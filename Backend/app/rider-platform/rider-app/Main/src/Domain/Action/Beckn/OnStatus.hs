{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Beckn.OnStatus
  ( onStatus,
    DOnStatusReq (..),
    RideDetails (..),
    OnStatusFareBreakup (..),
    NewRideInfo (..),
    RideStartedInfo (..),
    RideCompletedInfo (..),
    ValidatedOnStatusReq (..),
    BookingReallocationReq (..),
    validateRequest,
  )
where

import qualified Data.HashMap.Strict as HM
import qualified Domain.Action.Beckn.Common as DCommon
import qualified Domain.Action.Beckn.OnUpdate as OnUpdate
import qualified Domain.Types.Booking as DB
import qualified Domain.Types.BookingCancellationReason as DBCR
import qualified Domain.Types.BookingStatus as DB
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import qualified Domain.Types.VehicleVariant as DV
import Environment
import EulerHS.Prelude hiding (id)
import Kernel.Beam.Functions as B
import Kernel.External.Encryption
import Kernel.Sms.Config (SmsConfig)
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import Kernel.Tools.Logging
import Kernel.Types.Common hiding (id)
import Kernel.Types.Error
import Kernel.Types.Id (Id, cast)
import Kernel.Types.Version (CloudType)
import Kernel.Utils.Common
import Lib.SessionizerMetrics.Types.Event
import qualified Safety.Domain.Types.SafetySettings as Fields
import qualified Safety.Storage.Queries.SafetySettings as QSafetySettings
import SharedLogic.Payment as SPayment
import qualified SharedLogic.Person as SLP
import qualified SharedLogic.SharedRoute.Seats as Seats
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.Queries.Booking as QB
import qualified Storage.Queries.BookingCancellationReason as QBCR
import qualified Storage.Queries.Ride as QRide
import qualified Tools.Fields as Fields
import Tools.Metrics (HasBAPMetrics)

data DOnStatusReq = DOnStatusReq
  { bppBookingId :: Id DB.BPPBooking,
    rideDetails :: RideDetails
  }

data ValidatedOnStatusReq = ValidatedOnStatusReq
  { bppBookingId :: Id DB.BPPBooking,
    validatedRideDetails :: ValidatedRideDetails
  }

data NewRideInfo = NewRideInfo
  { bppRideId :: Id DRide.BPPRide,
    driverName :: Text,
    driverImage :: Maybe Text,
    driverMobileNumber :: Text,
    driverMobileCountryCode :: Maybe Text,
    driverRating :: Maybe Centesimal,
    driverRegisteredAt :: UTCTime,
    otp :: Text,
    vehicleNumber :: Text,
    vehicleColor :: Text,
    vehicleModel :: Text
  }

data RideStartedInfo = RideStartedInfo
  { rideStartTime :: UTCTime,
    driverArrivalTime :: Maybe UTCTime
  }

data RideCompletedInfo = RideCompletedInfo
  { rideEndTime :: UTCTime,
    fare :: Money,
    totalFare :: Money,
    fareBreakups :: [OnStatusFareBreakup],
    chargeableDistance :: HighPrecMeters,
    traveledDistance :: HighPrecMeters,
    paymentUrl :: Maybe Text
  }

data RideDetails
  = NewBookingDetails
  | RideAssignedDetails DCommon.RideAssignedReq
  | RideEnroutePickupDetails
  | RideStartedDetails DCommon.RideStartedReq
  | RideCompletedDetails DCommon.RideCompletedReq
  | BookingCancelledDetails DCommon.BookingCancelledReq
  | BookingReallocationDetails BookingReallocationReq
  | DriverArrivedDetails DCommon.DriverArrivedReq

data ValidatedRideDetails
  = ValidatedNewBookingDetails
  | ValidatedRideAssignedDetails DCommon.ValidatedRideAssignedReq
  | ValidatedRideEnroutePickupDetails
  | ValidatedRideStartedDetails DCommon.ValidatedRideStartedReq
  | ValidatedRideCompletedDetails DCommon.ValidatedRideCompletedReq
  | ValidatedFarePaidDetails DCommon.ValidatedFarePaidReq
  | ValidatedBookingCancelledDetails DCommon.ValidatedBookingCancelledReq
  | ValidatedBookingReallocationDetails ValidatedBookingReallocationReq
  | ValidatedDriverArrivedDetails DCommon.ValidatedDriverArrivedReq

data BookingReallocationReq = BookingReallocationReq
  { bookingDetails :: DCommon.BookingDetails,
    reallocationSource :: DBCR.CancellationSource,
    transactionId :: Text
  }

type ValidatedBookingReallocationReq = BookingReallocationReq

-- the same as OnUpdateFareBreakup
data OnStatusFareBreakup = OnStatusFareBreakup
  { amount :: HighPrecMoney,
    description :: Text
  }

data RideEntity = UpdatedRide DUpdatedRide | RenewedRide DRide.Ride

data DUpdatedRide = DUpdatedRide
  { ride :: DRide.Ride,
    rideOldStatus :: DRide.RideStatus
  }

buildRideEntity :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EncFlow m r, HasFlowEnv m r '["cloudType" ::: Maybe CloudType]) => DB.Booking -> (DRide.Ride -> DRide.Ride) -> DCommon.BookingDetails -> m RideEntity
buildRideEntity booking updRide newRideInfo = do
  mbExistingRide <- B.runInReplica $ QRide.findByBPPRideId newRideInfo.bppRideId
  case mbExistingRide of
    Nothing -> do
      mbMerchant <- CQM.findById booking.merchantId
      newRide <- buildNewRide mbMerchant booking newRideInfo
      pure $ RenewedRide (updRide newRide)
    Just existingRide -> do
      unless (existingRide.bookingId == booking.id) $ throwError (InvalidRequest "Invalid rideId")
      pure $ UpdatedRide $ DUpdatedRide {ride = updRide existingRide, rideOldStatus = existingRide.status}

rideBookingTransaction :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, HasField "storeRidesTimeLimit" r Int) => DB.BookingStatus -> DRide.RideStatus -> DB.Booking -> RideEntity -> m ()
rideBookingTransaction bookingNewStatus rideNewStatus booking rideEntity = do
  unless (booking.status == bookingNewStatus) $ do
    QB.updateStatus booking.riderId booking.id bookingNewStatus
  -- not making booking parties link inactive as this function is not used
  case rideEntity of
    UpdatedRide (DUpdatedRide {ride, rideOldStatus}) -> do
      unless (rideOldStatus == rideNewStatus) $ do
        QRide.updateMultiple ride.id ride
    RenewedRide renewedRide -> do
      QRide.createRide renewedRide

isStatusChanged :: DB.BookingStatus -> DB.BookingStatus -> RideEntity -> Bool
isStatusChanged bookingOldStatus bookingNewStatus rideEntity = do
  let bookingStatusChanged = bookingOldStatus == bookingNewStatus
  let rideStatusChanged = case rideEntity of
        UpdatedRide (DUpdatedRide {ride, rideOldStatus}) -> rideOldStatus == ride.status
        RenewedRide {} -> True
  bookingStatusChanged || rideStatusChanged

-- TODO: When making a onStatus request, make sure status only goes in forward direction.
onStatus ::
  ValidatedOnStatusReq ->
  Flow ()
onStatus req = withDynamicLogLevel "rider-onstatus-domain" $ do
  logDebug $ "RIDER_ONSTATUS_DOMAIN_DEBUG: Processing on_status domain logic for bppBookingId: " <> req.bppBookingId.getId
  booking <- QB.findByBPPBookingId req.bppBookingId >>= fromMaybeM (BookingDoesNotExist $ "BppBookingId: " <> req.bppBookingId.getId)
  logDebug $ "RIDER_ONSTATUS_DOMAIN_DEBUG: Found booking: " <> booking.id.getId <> " with status: " <> show booking.status
  if Seats.isSeat booking
    then onSeatStatus booking req.validatedRideDetails
    else onBookingStatus booking req.validatedRideDetails

-- | A shared-route run's on_status (the driver platform sends a ride's start, and may send its driver's arrival, as
-- on_status). Its BPP booking is the run's, which every seat names, so the booking found for it is any one of the seats:
-- the event is the run's, applied to the seats it concerns exactly as the same event sent as on_update is
-- ('OnUpdate.onUpdate': the seats at the run's first stop board on its start, and so on). The events on_update has no
-- seat dispatch for are not applied to the one seat found.
onSeatStatus :: DB.Booking -> ValidatedRideDetails -> Flow ()
onSeatStatus booking details = case asRunUpdate details of
  Just runUpdate -> OnUpdate.onUpdate runUpdate
  -- the run's driver set off to its first pickup before the run's activation: every seat waiting on it may track them
  Nothing | ValidatedRideEnroutePickupDetails <- details -> whenJust booking.bppBookingId $ \runId -> Seats.activeSeats runId >>= mapM_ DCommon.driverEnrouteToPickupHandler
  Nothing -> logInfo $ "shared-route run " <> Seats.runKey booking <> ": on_status event not applied to its seats"
  where
    asRunUpdate = \case
      ValidatedRideAssignedDetails request -> Just (OnUpdate.OUValidatedRideAssignedReq request)
      ValidatedDriverArrivedDetails request -> Just (OnUpdate.OUValidatedDriverArrivedReq request)
      ValidatedRideStartedDetails request -> Just (OnUpdate.OUValidatedRideStartedReq request)
      ValidatedRideCompletedDetails request -> Just (OnUpdate.OUValidatedRideCompletedReq request)
      ValidatedFarePaidDetails request -> Just (OnUpdate.OUValidatedFarePaidReq request)
      ValidatedBookingCancelledDetails request -> Just (OnUpdate.OUValidatedBookingCancelledReq request)
      ValidatedNewBookingDetails -> Nothing
      ValidatedRideEnroutePickupDetails -> Nothing
      ValidatedBookingReallocationDetails _ -> Nothing

onBookingStatus :: DB.Booking -> ValidatedRideDetails -> Flow ()
onBookingStatus booking validatedRideDetails =
  case validatedRideDetails of
    ValidatedNewBookingDetails -> do
      logDebug $ "RIDER_ONSTATUS_DOMAIN_DEBUG: Processing ValidatedNewBookingDetails for booking: " <> booking.id.getId
      mbExistingRide <- B.runInReplica $ QRide.findActiveByRBId booking.id
      unless (booking.status == bookingNewStatus) $ do
        QB.updateStatus booking.riderId booking.id bookingNewStatus
      -- not making booking parties link inactive as this function is not used
      whenJust mbExistingRide \existingRide -> do
        unless (existingRide.status == rideNewStatus) $ do
          QRide.updateStatus existingRide.id rideNewStatus
      where
        bookingNewStatus = DB.NEW
        rideNewStatus = DRide.CANCELLED
    ValidatedRideAssignedDetails request -> do
      logDebug $ "RIDER_ONSTATUS_DOMAIN_DEBUG: Processing ValidatedRideAssignedDetails for booking: " <> booking.id.getId
      DCommon.rideAssignedReqHandler request
    ValidatedRideEnroutePickupDetails -> do
      logDebug $ "RIDER_ONSTATUS_DOMAIN_DEBUG: Processing ValidatedRideEnroutePickupDetails for booking: " <> booking.id.getId
      DCommon.driverEnrouteToPickupHandler booking
    ValidatedDriverArrivedDetails request -> do
      logDebug $ "RIDER_ONSTATUS_DOMAIN_DEBUG: Processing ValidatedDriverArrivedDetails for booking: " <> booking.id.getId
      DCommon.driverArrivedReqHandler request
    ValidatedRideStartedDetails request -> do
      logDebug $ "RIDER_ONSTATUS_DOMAIN_DEBUG: Processing ValidatedRideStartedDetails for booking: " <> booking.id.getId
      DCommon.rideStartedReqHandler request
    ValidatedRideCompletedDetails request -> do
      logDebug $ "RIDER_ONSTATUS_DOMAIN_DEBUG: Processing ValidatedRideCompletedDetails for booking: " <> booking.id.getId
      DCommon.rideCompletedReqHandler request
    ValidatedFarePaidDetails request -> do
      logDebug $ "RIDER_ONSTATUS_DOMAIN_DEBUG: Processing ValidatedFarePaidDetails for booking: " <> booking.id.getId
      DCommon.farePaidReqHandler request
    ValidatedBookingCancelledDetails request -> do
      logDebug $ "RIDER_ONSTATUS_DOMAIN_DEBUG: Processing ValidatedBookingCancelledDetails for booking: " <> booking.id.getId
      DCommon.bookingCancelledReqHandler request
    ValidatedBookingReallocationDetails BookingReallocationReq {bookingDetails, reallocationSource} -> do
      logDebug $ "RIDER_ONSTATUS_DOMAIN_DEBUG: Processing ValidatedBookingReallocationDetails for booking: " <> booking.id.getId
      rideEntity <- buildRideEntity booking updateReallocatedRide bookingDetails
      let rideId = case rideEntity of
            UpdatedRide (DUpdatedRide {ride}) -> ride.id
            RenewedRide ride -> ride.id
      bookingCancellationReason <- mkBookingCancellationReason booking (Just rideId) reallocationSource
      rideBookingTransaction bookingNewStatus rideNewStatus booking rideEntity
      when (isStatusChanged booking.status bookingNewStatus rideEntity) $ do
        QBCR.upsert bookingCancellationReason
      where
        bookingNewStatus = DB.AWAITING_REASSIGNMENT
        rideNewStatus = DRide.CANCELLED
        updateReallocatedRide newRide = newRide{DRide.status = rideNewStatus}

validateRequest ::
  ( MonadFlow m,
    HasField "minTripDistanceForReferralCfg" r (Maybe Distance),
    CacheFlow m r,
    EsqDBFlow m r,
    HasBAPMetrics m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasLongDurationRetryCfg r c,
    EventStreamFlow m r,
    EsqDBReplicaFlow m r,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["nwAddress" ::: BaseUrl, "smsCfg" ::: SmsConfig, "cloudType" ::: Maybe CloudType],
    HasField "hotSpotExpiry" r Seconds
  ) =>
  DOnStatusReq ->
  m ValidatedOnStatusReq
validateRequest req@DOnStatusReq {..} = do
  case req.rideDetails of
    NewBookingDetails -> do
      let validatedRideDetails = ValidatedNewBookingDetails
      return ValidatedOnStatusReq {..}
    RideAssignedDetails request -> do
      rideDetails' <- DCommon.validateRideAssignedReq request
      let validatedRideDetails = ValidatedRideAssignedDetails rideDetails'
      return ValidatedOnStatusReq {..}
    RideEnroutePickupDetails -> do
      let validatedRideDetails = ValidatedRideEnroutePickupDetails
      return ValidatedOnStatusReq {..}
    DriverArrivedDetails request -> do
      rideDetails' <- DCommon.validateDriverArrivedReq request
      let validatedRideDetails = ValidatedDriverArrivedDetails rideDetails'
      return ValidatedOnStatusReq {..}
    RideStartedDetails request -> do
      rideDetails' <- DCommon.validateRideStartedReq request
      let validatedRideDetails = ValidatedRideStartedDetails rideDetails'
      return ValidatedOnStatusReq {..}
    RideCompletedDetails request -> do
      rideDetails' <- DCommon.validateRideCompletedReq request
      case rideDetails' of
        Left rideDetails'' -> do
          let validatedRideDetails = ValidatedRideCompletedDetails rideDetails''
          return ValidatedOnStatusReq {..}
        Right rideDetails'' -> do
          let validatedRideDetails = ValidatedFarePaidDetails rideDetails''
          return ValidatedOnStatusReq {..}
    BookingCancelledDetails request -> do
      rideDetails' <- DCommon.validateBookingCancelledReq request
      let validatedRideDetails = ValidatedBookingCancelledDetails rideDetails'
      return ValidatedOnStatusReq {..}
    BookingReallocationDetails request -> do
      let validatedRideDetails = ValidatedBookingReallocationDetails request
      return ValidatedOnStatusReq {..}

buildNewRide :: (MonadFlow m, EncFlow m r, CacheFlow m r, EsqDBFlow m r, HasFlowEnv m r '["cloudType" ::: Maybe CloudType]) => Maybe DM.Merchant -> DB.Booking -> DCommon.BookingDetails -> m DRide.Ride
buildNewRide mbMerchant booking DCommon.BookingDetails {..} = do
  id <- generateGUID
  shortId <- generateShortId
  now <- getCurrentTime
  let fromLocation = booking.fromLocation
      (toLocation, stops) = case booking.bookingDetails of
        DB.OneWayDetails details -> (Just details.toLocation, DB.ownStops booking.tripCategory details.stops)
        DB.RentalDetails details -> (details.stopLocation, details.stops)
        -- EasyBooking is destination-less: no toLocation, no stops.
        DB.EasyBookingDetails _ -> (Nothing, [])
        DB.DriverOfferDetails details -> (Just details.toLocation, details.stops)
        DB.OneWaySpecialZoneDetails details -> (Just details.toLocation, details.stops)
        DB.InterCityDetails details -> (Just details.toLocation, [])
        DB.AmbulanceDetails details -> (Just details.toLocation, [])
        DB.DeliveryDetails details -> (Just details.toLocation, [])
        DB.MeterRideDetails details -> (details.toLocation, [])
  let allowedEditLocationAttempts = Just $ maybe 0 (.numOfAllowedEditLocationAttemptsThreshold) mbMerchant
  let allowedEditPickupLocationAttempts = Just $ maybe 0 (.numOfAllowedEditPickupLocationAttemptsThreshold) mbMerchant
  driverPhoneNumber' <- encrypt driverMobileNumber
  driverAlternateNumber' <- mapM encrypt driverAlternatePhoneNumber
  cloudType <- asks (.cloudType)
  let createdAt = now
      updatedAt = now
      merchantId = Just booking.merchantId
      merchantOperatingCityId = Just booking.merchantOperatingCityId
      bookingId = booking.id
      status = DRide.NEW
      vehicleVariant = fromMaybe (DV.castServiceTierToVariant booking.vehicleServiceTierType) assignedVehicleVariant
      vehicleServiceTierType = Just booking.vehicleServiceTierType
      trackingUrl = Nothing
      fare = Nothing
      totalFare = Nothing
      chargeableDistance = Nothing
      isPetRide = booking.isPetRide
      traveledDistance = Nothing
      driverArrivalTime = Nothing
      rideStartTime = Nothing
      rideEndTime = Nothing
      rideRating = Nothing
      isFreeRide = Nothing
      safetyCheckStatus = Nothing
      endOtp = Nothing
      returnOtp = Nothing
      returnStartedAt = Nothing
      startOdometerReading = Nothing
      endOdometerReading = Nothing
      driversPreviousRideDropLoc = Nothing
      showDriversPreviousRideDropLoc = False
      clientId = booking.clientId
      backendAppVersion = Nothing
      backendConfigVersion = Nothing
      clientBundleVersion = Nothing
      clientConfigVersion = Nothing
      clientDevice = Nothing
      clientSdkVersion = Nothing
      tollConfidence = Nothing
      distanceUnit = booking.distanceUnit
      paymentStatus = DRide.NotInitiated
      driverAccountId = Nothing
      vehicleAge = Nothing
      driverPhoneNumber = Just driverPhoneNumber'
      driverAlternateNumber = driverAlternateNumber'
      onlinePayment = SPayment.isOnlinePayment mbMerchant booking
      cancellationFeeIfCancelled = Nothing
      cancellationFeeImmediateCapture = Nothing
      cancellationFeeStatus = Nothing
      isAlreadyFav = Just False
      favCount = Just 0
      safetyJourneyStatus = Nothing
      destinationReachedAt = Nothing
      estimatedEndTimeRange = Nothing
      tipAmount = Nothing
      hasStops = booking.hasStops
      wasRideSafe = Nothing
      feedbackSkipped = False
      pickupRouteCallCount = Just 0
      talkedWithDriver = Nothing
      isSafetyPlus = booking.preferSafetyPlus
      billingCategory = booking.billingCategory
      isInsured = booking.isInsured
      insuredAmount = booking.insuredAmount
      cancellationChargesOnCancel = Nothing
      cancellationPaymentCharge = Nothing
      cancellationPaymentChargeTaxBreakup = Nothing
      pickupEtaLogicVersion = Nothing
      commission = booking.commission
      paymentCharge = booking.paymentCharge
      paymentChargeBearer = booking.paymentChargeBearer
      pickupSpeedInMPS = Nothing
      refundRequestStatus = Nothing
      sosId = Nothing
      offersFraudCheckFailureReason = booking.offersFraudCheckFailureReason
      enrouteToPickupAt = Nothing
      driverArrivalStatus = Nothing
  mbSafetySettings <- QSafetySettings.findByPersonId (cast booking.riderId)
  enableOtpLessRide <- Just <$> SLP.isOtpLessRide booking (mbSafetySettings >>= (.enableOtpLessRide))
  -- driverMobileNumber is still written so pods on releases where it is non-null can read the row.
  pure $ DRide.Ride {driverMobileNumber = Just driverMobileNumber, cloudType = cloudType, isTierUpgrade = Just isTierUpgrade, assignedServiceTierName = assignedServiceTierName, enableOtpLessRide = enableOtpLessRide, rideTags = Nothing, collectedFare = Nothing, collectedFareAt = Nothing, collectedFareTollPendingConfirmation = Nothing, collectedFareDiscount = Nothing, acUpgradeOffer = Nothing, acUpgradeCharge = Nothing, ..}

mkBookingCancellationReason ::
  (MonadFlow m) =>
  DB.Booking ->
  Maybe (Id DRide.Ride) ->
  DBCR.CancellationSource ->
  m DBCR.BookingCancellationReason
mkBookingCancellationReason booking mbRideId cancellationSource = do
  now <- getCurrentTime
  return $
    DBCR.BookingCancellationReason
      { bookingId = booking.id,
        rideId = mbRideId,
        merchantId = Just booking.merchantId,
        distanceUnit = booking.distanceUnit,
        source = cancellationSource,
        reasonCode = Nothing,
        reasonStage = Nothing,
        additionalInfo = Nothing,
        driverCancellationLocation = Nothing,
        faultParty = Nothing,
        driverDistToPickup = Nothing,
        riderId = Just booking.riderId,
        riderAcknowledgedAt = Nothing,
        createdAt = now,
        updatedAt = now
      }
