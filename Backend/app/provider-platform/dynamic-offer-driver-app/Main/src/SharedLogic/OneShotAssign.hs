{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | One-shot assignment (docs/backend/design/one-shot-assign-plan.md): for enabled value-add-NP
-- BAPs with auto-assign, the driver's accept creates booking + ride here in one
-- synchronous sequence and informs the BAP through a single internal API call,
-- replacing the on_select -> init -> on_init -> confirm -> on_confirm relay.
-- Rows are written once in their final state (booking is born TRIP_ASSIGNED); the
-- only kept transition is SearchTry ACTIVE -> COMPLETED, the cross-driver gate.
module SharedLogic.OneShotAssign
  ( OneShotAssignReq (..),
    oneShotAssign,
    buildOneShotAssignPayload,
    buildAssignedDriverRideRes,
  )
where

import BecknV2.OnDemand.Settlement (offerDiscountForEstimate, offerIdForEstimate, offerIncludedChargesForEstimate, offerRedemptionMethodForEstimate)
import qualified Data.Text as T
import qualified Domain.Action.Beckn.Init as DInit
import qualified Domain.Action.UI.Person as SP
import qualified Domain.Action.UI.Ride as DRideUI
import qualified Domain.Action.UI.Ride.Common as RideCommon
import qualified Domain.Action.UI.RideDetails as RD
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.DriverInformation as DDI
import qualified Domain.Types.DriverQuote as DDQ
import qualified Domain.Types.DriverStats as DStats
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.OnUpdate as DOU
import qualified Domain.Types.Person as DPerson
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideDetails as DRD
import qualified Domain.Types.SearchRequest as DSR
import qualified Domain.Types.SearchTry as DST
import Domain.Types.TransporterConfig (TransporterConfig)
import qualified Domain.Types.Vehicle as DVeh
import Environment
import Kernel.External.Encryption (decrypt)
import qualified Kernel.External.Types as KET
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.Beckn.Domain as BecknDomain
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import SharedLogic.Booking (cancelBooking)
import qualified SharedLogic.CallBAP as BP
import qualified SharedLogic.CallBAPInternal as CallBAPInternal
import SharedLogic.Cancel (mkCancelSearchInitLockKey)
import SharedLogic.FareCalculator (mkFareParamsBreakups)
import qualified SharedLogic.MetricsLabels as SML
import SharedLogic.QuickRetry (withQuickRetry)
import SharedLogic.Ride (deactivateExistingQuotes, initializeRide)
import qualified Storage.CachedQueries.BapMetadata as CQSM
import qualified Storage.CachedQueries.Exophone as CQExophone
import qualified Storage.CachedQueries.ValueAddNP as CQVAN
import Storage.ConfigPilot.Config.Exophone (ExophoneDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.FareParameters as QFP
import qualified Storage.Queries.FleetDriverAssociation as QFDA
import qualified Storage.Queries.RiderDetails as QRD
import qualified Storage.Queries.SearchTry as QST
import qualified Storage.Queries.StopInformation as QSI
import Tools.Error
import Tools.Event
import qualified Tools.Fields as Fields
import qualified Tools.Metrics as Metrics
import Tools.Utils (generateTwillioCallerIdentity)

data OneShotAssignReq = OneShotAssignReq
  { merchant :: DM.Merchant,
    searchReq :: DSR.SearchRequest,
    searchTry :: DST.SearchTry,
    driverQuote :: DDQ.DriverQuote,
    driver :: DPerson.Person,
    -- | Already loaded by respondQuote; carried through so the callback payload
    -- builder does not re-read them.
    driverStats :: DStats.DriverStats,
    clientId :: Maybe Text,
    transporterConfig :: TransporterConfig
  }

-- | Returns the same 'RideCommon.DriverRideRes' the /driver/ride/{rideId} endpoint
-- would serve for the just-created ride, so respondQuote can hand it back in the
-- accept response; Nothing only when the assignment succeeded but the response
-- payload could not be built (the driver app then falls back to fetching the ride).
oneShotAssign :: OneShotAssignReq -> Flow (Maybe RideCommon.DriverRideRes)
oneShotAssign OneShotAssignReq {..} = do
  now <- getCurrentTime
  -- Same lock Beckn init takes: a concurrent cancel-search deactivates the quote after
  -- this lock releases, so holding it means the assignment below cannot race the cancel.
  isLockAcquired <- Redis.tryLockRedis (mkCancelSearchInitLockKey searchReq.transactionId) 30
  unless isLockAcquired $ throwError CustomerCancelled
  result <- withTryCatch "oneShotAssign" $ do
    let bArgs =
          DInit.BuildBookingReq
            { merchantId = merchant.id,
              bapId = searchReq.bapId,
              bapCity = searchReq.bapCity,
              bapCountry = searchReq.bapCountry,
              maxEstimatedDistance = Nothing,
              estimateId = driverQuote.estimateId.getId,
              isInsured = Nothing,
              insuredAmount = Nothing,
              displayBookingId = Nothing,
              discountAmount = offerDiscountForEstimate driverQuote.estimateId.getId searchTry.estimateOfferDiscounts,
              fixedPriceIncludedCharges = offerIncludedChargesForEstimate driverQuote.estimateId.getId searchTry.estimateOfferDiscounts,
              fixedPriceRedemptionMethod = readMaybe . T.unpack =<< offerRedemptionMethodForEstimate driverQuote.estimateId.getId searchTry.estimateOfferDiscounts,
              selectedOfferId = offerIdForEstimate driverQuote.estimateId.getId searchTry.estimateOfferDiscounts,
              paymentChargeDetails = searchTry.paymentChargeDetails,
              paymentStatus = Nothing, -- no init on this path; NOT_PAID until confirm / update says otherwise
              initialStatus = DRB.TRIP_ASSIGNED,
              riderId = searchReq.riderId,
              riderName = searchReq.riderName
            }
    mbRiderConsent <- maybe (pure Nothing) (fmap (>>= (.consentToShareMobileNumber)) . QRD.findById) searchReq.riderId
    booking <- (\b -> b {DRB.numberShareConsent = mbRiderConsent}) <$> DInit.buildBooking bArgs searchReq driverQuote searchTry.billingCategory driverQuote.id.getId driverQuote.tripCategory now Nothing Nothing (Just driverQuote.distanceToPickup) Nothing searchReq.configInExperimentVersions driverQuote.coinsRewardedOnGoldTierRide driverQuote.preferenceMatchScore (Just driverQuote.searchTryId) (Just driverQuote.durationToPickup) searchTry.emailDomain searchTry.businessEmailDomain driverQuote.isAutoAccepted searchTry.addOnData
    triggerBookingCreatedEvent BookingEventData {booking = booking, personId = driverQuote.driverId, merchantId = merchant.id}
    QRB.createBooking booking
    QFP.updatePaymentCharge driverQuote.fareParams booking.fareParams
    -- One-shot bypasses the Beckn confirm handler, whose mkDConfirmResp is the only other
    -- BPP_booking_created_count site, so increment here too or one-shot bookings are uncounted.
    cityLabel <- SML.getCityLabel booking.merchantOperatingCityId
    metricsDistanceBucketEdges <- SML.getDistanceBucketEdges booking.merchantOperatingCityId
    let (pickupZone, dropZone) = SML.specialZoneLabels booking.area
    Metrics.incrementBookingCreatedCount merchant.shortId.getShortId cityLabel (show booking.vehicleServiceTier) (SML.distanceBucketLabel metricsDistanceBucketEdges booking.estimatedDistance) pickupZone dropZone
    -- Assignment gate, same transition Beckn init performs: any driver responding after
    -- this gets RideRequestAlreadyAccepted from respondQuote.
    QST.updateStatus DST.COMPLETED searchTry.id
    QST.markReallocationOutcome searchTry
    -- From here the booking row exists: any failure must cancel it (silently — the BAP
    -- never learned of it) and expire the customer's search, mirroring the Beckn
    -- confirm errHandler, or we'd strand an orphaned TRIP_ASSIGNED booking.
    postBookingResult <- withTryCatch "oneShotAssign:postBooking" $ do
      mFleetAssociation <- QFDA.findByDriverId driver.id True
      (ride, rideDetails, vehicle) <- initializeRide merchant driver booking Nothing Nothing clientId Nothing (mFleetAssociation <&> (.fleetOwnerId) <&> Id) True True Nothing
      void $ deactivateExistingQuotes booking.merchantOperatingCityId merchant.id driver.id driverQuote.searchTryId (mkPrice (Just driverQuote.currency) driverQuote.estimatedFare) (Just transporterConfig)
      driverInfo <- QDI.findById driver.id >>= fromMaybeM DriverInfoNotFound
      -- Everything the payload builder would otherwise re-read is already in hand;
      -- rideDetails in particular would be a replica read of a row created
      -- milliseconds ago (replica-lag abort risk, not just wasted latency).
      let prefetch =
            BP.RideAssignedPrefetch
              { merchant = Just merchant,
                driverInfo = Just driverInfo,
                driverStats = Just driverStats,
                transporterConfig = Just transporterConfig,
                rideDetails = Just rideDetails
              }
      fork "one-shot assign callback to BAP" $ do
        callbackResult <- withTryCatch "oneShotAssignCallback" $ do
          payload <- buildOneShotAssignPayload prefetch booking ride driver vehicle driverQuote
          appBackendBapInternal <- asks (.appBackendBapInternal)
          void $ withQuickRetry $ CallBAPInternal.oneShotAssign appBackendBapInternal.apiKey appBackendBapInternal.url payload
        case callbackResult of
          Right _ -> logInfo $ "One-shot assign callback delivered for booking " <> booking.id.getId
          Left err -> do
            logError $ "One-shot assign callback failed for booking " <> booking.id.getId <> ", cancelling: " <> show err
            abortOneShotBooking booking
      -- Response enrichment only: a failure here must not abort a completed
      -- assignment, so it degrades to Nothing instead of propagating into the
      -- booking-cancelling handler below.
      rideResResult <- withTryCatch "oneShotAssign:driverRideRes" $ buildAssignedDriverRideRes driver driverInfo transporterConfig booking ride rideDetails
      case rideResResult of
        Right res -> pure (Just res)
        Left err -> do
          logError $ "One-shot assign: building driver ride response failed for ride " <> ride.id.getId <> ": " <> show err
          pure Nothing
    case postBookingResult of
      Right mbRideRes -> pure mbRideRes
      Left err -> do
        logError $ "One-shot assign failed after booking creation for booking " <> booking.id.getId <> ", cancelling: " <> show err
        abortOneShotBooking booking
        throwM err
  Redis.unlockRedis (mkCancelSearchInitLockKey searchReq.transactionId)
  either throwM pure result
  where
    abortOneShotBooking booking = do
      -- Guarded so a cancel failure (lock contention etc.) can't skip the search-expired
      -- signal below and leave the customer waiting forever.
      -- Notifying cancel, NOT silent: the callback having failed does not prove the BAP
      -- has nothing — a timed-out first attempt can still complete server-side after we
      -- give up, leaving the customer a ride whose BPP side we cancelled (measured
      -- ~3-15 ghost rides/day). The on_cancel closes that ride; when the BAP truly has
      -- no booking it NACKs booking-not-found inside the notify fork, which is
      -- harmless. The customer additionally gets rideSearchExpired below either way.
      cancelResult <- withTryCatch "oneShotAssignCancelBooking" $ cancelBooking booking (Just driver) merchant
      case cancelResult of
        Left cancelErr -> logError $ "One-shot assign: cancelling booking " <> booking.id.getId <> " failed: " <> show cancelErr
        Right _ -> pure ()
      appBackendBapInternal <- asks (.appBackendBapInternal)
      void $
        withTryCatch "oneShotAssignRideSearchExpired" $
          CallBAPInternal.rideSearchExpired appBackendBapInternal.apiKey appBackendBapInternal.url (CallBAPInternal.RideSearchExpiredReq {transactionId = searchReq.transactionId})

-- | Derives the internal payload from the same builder the Beckn on_confirm/on_update
-- RIDE_ASSIGNED paths use (rideAssignedCommon), so driver image, birthday, favourites,
-- tier upgrade and vehicle-model refill behave identically in both flows.
buildOneShotAssignPayload :: BP.RideAssignedPrefetch -> DRB.Booking -> DRide.Ride -> DPerson.Person -> DVeh.Vehicle -> DDQ.DriverQuote -> Flow CallBAPInternal.OneShotAssignReq
buildOneShotAssignPayload prefetch booking ride driver vehicle driverQuote = do
  buildReq <- BP.rideAssignedCommonPrefetched prefetch booking ride driver vehicle
  rideAssignedReq <- case buildReq of
    DOU.RideAssignedBuildReq r -> pure r
    DOU.ScheduledRideAssignedBuildReq r -> pure r
    _ -> throwError $ InternalError "rideAssignedCommon returned an unexpected build request"
  let bookingDetails = rideAssignedReq.bookingDetails
  driverName <- SP.getPersonFullName driver & fromMaybeM (PersonFieldNotPresent "firstName")
  driverMobile <- mapM decrypt driver.mobileNumber >>= fromMaybeM (PersonFieldNotPresent "mobileNumber")
  let fareBreakups = mkFareParamsBreakups True identity CallBAPInternal.OneShotFareBreakupItem booking.fareParams
  pure
    CallBAPInternal.OneShotAssignReq
      { transactionId = booking.transactionId,
        bppEstimateId = driverQuote.estimateId.getId,
        bppQuoteId = driverQuote.id.getId,
        bppBookingId = booking.id.getId,
        bppRideId = ride.id.getId,
        currency = booking.currency,
        estimatedFare = booking.estimatedFare,
        commission = if isJust booking.commission || isJust booking.cancellationDuesCommission then Just (fromMaybe 0 booking.commission + fromMaybe 0 booking.cancellationDuesCommission) else Nothing,
        paymentCharge = booking.paymentCharge,
        paymentChargeBearer = booking.paymentChargeBearer,
        paymentChargeDetails = booking.paymentChargeDetails,
        fareBreakups = fareBreakups,
        quoteValidTill = driverQuote.validTill,
        otp = fromMaybe ride.otp ride.endOtp,
        trackingUrl = ride.trackingUrl,
        driverDetails =
          CallBAPInternal.OneShotDriverDetails
            { name = driverName,
              mobileCountryCode = driver.mobileCountryCode,
              mobileNumber = driverMobile,
              rating = SP.roundToOneDecimal <$> bookingDetails.driverStats.rating,
              registeredAt = Just driver.createdAt,
              image = rideAssignedReq.image,
              isDriverBirthDay = rideAssignedReq.isDriverBirthDay,
              accountId = Nothing, -- online payment is out of one-shot scope (phase 1 is cash/postpaid)
              callIdentity = generateTwillioCallerIdentity driver.id <$ booking.riderCallIdentity
            },
        vehicleDetails =
          CallBAPInternal.OneShotVehicleDetails
            { number = bookingDetails.vehicle.registrationNo,
              color = Just bookingDetails.vehicle.color,
              model = Just bookingDetails.vehicle.model,
              variant = bookingDetails.vehicle.variant,
              serviceTierType = booking.vehicleServiceTier,
              serviceTierName = Just booking.vehicleServiceTierName,
              vehicleAge = rideAssignedReq.vehicleAge
            },
        distanceToPickup = Just driverQuote.distanceToPickup,
        durationToPickup = Just driverQuote.durationToPickup,
        previousRideEndPos = ride.previousRideTripEndPos,
        isAlreadyFav = rideAssignedReq.isAlreadyFav,
        favCount = Just rideAssignedReq.favCount,
        isSafetyPlus = rideAssignedReq.isSafetyPlus,
        isFreeRide = rideAssignedReq.isFreeRide,
        specialLocationTag = booking.specialLocationTag,
        isTierUpgrade = rideAssignedReq.isTierUpgrade,
        assignedServiceTierName = rideAssignedReq.assignedServiceTierName,
        billingCategory = booking.billingCategory,
        oldBppBookingId = Nothing,
        betterDriverAbortRadiusMeters = rideAssignedReq.betterDriverAbortRadiusMeters,
        acUpgradeOffer = rideAssignedReq.acUpgradeOffer
      }

-- | The same payload getDriverRideById serves for this ride, built from the entities
-- already in hand: the ride/rideDetails rows were written milliseconds ago, so the
-- replica reads the shared buildDriverRideResItem does would race replication lag.
-- Rating is Nothing (the ride was just born) and earnings labels are Nothing
-- (getDriverRideById only adds them when financeData=true is requested).
-- Shared by one-shot assign and the static-offer accept path — both create the
-- ride synchronously inside the driver's accept.
buildAssignedDriverRideRes :: DPerson.Person -> DDI.DriverInformation -> TransporterConfig -> DRB.Booking -> DRide.Ride -> DRD.RideDetails -> Flow RideCommon.DriverRideRes
buildAssignedDriverRideRes driver driverInfo transporterConfig booking ride rideDetails = do
  let driverLanguage = fromMaybe KET.ENGLISH driver.language
  driverNumber <- RD.getDriverNumber rideDetails
  mbExophone <- listToMaybe <$> getConfig (ExophoneDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId, phoneNumber = Just booking.primaryExophone, callService = Nothing, exophoneType = Nothing}) (Just (maybeToList <$> CQExophone.findByPrimaryPhone booking.merchantOperatingCityId booking.primaryExophone))
  bapMetadata <- CQSM.findBySubscriberIdAndDomain (Id booking.bapId) BecknDomain.MOBILITY
  callingOption <- DRideUI.effectiveCallingOption transporterConfig
  resolvedCalling <- DRideUI.resolveCallingNumber booking ride callingOption (RideCommon.mkExoPhone mbExophone booking)
  isValueAddNP <- CQVAN.isValueAddNP booking.bapId
  stopsInfo <- if fromMaybe False ride.hasStops then QSI.findAllByRideId ride.id else pure []
  RideCommon.mkDriverRideRes driverLanguage Nothing rideDetails driverNumber Nothing mbExophone (ride, booking) bapMetadata ride.driverGoHomeRequestId (Just driverInfo) isValueAddNP stopsInfo resolvedCalling transporterConfig.showRoutePerRequest transporterConfig.enableManualArrival Nothing driver.clientFeatures
