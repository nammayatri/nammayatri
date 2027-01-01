{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.Ride where

import Control.Applicative ((<|>))
import qualified Data.HashMap.Strict as HM
import Data.String.Conversions (cs)
import qualified Data.Text as T
import qualified Domain.Types as DTrip
import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.BookingUpdateRequest as DBUR
import qualified Domain.Types.Common as SReqD
import qualified Domain.Types.DriverGoHomeRequest as DGetHomeRequest
import qualified Domain.Types.DriverInformation as DDI
import qualified Domain.Types.DriverQuote as Fields
import qualified Domain.Types.DriverRidePayoutBankAccount as DDPBA
import qualified Domain.Types.FareParameters as DFP
import Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity as DTMM
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import Domain.Types.Person
import qualified Domain.Types.Person as DPerson
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideDetails as SRD
import qualified Domain.Types.RideRelatedNotificationConfig as DRN
import Domain.Types.SearchRequestForDriver
import qualified Domain.Types.SearchRequestForDriver as SReqD
import Domain.Types.SearchTry
import qualified Domain.Types.ServiceTierType as DST
import Domain.Types.TranslationKey (textAsReceived, translatedTextWithFallback)
import Domain.Types.TranslationKeys (DriverPushKey (..))
import qualified Domain.Types.TranslationKeys as TK
import qualified Domain.Types.TransporterConfig as DTC
import qualified Domain.Types.Vehicle as DVeh
import qualified Domain.Types.VehicleRegistrationCertificate as DVRC
import qualified Domain.Types.VehicleServiceTier as Fields
import Domain.Types.VehicleVariant (castServiceTierToVehicleCategory)
import Domain.Utils
import Environment
import Kernel.External.Encryption (decrypt)
import Kernel.External.Maps (LatLong (..))
import qualified Kernel.External.Maps.Types as Maps
import qualified Kernel.External.Notification as Notification
import Kernel.External.Types (ServiceFlow)
import qualified Kernel.External.Types as KET
import Kernel.Prelude
import Kernel.Sms.Config (SmsConfig)
import qualified Kernel.Storage.Clickhouse.Config as CH
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics, DeploymentVersion)
import Kernel.Types.Id
import Kernel.Types.Version (CloudType)
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified Lib.DriverScore as DS
import qualified Lib.DriverScore.Types as DST
import Lib.Finance.Balance (withOwnerLock)
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Domain.Types.Account as Fields
import qualified Lib.Finance.Domain.Types.LedgerEntry as Fields
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified "location-updates" Lib.LocationUpdates as LocUpd
import qualified Lib.Payment.Domain.Types.Offer as DOffer
import qualified Lib.Payment.Domain.Types.PayoutRequest as DPR
import Lib.Scheduler.Environment (JobCreator)
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import Lib.SessionizerMetrics.Types.Event (EventStreamFlow)
import qualified Lib.Types.SpecialLocation as SL
import SharedLogic.Allocator (AllocatorJobType (..), CheckDriverPickupProgressJobData (..))
import qualified SharedLogic.Analytics as Analytics
import qualified SharedLogic.BehaviourManagement.RecordOffence as RecordOffence
import SharedLogic.BehaviourManagement.RideFacts (ZeroMoment (..), mkRideFacts)
import qualified SharedLogic.CallBAPInternal as CallBAPInternal
import SharedLogic.ClientFeatures (ClientFeature (OFFER_WALLET_SPLIT), hasClientFeature)
import qualified SharedLogic.DriverPool as DP
import qualified SharedLogic.External.LocationTrackingService.Flow as LF
import qualified SharedLogic.External.LocationTrackingService.Types as LT
import qualified SharedLogic.FareCalculator as FC
import qualified SharedLogic.FarePolicy as SFP
import SharedLogic.Finance.PostActions (PostActionsEnv)
import SharedLogic.Finance.Prepaid
import SharedLogic.Finance.Wallet (getPrepaidOfferHoldTotalExcluding, removePrepaidOfferHold, reserveWalletForCashRide, resolveIsOnlineFromBooking, voidWalletHoldByReference)
import qualified SharedLogic.FindAnotherDriver as FindAnotherDriver
import qualified SharedLogic.FleetEngine as FleetEngine
import qualified SharedLogic.MetricsLabels as SML
import qualified SharedLogic.PassengerLuggage as SPL
import qualified SharedLogic.ScheduledNotifications as SN
import qualified Storage.CachedQueries.Driver.GoHomeRequest as CQDGR
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Translations as CQTranslations
import qualified Storage.CachedQueries.ValueAddNP as CQVAN
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import Storage.ConfigPilot.Config.RideRelatedNotificationConfig (RideRelatedNotificationConfigDimensions (..))
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.BusinessEvent as QBE
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.DriverQuote as QDQ
import qualified Storage.Queries.DriverRidePayoutBankAccount as QDRPB
import qualified Storage.Queries.FareParameters as QFP
import qualified Storage.Queries.FleetDriverAssociationExtra as QFDA
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RideDetails as QRideD
import qualified Storage.Queries.RiderDetails as QRiderD
import qualified Storage.Queries.SearchRequestForDriver as QSRD
import Storage.Queries.Vehicle as QVeh
import Storage.Queries.VehicleRegistrationCertificate as QVRC
import Tools.Error
import Tools.Event
import qualified Tools.Fields as Fields
import qualified Tools.Metrics as Metrics
import qualified Tools.Notifications as Notify

-- | Used to allow unsubscribed drivers for special "Kaali Peeli" rides.
isKaaliPeeliBooking :: DBooking.Booking -> Bool
isKaaliPeeliBooking booking =
  let nameLower = T.toLower booking.vehicleServiceTierName
      tierNameOk = "kaali peeli" `T.isInfixOf` nameLower
   in tierNameOk

validateRideLocation :: (MonadThrow m, Log m) => LatLong -> m ()
validateRideLocation point =
  when (point.lat == 0 && point.lon == 0) $ do
    logError "Invalid ride location (0, 0) received"
    throwError InvalidRideLocation

-- | What a booking's holds are keyed by: the search try whose offer holds convert into them, and the
-- fleet owner whose wallet pays (Nothing: the driver's own).
resolveBookingHoldKeys :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id Person -> DBooking.Booking -> Maybe (Id Person) -> m (Maybe Text, Maybe Text)
resolveBookingHoldKeys driverId booking mFleetOwnerId = do
  mbSearchTryId <- fmap ((.getId) . (.searchTryId)) <$> QDQ.findById (Id booking.quoteId)
  mbFinanceFleetOwnerId <- QFDA.resolveFinanceFleetOwnerId driverId ((.getId) <$> mFleetOwnerId)
  pure (mbSearchTryId, mbFinanceFleetOwnerId)

-- | Check the cash-ride wallet and place its hold for a booking, ahead of 'initializeRide', with the same
-- wallet and search try 'initializeRide' uses. 'initializeRide' finds the hold and does not check again.
reserveCashRideWalletForBooking ::
  (BeamFlow m r, CacheFlow m r, EsqDBFlow m r, MonadFlow m, Finance.HasActorInfo m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r, PostActionsEnv r) =>
  DTC.TransporterConfig ->
  DPerson.Person ->
  DBooking.Booking ->
  Maybe (Id Person) ->
  m ()
reserveCashRideWalletForBooking transporterConfig driver booking mFleetOwnerId = do
  (mbSearchTryId, mbFinanceFleetOwnerId) <- resolveBookingHoldKeys driver.id booking mFleetOwnerId
  reserveWalletForCashRide transporterConfig driver booking mbFinanceFleetOwnerId mbSearchTryId

-- | What creating a ride asks of its environment. The driver app's Flow has all of it, and so does the allocator's,
-- which is how the shared-run engine hands a run to its bound vehicle in-process instead of calling the driver app.
type InitializeRideFlow m r c =
  ( ServiceFlow m r,
    MonadCatch m,
    EsqDBReplicaFlow m r,
    BeamFlow m r,
    Finance.HasActorInfo m r,
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r,
    CoreMetrics m,
    HasRequestId r,
    HasShortDurationRetryCfg r c,
    LT.HasLocationService m r,
    EventStreamFlow m r,
    JobCreator r m,
    FleetEngine.FleetEngineRetryFlow m r,
    Metrics.HasBPPMetrics m r,
    CH.ClickhouseFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    HasFlowEnv m r '["smsCfg" ::: SmsConfig],
    PostActionsEnv r,
    HasField "selfUIUrl" r BaseUrl,
    HasField "cloudType" r (Maybe CloudType),
    HasField "version" r DeploymentVersion,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasField "appBackendBapInternal" r CallBAPInternal.AppBackendBapInternal
  )

initializeRide ::
  InitializeRideFlow m r c =>
  Merchant ->
  DPerson.Person ->
  DBooking.Booking ->
  Maybe Text ->
  Maybe Bool ->
  Maybe Text ->
  Maybe Bool ->
  Maybe (Id Person) ->
  Bool ->
  -- | bookingPreAssigned: one-shot assignment creates the booking row directly as
  -- TRIP_ASSIGNED, so the status update here must be skipped (no double write).
  Bool ->
  -- | mbForcedScheduledAcceptanceMode: overrides the timing-based computation below with a
  -- fixed acceptance mode, for accept paths that aren't a driver's own self-accept (e.g. an
  -- ops or fleet-owner dashboard assignment). Nothing at every ordinary self-accept call site.
  Maybe DRide.ScheduledAcceptanceMode ->
  m (DRide.Ride, SRD.RideDetails, DVeh.Vehicle)
initializeRide merchant driver booking mbOtpCode enableFrequentLocationUpdates mbClientId enableOtpLessRide mFleetOwnerId monitorPickupProgress bookingPreAssigned mbForcedScheduledAcceptanceMode = releaseHoldsOnInitializeRideFailure booking driver.id mFleetOwnerId $ do
  let merchantId = merchant.id
      isPrepaidSubscriptionAndWalletEnabled = fromMaybe False merchant.prepaidSubscriptionAndWalletEnabled
      isSharedRun = DTrip.isSharedRouteTrip booking.tripCategory
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound booking.merchantOperatingCityId.getId)
  (mbSearchTryId, mbFinanceFleetOwnerId) <- resolveBookingHoldKeys driver.id booking mFleetOwnerId
  when isPrepaidSubscriptionAndWalletEnabled $ do
    let (counterpartyType, ownerId) = case mbFinanceFleetOwnerId of
          Just fleetOwnerId -> (counterpartyFleetOwner, fleetOwnerId)
          Nothing -> (counterpartyDriver, driver.id.getId)
        vehicleCategoryScopedPrepaidEnabled = fromMaybe False transporterConfig.subscriptionConfig.vehicleCategoryScopedPrepaidEnabled
        mbVehicleCategory = if vehicleCategoryScopedPrepaidEnabled then Just (castServiceTierToVehicleCategory booking.vehicleServiceTier) else Nothing
    mbAccount <- getPrepaidAccountByOwner counterpartyType ownerId mbVehicleCategory
    -- if prepaid wallet isolation is enabled and there is no account, throw an error. It will prevent the ride from being created.
    when (isPrepaidSubscriptionAndWalletEnabled && isNothing mbAccount) $ do
      logError $
        "Prepaid scoped RideCredit account missing at accept"
          <> " | counterpartyType="
          <> show counterpartyType
          <> " | ownerId="
          <> ownerId
          <> " | vehicleCategory="
          <> show mbVehicleCategory
          <> " | bookingId="
          <> booking.id.getId
      throwError $
        InvalidRequest "Prepaid ride credits are not available for this vehicle category. Purchase a subscription plan for this category."
    whenJust mbAccount $ \account -> do
      Redis.withWaitAndLockRedisWithTimeout (makeSubscriptionRunningBalanceLockKey ownerId) 10 10 50000 $ do
        mbAvailableBalance <- getPrepaidAvailableBalanceByOwner counterpartyType ownerId mbVehicleCategory
        otherPrepaidOfferHolds <- getPrepaidOfferHoldTotalExcluding ownerId mbSearchTryId
        existingBookingHold <- maybe 0 (.amount) <$> findPendingPrepaidHoldByReference account.id prepaidRideDebitReferenceType booking.id.getId
        let rideFare = FC.netRideFare booking.fareParams booking.estimatedFare
            threshold = fromMaybe 0 $ case mbFinanceFleetOwnerId of
              Just _ -> transporterConfig.subscriptionConfig.fleetPrepaidSubscriptionThreshold
              Nothing -> transporterConfig.subscriptionConfig.prepaidSubscriptionThreshold
            balance = fromMaybe 0 mbAvailableBalance
            fareSumTotal = FC.fareSum booking.fareParams Nothing
            fareScale = case booking.fareParams.bufferedFare of
              Just bf | fareSumTotal > 0 -> bf.getHighPrecMoney / fareSumTotal.getHighPrecMoney
              _ -> 1
            bufferedRideFare = HighPrecMoney (rideFare.getHighPrecMoney * fareScale)
        when (balance + existingBookingHold - otherPrepaidOfferHolds < bufferedRideFare + threshold) $ throwError (InvalidRequest "Low balance.")
        _ <-
          createPrepaidHold
            counterpartyType
            ownerId
            bufferedRideFare
            booking.currency
            booking.providerId.getId
            booking.merchantOperatingCityId.getId
            booking.id.getId
            Nothing
            mbVehicleCategory
            >>= fromEitherM (\err -> InternalError ("Failed to create prepaid hold: " <> show err))
        whenJust mbSearchTryId $ removePrepaidOfferHold ownerId
  reserveWalletForCashRide transporterConfig driver booking mbFinanceFleetOwnerId mbSearchTryId
  otpCode <-
    case mbOtpCode of
      Just otp -> pure otp
      -- a shared-route run has no rider to hold an OTP: the driver starts it without one (enableOtpLessRide below)
      Nothing | isSharedRun -> generateOTPCode
      Nothing -> do
        riderId <- booking.riderId & fromMaybeM (BookingFieldNotPresent "riderId")
        riderDetails <- QRiderD.findById riderId >>= fromMaybeM (RiderDetailsNotFound riderId.getId)
        case riderDetails.otpCode of
          Nothing -> do
            otpCode <- generateOTPCode
            QRiderD.updateOtpCode (Just otpCode) riderDetails.id
            pure otpCode
          Just otp -> pure otp
  ghrId <- CQDGR.setDriverGoHomeIsOnRideStatus driver.id booking.merchantOperatingCityId True
  previousRideInprogress <- bool (QDI.findByPrimaryKey driver.id) (pure Nothing) (booking.isScheduled)
  let isDriverOnRide = bool (Just False) (previousRideInprogress >>= Just . isJust <$> (.driverTripEndLocation)) (isJust previousRideInprogress)
  now <- getCurrentTime
  vehicle <- QVeh.findById driver.id >>= fromMaybeM (VehicleNotFound driver.id.getId)
  mbFarePolicy <- SFP.getFarePolicyByEstOrQuoteIdWithoutFallback booking.quoteId
  commission <- FC.calculateCommission booking.fareParams mbFarePolicy
  let cancellationDuesCommission = FC.calculateCancellationDuesCommission booking.cancellationDuesCommission booking.fareParams
  let (mbPaymentCharge, mbPaymentChargeBearer) = (booking.paymentCharge, booking.paymentChargeBearer)
      -- A dashboard/fleet assignment always wins regardless of timing; only a genuine
      -- driver self-accept falls back to the broadcast-window timing check. A driver
      -- accepting from the last-minute broadcast is treated as a normal request, using the
      -- same open-to-all threshold that already governs pool eligibility.
      mbScheduledAcceptanceMode
        | not booking.isScheduled = Nothing
        | isJust mbForcedScheduledAcceptanceMode = mbForcedScheduledAcceptanceMode
        | DP.isScheduledOpenToAll transporterConfig.scheduledRideOpenToAllThresholdMinutes booking.startTime now = Just DRide.AcceptedFromBroadcast
        | otherwise = Just DRide.AcceptedAsScheduled
  ride <- buildRide driver booking ghrId otpCode enableFrequentLocationUpdates mbClientId previousRideInprogress now vehicle merchant.onlinePayment (if isSharedRun then Just True else enableOtpLessRide) mFleetOwnerId commission cancellationDuesCommission mbPaymentCharge mbPaymentChargeBearer mbScheduledAcceptanceMode
  rideDetails <- buildRideDetails booking ride driver vehicle
  unless bookingPreAssigned $ QRB.updateStatus booking.id DBooking.TRIP_ASSIGNED
  QRide.createRide ride
  when booking.isScheduled $ FindAnotherDriver.clearSwap booking
  cityLabel <- SML.getCityLabel booking.merchantOperatingCityId
  let (pickupZone, dropZone) = SML.specialZoneLabels booking.area
  Metrics.incrementRideCreatedCount merchant.shortId.getShortId cityLabel (show booking.vehicleServiceTier) (SML.distanceBucketLabel (SML.distanceBucketEdges transporterConfig) booking.estimatedDistance) pickupZone dropZone
  -- The assignment-time value lives on the booking (copied from the accepted driver
  -- quote); ride.distanceToPickup is only filled in once the pickup leg is measured at
  -- ride start, so reading it here would leave the pre_ride stage permanently empty.
  fork "BPP pre_ride pickup-distance histogram" $
    whenJust booking.distanceToPickup $ \pickupDistanceVal ->
      Metrics.observePickupDistanceMeters merchant.shortId.getShortId cityLabel (show booking.vehicleServiceTier) (SML.distanceBucketLabel (SML.distanceBucketEdges transporterConfig) booking.estimatedDistance) "pre_ride" (realToFrac pickupDistanceVal)
  QRideD.create rideDetails
  whenJust booking.riderId (QRiderD.updateTotalBookingsCount . getId)
  Redis.withWaitAndLockRedisWithTimeout (isOnRideWithAdvRideConditionKey driver.id.getId) 4 4 50000 $ do
    when (not booking.isScheduled) $ do
      whenJust (booking.toLocation) $ \toLoc -> do
        QDI.updateTripCategoryAndTripEndLocationByDriverId (cast driver.id) (Just ride.tripCategory) (Just (Maps.LatLong toLoc.lat toLoc.lon))
      QDI.updateOnRide True (cast driver.id)
    Redis.unlockRedis (offerQuoteLockKeyWithCoolDown ride.driverId)
    when (isDriverOnRide == Just True) $ QDI.updateHasAdvancedRide (cast ride.driverId) True
    Redis.unlockRedis (editDestinationLockKey ride.driverId)
  -- Start this ride's pickup leg from a clean slate: the leg is only finalized (and its
  -- buffers cleared) when a ride starts, so an earlier assignment that was cancelled or
  -- reallocated before start would otherwise leave waypoints and a cumulative distance
  -- behind for the keys' TTL, and this ride's distanceToPickup would include them.
  LocUpd.resetPickupLegState ride.driverId
  unless booking.isScheduled $ void $ LF.rideDetails ride.id DRide.NEW merchantId ride.driverId booking.fromLocation.lat booking.fromLocation.lon (Just ride.isAdvanceBooking) (Just (LT.Car $ LT.CarRideInfo {pickupLocation = LatLong (booking.fromLocation.lat) (booking.fromLocation.lon), minDistanceBetweenTwoPoints = Nothing, rideStops = Just $ map (\stop -> LatLong stop.lat stop.lon) booking.stops, dropLocation = Nothing, isManualArrival = transporterConfig.enableManualArrival}))
  -- Monitoring is opted in by the caller: remote-driver assignments (Beckn confirm) monitor;
  -- OTP/meter rides (customer is already with the driver) and scheduled-booking accepts don't.
  when (monitorPickupProgress && not booking.isScheduled) $
    fork "schedule pickup progress monitor" $ do
      mbMonitoringTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
      whenJust (mbMonitoringTransporterConfig >>= (.pickupStallMonitoringConfig)) $ \monitoringConfig ->
        -- no separate grace period: the first tick is a baseline (sets bestDistance, no
        -- fault accrual), so monitoring effectively starts one tick after assignment
        createJobIn @_ @'CheckDriverPickupProgress (Just merchantId) (Just booking.merchantOperatingCityId) (fromIntegral monitoringConfig.tickIntervalSec) $
          CheckDriverPickupProgressJobData
            { driverId = ride.driverId,
              bookingId = booking.id,
              rideId = ride.id
            }

  triggerRideCreatedEvent RideEventData {ride = ride, personId = cast driver.id, merchantId = merchantId}
  QBE.logDriverAssignedEvent (cast driver.id) booking.id ride.id booking.distanceUnit

  if booking.isScheduled
    then do
      -- A booking with passenger or luggage counts gets the text that carries its group line.
      let mbGroup = luggageGroup booking
          pushKey = maybe DriverPush_Ride_ScheduledAssigned (const DriverPush_Ride_ScheduledAssignedWithGroup) mbGroup
      content <- Notify.buildMerchantPNContentWithFallback booking.merchantOperatingCityId driver.language pushKey (templateParams transporterConfig.timeDiffFromUtc booking <> [("group", fromMaybe "" mbGroup)]) (notificationTitle, messageForScheduled transporterConfig.timeDiffFromUtc booking)
      Notify.driverScheduledRideAcceptanceAlert booking.merchantOperatingCityId Notification.SCHEDULED_RIDE_NOTIFICATION content driver driver.deviceToken
    else do
      content <- Notify.buildMerchantPNContentWithFallback booking.merchantOperatingCityId driver.language DriverPush_Ride_Assigned (templateParams transporterConfig.timeDiffFromUtc booking) (notificationTitle, message transporterConfig.timeDiffFromUtc booking)
      offerFareSplit <-
        try (mkOfferFareSplit (fromMaybe KET.ENGLISH driver.language) booking booking.discountAmount) >>= \case
          Right split -> pure split
          Left (err :: SomeException) -> logWarning ("Offer fare split left out of the assignment push: " <> show err) >> pure Nothing
      Notify.notifyDriverWithProviders booking.merchantOperatingCityId notificationType content driver driver.deviceToken (Just ride.id) (Notify.RideAssignedNotificationData {isAutoAccepted = fromMaybe False booking.isAutoAccepted, offerFareSplit})

  fork "DriverScoreEventHandler OnNewRideAssigned" $
    DS.driverScoreEventHandler booking.merchantOperatingCityId DST.OnNewRideAssigned {merchantId = merchantId, driverId = ride.driverId, currency = ride.currency, distanceUnit = booking.distanceUnit}

  -- Ride-feedback '0' (an eligible ride) for the behaviours that count at assign. The domain list is
  -- computed first so that no thread is forked until a behaviour has an events window and this moment.
  let rideFacts = mkRideFacts ride booking.vehicleServiceTier
  unless (null (RecordOffence.zeroDomains AtAssign rideFacts)) $
    fork "RF zero at assign" $ RecordOffence.recordZeros AtAssign rideFacts

  fork "FleetEngine: create trip on ride assigned" $ FleetEngine.notifyTripCreated booking ride

  notifyRideRelatedNotificationOnEvent ride now DRN.RIDE_ASSIGNED
  notifyRideRelatedNotificationOnEvent ride now DRN.PICKUP_TIME

  return (ride, rideDetails, vehicle)
  where
    notificationType = Notification.DRIVER_ASSIGNMENT
    notificationTitle = "Driver has been assigned the ride!"
    templateParams timeDiffFromUtc uBooking = [("startTime", Notify.showLocalTime timeDiffFromUtc uBooking.startTime)]
    luggageGroup uBooking = SPL.passengerLuggageSummary uBooking.numberOfPassengers uBooking.numberOfCheckInBags uBooking.numberOfCabinBags

    message timeDiffFromUtc uBooking =
      cs $
        unwords
          [ "You have been assigned a ride for",
            cs (Notify.showLocalTime timeDiffFromUtc uBooking.startTime) <> ".",
            "Check the app for more details."
          ]
    messageForScheduled timeDiffFromUtc uBooking =
      cs $
        unwords
          ( [ "You have been assigned a scheduled ride for",
              cs (Notify.showLocalTime timeDiffFromUtc uBooking.startTime) <> "."
            ]
              <> maybe [] (\group -> ["Group: " <> cs group <> "."]) (luggageGroup uBooking)
              <> ["Check the app for more details."]
          )

    notifyRideRelatedNotificationOnEvent ride now timeDiffEvent = do
      rideRelatedNotificationConfigList <- getConfig (RideRelatedNotificationConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId, timeDiffEvent = Just timeDiffEvent}) Nothing
      forM_ rideRelatedNotificationConfigList (SN.pushReminderUpdatesInScheduler booking ride now driver.id)

recomputeRideFinancialsForFareUpdate ::
  DBooking.Booking ->
  DRide.Ride ->
  DBUR.BookingUpdateRequest ->
  -- | The drop the ride is moving to.
  Maybe LatLong ->
  Flow ()
recomputeRideFinancialsForFareUpdate booking ride bookingUpdateReq mbNewDrop = do
  newFareParams <- QFP.findById bookingUpdateReq.fareParamsId >>= fromMaybeM (FareParametersNotFound bookingUpdateReq.fareParamsId.getId)
  mbFarePolicy <- SFP.getFarePolicyByEstOrQuoteIdWithoutFallback booking.quoteId
  newCommission <- FC.calculateCommission newFareParams mbFarePolicy
  let newCancellationDuesCommission = FC.calculateCancellationDuesCommission booking.cancellationDuesCommission newFareParams
  finalDiscount <- editFinalDiscount booking ride.discountAmount bookingUpdateReq newFareParams mbNewDrop
  QRide.updateCommissionAndDiscount newCommission newCancellationDuesCommission (FC.calculateCancellationDuesCommissionTax booking.cancellationDuesCommissionTaxBreakup newFareParams) finalDiscount ride.id

-- | With no ride yet, the booking carries the discount the ride will be created with.
recomputeBookingDiscountForFareUpdate ::
  DBooking.Booking ->
  DBUR.BookingUpdateRequest ->
  -- | The drop the booking is moving to.
  Maybe LatLong ->
  Flow ()
recomputeBookingDiscountForFareUpdate booking bookingUpdateReq mbNewDrop = do
  newFareParams <- QFP.findById bookingUpdateReq.fareParamsId >>= fromMaybeM (FareParametersNotFound bookingUpdateReq.fareParamsId.getId)
  finalDiscount <- editFinalDiscount booking booking.discountAmount bookingUpdateReq newFareParams mbNewDrop
  -- Later re-pricing of an offer that is not a fixed price starts from the booking's discount, so it is never cleared.
  when (isJust finalDiscount || isJust booking.fixedPriceIncludedCharges) $
    QRB.updateDiscountAmountById finalDiscount booking.id

-- | The offer discount an accepted edit leaves on the trip, given the discount the trip carries now.
editFinalDiscount ::
  DBooking.Booking ->
  Maybe HighPrecMoney ->
  DBUR.BookingUpdateRequest ->
  DFP.FareParameters ->
  Maybe LatLong ->
  Flow (Maybe HighPrecMoney)
editFinalDiscount booking tripDiscount bookingUpdateReq newFareParams mbNewDrop = do
  let softStaleAgainstBooking = booking.estimatedFare /= bookingUpdateReq.oldEstimatedFare
      -- A fixed price is priced on the edit's drop: an edit out of its zone carries no discount, and an edit back in prices it again.
      fixedPriceBookedDiscount = booking.discountAmount <* booking.fixedPriceIncludedCharges
      currentDiscount
        | softStaleAgainstBooking = tripDiscount <|> fixedPriceBookedDiscount
        | isJust booking.fixedPriceIncludedCharges = bookingUpdateReq.discountAmount
        | otherwise = bookingUpdateReq.discountAmount <|> tripDiscount
  rawDiscountAmount <-
    if softStaleAgainstBooking
      then (.discountAmount) <$> CallBAPInternal.refreshOfferDiscountWithTerms mbNewDrop booking currentDiscount Nothing booking.fareParams newFareParams
      else pure currentDiscount
  pure $ FC.clampDiscountToDiscountable booking.fixedPriceIncludedCharges newFareParams rawDiscountAmount

releaseLien ::
  ( Finance.HasActorInfo m r,
    BeamFlow m r,
    MonadCatch m
  ) =>
  DBooking.Booking ->
  DRide.Ride ->
  m ()
releaseLien booking ride =
  releaseBookingHolds booking ride.driverId ride.fleetOwnerId "Ride cancelled" ("releaseLien failed for rideId " <> getId ride.id)

releaseHoldsOnInitializeRideFailure ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, BeamFlow m r, Finance.HasActorInfo m r, MonadCatch m) =>
  DBooking.Booking ->
  Id Person ->
  Maybe (Id Person) ->
  m a ->
  m a
releaseHoldsOnInitializeRideFailure booking driverId mbFleetOwnerId action = do
  result <- try action
  case result of
    Right res -> pure res
    Left (e :: SomeException) -> do
      let failureLogTag = "Failed to release holds for bookingId " <> booking.id.getId
      cleanup <- try $ do
        mbRide <- QRide.findActiveByRBId booking.id
        when (isNothing mbRide) $
          releaseBookingHolds booking driverId mbFleetOwnerId "Ride initialization failed" failureLogTag
      case cleanup of
        Left (cleanupErr :: SomeException) -> logTagError failureLogTag (show cleanupErr)
        Right () -> pure ()
      throwM e

releaseBookingHolds ::
  ( Finance.HasActorInfo m r,
    BeamFlow m r,
    MonadCatch m
  ) =>
  DBooking.Booking ->
  Id Person ->
  Maybe (Id Person) ->
  Text ->
  Text ->
  m ()
releaseBookingHolds booking driverId mbFleetOwnerId reason failureLogTag = do
  result <- try $ do
    mbFinanceFleetOwnerId <- QFDA.resolveFinanceFleetOwnerId driverId ((.getId) <$> mbFleetOwnerId)
    let (counterpartyType, ownerId) = case mbFinanceFleetOwnerId of
          Just fleetOwnerId -> (counterpartyFleetOwner, fleetOwnerId)
          Nothing -> (counterpartyDriver, driverId.getId)
    mbMerchant <- CQM.findById booking.providerId
    mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
    -- Holds are created for prepaid rides AND for wallet cash-ride deductions
    -- (reserveWalletForCashRide gates on enableDriverWallet, not the prepaid
    -- flag) -- release must cover the same union, or a wallet-only merchant's
    -- cancelled rides leak PENDING holds that never expire. The gate lives here
    -- so every cancel path inherits it.
    let prepaidEnabled = fromMaybe False (mbMerchant >>= (.prepaidSubscriptionAndWalletEnabled))
        walletEnabled = maybe False (.driverWalletConfig.enableDriverWallet) mbTransporterConfig
    when (prepaidEnabled || walletEnabled) $ do
      let vehicleCategoryScopedPrepaidEnabled = fromMaybe False $ mbTransporterConfig >>= (.subscriptionConfig.vehicleCategoryScopedPrepaidEnabled)
          mbVehicleCategory = if vehicleCategoryScopedPrepaidEnabled then Just (castServiceTierToVehicleCategory booking.vehicleServiceTier) else Nothing
      Redis.withWaitAndLockRedisWithTimeout (makeSubscriptionRunningBalanceLockKey ownerId) 10 10 50000 $ do
        voidPrepaidHold
          counterpartyType
          ownerId
          booking.id.getId
          reason
          mbVehicleCategory
      -- Waits for the lock: nothing else releases a cancelled booking's hold, so a skip would keep it
      -- reducing the balance for good.
      withOwnerLock ownerId $
        voidWalletHoldByReference counterpartyType ownerId booking.id.getId reason
  case result of
    Left (e :: SomeException) ->
      logTagError failureLogTag (show e)
    Right () -> pure ()

makeSubscriptionRunningBalanceLockKey :: Text -> Text
makeSubscriptionRunningBalanceLockKey personId = "SubscriptionRunningBalanceLockKey:" <> personId

-- | Get rcId for a ride: prefer RideDetails.rcId, otherwise fall back to RC by vehicleNumber.
getRcIdForRide ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r, EncFlow m r) =>
  Id DRide.Ride ->
  m (Maybe Text)
getRcIdForRide rideId = do
  mbRideDetails <- QRideD.findById rideId
  case mbRideDetails of
    Nothing -> pure Nothing
    Just rideDetails ->
      case rideDetails.rcId of
        Just t -> pure (Just t)
        Nothing -> fmap (fmap (.id.getId)) (QVRC.findLastVehicleRCWrapper rideDetails.vehicleNumber)

-- | Get payout details for a ride using rcId -> driver_ride_payout_bank_account.
getPayoutDetailsForRide ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r, EncFlow m r, Redis.HedisFlow m r) =>
  Id DRide.Ride ->
  HighPrecMoney ->
  m (Maybe Text, HighPrecMoney, Maybe HighPrecMoney)
getPayoutDetailsForRide rideId payoutAmount = do
  mbRcIdText <- getRcIdForRide rideId
  case mbRcIdText of
    Nothing -> pure (Nothing, payoutAmount, Nothing)
    Just rcIdText -> do
      Redis.withWaitAndLockRedis (mkVehicleBalanceLockKey rcIdText) 10 50000 $ do
        mbBankAccount <- QDRPB.findByRcId (Id rcIdText :: Id DVRC.VehicleRegistrationCertificate)
        case mbBankAccount of
          Nothing -> pure (Nothing, payoutAmount, Nothing)
          Just rcAccount -> do
            accountNumber <- decrypt `mapM` rcAccount.bankAccountNumber
            ifscCode <- decrypt `mapM` rcAccount.bankIfscCode
            let vpa = (\a i -> a <> "@" <> i <> ".ifsc.npci") <$> accountNumber <*> ifscCode
                (netPayoutAmount, payoutFee) = calculateNetPayoutAndFee rcAccount.vehicleBalance rcAccount.vehicleBalanceAdjustmentPercentage

            whenJust payoutFee $ \fee -> do
              let currentBalance = fromMaybe 0 rcAccount.vehicleBalance
                  newBalance = currentBalance + fee
              -- We are updating the vehicle balance here before the payout is successfully credited.
              -- While this might seem premature, we must do it now because if a subsequent ride for
              -- the same vehicle happens before the current payout completes, `calculateNetPayoutAndFee`
              -- would use the old, outdated vehicle balance, which is incorrect.
              -- If a payout request for a special zone is cancelled or fails later, we will check if
              -- a `payoutFee` was present and revert the vehicle balance accordingly so it can be handled
              -- cleanly in the next ride.
              QDRPB.updateByPrimaryKey (rcAccount {DDPBA.vehicleBalance = Just newBalance})

            pure (vpa, netPayoutAmount, payoutFee)
  where
    calculateNetPayoutAndFee :: Maybe HighPrecMoney -> Maybe Centesimal -> (HighPrecMoney, Maybe HighPrecMoney)
    calculateNetPayoutAndFee mbVehicleBalance mbVehicleBalanceAdjustmentPercentage =
      case (mbVehicleBalance, mbVehicleBalanceAdjustmentPercentage) of
        (Just vb, Just pct)
          | toRational pct < 0 || toRational pct > 100 ->
            (payoutAmount, Nothing)
          | getHighPrecMoney vb < 0 ->
            let avbBase = getHighPrecMoney payoutAmount * toRational pct / 100
                avb = toHighPrecMoney (roundToIntegral avbBase :: Integer)
             in if getHighPrecMoney avb > 0
                  then
                    if getHighPrecMoney (avb + vb) >= 0
                      then ((payoutAmount + vb), Just (abs vb)) -- since vb is negative, adding it will reduce the payout amount (PA - AVB) + (AVB + VB)
                      else (payoutAmount - avb, Just avb)
                  else (payoutAmount, Nothing)
        _ -> (payoutAmount, Nothing)

mkRevertVehicleBalanceRedisKey :: Id DPR.PayoutRequest -> Text
mkRevertVehicleBalanceRedisKey payoutRequestId = "revertVehicleBalance:" <> payoutRequestId.getId

mkVehicleBalanceLockKey :: Text -> Text
mkVehicleBalanceLockKey rcIdText = "lock:vehicleBalance:" <> rcIdText

safeRevertVehicleBalanceForPayout ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r, EncFlow m r, Redis.HedisFlow m r) =>
  DPR.PayoutRequest ->
  m ()
safeRevertVehicleBalanceForPayout pr = do
  whenJust pr.payoutFee $ \fee -> do
    mbRcIdText <- getRcIdForRide (Id pr.entityId)
    whenJust mbRcIdText $ \rcIdText -> do
      Redis.withWaitAndLockRedis (mkVehicleBalanceLockKey rcIdText) 10 50000 $ do
        let redisKey = mkRevertVehicleBalanceRedisKey pr.id
        alreadyReverted <- Redis.get redisKey -- Added this because webhook might call this revert function more then once times
        case (alreadyReverted :: Maybe Bool) of
          Just True -> pure ()
          _ -> do
            Redis.setExp redisKey True (60 * 60 * 24 * 30)
            revertVehicleBalanceForRc rcIdText fee
  where
    revertVehicleBalanceForRc :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r, EncFlow m r) => Text -> HighPrecMoney -> m ()
    revertVehicleBalanceForRc rcIdText fee = do
      mbBankAccount <- QDRPB.findByRcId (Id rcIdText)
      case mbBankAccount of
        Nothing -> pure ()
        Just rcAccount -> do
          let currentBalance = fromMaybe 0 rcAccount.vehicleBalance
              newBalance = currentBalance - fee
          QDRPB.updateByPrimaryKey (rcAccount {DDPBA.vehicleBalance = Just newBalance})

safeApplyVehicleBalanceForPayout ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r, EncFlow m r, Redis.HedisFlow m r) =>
  DPR.PayoutRequest ->
  m ()
safeApplyVehicleBalanceForPayout pr = do
  whenJust pr.payoutFee $ \fee -> do
    mbRcIdText <- getRcIdForRide (Id pr.entityId)
    whenJust mbRcIdText $ \rcIdText -> do
      Redis.withWaitAndLockRedis (mkVehicleBalanceLockKey rcIdText) 10 50000 $ do
        let redisKey = mkRevertVehicleBalanceRedisKey pr.id
        wasReverted <- Redis.get redisKey
        case (wasReverted :: Maybe Bool) of
          Just True -> do
            applyVehicleBalanceForRc rcIdText fee
            Redis.del redisKey
          _ -> pure ()
  where
    applyVehicleBalanceForRc :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r, EncFlow m r) => Text -> HighPrecMoney -> m ()
    applyVehicleBalanceForRc rcIdText fee = do
      mbBankAccount <- QDRPB.findByRcId (Id rcIdText)
      case mbBankAccount of
        Nothing -> pure ()
        Just rcAccount -> do
          let currentBalance = fromMaybe 0 rcAccount.vehicleBalance
              newBalance = currentBalance + fee
          QDRPB.updateByPrimaryKey (rcAccount {DDPBA.vehicleBalance = Just newBalance})

-- | A wallet split goes on the ride only to an app that declares OFFER_WALLET_SPLIT, since an older app's card shows it as paid at the booth.
offerFareSplitSupported :: Maybe [Text] -> DBooking.Booking -> Bool
offerFareSplitSupported clientFeatures booking = booking.fixedPriceRedemptionMethod /= Just DOffer.CREDIT_TO_WALLET || hasClientFeature OFFER_WALLET_SPLIT clientFeatures

-- | On a cash ride, not settled at a booth, whose fixed-price offer has a discount: what the driver collects from the
-- customer (the fare less the discount) and gets for the discount, as the ride-completed screen splits it.
mkOfferFareSplit ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasField "appBackendBapInternal" r CallBAPInternal.AppBackendBapInternal,
    HasRequestId r
  ) =>
  KET.Language ->
  DBooking.Booking ->
  Maybe HighPrecMoney ->
  m (Maybe Notify.OfferFareSplit)
mkOfferFareSplit language booking mbDiscount = case mbDiscount of
  Just discount
    | FC.hasFixedPriceOfferDiscount booking.fixedPriceIncludedCharges discount,
      isNothing booking.fareSettlementType,
      DMPM.Cash <- fromMaybe DMPM.Cash booking.paymentInstrument -> do
      let fareSplitKey = TK.OfferRedemption_FareSplit
      texts <- CQTranslations.findTextsByKeys (Just booking.merchantOperatingCityId) language (map fareSplitKey [minBound .. maxBound])
      mbOfferTexts <- CallBAPInternal.getOfferFareSplitTexts booking language
      let translated offerText key english = maybe (translatedTextWithFallback english (texts key)) textAsReceived (offerText =<< mbOfferTexts)
          redemptionMethod = fromMaybe DOffer.MANUAL_REDEMPTION booking.fixedPriceRedemptionMethod
      pure $
        Just
          Notify.OfferFareSplit
            { title = translated (.title) (fareSplitKey TK.SplitTitle) "Collect your fare in 2 steps",
              subtitle = translated (.subtitle) (fareSplitKey TK.SplitSubtitle) "This ride includes a customer discount",
              customerAmount = roundAmountByCurrency booking.currency (max 0 (booking.estimatedFare - discount)),
              customerLabel = translated (.customerLabel) (fareSplitKey TK.FromCustomer) "from customer",
              boothAmount = roundAmountByCurrency booking.currency discount,
              boothLabel = translated (.discountLabel) (fareSplitKey TK.FromBooth) "from the airport booth",
              redemptionMethod,
              currency = booking.currency
            }
  _ -> pure Nothing

buildRideDetails ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, EncFlow m r) =>
  DBooking.Booking ->
  DRide.Ride ->
  DPerson.Person ->
  DVeh.Vehicle ->
  m SRD.RideDetails
buildRideDetails booking ride driver vehicle = do
  now <- getCurrentTime
  vehicleRegCert <- QVRC.findLastVehicleRCWrapper vehicle.registrationNo
  cityServiceTiers <- CQVST.findAllByMerchantOpCityIdInRideFlow ride.merchantOperatingCityId (booking.area >>= SL.pickupSpecialZoneIdFromArea)
  let defaultServiceTierName = (.name) <$> find (\vst -> vehicle.variant `elem` vst.defaultForVehicleVariant) cityServiceTiers
  return $
    SRD.RideDetails
      { id = ride.id,
        driverName = driver.firstName,
        driverNumber = driver.mobileNumber,
        driverCountryCode = driver.mobileCountryCode,
        vehicleNumber = vehicle.registrationNo,
        vehicleColor = Just vehicle.color,
        vehicleVariant = Just vehicle.variant,
        vehicleModel = Just vehicle.model,
        vehicleClass = Nothing,
        vehicleAge = getVehicleAge vehicle.mYManufacturing now,
        fleetOwnerId = vehicleRegCert >>= (.fleetOwnerId),
        rcId = (.id.getId) <$> vehicleRegCert,
        defaultServiceTierName = defaultServiceTierName,
        createdAt = Just now,
        merchantId = ride.merchantId,
        merchantOperatingCityId = Just ride.merchantOperatingCityId
      }

buildRide ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    EncFlow m r,
    BeamFlow m r,
    Redis.HedisFlow m r,
    HasField "selfUIUrl" r BaseUrl,
    HasField "cloudType" r (Maybe CloudType),
    HasField "version" r DeploymentVersion
  ) =>
  DPerson.Person ->
  DBooking.Booking ->
  Maybe (Id DGetHomeRequest.DriverGoHomeRequest) ->
  Text ->
  Maybe Bool ->
  Maybe Text ->
  Maybe DDI.DriverInformation ->
  UTCTime ->
  DVeh.Vehicle ->
  Bool ->
  Maybe Bool ->
  Maybe (Id Person) ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Maybe Text ->
  Maybe DRide.ScheduledAcceptanceMode ->
  m DRide.Ride
buildRide driver booking ghrId otp enableFrequentLocationUpdates clientId dinfo now vehicle onlinePayment enableOtpLessRide mFleetOwnerId commission cancellationDuesCommission mbPaymentCharge mbPaymentChargeBearer mbScheduledAcceptanceMode = do
  guid <- Id <$> generateGUID
  shortId <- generateShortId
  envCloudType <- asks (.cloudType)
  isValueAddNP <- CQVAN.isValueAddNP booking.bapId
  -- an online ride's fare is settled to us through RSF: False until on_receiver_recon reports its
  -- order 01 Paid; a cash ride never goes through RSF and stays Nothing
  isOnlinePayment <- resolveIsOnlineFromBooking booking
  let cloudType =
        if isValueAddNP
          then envCloudType
          else case driver.cloudType of
            Just ct -> Just ct
            Nothing -> envCloudType
  deploymentVersion <- asks (.version)
  trackingUrl <- buildTrackingUrl guid
  let previousRideToLocation = dinfo >>= (.driverTripEndLocation)
  let status = bool DRide.NEW DRide.UPCOMING booking.isScheduled
  return
    DRide.Ride
      { id = guid,
        pickupDropOutsideOfThreshold = Nothing,
        bookingId = booking.id,
        clientId = clientId,
        shortId = shortId,
        merchantId = Just booking.providerId,
        merchantOperatingCityId = booking.merchantOperatingCityId,
        status = status,
        driverId = cast driver.id,
        fleetOwnerId = mFleetOwnerId, -- fleet owner of driver, rideDetails stores fleet owner of vehicle
        otp = otp,
        endOtp = Nothing,
        trackingUrl = trackingUrl,
        fare = Nothing,
        currency = booking.currency,
        distanceUnit = booking.distanceUnit,
        traveledDistance = 0,
        distanceToPickup = Nothing,
        pickupDistanceCalculationFailed = Nothing,
        chargeableDistance = Nothing,
        driverArrivalTime = Nothing,
        enrouteToPickupAt = Nothing,
        tripStartTime = Nothing,
        tripEndTime = Nothing,
        tripStartPos = Nothing,
        tripEndPos = Nothing,
        billingCategory = booking.billingCategory,
        rideEndedBy = Nothing,
        isDriverSpecialLocWarrior = fromMaybe False (dinfo <&> (.isSpecialLocWarrior)),
        previousRideTripEndPos = LatLong <$> (previousRideToLocation <&> (.lat)) <*> (previousRideToLocation <&> (.lon)),
        previousRideTripEndTime = Nothing,
        isAdvanceBooking = isJust previousRideToLocation,
        scheduledAcceptanceMode = mbScheduledAcceptanceMode,
        isPetRide = booking.isPetRide,
        startOdometerReading = Nothing,
        endOdometerReading = Nothing,
        fromLocation = booking.fromLocation, --check if correct
        toLocation = booking.toLocation, --check if correct
        stops = booking.stops,
        fareParametersId = Nothing,
        distanceCalculationFailed = Nothing,
        createdAt = now,
        updatedAt = now,
        driverDeviatedToTollRoute = Just False,
        driverDeviatedFromRoute = Just False,
        numberOfSnapToRoadCalls = Nothing,
        numberOfOsrmSnapToRoadCalls = Nothing,
        numberOfSelfTuned = Nothing,
        numberOfDeviation = Nothing,
        tollCharges = Nothing,
        tollNames = Nothing,
        tollConfidence = Nothing,
        estimatedTollCharges = booking.tollCharges,
        estimatedTollNames = booking.tollNames,
        estimatedTollIds = booking.tollIds,
        tollIds = Nothing,
        uiDistanceCalculationWithAccuracy = Nothing,
        uiDistanceCalculationWithoutAccuracy = Nothing,
        isFreeRide = Just False,
        driverGoHomeRequestId = ghrId,
        safetyAlertTriggered = False,
        enableFrequentLocationUpdates = enableFrequentLocationUpdates,
        vehicleServiceTierSeatingCapacity = booking.vehicleServiceTierSeatingCapacity,
        vehicleServiceTierAirConditioned = booking.vehicleServiceTierAirConditioned,
        isAirConditioned = booking.isAirConditioned,
        clientSdkVersion = driver.clientSdkVersion,
        clientBundleVersion = driver.clientBundleVersion,
        clientDevice = driver.clientDevice,
        clientConfigVersion = driver.clientConfigVersion,
        backendConfigVersion = driver.backendConfigVersion,
        backendAppVersion = Just deploymentVersion.getDeploymentVersion,
        tripCategory = booking.tripCategory,
        -- the run's GTFS trip, route and feed, set on the booking by the shared-run materialiser; Nothing on every other ride
        tripId = booking.tripId,
        routeCode = booking.routeCode,
        integratedBppConfigId = booking.integratedBppConfigId,
        vehicleServiceTierName = Just booking.vehicleServiceTierName,
        vehicleVariant = Just $ vehicle.variant,
        onlinePayment = onlinePayment,
        enableOtpLessRide = enableOtpLessRide,
        cancellationFeeIfCancelled = Nothing,
        tipAmount = Nothing,
        passedThroughDestination = Nothing,
        routeDeviatedAtRideEnd = Nothing,
        recomputeReason = Nothing,
        offerDriverMessages = Nothing,
        nudgeRideMetadata = Nothing,
        deliveryFileIds = Nothing,
        destinationReachedAt = Nothing,
        returnOtp = Nothing,
        returnStartedAt = Nothing,
        estimatedEndTimeRange = Nothing,
        rideTags = Nothing,
        hasStops = booking.hasStops,
        isPickupOrDestinationEdited = Just False,
        isInsured = booking.isInsured,
        commission = commission,
        cancellationDuesCommission = cancellationDuesCommission,
        cancellationDuesCommissionTaxBreakup = FC.calculateCancellationDuesCommissionTax booking.cancellationDuesCommissionTaxBreakup booking.fareParams,
        paymentCharge = mbPaymentCharge,
        paymentChargeBearer = mbPaymentChargeBearer,
        discountAmount = booking.discountAmount,
        driverGpsTurnedOff = Nothing,
        insuredAmount = booking.insuredAmount,
        reactBundleVersion = driver.reactBundleVersion,
        driverCancellationPenaltyFeeId = Nothing,
        driverCancellationPenaltyAmount = Nothing,
        cancellationChargesOnCancel = Nothing,
        driverCancellationPenaltyWaivedReason = Nothing,
        finalFarePolicyId = Nothing,
        subscriptionPurchaseIds = Nothing,
        cloudType = cloudType,
        sosId = Nothing,
        referralFlagReason = Nothing,
        cancellationFaultRule = Nothing,
        cancellationFeeTaxIfCancelled = Nothing,
        cancellationConsequenceRowIdIfCancelled = Nothing,
        cancellationFaultVerdict = Nothing,
        pickupBehaviour = Nothing,
        pickupDarkSeconds = Nothing,
        pickupFaultSeconds = Nothing,
        cancelledBy = Nothing,
        cancellationReasonCode = Nothing,
        cancellationAdditionalInfo = Nothing,
        bapSettled = if isOnlinePayment then Just False else Nothing,
        -- Collect-payment snapshot: set only by the collect-payment API during the ride.
        collectedFare = Nothing,
        collectedChargeableDistance = Nothing,
        collectedFareAt = Nothing
      }

buildTrackingUrl :: (MonadReader r m, HasField "selfUIUrl" r BaseUrl) => Id DRide.Ride -> m BaseUrl
buildTrackingUrl rideId = do
  bppUIUrl <- asks (.selfUIUrl)
  let rideid = T.unpack (getId rideId)
  return $
    bppUIUrl
      { --TODO: find a way to build it using existing types from Routes
        baseUrlPath = baseUrlPath bppUIUrl <> "/driver/location/" <> rideid
      }

deactivateExistingQuotes :: Id DTMM.MerchantOperatingCity -> Id Merchant -> Id Person -> Id SearchTry -> Price -> Maybe DTC.TransporterConfig -> Flow [SearchRequestForDriver]
deactivateExistingQuotes merchantOpCityId merchantId quoteDriverId searchTryId estimatedFare mbTransporterConfig = do
  driverSearchReqs <- QSRD.findAllActiveBySTId searchTryId SReqD.Active
  QDQ.setInactiveBySTId searchTryId
  QSRD.setInactiveBySTId (Just driverSearchReqs) searchTryId.getId
  transporterConfig <- case mbTransporterConfig of
    Just transporterConfig -> pure transporterConfig
    Nothing -> getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  pullExistingRideRequests merchantOpCityId driverSearchReqs merchantId quoteDriverId estimatedFare transporterConfig
  return driverSearchReqs

pullExistingRideRequests ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    Redis.HedisFlow m r,
    ServiceFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    Analytics.PublishesFleetAnalytics m,
    Redis.HedisLTSFlowEnv r,
    HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
    HasField "serviceClickhouseEnv" r CH.ClickhouseEnv
  ) =>
  Id DTMM.MerchantOperatingCity ->
  [SearchRequestForDriver] ->
  Id Merchant ->
  Id Person ->
  Price ->
  DTC.TransporterConfig ->
  m ()
pullExistingRideRequests merchantOpCityId driverSearchReqs merchantId quoteDriverId estimatedFare transporterConfig = do
  -- Forked: the loop is ~6 serial KV/Redis round trips per pooled driver, which put the
  -- whole driver pool's cleanup on the accepting driver's respond latency. Nothing reads
  -- its effects synchronously — losers are additionally bulk-deactivated by
  -- deactivateExistingQuotes, and a racing loser respond fails on the searchTry gate.
  fork "pulling ride requests from other drivers" $ do
    -- Rows of earlier batches stay Active past validTill (a new batch only retracts
    -- drivers it re-offers), so the sweep also finds offers that expired unanswered.
    -- Those were ignored, not pulled: close them without a response and without
    -- uncounting them from the driver's quote-response eligible count.
    now <- getCurrentTime
    let (pulledReqs, expiredReqs) = QSRD.partitionRespondable now $ filter ((/= quoteDriverId) . (.driverId)) driverSearchReqs
    QSRD.setInactiveByIds expiredReqs
    for_ pulledReqs $ \driverReq -> do
      let driverId = driverReq.driverId
      DP.removeSearchReqIdFromMap merchantId driverId driverReq.requestId
      DP.decrementSrdSentCount driverReq.createdAt driverId
      Analytics.recordFleetOperatorAnalytics transporterConfig (Analytics.OfferPulled driverId driverReq.searchTryId.getId)
      void $ QSRD.updateDriverResponse (Just SReqD.Pulled) SReqD.Inactive Nothing driverReq.renderedAt driverReq.respondedAt driverReq.id
      driver_ <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
      Notify.notifyDriverClearedFare merchantOpCityId driver_ driverReq.searchTryId estimatedFare

searchRequestKey :: Text -> Text
searchRequestKey sId = "Driver:Search:Request:" <> sId

multipleRouteKey :: Text -> Text
multipleRouteKey id = "multiple-routes-" <> id

confirmLockKey :: Id DBooking.Booking -> Text
confirmLockKey (Id id) = "Driver:Confirm:BookingId-" <> id

bookingRequestKeySoftUpdate :: Text -> Text
bookingRequestKeySoftUpdate bId = "Driver:Booking:Request:SoftUpdate" <> bId

multipleRouteKeySoftUpdate :: Text -> Text
multipleRouteKeySoftUpdate id = "multiple-routes-SoftUpdate-" <> id

isOnRideWithAdvRideConditionKey :: Text -> Text
isOnRideWithAdvRideConditionKey driverId = "Driver:SetOnRide:" <> driverId

lockRide :: Text -> Text
lockRide rideId = "D:C:Rd-" <> rideId

-- | Held by a driver-side cancel for as long as it runs. Anything else that writes the ride's row holds it too: a row
-- is written whole, so a write that overlaps the cancel's would put the ride back to its status before the cancel.
cancelRideTransactionKey :: Id DRide.Ride -> Text
cancelRideTransactionKey rideId = "CancelRideTransaction:RID:-" <> rideId.getId

-- | Held by a start of the ride for as long as it runs, and by an AC accept while it writes the ride's row.
startRideTransactionKey :: Id DRide.Ride -> Text
startRideTransactionKey rideId = "StartTransaction:RID:-" <> rideId.getId

editDestinationLockKey :: Id Person -> Text
editDestinationLockKey driverId = "Driver:EditDes:DId-" <> driverId.getId

editDestinationUpdatedLocGeohashKey :: Id Person -> Text
editDestinationUpdatedLocGeohashKey driverId = "Driver:EditDes:GeoHash:DId-" <> driverId.getId

offerQuoteLockKeyWithCoolDown :: Id Person -> Text
offerQuoteLockKeyWithCoolDown driverId = "Driver:OffQuote:CD:DId-" <> driverId.getId

updateOnRideStatusWithAdvancedRideCheck :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r, Redis.HedisLTSFlowEnv r) => Id Person -> Maybe DRide.Ride -> m ()
updateOnRideStatusWithAdvancedRideCheck personId mbRide = do
  lockAcquired <- case mbRide of
    Just ride -> Redis.tryLockRedis (lockRide (ride.id.getId)) 10
    Nothing -> pure True
  if lockAcquired
    then do
      Redis.withWaitAndLockRedisWithTimeout (isOnRideWithAdvRideConditionKey personId.getId) 4 4 50000 $ do
        hasAdvancedRide <- QDI.findById (cast personId) <&> maybe False (.hasAdvanceBooking)
        unless hasAdvancedRide $ QDI.updateOnRideAndTripEndLocationByDriverId (cast personId) False Nothing
        QDI.updateHasAdvancedRide (cast personId) False
        void $ Redis.del $ editDestinationUpdatedLocGeohashKey personId
    else throwError $ DriverTransactionTryAgain (Just personId.getId)

throwErrorOnRide :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Bool -> DDI.DriverInformation -> Bool -> m ()
throwErrorOnRide includeDriverCurrentlyOnRide driverInfo isForwardRequest = do
  let checkOnRide = if includeDriverCurrentlyOnRide && isForwardRequest then driverInfo.hasAdvanceBooking else driverInfo.onRide
  when checkOnRide $ throwError DriverOnRide

calculateEstimatedEndTimeRange :: UTCTime -> Seconds -> Maybe DTC.ArrivalTimeBufferOfVehicle -> DST.ServiceTierType -> Maybe DRide.EstimatedEndTimeRange
calculateEstimatedEndTimeRange currTime tripEstimatedDuration bufferJson serviceTier =
  case getArrivalTimeBufferOfVehicle bufferJson serviceTier of
    Nothing -> Nothing
    Just timebufferOfVehicle ->
      let start = addUTCTime (secondsToNominalDiffTime (tripEstimatedDuration + div timebufferOfVehicle 2)) currTime
          end = addUTCTime (secondsToNominalDiffTime timebufferOfVehicle) start
       in Just $ DRide.EstimatedEndTimeRange {start = start, end = end}

getArrivalTimeBufferOfVehicle :: Maybe DTC.ArrivalTimeBufferOfVehicle -> DST.ServiceTierType -> Maybe Seconds
getArrivalTimeBufferOfVehicle bufferJson serviceTier =
  bufferJson >>= \buffer -> case serviceTier of
    DST.SEDAN -> buffer.sedan
    DST.SUV -> buffer.suv
    DST.HATCHBACK -> buffer.hatchback
    DST.AUTO_RICKSHAW -> buffer.autorickshaw
    DST.BIKE -> buffer.bike
    DST.DELIVERY_BIKE -> buffer.deliverybike
    DST.TAXI -> buffer.taxi
    DST.TAXI_PLUS -> buffer.taxiplus
    DST.PREMIUM_SEDAN -> buffer.premiumsedan
    DST.BLACK -> buffer.black
    DST.BLACK_XL -> buffer.blackxl
    DST.ECO -> buffer.hatchback
    DST.COMFY -> buffer.sedan
    DST.PREMIUM -> buffer.sedan
    DST.AMBULANCE_TAXI -> buffer.ambulance
    DST.AMBULANCE_TAXI_OXY -> buffer.ambulance
    DST.AMBULANCE_AC -> buffer.ambulance
    DST.AMBULANCE_AC_OXY -> buffer.ambulance
    DST.AMBULANCE_VENTILATOR -> buffer.ambulance
    DST.SUV_PLUS -> buffer.suvplus
    DST.HERITAGE_CAB -> buffer.heritagecab
    DST.EV_AUTO_RICKSHAW -> buffer.evautorickshaw
    DST.EV_HATCHBACK -> buffer.hatchback
    DST.EV_SEDAN -> buffer.sedan
    DST.EV_SUV -> buffer.suv
    DST.DELIVERY_LIGHT_GOODS_VEHICLE -> buffer.deliveryLightGoodsVehicle
    DST.DELIVERY_TRUCK_MINI -> buffer.deliveryLightGoodsVehicle
    DST.DELIVERY_TRUCK_SMALL -> buffer.deliveryLightGoodsVehicle
    DST.DELIVERY_TRUCK_MEDIUM -> buffer.deliveryLightGoodsVehicle
    DST.DELIVERY_TRUCK_LARGE -> buffer.deliveryLightGoodsVehicle
    DST.DELIVERY_TRUCK_ULTRA_LARGE -> buffer.deliveryLightGoodsVehicle
    DST.BUS_NON_AC -> buffer.busNonAc
    DST.BUS_AC -> buffer.busAc
    DST.AUTO_PLUS -> buffer.autorickshaw
    DST.BOAT -> buffer.boat
    DST.VIP_ESCORT -> buffer.vipEscort
    DST.VIP_OFFICER -> buffer.vipOfficer
    DST.AC_PRIORITY -> buffer.sedan
    DST.BIKE_PLUS -> buffer.bikeplus
    DST.E_RICKSHAW -> buffer.erickshaw
    DST.AUTO_LITE -> buffer.autorickshaw
    DST.PINK_AUTO -> buffer.autorickshaw
    DST.MAHILA_SHAKTI -> buffer.autorickshaw
    DST.INSTANT_AUTO -> buffer.autorickshaw
    DST.SHARED_CAB -> buffer.sedan
