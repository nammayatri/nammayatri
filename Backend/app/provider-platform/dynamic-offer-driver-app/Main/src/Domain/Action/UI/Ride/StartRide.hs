{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.UI.Ride.StartRide
  ( ServiceHandle (..),
    DriverStartRideReq (..),
    DashboardStartRideReq (..),
    buildStartRideHandle,
    driverStartRide,
    dashboardStartRide,
    makeStartRideIdKey,
  )
where

import Data.Maybe (listToMaybe)
import qualified Data.Text as Text
import qualified Domain.Action.Internal.BulkLocPickupUpdate as BulkLocPickupUpdate
import qualified Domain.Action.Internal.StopDetection as StopDetection
import qualified Domain.Action.UI.DemandHotspots as DemandHotspots
import qualified Domain.Action.UI.Ride.StartRide.Internal as SInternal
import qualified Domain.Types as DTC
import qualified Domain.Types.Booking as SRB
import qualified Domain.Types.DriverInformation as DDI
import qualified Domain.Types.DriverQuote as Fields
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Quote as Fields
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideRelatedNotificationConfig as DRN
import qualified Domain.Types.SearchRequest as Fields
import qualified Domain.Types.TransporterConfig as DTConf
import Domain.Types.Trip
import qualified Domain.Types.VehicleVariant as Veh
import Environment (Flow)
import qualified Environment as Fields
import qualified EulerHS.Language as L
import EulerHS.Prelude
import Kernel.Beam.Types (TxnIdKey (..))
import Kernel.External.Encryption (decrypt)
import Kernel.External.Maps.HasCoordinates
import Kernel.External.Maps.Types
import Kernel.External.Types (SchedulerFlow, ServiceFlow)
import Kernel.Prelude (roundToIntegral)
import Kernel.Sms.Config (SmsConfig)
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Tools.Metrics.CoreMetrics
import qualified Kernel.Types.APISuccess as APISuccess
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.Common
import Kernel.Utils.DatastoreLatencyCalculator
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimit)
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified Lib.Finance.Core.Types as Finance
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.IncentiveJourney.Storage.Beam.BeamFlow as IJBeamFlow
import qualified Lib.LocationUpdates as LocUpd
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PayoutRequest as DPR
import qualified Lib.Payment.Payout.Request as PayoutRequest
import qualified Lib.Payment.Storage.Queries.PayoutRequest as QPR
import qualified Lib.Scheduler.JobStorageType.SchedulerType as QAllJ
import qualified Lib.Types.SpecialLocation as SL
import qualified SharedLogic.ActiveDriversList as ADL
import qualified SharedLogic.AirportEntryFee as AirportEntryFee
import SharedLogic.Allocator (AllocatorJobType (..), SpecialZonePayoutJobData (..))
import qualified SharedLogic.BehaviourManagement.RecordOffence as RecordOffence
import SharedLogic.BehaviourManagement.RideFacts (ZeroMoment (..), mkRideFacts)
import SharedLogic.CallBAP (sendRideStartedUpdateToBAP)
import qualified SharedLogic.CallBAPInternal as CallBAPInternal
import qualified SharedLogic.DriverSupplyCounter as DSC
import qualified SharedLogic.External.LocationTrackingService.Flow as LF
import qualified SharedLogic.External.LocationTrackingService.Types as LT
import qualified SharedLogic.FareCalculator as FC
import qualified SharedLogic.FarePolicy as SFP
import SharedLogic.Finance.PostActions (PostActionsEnv)
import qualified SharedLogic.IffcoTokioInsurance as IffcoInsurance
import qualified SharedLogic.MetricsLabels as SML
import SharedLogic.Ride (calculateEstimatedEndTimeRange, getPayoutDetailsForRide, isKaaliPeeliBooking, startRideTransactionKey, validateRideLocation)
import qualified SharedLogic.ScheduledBooking.OverlapCheck as SBOC
import qualified SharedLogic.ScheduledNotifications as SN
import qualified SharedLogic.SearchTryLocker as CS
import qualified SharedLogic.SpecialZoneDriverDemand as SpecialZoneDriverDemand
import SharedLogic.Subscription.BillingModel (isExemptFromPostpaidDuesFlag)
import Storage.Beam.IncentiveJourney ()
import Storage.Beam.Payment ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.ConfigPilot.Config.RideRelatedNotificationConfig (RideRelatedNotificationConfigDimensions (..))
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.DriverQuote as QDQ
import qualified Storage.Queries.FleetDriverAssociationExtra as QFDA
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Quote as QQuote
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.ScheduledPayout as QSP
import qualified Storage.Queries.SearchRequest as QSR
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Metrics.ARDUBPPMetrics as TMetrics
import qualified Tools.Notifications as Notify

data StartRideReq = DriverReq DriverStartRideReq | DashboardReq DashboardStartRideReq

data DriverStartRideReq = DriverStartRideReq
  { rideOtp :: Text,
    point :: LatLong,
    requestor :: DP.Person,
    odometer :: Maybe DRide.OdometerReading,
    -- | a shared-route run: the seats (rider-platform booking ids) whose rider was not at its first stop
    noShowBookingIds :: Maybe [Text]
  }

data DashboardStartRideReq = DashboardStartRideReq
  { point :: Maybe LatLong,
    merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    odometer :: Maybe DRide.OdometerReading
  }

data ServiceHandle m = ServiceHandle
  { findRideById :: Id DRide.Ride -> m (Maybe DRide.Ride),
    findBookingById :: Id SRB.Booking -> m (Maybe SRB.Booking),
    startRideAndUpdateLocation :: Id DP.Person -> DRide.Ride -> Id SRB.Booking -> LatLong -> Id DM.Merchant -> Maybe DRide.OdometerReading -> DTConf.TransporterConfig -> DDI.DriverInformation -> m (),
    notifyBAPRideStarted :: SRB.Booking -> DRide.Ride -> Maybe LatLong -> m (),
    departRunFirstStop :: DRide.Ride -> [Text] -> m (),
    rateLimitStartRide :: Id DP.Person -> Id DRide.Ride -> m (),
    initializeDistanceCalculation :: Id DRide.Ride -> Id DP.Person -> LatLong -> m (),
    finalizePickupDistance :: Id DRide.Ride -> Id DP.Person -> m (),
    whenWithLocationUpdatesLock :: Id DP.Person -> m () -> m ()
  }

buildStartRideHandle :: Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe (Id DRide.Ride) -> Flow (ServiceHandle Flow)
buildStartRideHandle merchantId merchantOpCityId rideId = do
  defaultRideInterpolationHandler <- LocUpd.buildRideInterpolationHandler merchantId merchantOpCityId rideId False Nothing
  pure
    ServiceHandle
      { findRideById = QRide.findById,
        findBookingById = QRB.findById,
        startRideAndUpdateLocation = SInternal.startRideTransaction,
        notifyBAPRideStarted = sendRideStartedUpdateToBAP,
        departRunFirstStop = \runRide noShows -> void . withTryCatch "startRide:departRunFirstStop" $ do
          departedAt <- getCurrentTime
          appBackendBapInternal <- asks (.appBackendBapInternal)
          runBooking <- QRB.findById runRide.bookingId >>= fromMaybeM (BookingNotFound runRide.bookingId.getId)
          QRB.updateNumberOfPassengers (Just (max 0 (fromMaybe 0 runBooking.numberOfPassengers - length noShows))) runBooking.id
          let request = CallBAPInternal.StopEventsReq CallBAPInternal.Depart runRide.id 0 departedAt (Just departedAt) (Just noShows)
          void $ CallBAPInternal.stopEvents appBackendBapInternal.apiKey appBackendBapInternal.url request,
        rateLimitStartRide = \personId' rideId' -> checkSlidingWindowLimit (getId personId' <> "_" <> getId rideId'),
        initializeDistanceCalculation = LocUpd.initializeDistanceCalculation defaultRideInterpolationHandler,
        finalizePickupDistance = BulkLocPickupUpdate.finalizePickupDistanceOnRideStart merchantId merchantOpCityId,
        whenWithLocationUpdatesLock = LocUpd.whenWithLocationUpdatesLock
      }

type StartRideFlow m r = (MonadThrow m, Log m, CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, MonadTime m, CoreMetrics m, MonadReader r m, HasField "enableAPILatencyLogging" r Bool, HasField "enableAPIPrometheusMetricLogging" r Bool, LT.HasLocationService m r, ServiceFlow m r, HasFlowEnv m r '["maxNotificationShards" ::: Int], HasFlowEnv m r '["smsCfg" ::: SmsConfig], Redis.HedisLTSFlowEnv r, TMetrics.HasBPPMetrics m r)

driverStartRide ::
  ( StartRideFlow m r,
    SchedulerFlow r,
    HasShortDurationRetryCfg r c,
    PostActionsEnv r,
    BeamFlow m r,
    IJBeamFlow.BeamFlow m r,
    HasField "blackListedJobs" r [Text],
    HasField "activeDriversListKeyShards" r Int,
    Finance.HasActorInfo m r
  ) =>
  ServiceHandle m ->
  Id DRide.Ride ->
  DriverStartRideReq ->
  m APISuccess.APISuccess
driverStartRide handle rideId req =
  withLogTag ("requestorId-" <> req.requestor.id.getId) $ do
    result <- startRide handle rideId (DriverReq req)
    pure result

dashboardStartRide ::
  ( StartRideFlow m r,
    SchedulerFlow r,
    HasShortDurationRetryCfg r c,
    PostActionsEnv r,
    BeamFlow m r,
    IJBeamFlow.BeamFlow m r,
    HasField "blackListedJobs" r [Text],
    HasField "activeDriversListKeyShards" r Int,
    Finance.HasActorInfo m r
  ) =>
  ServiceHandle m ->
  Id DRide.Ride ->
  DashboardStartRideReq ->
  m APISuccess.APISuccess
dashboardStartRide handle rideId req =
  withLogTag ("merchantId-" <> req.merchantId.getId)
    . startRide handle rideId
    $ DashboardReq req

startRide ::
  ( StartRideFlow m r,
    SchedulerFlow r,
    HasShortDurationRetryCfg r c,
    Redis.HedisLTSFlowEnv r,
    PostActionsEnv r,
    BeamFlow m r,
    IJBeamFlow.BeamFlow m r,
    HasField "blackListedJobs" r [Text],
    HasField "activeDriversListKeyShards" r Int,
    Finance.HasActorInfo m r
  ) =>
  ServiceHandle m ->
  Id DRide.Ride ->
  StartRideReq ->
  m APISuccess.APISuccess
startRide handle rideId req = withLogTag ("rideId-" <> rideId.getId) $ do
  isLocked <- Redis.tryLockRedis mkLockKey 60
  if isLocked
    then
      finally
        (startRideHandler handle rideId req)
        ( do
            Redis.unlockRedis mkLockKey
            logDebug $ "Start ride for RideId: " <> rideId.getId <> " Unlocked"
        )
    else throwError (InvalidRequest "Start ride already in progress, please wait")
  where
    mkLockKey = startRideTransactionKey rideId

startRideHandler ::
  ( StartRideFlow m r,
    SchedulerFlow r,
    HasShortDurationRetryCfg r c,
    Redis.HedisLTSFlowEnv r,
    PostActionsEnv r,
    BeamFlow m r,
    IJBeamFlow.BeamFlow m r,
    HasField "blackListedJobs" r [Text],
    HasField "activeDriversListKeyShards" r Int,
    Finance.HasActorInfo m r
  ) =>
  ServiceHandle m ->
  Id DRide.Ride ->
  StartRideReq ->
  m APISuccess.APISuccess
startRideHandler ServiceHandle {..} rideId req = do
  ride <- findRideById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
  let driverId = ride.driverId
  driverInfo <- QDI.findById (cast driverId) >>= fromMaybeM (PersonNotFound driverId.getId)
  booking <- findBookingById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
  L.setOptionLocal TxnIdKey booking.transactionId
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = ride.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound (getId ride.merchantOperatingCityId))
  when (fromMaybe False transporterConfig.airportEntryFeeCheckAtStartRide) $
    AirportEntryFee.checkAirportEntryFeeBalanceBeforeStartRide (fromMaybe False transporterConfig.airportEntryFeeEnabled) driverId booking
  (openMarketAllow, includeDriverCurrentlyOnRide) <-
    maybe
      (pure (False, False))
      ( \_ -> do
          pure (transporterConfig.openMarketUnBlocked, transporterConfig.includeDriverCurrentlyOnRide)
      )
      driverInfo.merchantId
  when (includeDriverCurrentlyOnRide && driverInfo.hasAdvanceBooking) do throwError $ CurrentRideInprogress driverId.getId
  let driverKey = makeStartRideIdKey driverId
  Redis.setExp driverKey ride.id 60
  rateLimitStartRide driverId ride.id -- do we need it for dashboard?
  merchant <- CQM.findById booking.providerId >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
  let isPrepaidEnabled = fromMaybe False merchant.prepaidSubscriptionAndWalletEnabled
  mbFinanceFleetOwnerId <- QFDA.resolveFinanceFleetOwnerId ride.driverId ((.getId) <$> ride.fleetOwnerId)
  unless (isExemptFromPostpaidDuesFlag isPrepaidEnabled mbFinanceFleetOwnerId driverInfo.rideBillingModel) $
    unless (driverInfo.subscribed || openMarketAllow || isKaaliPeeliBooking booking) $ throwError DriverUnsubscribed
  case req of
    DriverReq driverReq -> do
      let requestor = driverReq.requestor
      case requestor.role of
        DP.DRIVER -> unless (requestor.id == driverId) $ throwError NotAnExecutor
        _ -> throwError AccessDenied
    DashboardReq dashboardReq -> do
      unless (booking.providerId == dashboardReq.merchantId && booking.merchantOperatingCityId == dashboardReq.merchantOperatingCityId) $ throwError (RideDoesNotExist ride.id.getId)

  if isInProgress ride.status
    then pure APISuccess.Success
    else do
      unless (isValidRideStatus (ride.status)) $ throwError $ RideInvalidStatus ("This ride cannot be started" <> Text.pack (show ride.status))
      (point, odometer) <- case req of
        DriverReq driverReq -> do
          when (DTC.isOdometerReadingsRequired booking.tripCategory && isNothing driverReq.odometer) $ throwError $ OdometerReadingRequired (show booking.tripCategory)
          when (not (fromMaybe False ride.enableOtpLessRide) && driverReq.rideOtp /= ride.otp) $ throwError IncorrectOTP
          logTagInfo "driver -> startRide : " ("DriverId " <> getId driverId <> ", RideId " <> getId ride.id)
          validateRideLocation driverReq.point
          pure (driverReq.point, driverReq.odometer)
        DashboardReq dashboardReq -> do
          when (DTC.isOdometerReadingsRequired booking.tripCategory && isNothing dashboardReq.odometer) $ throwError $ OdometerReadingRequired (show booking.tripCategory)
          logTagInfo "dashboard -> startRide : " ("DriverId " <> getId driverId <> ", RideId " <> getId ride.id)
          case dashboardReq.point of
            Just point -> do
              validateRideLocation point
              pure (point, dashboardReq.odometer)
            Nothing -> do
              driverLocation <- do
                driverLocations <- LF.driversLocation [driverId]
                listToMaybe driverLocations & fromMaybeM LocationNotFound
              pure (getCoordinates driverLocation, dashboardReq.odometer)
      AirportEntryFee.deductAirportEntryFeeAtStartRide (fromMaybe False transporterConfig.airportEntryFeeEnabled) ride booking
      now <- getCurrentTime
      -- create first entry of eta here
      let estimatedEndTimeRange = booking.estimatedDuration >>= \estDuration -> calculateEstimatedEndTimeRange now estDuration transporterConfig.arrivalTimeBufferOfVehicle booking.vehicleServiceTier
      when (isJust estimatedEndTimeRange) $ QRide.updateEstimatedEndTimeRange estimatedEndTimeRange ride.id
      updatedRide <-
        if DTC.isEndOtpRequired booking.tripCategory
          then do
            endOtp <- Just <$> generateOTPCode
            QRide.updateEndRideOtp ride.id endOtp
            return $ ride {DRide.endOtp = endOtp, DRide.startOdometerReading = odometer, DRide.tripStartTime = Just now, DRide.estimatedEndTimeRange = estimatedEndTimeRange}
          else pure ride {DRide.tripStartTime = Just now, DRide.estimatedEndTimeRange = estimatedEndTimeRange}

      rideRelatedNotificationConfigList <- getConfig (RideRelatedNotificationConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId, timeDiffEvent = Just DRN.START_TIME}) Nothing
      forM_ rideRelatedNotificationConfigList (SN.pushReminderUpdatesInScheduler booking updatedRide now driverId)

      void $ Redis.del (StopDetection.mkStopCountRedisKey rideId.getId)
      whenWithLocationUpdatesLock driverId $ do
        withTimeAPI "startRide" "initializeDistanceCalculation" $ initializeDistanceCalculation updatedRide.id driverId point
        withTimeAPI "startRide" "startRideAndUpdateLocation" $ startRideAndUpdateLocation driverId updatedRide booking.id point booking.providerId odometer transporterConfig driverInfo
        when booking.isScheduled $
          -- recompute the gate under the per-driver hold lock to avoid racing an accept/release
          CS.withDriverScheduledHoldLock (cast driverId) $ do
            mbNextHold <- SBOC.nextScheduledHoldAfterRelease transporterConfig (cast driverId) booking.id
            void $ QDI.updateOnRideAndLatestScheduledBookingAndPickup True (fst <$> mbNextHold) (snd <$> mbNextHold) (cast driverId)

      fork "finalize distance to pickup" $ finalizePickupDistance ride.id driverId

      -- Ride-feedback '0' (an eligible ride) for the behaviours that count at start. Built from the
      -- updated ride (it has the start time) and the booking already loaded; nothing is forked until
      -- a behaviour has an events window and this moment.
      let rideFacts = mkRideFacts updatedRide booking.vehicleServiceTier
      unless (null (RecordOffence.zeroDomains AtStart rideFacts)) $
        fork "RF zero at start" $ RecordOffence.recordZeros AtStart rideFacts

      -- a shared-run's first stop is left as its other stops are, before the rider platform hears of the start: the
      -- seats waiting there board and the driver's no-shows are cancelled
      case req of
        DriverReq DriverStartRideReq {noShowBookingIds = Just noShows}
          | DTC.isSharedRouteTrip booking.tripCategory && not (null noShows) -> departRunFirstStop updatedRide noShows
        _ -> pure ()
      fork "notify customer for ride start" $ notifyBAPRideStarted booking updatedRide (Just point)
      fork "startRide - Notify driver" $ Notify.notifyOnRideStarted ride booking
      fork "startRide - Complete pickup zone request and add driver to active list" $ do
        ADL.addDriverToActiveList driverId (secondsToNominalDiffTime transporterConfig.timeDiffFromUtc)
      fork "startRide - Complete pickup zone request" $
        SpecialZoneDriverDemand.completePickupZoneRequestsForDriver driverId booking.id.getId booking.pickupGateId (show $ Veh.castServiceTierToVariant booking.vehicleServiceTier)
      if isInterCityTrip booking.tripCategory || isRentalTrip booking.tripCategory
        then logTagInfo "IffcoTokio driver insurance skipped" ("tripCategory=" <> show booking.tripCategory <> ", rideId=" <> ride.id.getId)
        else fork "IffcoTokio driver insurance" $ IffcoInsurance.triggerIffcoTokioInsurance driverId booking.providerId ride.merchantOperatingCityId

      DSC.recordOnRideChange booking.merchantOperatingCityId True
      fork "Push Start Ride Metric" $ do
        incrementRideStartCounter "startRide"
        (merchantLabel, cityLabel) <- SML.getMetricsLabels booking.providerId booking.merchantOperatingCityId
        let (pickupZone, dropZone) = SML.specialZoneLabels booking.area
        TMetrics.incrementRideStartedCount merchantLabel cityLabel (show booking.vehicleServiceTier) (SML.distanceBucketLabel (SML.distanceBucketEdges transporterConfig) booking.estimatedDistance) pickupZone dropZone
      -- Schedule payout for special zone rides if enabled
      -- Online pays out as UPI did before it existed.
      let paymentInstrument = DMPM.bookablePaymentInstrument $ fromMaybe DMPM.Cash booking.paymentInstrument
      when
        ( booking.isDashboardRequest
            && isRideOtpTrip booking.tripCategory
            && fromMaybe False transporterConfig.payoutRideMoneyToDriver
            && not (SL.commissionCollectedAtBooth booking.fareSettlementType)
        )
        $ do
          -- Checking iff duplicate is there.
          whenJust transporterConfig.payoutRideScheduleTimeBuffer $ \buffer -> do
            existingPayout <- QPR.findByEntity ride.id.getId (Just DPayment.SPECIAL_ZONE_PAYOUT)
            existingScheduledPayout <- QSP.findByRideId ride.id.getId
            when (isNothing existingPayout && isNothing existingScheduledPayout) $ do
              mbFarePolicy <- SFP.getFarePolicyByEstOrQuoteIdWithoutFallback booking.quoteId
              commission <- FC.calculateCommission booking.fareParams mbFarePolicy
              let cancellationDuesCommission = FC.calculateCancellationDuesCommission booking.cancellationDuesCommission booking.fareParams
              -- The payout base is the fare minus every commission the platform takes: ride AND cancellation.
              let totalCommission = fromMaybe 0 commission + fromMaybe 0 cancellationDuesCommission
                  payoutAmountBase = if totalCommission > 0 then booking.estimatedFare - totalCommission else booking.estimatedFare
                  payoutAmount =
                    toHighPrecMoney
                      (roundToIntegral (getHighPrecMoney payoutAmountBase) :: Integer)
              payoutRequestId <- Id <$> generateGUID
              let scheduledTime = addUTCTime (secondsToNominalDiffTime buffer) now
              (payoutVpa, netPayoutAmount, mbAdjustVehicleBalance) <- getPayoutDetailsForRide ride.id payoutAmount
              let payoutStatus =
                    if ( paymentInstrument `elem` (fromMaybe [] transporterConfig.allowedPaymentInstrumentForPayout)
                           && isJust payoutVpa
                       )
                      then DPR.INITIATED
                      else DPR.CASH_PENDING
              person <- QPerson.findById (cast driverId) >>= fromMaybeM (PersonNotFound driverId.getId)
              phoneNo <- mapM decrypt person.mobileNumber
              merchantOperatingCity <- CQMOC.findById ride.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound ride.merchantOperatingCityId.getId)
              let payoutRequest =
                    DPR.PayoutRequest
                      { id = payoutRequestId,
                        batchId = Nothing,
                        entityName = Just DPayment.SPECIAL_ZONE_PAYOUT,
                        entityId = ride.id.getId,
                        entityRefId = Just booking.id.getId,
                        beneficiaryId = driverId.getId,
                        amount = Just netPayoutAmount,
                        status = payoutStatus,
                        retryCount = Nothing,
                        failureReason = Nothing,
                        payoutTransactionId = Nothing,
                        cashMarkedById = Nothing,
                        cashMarkedByName = Nothing,
                        cashMarkedAt = Nothing,
                        expectedCreditTime = if payoutStatus == DPR.INITIATED then Just scheduledTime else Nothing,
                        scheduledAt = if payoutStatus == DPR.INITIATED then Just scheduledTime else Nothing,
                        customerVpa = payoutVpa,
                        bankName = Nothing,
                        bankAccountLast4 = Nothing,
                        customerPhone = phoneNo,
                        customerEmail = person.email,
                        customerName = Just person.firstName,
                        remark = Just "Payout for Airport Ride",
                        orderType = Just "FULFILL_ONLY",
                        city = Just (show merchantOperatingCity.city),
                        createdAt = now,
                        updatedAt = now,
                        merchantId = booking.providerId.getId,
                        merchantOperatingCityId = ride.merchantOperatingCityId.getId,
                        payoutFee = mbAdjustVehicleBalance,
                        coverageFrom = Nothing,
                        coverageTo = Nothing,
                        payoutType = Nothing,
                        ledgerEntryIds = Nothing
                      }
              PayoutRequest.createPayoutRequest payoutRequest
              when (payoutStatus == DPR.INITIATED) $ do
                let jobData = SpecialZonePayoutJobData {payoutRequestId = Just payoutRequestId, scheduledPayoutId = Nothing}
                QAllJ.createJobByTime @_ @'SpecialZonePayout (Just booking.providerId) (Just ride.merchantOperatingCityId) scheduledTime jobData

      fork "remove demand hotspot on ride start" $ do
        -- booking.quoteId is DriverQuote.id for estimate/init (on-demand) and Quote.id for static offers.
        mbSearchRequestId <- do
          mbDriverQuote <- QDQ.findById (Id booking.quoteId)
          case mbDriverQuote of
            Just driverQuote -> pure (Just driverQuote.requestId)
            Nothing -> fmap (.searchRequestId) <$> QQuote.findById (Id booking.quoteId)
        case mbSearchRequestId of
          Nothing -> logWarning $ "Demand hotspot not removed; quote missing for booking " <> booking.id.getId
          Just searchRequestId -> do
            mbSearchReq <- QSR.findById searchRequestId
            -- Prefer search-time pickup / trip / schedule so geohash + member match the write.
            let pickup = maybe booking.fromLocation (.fromLocation) mbSearchReq
                tripCategories = maybe [booking.tripCategory] (\sr -> maybe [booking.tripCategory] (: []) sr.tripCategory) mbSearchReq
                isScheduled = maybe booking.isScheduled (.isScheduled) mbSearchReq
            DemandHotspots.removeDemandHotspot
              searchRequestId
              booking.merchantOperatingCityId
              transporterConfig
              (LatLong pickup.lat pickup.lon)
              (Just (DemandHotspots.tripOptionFromCategories tripCategories))
              isScheduled

      pure APISuccess.Success
  where
    isValidRideStatus status = status `elem` [DRide.NEW, DRide.UPCOMING]
    isInProgress status = (status == DRide.INPROGRESS)

makeStartRideIdKey :: Id DP.Person -> Text
makeStartRideIdKey driverId = "StartRideKey:PersonId-" <> driverId.getId
