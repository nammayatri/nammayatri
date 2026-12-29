{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.Allocator.Jobs.SendSearchRequestToDrivers where

import BecknV2.OnDemand.Settlement (EstimateOfferDiscount (EstimateOfferDiscount))
import qualified Control.Monad.Catch as C
import qualified Data.HashMap.Strict as HM
import qualified Data.HashMap.Strict as HMS
import qualified Data.Map as M
import qualified Domain.Action.UI.SearchRequestForDriver as USRD
import Domain.Types as DTC
import Domain.Types.Booking (Booking, BookingStatus (..))
import qualified Domain.Types.Booking as Fields
import qualified Domain.Types.ConditionalCharges as DAC
import Domain.Types.DriverPoolConfig
import qualified Domain.Types.Estimate as DEst
import qualified Domain.Types.FareParameters as Fields
import qualified Domain.Types.FarePolicy as DFP
import Domain.Types.GoHomeConfig (GoHomeConfig)
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import qualified Domain.Types.Person as DPerson
import qualified Domain.Types.Quote as DQuote
import qualified Domain.Types.RiderDetails as DRD
import qualified Domain.Types.SearchRequest as DSR
import qualified Domain.Types.SearchRequestForDriver as DSRD
import Domain.Types.SearchTry (SearchTry)
import qualified Domain.Types.SearchTry as DST
import qualified Domain.Types.VehicleVariant as DVeh
import qualified Environment
import qualified EulerHS.Language as L
import qualified Kernel.Beam.Functions as B
import Kernel.Beam.Types (TxnIdKey (..))
import Kernel.External.Types (ServiceFlow)
import Kernel.Prelude hiding (handle)
import Kernel.Storage.Clickhouse.Config as CH
import qualified Kernel.Storage.ClickhouseV2 as CHV2
import Kernel.Storage.Esqueleto as Esq hiding (isNothing)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (KafkaProducerTools)
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics, DeploymentVersion)
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified Lib.Finance.Core.Types as Finance
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.IncentiveJourney.Storage.Beam.BeamFlow as IJBeamFlow
import Lib.Scheduler
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import Lib.SessionizerMetrics.Types.Event (EventStreamFlow)
import qualified Lib.Types.SpecialLocation as SL
import SharedLogic.Allocator (AllocatorJobType (..), CancelUnassignedScheduledBookingJobData (..), DispatchSharedRunJobData (..), SendSearchRequestToDriverJobData (..))
import SharedLogic.Allocator.Jobs.SendSearchRequestToDrivers.Handle (Handle (..), MetricsHandle (..), handler)
import qualified SharedLogic.Allocator.Jobs.SendSearchRequestToDrivers.Handle.Internal as I
import qualified SharedLogic.Allocator.Jobs.SendSearchRequestToDrivers.Handle.Internal.DriverPoolUnified as UI
import qualified SharedLogic.Analytics as Analytics
import qualified SharedLogic.Booking as SBooking
import SharedLogic.CallBAPInternal
import SharedLogic.DriverPool
import qualified SharedLogic.External.LocationTrackingService.Types as LT
import SharedLogic.GoogleTranslate (TranslateFlow)
import SharedLogic.MerchantPaymentMethod (mkPaymentMethodInfo, resolveBookingPaymentMethodInfo)
import SharedLogic.ScheduledRideTopDrivers (topDriversRoundCutoff)
import qualified SharedLogic.SearchTry as SST
import qualified SharedLogic.SearchTryLocker as CS
import qualified SharedLogic.SharedRoute.Plan as SPlan
import qualified SharedLogic.Type as SLT
import Storage.Beam.IncentiveJourney ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantPaymentMethod as CQMPM
import Storage.ConfigPilot.Config.GoHomeConfig (GoHomeConfigDimensions (..))
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.Estimate as QEst
import qualified Storage.Queries.Quote as QQuote
import qualified Storage.Queries.RiderDetails as QRD
import qualified Storage.Queries.SearchRequest as QSR
import qualified Storage.Queries.SearchRequestForDriver as QSRD
import qualified Storage.Queries.SearchTry as QST
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Metrics as Metrics
import Tools.Utils
import TransactionLogs.Types

-- | Dummy driverId for the "drivers exhausted" marker row; analytics filter on it.
driversNotFoundDriverId :: Id DPerson.Person
driversNotFoundDriverId = Id "drivers-not-found"

-- | Single dummy SRFD marking mid-search pool exhaustion; only analytics-correlation fields carry real values.
buildDriversExhaustedMarker :: MonadFlow m => DSR.SearchRequest -> SearchTry -> Int -> m DSRD.SearchRequestForDriver
buildDriversExhaustedMarker searchReq searchTry batchNumber = do
  now <- getCurrentTime
  guid <- generateGUID
  pure
    DSRD.SearchRequestForDriver
      { id = guid,
        batchingMode = searchTry.batchingMode,
        driverId = driversNotFoundDriverId,
        searchTryId = searchTry.id,
        requestId = searchReq.id,
        merchantId = Nothing,
        merchantOperatingCityId = searchReq.merchantOperatingCityId,
        status = DSRD.Inactive,
        response = Nothing,
        createdAt = now,
        updatedAt = Nothing,
        currency = searchTry.currency,
        distanceUnit = searchReq.distanceUnit,
        vehicleServiceTier = searchTry.vehicleServiceTier,
        vehicleServiceTierName = Nothing,
        vehicleVariant = DVeh.SEDAN,
        vehicleCategory = Nothing,
        vehicleNumber = Nothing,
        vehicleAge = Nothing,
        startTime = now,
        searchRequestValidTill = now,
        renderedAt = Nothing,
        respondedAt = Nothing,
        batchNumber = batchNumber,
        actualDistanceToPickup = 0,
        straightLineDistanceToPickup = 0,
        durationToPickup = 0,
        displayDistanceToPickup = Nothing,
        displayDurationToPickup = Nothing,
        keepHiddenForSeconds = 0,
        rideRequestPopupDelayDuration = 0,
        totalRides = 0,
        customerCancellationDues = 0,
        baseFare = Nothing,
        commissionCharges = Nothing,
        driverMinExtraFee = Nothing,
        driverMaxExtraFee = Nothing,
        driverStepFee = Nothing,
        driverDefaultStepFee = Nothing,
        acceptanceRatio = Nothing,
        cancellationRatio = Nothing,
        driverAvailableTime = Nothing,
        driverSpeed = Nothing,
        rideFrequencyScore = Nothing,
        preferenceMatchScore = Nothing,
        hasApplicablePreferences = Nothing,
        autoAssignMaxPickupDistance = Nothing,
        coinsRewardedOnGoldTierRide = Nothing,
        conditionalCharges = [],
        isPartOfIntelligentPool = False,
        isForwardRequest = False,
        pickupZone = False,
        isFavourite = Nothing,
        isSafetyPlus = Nothing,
        airConditioned = Nothing,
        upgradeCabRequest = Nothing,
        lat = Nothing,
        lon = Nothing,
        fromLocGeohash = Nothing,
        previousDropGeoHash = Nothing,
        mode = Nothing,
        notificationSource = Nothing,
        goHomeRequestId = Nothing,
        fleetOwnerId = Nothing,
        estimateId = Nothing,
        driverTags = Nothing,
        driverTagScore = Nothing,
        customerTags = Nothing,
        middleStopCount = Nothing,
        parcelType = Nothing,
        parcelQuantity = Nothing,
        parallelSearchRequestCount = Nothing,
        poolingLogicVersion = searchReq.poolingLogicVersion,
        poolingConfigVersion = searchReq.poolingConfigVersion,
        tripEstimatedDistance = Nothing,
        tripEstimatedDuration = Nothing,
        backendAppVersion = Nothing,
        backendConfigVersion = Nothing,
        clientSdkVersion = Nothing,
        clientBundleVersion = Nothing,
        clientConfigVersion = Nothing,
        clientDevice = Nothing,
        reactBundleVersion = Nothing,
        driverCancellationNotAllowed = Nothing,
        isAutoAccepted = Nothing,
        hasAvailableForRidesTag = Nothing
      }

type SendSearchRequestJobFlow m r c =
  ( HasField "enableAPILatencyLogging" r Bool,
    HasField "enableAPIPrometheusMetricLogging" r Bool,
    EncFlow m r,
    TranslateFlow m r,
    EsqDBReplicaFlow m r,
    Metrics.HasSendSearchRequestToDriverMetrics m r,
    Metrics.HasBPPMetrics m r,
    CacheFlow m r,
    EsqDBFlow m r,
    LT.HasLocationService m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    HasField "maxShards" r Int,
    HasField "schedulerSetName" r Text,
    HasField "schedulerType" r SchedulerType,
    HasField "jobInfoMap" r (M.Map Text Bool),
    HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
    HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
    CHV2.HasClickhouseEnv CHV2.APP_SERVICE_CLICKHOUSE m,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasHttpClientOptions r c,
    HasLongDurationRetryCfg r c,
    HasField "singleBatchProcessingTempDelay" r NominalDiffTime,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasShortDurationRetryCfg r c,
    HasField "enableAPILatencyLogging" r Bool,
    HasField "enableAPIPrometheusMetricLogging" r Bool,
    HasFlowEnv m r '["appBackendBapInternal" ::: AppBackendBapInternal],
    HasField "blackListedJobs" r [Text],
    ClickhouseFlow m r,
    Redis.HedisLTSFlowEnv r,
    HasField "enableLtsPoolDataForPooling" r Bool,
    Finance.HasActorInfo m r,
    Redis.HedisFlow m r,
    BeamFlow m r,
    IJBeamFlow.BeamFlow m r,
    CoreMetrics m,
    HasField "driverQuoteExpirationSeconds" r NominalDiffTime,
    HasField "ijBehaviorTickPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg),
    HasFlowEnv m r '["version" ::: DeploymentVersion],
    Metrics.HasDriverSearchRequestResponseMetrics m r,
    EventStreamFlow m r,
    HasPrettyLogger m r,
    ServiceFlow m r,
    HasField "quoteRespondCoolDown" r Int,
    HasField "driverUnlockDelay" r Seconds,
    C.MonadCatch m,
    Analytics.PublishesFleetAnalytics m
  )

-- Immediate dispatch (Redis-backed). Scheduled dispatch uses the sibling handler below.
sendSearchRequestToDrivers ::
  SendSearchRequestJobFlow m r c =>
  Job 'SendSearchRequestToDriver ->
  m ExecutionResult
sendSearchRequestToDrivers Job {id, jobInfo} = processSendSearchRequestJob id.getId jobInfo.jobData

sendScheduledSearchRequestToDrivers ::
  SendSearchRequestJobFlow m r c =>
  Job 'SendScheduledSearchRequestToDriver ->
  m ExecutionResult
sendScheduledSearchRequestToDrivers Job {id, jobInfo} = processSendSearchRequestJob id.getId jobInfo.jobData

sendScheduledSearchRequestToTopDrivers ::
  SendSearchRequestJobFlow m r c =>
  Job 'SendScheduledSearchRequestToTopDrivers ->
  m ExecutionResult
sendScheduledSearchRequestToTopDrivers Job {id, jobInfo} = processSendSearchRequestJobWithMode ScheduledTopDriversDispatch id.getId jobInfo.jobData

cancelUnassignedScheduledBooking ::
  SendSearchRequestJobFlow m r c =>
  Job 'CancelUnassignedScheduledBooking ->
  m ExecutionResult
cancelUnassignedScheduledBooking Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) $ do
  let bookingId = jobInfo.jobData.bookingId
  mbBooking <- B.runInMasterRedis $ QRB.findById bookingId
  case mbBooking of
    Just booking | booking.status == NEW -> do
      assignmentInProgress <- CS.isBookingAssignmentInprogress booking.id
      if assignmentInProgress
        then do
          logInfo $ "Booking " <> bookingId.getId <> " is being assigned; checking again in a minute"
          ReSchedule . addUTCTime 60 <$> getCurrentTime
        else do
          merchant <- CQM.findById booking.providerId >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
          CS.whenBookingCancellable booking.id False $ do
            mbActiveSearchTry <- QST.findActiveTryByQuoteId booking.quoteId
            whenJust mbActiveSearchTry $ \activeSearchTry -> QST.updateStatus DST.CANCELLED activeSearchTry.id
            SBooking.cancelBooking booking Nothing merchant
          logInfo $ "Cancelled booking " <> bookingId.getId <> ": no driver assigned by its cancel time"
          pure Complete
    _ -> do
      logInfo $ "Booking " <> bookingId.getId <> " is no longer unassigned; nothing to cancel"
      pure Complete

dispatchSharedRun ::
  SendSearchRequestJobFlow m r c =>
  Job 'DispatchSharedRun ->
  m ExecutionResult
dispatchSharedRun Job {id, jobInfo, merchantId, merchantOperatingCityId} = withLogTag ("JobId-" <> id.getId) . B.runInMasterRedis $ do
  let jobData = jobInfo.jobData
      sharedRunId = jobData.runId
      attempt = fromMaybe 1 jobData.attemptCount
  result <- withTryCatch "dispatchSharedRun" $ do
    mbRun <- QRB.findById sharedRunId
    case mbRun of
      Just run
        | awaitsDispatch run -> do
          merchant <- CQM.findById run.providerId >>= fromMaybeM (MerchantNotFound run.providerId.getId)
          settings <- SPlan.citySettings run.merchantOperatingCityId
          SPlan.closeWindow settings sharedRunId.getId (dispatchRun merchant sharedRunId) >>= fromMaybeM (InternalError "the run has no plan")
        | run.status == CANCELLED -> SPlan.dropRun sharedRunId.getId
      _ -> logInfo $ "shared ride run " <> sharedRunId.getId <> " is no longer waiting for its window"
  case result of
    Right () -> pure ()
    Left err
      | attempt < dispatchSharedRunAttempts -> do
        logError $ "shared ride run " <> sharedRunId.getId <> ": dispatch attempt " <> show attempt <> " failed, retrying: " <> show err
        createJobIn @_ @'DispatchSharedRun merchantId merchantOperatingCityId dispatchSharedRunRetrySec (DispatchSharedRunJobData {runId = sharedRunId, attemptCount = Just (attempt + 1)})
      | otherwise -> do
        logError $ "shared ride run " <> sharedRunId.getId <> ": dispatch failed " <> show attempt <> " times, cancelling: " <> show err
        cancelUndispatchedRun sharedRunId
  pure Complete

awaitsDispatch :: Booking -> Bool
awaitsDispatch run = run.status == NEW && isNothing run.searchTryId

cancelUndispatchedRun ::
  SendSearchRequestJobFlow m r c =>
  Id Booking ->
  m ()
cancelUndispatchedRun sharedRunId = do
  cancelled <- SPlan.withRunLock sharedRunId.getId $ do
    run <- QRB.findById sharedRunId >>= fromMaybeM (BookingNotFound sharedRunId.getId)
    when (awaitsDispatch run) $ do
      merchant <- CQM.findById run.providerId >>= fromMaybeM (MerchantNotFound run.providerId.getId)
      SBooking.cancelBooking run Nothing merchant
    pure (awaitsDispatch run)
  when cancelled $ SPlan.dropRun sharedRunId.getId

dispatchSharedRunAttempts :: Int
dispatchSharedRunAttempts = 3

dispatchSharedRunRetrySec :: NominalDiffTime
dispatchSharedRunRetrySec = 5

dispatchRun ::
  SendSearchRequestJobFlow m r c =>
  DM.Merchant ->
  Id Booking ->
  SPlan.RunPlan ->
  m ()
dispatchRun merchant sharedRunId plan = do
  run <- QRB.findById sharedRunId >>= fromMaybeM (BookingNotFound sharedRunId.getId)
  case run.searchTryId of
    _ | run.status /= NEW -> logInfo $ "shared ride run " <> sharedRunId.getId <> " is " <> show run.status <> "; nothing to dispatch"
    Just searchTryId -> logInfo $ "shared ride run " <> sharedRunId.getId <> " already has driver search " <> searchTryId.getId
    Nothing
      | null plan.seats -> do
        SBooking.cancelBooking run Nothing merchant
        logInfo $ "shared ride run " <> sharedRunId.getId <> " closed with no seat sold; cancelled"
      | otherwise -> do
        settled <- SPlan.settleRun run plan
        quote <- QQuote.findById (Id settled.quoteId) >>= fromMaybeM (QuoteNotFound settled.quoteId)
        searchReq <- QSR.findById quote.searchRequestId >>= fromMaybeM (SearchRequestNotFound quote.searchRequestId.getId)
        (searchTry, _) <- searchDriversForBooking merchant searchReq quote settled Nothing Nothing
        logInfo $ "shared ride run " <> sharedRunId.getId <> " closed with " <> show (length plan.seats) <> " seats; driver search " <> searchTry.id.getId

searchDriversForBooking ::
  SendSearchRequestJobFlow m r c =>
  DM.Merchant ->
  DSR.SearchRequest ->
  DQuote.Quote ->
  Booking ->
  Maybe DRD.RiderDetails ->
  Maybe [Text] ->
  m (SearchTry, Maybe DMPM.PaymentMethodInfo)
searchDriversForBooking merchant searchReq quote booking mbRiderDetails driverPreference = do
  let mbDriverExtraFeeBounds = ((,) <$> searchReq.estimatedDistance <*> (join $ (.driverExtraFeeBounds) <$> quote.farePolicy)) <&> \(dist, driverExtraFeeBounds) -> DFP.findDriverExtraFeeBoundsByDistance dist driverExtraFeeBounds
      driverPickUpCharge = join $ USRD.extractDriverPickupCharges <$> ((.farePolicyDetails) <$> quote.farePolicy)
      driverParkingCharge = join $ (.parkingCharge) <$> quote.farePolicy
  tripQuoteDetail <- SST.buildTripQuoteDetail searchReq booking.tripCategory booking.vehicleServiceTier quote.vehicleServiceTierName booking.estimatedFare (Just booking.isDashboardRequest) (mbDriverExtraFeeBounds <&> (.minFee)) (mbDriverExtraFeeBounds <&> (.maxFee)) (mbDriverExtraFeeBounds <&> (.stepFee)) (mbDriverExtraFeeBounds <&> (.defaultStepFee)) driverPickUpCharge driverParkingCharge quote.id.getId [] False booking.fareParams.congestionCharge booking.fareParams.petCharges booking.fareParams.priorityCharges booking.commission booking.fareParams.tollCharges booking.fareParams.govtCharges booking.fareParams.driverCancellationNotAllowed booking.fareParams.bufferedFare Nothing Nothing
  paymentMethodInfo <- resolveBookingPaymentMethodInfo booking
  searchTry <-
    SST.initiateDriverSearchBatch
      DriverSearchBatchInput
        { sendSearchRequestToDrivers = sendSearchRequestToDrivers',
          merchant,
          searchReq,
          tripQuoteDetails = [tripQuoteDetail],
          customerExtraFee = Nothing,
          negativeFareAdjustment = Nothing,
          paymentChargeDetails = booking.paymentChargeDetails,
          estimateOfferDiscounts = [EstimateOfferDiscount tripQuoteDetail.estimateOrQuoteId discount booking.fixedPriceIncludedCharges (show <$> booking.fixedPriceRedemptionMethod) | Just discount <- [booking.discountAmount]],
          messageId = booking.id.getId,
          billingCategory = booking.billingCategory,
          isRepeatSearch = False,
          isAllocatorBatch = False,
          paymentMethodInfo,
          riderDetails = mbRiderDetails,
          emailDomain = booking.emailDomain,
          businessEmailDomain = booking.businessEmailDomain,
          driverPreference,
          addOnData = booking.addOnData,
          betterDriverSearchForBookingId = Nothing
        }
  QRB.updateSearchTryId booking.id searchTry.id
  pure (searchTry, paymentMethodInfo)

processSendSearchRequestJob ::
  SendSearchRequestJobFlow m r c =>
  Text ->
  SendSearchRequestToDriverJobData ->
  m ExecutionResult
processSendSearchRequestJob = processSendSearchRequestJobWithMode RegularDispatch

processSendSearchRequestJobWithMode ::
  SendSearchRequestJobFlow m r c =>
  DispatchMode ->
  Text ->
  SendSearchRequestToDriverJobData ->
  m ExecutionResult
processSendSearchRequestJobWithMode dispatchMode jobId jobData = withLogTag ("JobId-" <> jobId) $ do
  let searchTryId = jobData.searchTryId
  searchTry <- B.runInReplica $ QST.findById searchTryId >>= fromMaybeM (SearchTryNotFound searchTryId.getId)
  searchReq <- B.runInReplica $ QSR.findById searchTry.requestId >>= fromMaybeM (SearchRequestNotFound searchTry.requestId.getId)
  L.setOptionLocal TxnIdKey searchReq.transactionId
  merchant <- CQM.findById searchReq.providerId >>= fromMaybeM (MerchantNotFound (searchReq.providerId.getId))
  driverPoolConfigFetched <- getDriverPoolConfig searchReq.merchantOperatingCityId searchTry.vehicleServiceTier searchTry.tripCategory (fromMaybe SL.Default searchReq.area) jobData.estimatedRideDistance searchTry.searchRepeatType searchTry.searchRepeatCounter searchTry.baseFare searchReq
  mbSearchRadiusOverride <- SST.computeBetterDriverSearchRadiusOverride searchTry
  let driverPoolConfig = maybe driverPoolConfigFetched (\radius -> driverPoolConfigFetched {maxRadiusOfSearch = min radius driverPoolConfigFetched.maxRadiusOfSearch}) mbSearchRadiusOverride
  -- An early batch advance orphans the job that was already scheduled. Terminate the orphan here
  -- (Complete, so it does *not* reschedule) to keep exactly one live batch chain per search try.
  superseded <- maybe (I.isBatchChainSuperseded driverPoolConfig searchTryId jobData.batchEpoch) (const $ pure False) jobData.topUpSize
  if superseded
    then return Complete
    else do
      goHomeCfg <- getConfig (GoHomeConfigDimensions {merchantOperatingCityId = searchReq.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (InvalidRequest $ "GoHome Config not found for MerchantOperatingCity: " <> searchReq.merchantOperatingCityId.getId)
      tripQuoteDetailsWithoutUpgrades <- do
        let estimateIds = if length searchTry.estimateIds == 0 then [searchTry.estimateId] else searchTry.estimateIds
        estimateIds `forM` \estimateId -> do
          if DTC.isDynamicOfferTrip searchTry.tripCategory
            then do
              estimate <- B.runInReplica $ QEst.findById (Id estimateId) >>= fromMaybeM (EstimateNotFound estimateId)
              buildEstimateTripQuoteDetails searchTry searchReq estimate
            else do
              quote <- B.runInReplica $ QQuote.findById (Id estimateId) >>= fromMaybeM (QuoteNotFound estimateId)
              let mbDriverExtraFeeBounds = ((,) <$> searchReq.estimatedDistance <*> (join $ (.driverExtraFeeBounds) <$> quote.farePolicy)) <&> \(dist, driverExtraFeeBounds) -> DFP.findDriverExtraFeeBoundsByDistance dist driverExtraFeeBounds
                  driverPickUpCharge = join $ USRD.extractDriverPickupCharges <$> ((.farePolicyDetails) <$> quote.farePolicy)
                  driverParkingCharge = join $ (.parkingCharge) <$> quote.farePolicy
              SST.buildTripQuoteDetail searchReq quote.tripCategory quote.vehicleServiceTier quote.vehicleServiceTierName (quote.estimatedFare + fromMaybe 0 searchTry.customerExtraFee + fromMaybe 0 searchTry.petCharges) Nothing (mbDriverExtraFeeBounds <&> (.minFee)) (mbDriverExtraFeeBounds <&> (.maxFee)) (mbDriverExtraFeeBounds <&> (.stepFee)) (mbDriverExtraFeeBounds <&> (.defaultStepFee)) driverPickUpCharge driverParkingCharge quote.id.getId [] False quote.fareParams.congestionCharge searchTry.petCharges quote.fareParams.priorityCharges Nothing quote.fareParams.tollCharges quote.fareParams.govtCharges quote.fareParams.driverCancellationNotAllowed quote.fareParams.bufferedFare Nothing Nothing

      tripQuoteDetails <-
        case tripQuoteDetailsWithoutUpgrades of
          [tripQuoteDetail] ->
            -- allow upgrade for one way regular rides only if Auto is selected and rider is eligible for upgrade
            case (tripQuoteDetail.tripCategory, tripQuoteDetail.vehicleServiceTier, isRiderEligibleForCabUpgrade searchReq) of
              (OneWay OneWayOnDemandDynamicOffer, AUTO_RICKSHAW, True) -> do
                upgradeEstimates <- QEst.findEligibleForCabUpgrade searchReq.id True
                upgradeTripQuoteDetails <- upgradeEstimates `forM` buildEstimateTripQuoteDetails searchTry searchReq
                return $ tripQuoteDetailsWithoutUpgrades <> upgradeTripQuoteDetails
              _ -> return tripQuoteDetailsWithoutUpgrades
          _ -> return tripQuoteDetailsWithoutUpgrades

      mbRiderDetails <- maybe (pure Nothing) QRD.findById searchReq.riderId
      -- The job data carries no payment method, and the pool treats a missing instrument as cash
      -- (cash-wallet gate applies), so resolve it from the instrument stamped on the search try.
      paymentMethodInfo <- resolvePaymentMethodInfo searchReq.merchantOperatingCityId searchTry.paymentInstrument
      let driverSearchBatchInput =
            DriverSearchBatchInput
              { sendSearchRequestToDrivers = sendSearchRequestToDrivers',
                merchant,
                searchReq,
                tripQuoteDetails,
                customerExtraFee = searchTry.customerExtraFee,
                negativeFareAdjustment = searchTry.negativeFareAdjustment,
                paymentChargeDetails = searchTry.paymentChargeDetails,
                estimateOfferDiscounts = searchTry.estimateOfferDiscounts,
                messageId = searchTry.messageId,
                isRepeatSearch = False,
                isAllocatorBatch = True,
                billingCategory = searchTry.billingCategory,
                paymentMethodInfo,
                riderDetails = mbRiderDetails,
                emailDomain = searchTry.emailDomain,
                businessEmailDomain = searchTry.businessEmailDomain,
                driverPreference = searchTry.driverPreference,
                addOnData = searchTry.addOnData,
                -- This job continues an existing SearchTry; it never creates one.
                betterDriverSearchForBookingId = Nothing
              }
      (res, _, _) <- sendSearchRequestToDriversWithMode dispatchMode jobData.topUpSize driverPoolConfig searchTry driverSearchBatchInput goHomeCfg
      return res
  where
    -- Picks the city's merchant payment method for the instrument; only the instrument is consumed
    -- downstream (pool gates, next search try), so the first match is sufficient.
    resolvePaymentMethodInfo merchantOpCityId = \case
      Nothing -> pure Nothing
      Just instrument -> do
        methods <- CQMPM.findAllByMerchantOpCityId merchantOpCityId
        pure $ mkPaymentMethodInfo <$> find (\method -> method.paymentInstrument == instrument) methods

    buildEstimateTripQuoteDetails ::
      ( CacheFlow m r,
        EsqDBFlow m r,
        EsqDBReplicaFlow m r,
        HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
        HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
        HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
        CHV2.HasClickhouseEnv CHV2.APP_SERVICE_CLICKHOUSE m,
        ClickhouseFlow m r,
        HasField "enableAPILatencyLogging" r Bool,
        HasField "enableAPIPrometheusMetricLogging" r Bool
      ) =>
      SearchTry ->
      DSR.SearchRequest ->
      DEst.Estimate ->
      m TripQuoteDetail
    buildEstimateTripQuoteDetails searchTry searchReq estimate = do
      let mbDriverExtraFeeBounds = if isJust estimate.driverExtraFeeBounds then estimate.driverExtraFeeBounds else ((,) <$> estimate.estimatedDistance <*> (join $ (.driverExtraFeeBounds) <$> estimate.farePolicy)) <&> \(dist, driverExtraFeeBounds) -> DFP.findDriverExtraFeeBoundsByDistance dist driverExtraFeeBounds
          driverPickUpCharge = join $ USRD.extractDriverPickupCharges <$> ((.farePolicyDetails) <$> estimate.farePolicy)
          driverParkingCharge = join $ (.parkingCharge) <$> estimate.farePolicy
          driverAdditionalCharges = filterChargesByApplicability (fromMaybe [] $ (.conditionalCharges) <$> estimate.farePolicy) searchReq
          businessDiscount = if searchTry.billingCategory == SLT.BUSINESS then fromMaybe 0.0 estimate.businessDiscount else 0.0
          personalDiscount = if searchTry.billingCategory == SLT.PERSONAL then fromMaybe 0.0 estimate.personalDiscount else 0.0
      SST.buildTripQuoteDetail searchReq estimate.tripCategory estimate.vehicleServiceTier estimate.vehicleServiceTierName (estimate.minFare + fromMaybe 0 searchTry.customerExtraFee + fromMaybe 0 searchTry.petCharges - businessDiscount - personalDiscount) Nothing (mbDriverExtraFeeBounds <&> (.minFee)) (mbDriverExtraFeeBounds <&> (.maxFee)) (mbDriverExtraFeeBounds <&> (.stepFee)) (mbDriverExtraFeeBounds <&> (.defaultStepFee)) driverPickUpCharge driverParkingCharge estimate.id.getId driverAdditionalCharges estimate.eligibleForUpgrade ((.congestionCharge) =<< estimate.fareParams) searchTry.petCharges (estimate.fareParams >>= (.priorityCharges)) estimate.commissionCharges (estimate.fareParams >>= (.tollCharges)) (estimate.fareParams >>= (.govtCharges)) (estimate.fareParams >>= (.driverCancellationNotAllowed)) (estimate.fareParams >>= (.bufferedFare)) estimate.farePolicy estimate.fareParams
    filterChargesByApplicability conditionalCharges sReq = do
      let safetyCharges = if sReq.preferSafetyPlus then find (\ac -> (ac.chargeCategory) == DAC.SAFETY_PLUS_CHARGES) conditionalCharges else Nothing
          nyregularCharges = if fromMaybe False sReq.isReserveRide then find (\ac -> (ac.chargeCategory) == DAC.NYREGULAR_SUBSCRIPTION_CHARGE) conditionalCharges else Nothing
      catMaybes $ [safetyCharges, nyregularCharges]

sendSearchRequestToDrivers' ::
  SendSearchRequestJobFlow m r c =>
  DriverPoolConfig ->
  SearchTry ->
  DriverSearchBatchInput m ->
  GoHomeConfig ->
  m (ExecutionResult, PoolType, Maybe Seconds)
sendSearchRequestToDrivers' = sendSearchRequestToDriversWithTopUp Nothing

sendSearchRequestToDriversWithTopUp ::
  ( SendSearchRequestJobFlow m r c
  ) =>
  Maybe Int ->
  DriverPoolConfig ->
  SearchTry ->
  DriverSearchBatchInput m ->
  GoHomeConfig ->
  m (ExecutionResult, PoolType, Maybe Seconds)
sendSearchRequestToDriversWithTopUp = sendSearchRequestToDriversWithMode RegularDispatch

sendSearchRequestToDriversWithMode ::
  ( SendSearchRequestJobFlow m r c
  ) =>
  DispatchMode ->
  Maybe Int ->
  DriverPoolConfig ->
  SearchTry ->
  DriverSearchBatchInput m ->
  GoHomeConfig ->
  m (ExecutionResult, PoolType, Maybe Seconds)
sendSearchRequestToDriversWithMode dispatchMode mbTopUpSize driverPoolConfig searchTry driverSearchBatchInput' goHomeCfg = do
  searchReqWithPoolingVersion <- I.ensurePoolingLogicVersion driverSearchBatchInput'.searchReq
  let driverSearchBatchInput = driverSearchBatchInput' {searchReq = searchReqWithPoolingVersion}
  -- In case of static offer flow we will have booking created before driver ride request is sent
  mbBooking <-
    if DTC.isDynamicOfferTrip searchTry.tripCategory
      then do
        -- BPP single-booking reallocation reuses the cancelled booking and stamps its id into
        -- searchTry.messageId (SharedLogic.Cancel), so the dynamic re-broadcast does have a booking
        -- to keep valid and to cancel when nobody accepts. Master read: the CANCELLED -> NEW flip
        -- lands in the Main app moments earlier and the KV cluster is connectReadOnly.
        -- Non-throwing on purpose: this runs for every dynamic-offer batch in every city, flag on or off,
        -- and a momentarily unavailable config must not kill the search batch. No config => feature off.
        mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = searchReqWithPoolingVersion.merchantOperatingCityId.getId}) Nothing
        if (mbTransporterConfig >>= (.enableBppReallocation)) == Just True
          then do
            mbReusedBooking <- B.runInMasterRedis $ QRB.findById (Id searchTry.messageId)
            pure $ mbReusedBooking >>= \reusedBooking -> if reusedBooking.transactionId == searchReqWithPoolingVersion.transactionId then Just reusedBooking else Nothing
          else pure Nothing
      else QRB.findByQuoteId searchTry.estimateId
  handler (handle mbBooking driverSearchBatchInput) goHomeCfg searchReqWithPoolingVersion.transactionId
  where
    -- Top-drivers round: when to stop (20 batches, or the cutoff before the first regular round) and the cleanup at the end.
    topDriversRoundLimitReached = I.isTopDriversBatchLimitReached driverPoolConfig.maxNumberOfBatches (topDriversRoundCutoff (getNextBatchScheduleTime driverPoolConfig) driverPoolConfig.scheduleTryTimes searchTry.startTime) searchTry.id
    topDriversRoundEnded = I.resetBatchNumFor ScheduledTopDriversDispatch searchTry.id

    handle mbBooking driverSearchBatchInput =
      Handle
        { isBatchNumExceedLimit =
            case dispatchMode of
              ScheduledTopDriversDispatch -> topDriversRoundLimitReached
              RegularDispatch -> I.isDispatchBudgetExhausted driverPoolConfig searchTry driverSearchBatchInput.searchReq.transactionId,
          topDriversRoundDone = case dispatchMode of
            ScheduledTopDriversDispatch -> Just topDriversRoundEnded
            RegularDispatch -> Nothing,
          mbTopUpSize = mbTopUpSize,
          isReceivedMaxDriverQuotes = I.isReceivedMaxDriverQuotes driverPoolConfig searchTry.id,
          getNextDriverPoolBatch = UI.getNextDriverPoolBatch driverPoolConfig driverSearchBatchInput.searchReq searchTry driverSearchBatchInput.tripQuoteDetails driverSearchBatchInput.paymentMethodInfo driverSearchBatchInput.riderDetails dispatchMode,
          popTopUpDrivers = I.popTopUpDrivers driverPoolConfig searchTry.requestId searchTry.id,
          markDriversAttempted = I.markDriversAttempted searchTry.id,
          sendSearchRequestToDrivers = I.sendSearchRequestToDrivers dispatchMode driverSearchBatchInput.isAllocatorBatch (isJust mbTopUpSize) driverSearchBatchInput.tripQuoteDetails driverSearchBatchInput.searchReq searchTry driverPoolConfig driverSearchBatchInput.riderDetails mbBooking,
          logDriversExhausted = do
            logInfo $ "Drivers exhausted mid-search for searchTry: " <> searchTry.id.getId <> "; inserting analytics marker row"
            batchNumber <- I.getPoolBatchNumFor dispatchMode searchTry.id -- read post-increment, matching real rows' numbering
            markerRow <- buildDriversExhaustedMarker driverSearchBatchInput.searchReq searchTry batchNumber
            QSRD.createWithoutDriverLookup markerRow,
          getRescheduleTime = I.getRescheduleTime (getNextBatchScheduleTime driverPoolConfig),
          metrics =
            MetricsHandle
              { incrementTaskCounter = Metrics.incrementTaskCounter driverSearchBatchInput.merchant.name,
                incrementFailedTaskCounter = Metrics.incrementFailedTaskCounter driverSearchBatchInput.merchant.name,
                putTaskDuration = Metrics.putTaskDuration driverSearchBatchInput.merchant.name
              },
          isSearchTryValid = I.isSearchTryValid searchTry.id,
          initiateDriverSearchBatch = SST.initiateDriverSearchBatch driverSearchBatchInput,
          isScheduledBooking = searchTry.isScheduled,
          notifyBapOnExpiry = searchTry.searchRepeatType /= DST.BETTER_DRIVER_SEARCH,
          cancelSearchTry = I.cancelSearchTry searchTry.id,
          isBookingValid = do
            case mbBooking of
              Just booking -> booking.status `notElem` [COMPLETED, CANCELLED]
              Nothing -> True,
          -- A stand-by search must never cancel a booking: mbBooking here is the rider's LIVE
          -- one (messageId carries its id, and the transactionId matches). The status==NEW
          -- re-read below only spares it by accident. Mirrors notifyBapOnExpiry.
          cancelBookingIfApplies = unless (searchTry.searchRepeatType == DST.BETTER_DRIVER_SEARCH) $ do
            whenJust mbBooking $ \booking -> do
              -- Reused reallocation booking (dynamic OR static: both reuse booking.id, so both carry
              -- it in searchTry.messageId): re-read before cancelling, a driver can accept onto it
              -- between the batch-limit check and here. Ordinary bookings keep their snapshot.
              stillCancellable <-
                if booking.id.getId == searchTry.messageId
                  then maybe False (\latestBooking -> latestBooking.status == NEW) <$> B.runInMasterRedis (QRB.findById booking.id)
                  else pure True
              when stillCancellable $
                SBooking.cancelBooking booking Nothing driverSearchBatchInput.merchant
        }
