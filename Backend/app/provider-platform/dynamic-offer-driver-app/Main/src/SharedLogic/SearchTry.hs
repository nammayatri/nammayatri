{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.SearchTry where

import BecknV2.OnDemand.Settlement (EstimateOfferDiscount, PaymentChargeDetails)
import Control.Applicative ((<|>))
import qualified Data.HashMap.Strict as HM
import qualified Data.HashMap.Strict as HMS
import qualified Data.Map as M
import qualified Domain.Action.UI.SearchRequestForDriver as USRD
import qualified Domain.Types as DTC
import qualified Domain.Types as DVST
import qualified Domain.Types.AddOnConfig as DAddOnConfig
import qualified Domain.Types.Booking as Fields
import Domain.Types.ConditionalCharges as DAC
import Domain.Types.DriverPoolConfig
import Domain.Types.Extra.LeanFlow (LeanFlowFeature (DYNAMIC_PRICING))
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import qualified Domain.Types.FareParameters as DFParams
import qualified Domain.Types.FarePolicy as DFP
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.SearchRequest as DSR
import qualified Domain.Types.SearchTry as DST
import qualified Domain.Types.TransporterConfig as DTTC
import qualified Domain.Types.VehicleServiceTier as DVSTI
import qualified EulerHS.Language as L
import Kernel.Beam.Types (TxnIdKey (..))
import Kernel.External.Maps
import Kernel.Prelude
import Kernel.Storage.Clickhouse.Config (ClickhouseFlow)
import qualified Kernel.Storage.ClickhouseV2 as CHV2
import Kernel.Storage.Esqueleto as Esq
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (KafkaProducerTools)
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified Lib.Finance.Core.Types as Finance
import Lib.Scheduler
import Lib.Scheduler.JobStorageType.SchedulerType as JC
import qualified Lib.Types.SpecialLocation as SL
import SharedLogic.Allocator
import qualified SharedLogic.Analytics as Analytics
import qualified SharedLogic.Booking as SBooking
import SharedLogic.DriverPool (getBatchingMode, getNextBatchScheduleTime)
import SharedLogic.DriverPool.Config (getDriverPoolConfig)
import SharedLogic.DriverPool.Types
import qualified SharedLogic.External.LocationTrackingService.Types as LT
import SharedLogic.FarePolicy
import SharedLogic.GoogleTranslate (TranslateFlow)
import qualified SharedLogic.MetricsLabels as SML
import qualified SharedLogic.PassengerLuggage as SPL
import SharedLogic.Pricing
import SharedLogic.ScheduledRideTopDrivers (topDriversLeadTime)
import qualified SharedLogic.Type as SLT
import qualified Storage.CachedQueries.SystemConfigs.LeanFlow as CQLF
import qualified Storage.CachedQueries.VehicleServiceTier as CQDVST
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import Storage.ConfigPilot.Config.GoHomeConfig (GoHomeConfigDimensions (..))
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.DriverQuote as QDQ
import qualified Storage.Queries.SearchTry as QST
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Metrics as Metrics
import qualified Tools.SharedRedisKeys as SharedRedisKeys
import TransactionLogs.Types

-- | Earliest a scheduled search is first dispatched, in seconds. A rider reschedule waits longer: its old
-- driver, the search's dedicated driver, is freed only once the BAP has acked on_confirm and must be
-- free when the first round runs.
firstScheduledDispatchIn :: DSR.SearchRequest -> NominalDiffTime
firstScheduledDispatchIn searchReq = if isJust searchReq.rescheduledFromBookingId then 5 else 2

unassignedScheduledBookingCancelAfterPickup :: NominalDiffTime
unassignedScheduledBookingCancelAfterPickup = 45 * 60

getNextScheduleTime ::
  ( MonadFlow m,
    Metrics.CoreMetrics m,
    CacheFlow m r,
    MonadReader r m
  ) =>
  DriverPoolConfig ->
  DSR.SearchRequest ->
  UTCTime ->
  m (Maybe NominalDiffTime)
getNextScheduleTime driverPoolConfig searchRequest now = do
  mbScheduleTryTimes <- getKey
  scheduleTryTimes <-
    case mbScheduleTryTimes of
      Just scheduleTryTimes' -> pure scheduleTryTimes'
      Nothing -> do
        let origTryTimes = secondsToNominalDiffTime . Seconds <$> driverPoolConfig.scheduleTryTimes
        case origTryTimes of
          [] -> throwError $ InternalError "Non-emptiness of scheduleTryTime is guaranteed."
          (x : xs) -> pure (x : xs)
  case scheduleTryTimes of
    [] -> return Nothing
    (scheduleTryTime : rest) -> do
      if diffUTCTime searchRequest.startTime now <= scheduleTryTime
        then do
          setKey rest
          case rest of
            [] -> do
              void $ Redis.withCrossAppRedis $ Redis.del scheduleSearchKey
              return Nothing
            (next : _) -> return $ Just $ max (firstScheduledDispatchIn searchRequest) (searchRequest.startTime `diffUTCTime` (next `addUTCTime` now))
        else return $ Just $ max (firstScheduledDispatchIn searchRequest) (searchRequest.startTime `diffUTCTime` (scheduleTryTime `addUTCTime` now))
  where
    scheduleSearchKey = "ScheduleSearch-" <> searchRequest.id.getId
    setKey scheduleTryTimes = Redis.withCrossAppRedis $ Redis.setExp scheduleSearchKey scheduleTryTimes 432000
    getKey = Redis.withCrossAppRedis $ Redis.safeGet scheduleSearchKey

-- | Radius of a stand-by better-driver search: betterDriverSearchMaxRadiusMeters, the same for
-- every batch. Nothing for normal searches, or if the booking or the radius is missing (caller
-- then falls back to the normal radius).
computeBetterDriverSearchRadiusOverride ::
  ( EncFlow m r,
    EsqDBReplicaFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    CoreMetrics m,
    LT.HasLocationService m r,
    HasShortDurationRetryCfg r c,
    HasHttpClientOptions r c
  ) =>
  DST.SearchTry ->
  m (Maybe Meters)
computeBetterDriverSearchRadiusOverride searchTry
  | searchTry.searchRepeatType /= DST.BETTER_DRIVER_SEARCH = pure Nothing
  | otherwise =
    case searchTry.standInForBookingId of
      Nothing -> pure Nothing
      Just oldBookingIdText -> do
        mbBooking <- QRB.findById (Id oldBookingIdText)
        case mbBooking of
          Nothing -> pure Nothing
          Just booking -> do
            mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
            pure $ highPrecMetersToMeters <$> (mbTransporterConfig >>= (.betterDriverSearchMaxRadiusMeters))

initiateDriverSearchBatch ::
  ( EncFlow m r,
    TranslateFlow m r,
    EsqDBReplicaFlow m r,
    Metrics.HasSendSearchRequestToDriverMetrics m r,
    Metrics.HasBPPMetrics m r,
    CacheFlow m r,
    EsqDBFlow m r,
    Log m,
    LT.HasLocationService m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    HasField "maxShards" r Int,
    HasField "schedulerSetName" r Text,
    HasField "schedulerType" r SchedulerType,
    HasField "jobInfoMap" r (M.Map Text Bool),
    HasField "singleBatchProcessingTempDelay" r NominalDiffTime,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasHttpClientOptions r c,
    HasLongDurationRetryCfg r c,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasShortDurationRetryCfg r c,
    HasField "blackListedJobs" r [Text],
    CHV2.HasClickhouseEnv CHV2.APP_SERVICE_CLICKHOUSE m,
    ClickhouseFlow m r,
    Redis.HedisLTSFlowEnv r,
    Finance.HasActorInfo m r,
    Analytics.PublishesFleetAnalytics m
  ) =>
  DriverSearchBatchInput m ->
  m DST.SearchTry
initiateDriverSearchBatch searchBatchInput@DriverSearchBatchInput {..} = do
  L.setOptionLocal TxnIdKey searchReq.transactionId
  searchTry <- createNewSearchTry
  withTryCatch
    "initiateDriverSearchBatch"
    ( do
        driverPoolConfigFetched <- getDriverPoolConfig searchReq.merchantOperatingCityId searchTry.vehicleServiceTier searchTry.tripCategory (fromMaybe SL.Default searchReq.area) searchReq.estimatedDistance searchTry.searchRepeatType searchTry.searchRepeatCounter searchReq
        mbSearchRadiusOverride <- computeBetterDriverSearchRadiusOverride searchTry
        let driverPoolConfig = maybe driverPoolConfigFetched (\radius -> driverPoolConfigFetched {maxRadiusOfSearch = min radius driverPoolConfigFetched.maxRadiusOfSearch}) mbSearchRadiusOverride
        goHomeCfg <- getConfig (GoHomeConfigDimensions {merchantOperatingCityId = searchReq.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (InvalidRequest $ "GoHome Config not found for MerchantOperatingCity: " <> searchReq.merchantOperatingCityId.getId)
        singleBatchProcessingTempDelay <- asks (.singleBatchProcessingTempDelay)
        now <- getCurrentTime
        let offerValidity = fromIntegral driverPoolConfig.singleBatchProcessTime + singleBatchProcessingTempDelay
        let batchTime = fromIntegral (getNextBatchScheduleTime driverPoolConfig) + singleBatchProcessingTempDelay
        let totalBatchTime = fromIntegral (max 0 (driverPoolConfig.maxNumberOfBatches - 1)) * batchTime + offerValidity
        let scheduleTryTimes = secondsToNominalDiffTime . Seconds <$> driverPoolConfig.scheduleTryTimes
            instantReallocation = maybe True (\scheduleTryTime -> diffUTCTime searchReq.startTime now <= scheduleTryTime) (listToMaybe scheduleTryTimes)
            -- a shuttle run that reaches its departure still unassigned is cancelled, not searched on: a repeat search
            -- here would otherwise dispatch instantly again and keep going until the try expires, after the run left
            shuttleRunDeparted = DTC.isSharedRouteTrip searchTry.tripCategory && now >= searchReq.startTime
        if shuttleRunDeparted
          then cancelUnassignedRun searchTry
          else -- a corporate-shuttle run looks for its driver as soon as it is made (NYOwned silent assign, then
          -- popups), not scheduleTryTimes before departure

            if not searchTry.isScheduled || (instantReallocation && isRepeatSearch) || DTC.isSharedRouteTrip searchTry.tripCategory
              then do
                -- Write this try's budget before the inline first batch: under CONTINUOUS batching that
                -- batch checks the budget, and the key is shared with any earlier try of this search.
                SharedRedisKeys.setBatchConfig searchReq.transactionId $
                  SharedRedisKeys.BatchConfig
                    { totalBatches = driverPoolConfig.maxNumberOfBatches,
                      batchTime = nominalDiffTimeToSeconds batchTime,
                      batchingStartedAt = now,
                      batchingExpireAt = totalBatchTime `addUTCTime` now
                    }
                dispatchStartTime <- getCurrentTime
                (res, _, mbNewScheduleTimeIn) <- sendSearchRequestToDrivers driverPoolConfig searchTry searchBatchInput goHomeCfg
                afterDispatchTime <- getCurrentTime
                let inTime = singleBatchProcessingTempDelay + maybe (fromIntegral (getNextBatchScheduleTime driverPoolConfig)) fromIntegral mbNewScheduleTimeIn
                    -- Anchor batch 2 on batch 1's START: the inline dispatch above (pool
                    -- computation + fan-out) can take seconds, and scheduling relative to
                    -- its end would push the whole batch chain back by that much.
                    inTime' = max 1 (inTime - diffUTCTime afterDispatchTime dispatchStartTime)
                case res of
                  (ReSchedule _) -> scheduleBatching searchTry inTime'
                  _ -> return ()
                logInfo $ "initiateDriverSearchBatch: " <> show (totalBatchTime `addUTCTime` now)
              else do
                mbScheduleTime <- getNextScheduleTime driverPoolConfig searchReq now
                case mbScheduleTime of
                  Just scheduleTime -> do
                    scheduleBatching searchTry scheduleTime
                    let batchingStartedAt = scheduleTime `addUTCTime` now
                    SharedRedisKeys.setBatchConfig searchReq.transactionId $
                      SharedRedisKeys.BatchConfig
                        { totalBatches = driverPoolConfig.maxNumberOfBatches,
                          batchTime = nominalDiffTimeToSeconds batchTime,
                          batchingStartedAt,
                          batchingExpireAt = totalBatchTime `addUTCTime` batchingStartedAt
                        }
                    logInfo $ "initiateDriverSearchBatch: " <> show (totalBatchTime `addUTCTime` batchingStartedAt)
                    scheduleTopDriversRound searchTry driverPoolConfig now
                  Nothing
                    -- a shuttle run nobody took by its last round is cancelled now and logged for ops (cancelUnassignedRun)
                    | DTC.isSharedRouteTrip searchTry.tripCategory -> cancelUnassignedRun searchTry
                    | otherwise -> do
                      booking <- QRB.findByQuoteId searchTry.estimateId >>= fromMaybeM (BookingDoesNotExist searchTry.estimateId)
                      QST.updateStatus DST.CANCELLED searchTry.id
                      mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
                      if (mbTransporterConfig >>= (.scheduledRideConfig.enableScheduledRideActivationChecks)) == Just False
                        then do
                          let cancelIn = max 2 (diffUTCTime (addUTCTime unassignedScheduledBookingCancelAfterPickup searchReq.startTime) now)
                          JC.createJobIn @_ @'CancelUnassignedScheduledBooking (Just merchant.id) (Just booking.merchantOperatingCityId) cancelIn $
                            CancelUnassignedScheduledBookingJobData {bookingId = booking.id}
                          logInfo $ "initiateDriverSearchBatch: dispatch ended unassigned for booking " <> booking.id.getId <> "; cancel job queued in " <> show cancelIn
                        else SBooking.cancelBooking booking Nothing merchant
    )
    >>= \case
      Left e -> do
        logError $ "Error in initiateDriverSearchBatch: " <> show e
        return searchTry
      Right _ -> return searchTry
  where
    -- the last search round ended with nobody (or a shuttle run reached its departure unassigned): cancel the booking
    cancelUnassignedRun searchTry = do
      booking <- QRB.findByQuoteId searchTry.estimateId >>= fromMaybeM (BookingDoesNotExist searchTry.estimateId)
      -- a shuttle run nobody took: no rider platform to tell (CallBAP.unlessSharedRun), so ops see it here
      when (DTC.isSharedRouteTrip searchTry.tripCategory) $
        logError $ "UNASSIGNED_SHUTTLE_RUN: shared run " <> booking.id.getId <> " (trip " <> fromMaybe "-" booking.tripId <> ", route " <> fromMaybe "-" booking.routeCode <> ", starts " <> show booking.startTime <> ") had no driver by its last search round or its departure; cancelling"
      QST.updateStatus DST.CANCELLED searchTry.id
      SBooking.cancelBooking booking Nothing merchant

    -- Run 1 at booking; run 2 at pickup - lead time when the pickup is more than an hour away (closer than
    -- that, run 1 alone is enough). Both end at the cutoff.
    scheduleTopDriversRound searchTry driverPoolConfig now =
      -- a corporate-shuttle run's rounds are its own (NYOwned silent assign, then popups): no top-drivers round
      unless (isAllocatorBatch || DTC.isSharedRouteTrip searchTry.tripCategory) $ do
        mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = searchReq.merchantOperatingCityId.getId}) Nothing
        whenJust mbTransporterConfig $ \transporterConfig ->
          whenJust (topDriversLeadTime transporterConfig driverPoolConfig.scheduleTryTimes) $ \leadTime -> do
            let firstRunIn = firstScheduledDispatchIn searchReq
                secondRunIn = diffUTCTime searchReq.startTime now - leadTime
                pickupFarEnoughForSecondRun = diffUTCTime searchReq.startTime now > 3600
                jobData =
                  SendSearchRequestToDriverJobData
                    { searchTryId = searchTry.id,
                      estimatedRideDistance = searchReq.estimatedDistance,
                      batchEpoch = Nothing,
                      topUpSize = Nothing
                    }
                createRound runIn = do
                  JC.createJobIn @_ @'SendScheduledSearchRequestToTopDrivers (Just searchReq.providerId) (Just searchReq.merchantOperatingCityId) runIn jobData
                  logInfo $ "initiateDriverSearchBatch: top drivers round for searchTry " <> searchTry.id.getId <> " queued in " <> show runIn
            createRound firstRunIn
            when pickupFarEnoughForSecondRun $ createRound secondRunIn

    scheduleBatching searchTry inTime = do
      let jobData =
            SendSearchRequestToDriverJobData
              { searchTryId = searchTry.id,
                estimatedRideDistance = searchReq.estimatedDistance,
                batchEpoch = Nothing, -- start of the chain; early advances bump it from here
                topUpSize = Nothing
              }
      if searchTry.isScheduled
        then JC.createJobIn @_ @'SendScheduledSearchRequestToDriver (Just searchReq.providerId) (Just searchReq.merchantOperatingCityId) inTime jobData
        else JC.createJobIn @_ @'SendSearchRequestToDriver (Just searchReq.providerId) (Just searchReq.merchantOperatingCityId) inTime jobData

    resolveBatchingMode serviceTier tripCategory searchRepeatType searchRepeatCounter = do
      driverPoolConfig <-
        getDriverPoolConfig
          searchReq.merchantOperatingCityId
          serviceTier
          tripCategory
          (fromMaybe SL.Default searchReq.area)
          searchReq.estimatedDistance
          searchRepeatType
          searchRepeatCounter
          searchReq
      pure $ Just (getBatchingMode driverPoolConfig)

    createNewSearchTry = do
      mbLastSearchTry <- QST.findLastByRequestId searchReq.id
      -- Unwrapped to plain Text here: SearchTry.standInForBookingId can't be a typed
      -- Id Booking (Domain.Types.Booking already imports Domain.Types.SearchTry via its
      -- own searchTryId field, so the reverse import would be a module cycle).
      let standInForBookingId = (.getId) <$> searchBatchInput.betterDriverSearchForBookingId
      case tripQuoteDetails of
        [] -> throwError $ InternalError "No trip quote details found"
        (firstQuoteDetail : _) -> do
          let estimatedFare = firstQuoteDetail.baseFare
          let tripCategory = firstQuoteDetail.tripCategory -- for fallback case
          let serviceTier = firstQuoteDetail.vehicleServiceTier -- for fallback case
          let estOrQuoteId = firstQuoteDetail.estimateOrQuoteId -- for fallback case
          let estimateOrQuoteIds = tripQuoteDetails <&> (.estimateOrQuoteId)
          let estimateOrQuoteServiceTierNames = tripQuoteDetails <&> (.vehicleServiceTierName)
          -- Read once here and thread it down: buildSearchTry needs it, and so does the
          -- search-try counter's distance bucket, and both run on every search try.
          transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = searchReq.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound searchReq.merchantOperatingCityId.getId)
          searchTry <- case mbLastSearchTry of
            Nothing -> do
              let searchRepeatType = if isJust standInForBookingId then DST.BETTER_DRIVER_SEARCH else DST.INITIAL
              mbBatchingMode <- resolveBatchingMode serviceTier tripCategory searchRepeatType 0
              searchTry <- buildSearchTry merchant.id searchReq estimateOrQuoteIds estOrQuoteId estimatedFare 0 searchRepeatType tripCategory billingCategory customerExtraFee negativeFareAdjustment firstQuoteDetail.petCharges messageId estimateOrQuoteServiceTierNames serviceTier emailDomain searchBatchInput.businessEmailDomain driverPreference ((.paymentInstrument) <$> paymentMethodInfo) transporterConfig mbBatchingMode searchBatchInput.addOnData searchBatchInput.paymentChargeDetails searchBatchInput.estimateOfferDiscounts standInForBookingId
              _ <- QST.create searchTry
              return searchTry
            Just oldSearchTry -> do
              let searchRepeatType
                    | isJust standInForBookingId = DST.BETTER_DRIVER_SEARCH
                    | isRepeatSearch = DST.REALLOCATION
                    | oldSearchTry.status == DST.ACTIVE = DST.CANCELLED_AND_RETRIED
                    | otherwise = DST.RETRIED
              -- TODO : Fix this
              -- unless (pureEstimatedFare == oldSearchTry.baseFare - fromMaybe 0 oldSearchTry.customerExtraFee) $
              --   throwError SearchTryEstimatedFareChanged
              mbBatchingMode <- resolveBatchingMode serviceTier tripCategory searchRepeatType (oldSearchTry.searchRepeatCounter + 1)
              searchTry <- buildSearchTry merchant.id searchReq estimateOrQuoteIds estOrQuoteId estimatedFare (oldSearchTry.searchRepeatCounter + 1) searchRepeatType tripCategory billingCategory customerExtraFee negativeFareAdjustment firstQuoteDetail.petCharges messageId estimateOrQuoteServiceTierNames serviceTier emailDomain searchBatchInput.businessEmailDomain driverPreference ((.paymentInstrument) <$> paymentMethodInfo) transporterConfig mbBatchingMode searchBatchInput.addOnData searchBatchInput.paymentChargeDetails searchBatchInput.estimateOfferDiscounts standInForBookingId
              -- A better-driver-search must never cancel the real, currently-assigned try -
              -- in practice this never fires for that case anyway, since the real try is
              -- already COMPLETED (not ACTIVE) by the time a rider can trigger one.
              when (oldSearchTry.status == DST.ACTIVE && Kernel.Prelude.isNothing standInForBookingId) $ do
                QST.updateStatus DST.CANCELLED oldSearchTry.id
                void $ QDQ.setInactiveBySTId oldSearchTry.id
              _ <- QST.create searchTry
              return searchTry

          logDebug $
            "search try id=" <> show searchTry.id
              <> "; estimated distance = "
              <> show searchReq.estimatedDistance
              <> "; estimated base fare:"
              <> show estimatedFare
          cityLabel <- SML.getCityLabel searchReq.merchantOperatingCityId
          let (pickupZone, dropZone) = SML.specialZoneLabels searchReq.area
          Metrics.incrementSearchTryCount merchant.shortId.getShortId cityLabel (show searchTry.vehicleServiceTier) (show searchTry.searchRepeatType) (SML.distanceBucketLabel (SML.distanceBucketEdges transporterConfig) searchReq.estimatedDistance) pickupZone dropZone
          return searchTry

buildSearchTry ::
  ( MonadFlow m,
    CacheFlow m r,
    Metrics.CoreMetrics m,
    EsqDBFlow m r
  ) =>
  Id DM.Merchant ->
  DSR.SearchRequest ->
  [Text] ->
  Text ->
  HighPrecMoney ->
  Int ->
  DST.SearchRepeatType ->
  DTC.TripCategory ->
  SLT.BillingCategory ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Text ->
  [Text] ->
  DVST.ServiceTierType ->
  Maybe Text ->
  Maybe Text ->
  Maybe [Text] ->
  Maybe DMPM.PaymentInstrument ->
  DTTC.TransporterConfig ->
  Maybe BatchingMode ->
  [DAddOnConfig.AddOnData] ->
  Maybe PaymentChargeDetails ->
  [EstimateOfferDiscount] ->
  -- | Set only when searchRepeatType = BETTER_DRIVER_SEARCH: the booking this
  -- stand-by search is trying to find a better driver for.
  Maybe Text ->
  m DST.SearchTry
buildSearchTry merchantId searchReq estimateOrQuoteIds estOrQuoteId baseFare searchRepeatCounter searchRepeatType tripCategory billingCategory customerExtraFee negativeFareAdjustment petCharges messageId estimateOrQuoteServTierNames serviceTier emailDomain businessEmailDomain driverPreference mbPaymentInstrument transporterConfig mbBatchingMode addOnData mbPaymentChargeDetails estimateOfferDiscounts standInForBookingId = do
  now <- getCurrentTime
  id_ <- Id <$> generateGUID
  vehicleServiceTierItem <- CQVST.findByServiceTierTypeAndCityIdInRideFlow serviceTier searchReq.merchantOperatingCityId (searchReq.area >>= SL.pickupSpecialZoneIdFromArea) >>= fromMaybeM (VehicleServiceTierNotFound (show serviceTier))
  dynamicPricingExcluded <- CQLF.isFeatureExcluded DYNAMIC_PRICING
  if tripCategory == DTC.OneWay DTC.OneWayOnDemandDynamicOffer && transporterConfig.isDynamicPricingQARCalEnabled == Just True && not dynamicPricingExcluded
    then
      fork "updateDynamicPricingDemandCounters" $
        geoAddDynamicPricingCounter mkDemandVehicleCategoryWithDistanceBin mkDemandVehicleCategory mkDemandVehicleCategoryCity now vehicleServiceTierItem.vehicleCategory searchReq.fromLocation.lat searchReq.fromLocation.lon id_.getId ((.getMeters) <$> searchReq.estimatedDistance) searchReq.merchantOperatingCityId.getId
    else pure ()
  pure $
    DST.SearchTry
      { id = id_,
        batchingMode = mbBatchingMode,
        vehicleServiceTier = serviceTier,
        vehicleServiceTierName = vehicleServiceTierItem.name,
        requestId = searchReq.id,
        vehicleCategory = vehicleServiceTierItem.vehicleCategory,
        estimateIds = estimateOrQuoteIds,
        estimateId = estOrQuoteId,
        merchantId = Just merchantId,
        merchantOperatingCityId = searchReq.merchantOperatingCityId,
        messageId = messageId,
        startTime = searchReq.startTime,
        isScheduled = searchReq.isScheduled,
        validTill = searchReq.validTill,
        status = DST.ACTIVE,
        createdAt = now,
        updatedAt = now,
        currency = searchReq.currency,
        isAdvancedBookingEnabled = searchReq.isAdvanceBookingEnabled,
        serviceTierArray = estimateOrQuoteServTierNames,
        preferSafetyPlus = searchReq.preferSafetyPlus,
        addOnData = addOnData,
        driverPreference = driverPreference,
        businessEmailDomain = businessEmailDomain,
        paymentInstrument = mbPaymentInstrument,
        paymentChargeDetails = mbPaymentChargeDetails,
        estimateOfferDiscounts = estimateOfferDiscounts,
        -- Cohort marker for the silent reallocation A/B: only a REALLOCATION try can sit inside the
        -- rider-side window, so every other repeat type stays Nothing rather than a misleading False.
        isSilentReallocation = if searchRepeatType == DST.REALLOCATION then Just (searchReq.isSilentReallocationEnabled == Just True) else Nothing,
        -- The rider app hides this reallocation until this instant; a driver assigned before it is a
        -- silent-window hit, one assigned after it is an ordinary reallocation the rider saw on screen.
        silentReallocationWindowEndsAt =
          if searchRepeatType == DST.REALLOCATION && searchReq.isSilentReallocationEnabled == Just True
            then (\secs -> fromIntegral secs.getSeconds `addUTCTime` now) <$> searchReq.silentReallocationWindowSeconds
            else Nothing,
        reallocationOutcome = Nothing,
        ..
      }

buildTripQuoteDetail ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    CHV2.HasClickhouseEnv CHV2.APP_SERVICE_CLICKHOUSE m,
    ClickhouseFlow m r
  ) =>
  DSR.SearchRequest ->
  DTC.TripCategory ->
  DVST.ServiceTierType ->
  Maybe Text ->
  HighPrecMoney ->
  Maybe Bool ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Text ->
  [DAC.ConditionalCharges] ->
  Bool ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Maybe Bool ->
  Maybe HighPrecMoney -> -- bufferedFare, from this estimate/quote's FareParameters
  Maybe DFP.FarePolicy -> -- the estimate's fare policy, for the luggage rate
  Maybe DFParams.FareParameters -> -- the estimate's fare parameters, for the luggage charge it already holds
  m TripQuoteDetail
buildTripQuoteDetail searchReq tripCategory vehicleServiceTier mbVehicleServiceTierName baseFare isDashboardRequest mbDriverMinFee mbDriverMaxFee mbStepFee mbDefaultStepFee mDriverPickUpCharge mbDriverParkingCharge estimateOrQuoteId conditionalCharges eligibleForUpgrade congestionCharges petCharges priorityCharges commissionCharges mbTollCharges govtCharges mbDriverCancellationNotAllowed bufferedFare mbEstimateFarePolicy mbEstimateFareParams = do
  mbVehicleServiceTierItem <- CQDVST.findByServiceTierTypeAndCityIdInRideFlow vehicleServiceTier searchReq.merchantOperatingCityId (searchReq.area >>= SL.pickupSpecialZoneIdFromArea)
  let vehicleCategory = mbVehicleServiceTierItem >>= (.vehicleCategory)
  vehicleServiceTierName <-
    case mbVehicleServiceTierName of
      Just name -> return name
      _ -> do
        item <- mbVehicleServiceTierItem & fromMaybeM (VehicleServiceTierNotFound $ show vehicleServiceTier)
        return item.name
  (driverParkingCharge, tollCharges, driverPickUpCharge, driverMinFee, driverMaxFee, driverStepFee, driverDefaultStepFee, driverCancellationNotAllowed) <-
    case (mbDriverParkingCharge, mbTollCharges, mDriverPickUpCharge, mbDriverMinFee, mbDriverMaxFee, mbStepFee, mbDefaultStepFee) of
      (Just parkingCharge, Just tollCharges', Just charge, Just minFee, Just maxFee, Just stepFee, Just defaultStepFee) ->
        return (Just parkingCharge, Just tollCharges', Just charge, Just minFee, Just maxFee, Just stepFee, Just defaultStepFee, mbDriverCancellationNotAllowed)
      _ -> do
        farePolicy <- getFarePolicyByEstOrQuoteId Nothing (Just $ getCoordinates searchReq.fromLocation) (Just . getCoordinates =<< searchReq.toLocation) searchReq.fromLocGeohash searchReq.toLocGeohash searchReq.estimatedDistance searchReq.estimatedDuration searchReq.merchantOperatingCityId tripCategory vehicleServiceTier searchReq.area estimateOrQuoteId Nothing isDashboardRequest searchReq.dynamicPricingLogicVersion (Just searchReq.transactionId) searchReq.configInExperimentVersions searchReq.specialLocationName
        let mbDriverExtraFeeBounds = DFP.findDriverExtraFeeBoundsByDistance (fromMaybe 0 searchReq.estimatedDistance) <$> farePolicy.driverExtraFeeBounds
            -- Parking already EDC-collected at the booth for these settlement types isn't the
            -- driver's cash to hold - don't factor it into the driver's cash-wallet eligibility check.
            edcCollectsParking = SL.edcCollectsParking farePolicy.fareSettlementType
            driverFacingParkingCharge = if edcCollectsParking then Nothing else farePolicy.parkingCharge
        return $
          ( driverFacingParkingCharge,
            farePolicy.tollCharges,
            USRD.extractDriverPickupCharges farePolicy.farePolicyDetails,
            mbDriverExtraFeeBounds <&> (.minFee),
            mbDriverExtraFeeBounds <&> (.maxFee),
            mbDriverExtraFeeBounds <&> (.stepFee),
            mbDriverExtraFeeBounds <&> (.defaultStepFee),
            mbDriverCancellationNotAllowed <|> farePolicy.driverCancellationNotAllowed
          )
  (luggageFareAdjustment, luggageCharges) <-
    luggageQuoteCharges searchReq mbVehicleServiceTierItem mbEstimateFarePolicy mbEstimateFareParams $
      getFarePolicyByEstOrQuoteId Nothing (Just $ getCoordinates searchReq.fromLocation) (Just . getCoordinates =<< searchReq.toLocation) searchReq.fromLocGeohash searchReq.toLocGeohash searchReq.estimatedDistance searchReq.estimatedDuration searchReq.merchantOperatingCityId tripCategory vehicleServiceTier searchReq.area estimateOrQuoteId Nothing isDashboardRequest searchReq.dynamicPricingLogicVersion (Just searchReq.transactionId) searchReq.configInExperimentVersions searchReq.specialLocationName
  return $ TripQuoteDetail {baseFare = baseFare + luggageFareAdjustment, ..}

-- The stored bags price the booking: the excess charge replaces the estimate's plain luggage charge.
-- Returns the fare change and the luggage charge shown to the driver, present only when counts are stored.
-- The fare policy is fetched only when there is an excess.
luggageQuoteCharges ::
  Monad m =>
  DSR.SearchRequest ->
  Maybe DVSTI.VehicleServiceTier ->
  Maybe DFP.FarePolicy ->
  Maybe DFParams.FareParameters ->
  m DFP.FullFarePolicy ->
  m (HighPrecMoney, Maybe HighPrecMoney)
luggageQuoteCharges searchReq mbVehicleServiceTierItem mbEstimateFarePolicy mbEstimateFareParams fetchFarePolicy = do
  let mbExcessHalfUnits = do
        passengerLuggage <- SPL.storedPassengerLuggage searchReq.numberOfPassengers searchReq.numberOfCheckInBags searchReq.numberOfCabinBags
        tier <- mbVehicleServiceTierItem
        SPL.excessLuggageHalfUnits tier (Just passengerLuggage.checkInBags) (Just passengerLuggage.cabinBags)
      luggageFareAdjustment = SPL.luggageFareAdjustment mbExcessHalfUnits (DFP.perUnitLuggageCharge ((.luggageFitEnabled) =<< mbEstimateFarePolicy) ((.perLuggageCharge) =<< mbEstimateFarePolicy)) (mbEstimateFareParams >>= (.luggageCharge))
  luggageCharges <- case mbExcessHalfUnits of
    Just excessHalfUnits | excessHalfUnits > 0 -> do
      farePolicy <- fetchFarePolicy
      let charge = SPL.excessLuggageCharge (DFP.perUnitLuggageCharge farePolicy.luggageFitEnabled farePolicy.perLuggageCharge) mbExcessHalfUnits
      pure $ if charge > 0 then Just charge else Nothing
    _ -> pure Nothing
  pure (luggageFareAdjustment, luggageCharges)
