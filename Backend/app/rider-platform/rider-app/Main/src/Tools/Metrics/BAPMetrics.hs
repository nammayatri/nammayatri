{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Tools.Metrics.BAPMetrics
  ( module Tools.Metrics.BAPMetrics,
    module Reexport,
  )
where

import Data.Time (diffUTCTime)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Tools.Metrics.AppMetrics (shouldPushLatencyMetrics)
import Kernel.Tools.Metrics.CoreMetrics (DeploymentVersion (..))
import Kernel.Types.Common
import Prometheus as P hiding (counter)
import Tools.Metrics.BAPMetrics.Types as Reexport

data MetricsAction = INIT | CONFIRM | SEARCH_FRFS | SELECT_FRFS | INIT_FRFS | CONFIRM_FRFS | CANCEL_FRFS | CREATE_ORDER_FRFS

deriving instance Show MetricsAction

startSearchMetrics :: (Redis.HedisFlow m r, HasBAPMetrics m r) => Text -> Text -> m ()
startSearchMetrics merchantName txnId = do
  bmContainer <- asks (.bapMetrics)
  version <- asks (.version)
  startSearchMetrics' bmContainer merchantName version txnId

finishSearchMetrics :: (Redis.HedisFlow m r, HasBAPMetrics m r) => Text -> Text -> m ()
finishSearchMetrics merchantName txnId = do
  bmContainer <- asks (.bapMetrics)
  version <- asks (.version)
  finishSearchMetrics' bmContainer merchantName version txnId

startMetrics :: (Redis.HedisFlow m r, HasBAPMetrics m r) => MetricsAction -> Text -> Text -> Text -> m ()
startMetrics action merchantName txnId merchantOperatingCityId = do
  bmContainer <- asks (.bapMetrics)
  version <- asks (.version)
  startMetrics' bmContainer action merchantName version txnId merchantOperatingCityId

startMetricsBap :: (Redis.HedisFlow m r, HasBAPMetrics m r) => MetricsAction -> Text -> Text -> Text -> m ()
startMetricsBap action merchantName txnId merchantOperatingCityId = do
  shouldPush <- liftIO shouldPushLatencyMetrics
  when shouldPush $ startMetrics action merchantName txnId merchantOperatingCityId

finishMetricsBap :: (Redis.HedisFlow m r, HasBAPMetrics m r) => MetricsAction -> Text -> Text -> Text -> m ()
finishMetricsBap action merchantName txnId merchantOperatingCityId = do
  shouldPush <- liftIO shouldPushLatencyMetrics
  when shouldPush $ finishMetrics action merchantName txnId merchantOperatingCityId

finishMetrics :: (Redis.HedisFlow m r, HasBAPMetrics m r) => MetricsAction -> Text -> Text -> Text -> m ()
finishMetrics action merchantName txnId merchantOperatingCityId = do
  bmContainer <- asks (.bapMetrics)
  version <- asks (.version)
  finishMetrics' bmContainer action merchantName version txnId merchantOperatingCityId

withTimeFRFSMerchant :: (MonadIO m, MonadTime m, HasBAPMetrics m r) => Text -> Text -> Text -> m a -> m a
withTimeFRFSMerchant storeType operationName merchantId action = do
  startTime <- getCurrentTime
  result <- action
  endTime <- getCurrentTime
  bmContainer <- asks (.bapMetrics)
  liftIO $ P.withLabel bmContainer.frfsOperationDurationByMerchant (storeType, operationName, merchantId) (`P.observe` realToFrac (diffUTCTime endTime startTime))
  pure result

incrementRideCreatedRequestCount :: HasBAPMetrics m r => Text -> Text -> Text -> m ()
incrementRideCreatedRequestCount merchantId merchantOperatingCityId category = do
  bmContainer <- asks (.bapMetrics)
  version <- asks (.version)
  incrementRideCreatedRequestCount' bmContainer merchantId merchantOperatingCityId version category

incrementRideCreatedRequestCount' :: MonadIO m => BAPMetricsContainer -> Text -> Text -> DeploymentVersion -> Text -> m ()
incrementRideCreatedRequestCount' bmContainer merchantId merchantOperatingCityId version category = do
  let rideCreatedCounter = bmContainer.rideCreatedCounter
  liftIO $ P.withLabel rideCreatedCounter (merchantId, version.getDeploymentVersion, category, merchantOperatingCityId) P.incCounter

incrementSearchRequestCount :: HasBAPMetrics m r => Text -> Text -> m ()
incrementSearchRequestCount merchantName merchantOperatingCityId = do
  bmContainer <- asks (.bapMetrics)
  version <- asks (.version)
  incrementSearchRequestCount' bmContainer merchantName merchantOperatingCityId version

incrementSearchRequestCount' :: MonadIO m => BAPMetricsContainer -> Text -> Text -> DeploymentVersion -> m ()
incrementSearchRequestCount' bmContainer merchantName merchantOperatingCityId version = do
  let searchRequestCounter = bmContainer.searchRequestCounter
  liftIO $ P.withLabel searchRequestCounter (merchantName, version.getDeploymentVersion, merchantOperatingCityId) P.incCounter

incrementBusScanSearchRequestCount :: HasBAPMetrics m r => Text -> Text -> m ()
incrementBusScanSearchRequestCount merchantName merchantOperatingCityId = do
  bmContainer <- asks (.bapMetrics)
  version <- asks (.version)
  let busScanSearchRequestCounter = bmContainer.busScanSearchRequestCounter
  liftIO $ P.withLabel busScanSearchRequestCounter (merchantName, version.getDeploymentVersion, merchantOperatingCityId) P.incCounter

incrementBusScannetCounterMetric :: HasBAPMetrics m r => Text -> Text -> Text -> m ()
incrementBusScannetCounterMetric merchantName merchantOperatingCityId vehicleNumber = do
  bmContainer <- asks (.bapMetrics)
  version <- asks (.version)
  let busScannerCounter = bmContainer.busScannerCounter
  liftIO $ P.withLabel busScannerCounter (merchantName, version.getDeploymentVersion, merchantOperatingCityId, vehicleNumber) P.incCounter

incrementFleetRouteMapMissingCounter :: HasBAPMetrics m r => Text -> Text -> Text -> m ()
incrementFleetRouteMapMissingCounter merchantName merchantOperatingCityId vehicleNumber = do
  bmContainer <- asks (.bapMetrics)
  version <- asks (.version)
  let fleetRouteMapMissingCounter = bmContainer.fleetRouteMapMissingCounter
  liftIO $ P.withLabel fleetRouteMapMissingCounter (merchantName, version.getDeploymentVersion, merchantOperatingCityId, vehicleNumber) P.incCounter

incrementVehicleNoEtaCounter :: HasBAPMetrics m r => Text -> Text -> Text -> m ()
incrementVehicleNoEtaCounter merchantName merchantOperatingCityId source = do
  bmContainer <- asks (.bapMetrics)
  version <- asks (.version)
  let vehicleNoEtaCounter = bmContainer.vehicleNoEtaCounter
  liftIO $ P.withLabel vehicleNoEtaCounter (merchantName, version.getDeploymentVersion, merchantOperatingCityId, source) P.incCounter

incrementFavBusPushSentCounter :: HasBAPMetrics m r => Text -> Text -> Text -> m ()
incrementFavBusPushSentCounter merchantOperatingCityId platform kind = do
  bmContainer <- asks (.bapMetrics)
  version <- asks (.version)
  liftIO $ P.withLabel bmContainer.favBusPushSentCounter (version.getDeploymentVersion, merchantOperatingCityId, platform, kind) P.incCounter

incrementFavBusRouteTickCounter :: HasBAPMetrics m r => Text -> Text -> Text -> Text -> m ()
incrementFavBusRouteTickCounter merchantOperatingCityId route shard outcome = do
  bmContainer <- asks (.bapMetrics)
  version <- asks (.version)
  liftIO $ P.withLabel bmContainer.favBusRouteTickCounter (version.getDeploymentVersion, merchantOperatingCityId, route, shard, outcome) P.incCounter

addFavBusRouteTickSeconds :: HasBAPMetrics m r => Text -> Text -> Text -> Double -> m ()
addFavBusRouteTickSeconds merchantOperatingCityId route shard secs = do
  bmContainer <- asks (.bapMetrics)
  version <- asks (.version)
  liftIO $ P.withLabel bmContainer.favBusRouteTickSecondsCounter (version.getDeploymentVersion, merchantOperatingCityId, route, shard) (void . (`P.addCounter` secs))

incrementEmptyVehiclesCounter :: HasBAPMetrics m r => Text -> Text -> Text -> m ()
incrementEmptyVehiclesCounter merchantName merchantOperatingCityId serviceTier = do
  bmContainer <- asks (.bapMetrics)
  version <- asks (.version)
  let emptyVehiclesCounter = bmContainer.emptyVehiclesCounter
  liftIO $ P.withLabel emptyVehiclesCounter (merchantName, version.getDeploymentVersion, merchantOperatingCityId, serviceTier) P.incCounter

incrementVehicleHistoricCounter :: HasBAPMetrics m r => Text -> Text -> m ()
incrementVehicleHistoricCounter merchantName merchantOperatingCityId = do
  bmContainer <- asks (.bapMetrics)
  version <- asks (.version)
  let vehicleHistoricCounter = bmContainer.vehicleHistoricCounter
  liftIO $ P.withLabel vehicleHistoricCounter (merchantName, version.getDeploymentVersion, merchantOperatingCityId) P.incCounter

incrementVehicleScheduleBasedActiveTripCounter :: HasBAPMetrics m r => Text -> Text -> m ()
incrementVehicleScheduleBasedActiveTripCounter merchantName merchantOperatingCityId = do
  bmContainer <- asks (.bapMetrics)
  version <- asks (.version)
  let vehicleScheduleBasedActiveTripCounter = bmContainer.vehicleScheduleBasedActiveTripCounter
  liftIO $ P.withLabel vehicleScheduleBasedActiveTripCounter (merchantName, version.getDeploymentVersion, merchantOperatingCityId) P.incCounter

incrementVehicleWaybillStatusCounter :: HasBAPMetrics m r => Text -> Text -> Text -> m ()
incrementVehicleWaybillStatusCounter merchantName merchantOperatingCityId waybillStatus = do
  bmContainer <- asks (.bapMetrics)
  version <- asks (.version)
  let vehicleWaybillStatusCounter = bmContainer.vehicleWaybillStatusCounter
  liftIO $ P.withLabel vehicleWaybillStatusCounter (merchantName, version.getDeploymentVersion, merchantOperatingCityId, waybillStatus) P.incCounter

putSearchDuration :: MonadIO m => P.Vector P.Label2 P.Histogram -> Text -> DeploymentVersion -> Double -> m ()
putSearchDuration searchDurationHistogram merchantName version duration = liftIO $ P.withLabel searchDurationHistogram (merchantName, version.getDeploymentVersion) (`P.observe` duration)

searchDurationKey :: Text -> Text
searchDurationKey txnId = "beckn:" <> txnId <> ":on_search:received"

searchDurationLockKey :: Text -> Text
searchDurationLockKey txnId = txnId <> ":on_search"

putDuration :: MonadIO m => P.Vector P.Label3 P.Histogram -> Text -> DeploymentVersion -> Text -> Double -> m ()
putDuration durationHistogram merchantName version merchantOperatingCityId duration = liftIO $ P.withLabel durationHistogram (merchantName, version.getDeploymentVersion, merchantOperatingCityId) (`P.observe` duration)

durationKey :: Text -> MetricsAction -> Text
durationKey txnId action = "beckn:" <> txnId <> ":on_" <> show action <> ":received"

durationLockKey :: Text -> MetricsAction -> Text
durationLockKey txnId action = txnId <> ":on_" <> show action

startSearchMetrics' :: (Redis.HedisFlow m r, MonadFlow m, MonadMask m) => BAPMetricsContainer -> Text -> DeploymentVersion -> Text -> m ()
startSearchMetrics' bmContainer merchantName version txnId = do
  let (_, failureCounter) = bmContainer.searchDuration
      searchRedisExTime = getSeconds bmContainer.searchDurationTimeout
  startTime <- getCurrentTime
  Redis.setExp (searchDurationKey txnId) startTime (searchRedisExTime + 1) -- a bit more time to
  -- allow forked thread to handle failure
  fork "Gateway Search Metrics" $ do
    liftIO $ threadDelay $ searchRedisExTime * 1000000
    Redis.whenWithLockRedis (searchDurationLockKey txnId) searchRedisExTime $ do
      Redis.get (searchDurationKey txnId) >>= \case
        Just (_ :: UTCTime) -> do
          void $ Redis.del (searchDurationKey txnId)
          liftIO $ P.withLabel failureCounter (merchantName, version.getDeploymentVersion) P.incCounter
        Nothing -> return ()

finishSearchMetrics' :: (Redis.HedisFlow m r, MonadTime m, MonadMask m) => BAPMetricsContainer -> Text -> DeploymentVersion -> Text -> m ()
finishSearchMetrics' bmContainer merchantName version txnId = do
  let (searchDurationHistogram, _) = bmContainer.searchDuration
      searchRedisExTime = getSeconds bmContainer.searchDurationTimeout
  endTime <- getCurrentTime
  Redis.whenWithLockRedis (searchDurationLockKey txnId) searchRedisExTime $ do
    Redis.get (searchDurationKey txnId) >>= \case
      Just startTime -> do
        void $ Redis.del (searchDurationKey txnId)
        putSearchDuration searchDurationHistogram merchantName version . realToFrac . diffUTCTime endTime $ startTime
      Nothing -> return ()

startMetrics' :: (Redis.HedisFlow m r, MonadFlow m, MonadMask m) => BAPMetricsContainer -> MetricsAction -> Text -> DeploymentVersion -> Text -> Text -> m ()
startMetrics' bmContainer action merchantName version txnId merchantOperatingCityId = do
  let (_, failureCounter) = case action of
        INIT -> bmContainer.initDuration
        CONFIRM -> bmContainer.confirmDuration
        SEARCH_FRFS -> bmContainer.searchDurationFRFS
        SELECT_FRFS -> bmContainer.selectDurationFRFS
        INIT_FRFS -> bmContainer.initDurationFRFS
        CONFIRM_FRFS -> bmContainer.confirmDurationFRFS
        CANCEL_FRFS -> bmContainer.cancelDurationFRFS
        CREATE_ORDER_FRFS -> bmContainer.createOrderDurationFRFS
      redisExTime = getSeconds bmContainer.searchDurationTimeout
  startTime <- getCurrentTime
  Redis.setExp (durationKey txnId action) startTime (redisExTime + 1) -- a bit more time to
  -- allow forked thread to handle failure
  fork "Gateway Search Metrics" $ do
    liftIO $ threadDelay $ redisExTime * 1000000
    Redis.whenWithLockRedis (durationLockKey txnId action) redisExTime $ do
      Redis.get (durationKey txnId action) >>= \case
        Just (_ :: UTCTime) -> do
          void $ Redis.del (durationKey txnId action)
          liftIO $ P.withLabel failureCounter (merchantName, version.getDeploymentVersion, merchantOperatingCityId) P.incCounter
        Nothing -> return ()

finishMetrics' :: (Redis.HedisFlow m r, MonadTime m, MonadMask m) => BAPMetricsContainer -> MetricsAction -> Text -> DeploymentVersion -> Text -> Text -> m ()
finishMetrics' bmContainer action merchantName version txnId merchantOperatingCityId = do
  let (durationHistogram, _) = case action of
        INIT -> bmContainer.initDuration
        CONFIRM -> bmContainer.confirmDuration
        SEARCH_FRFS -> bmContainer.searchDurationFRFS
        SELECT_FRFS -> bmContainer.selectDurationFRFS
        INIT_FRFS -> bmContainer.initDurationFRFS
        CONFIRM_FRFS -> bmContainer.confirmDurationFRFS
        CANCEL_FRFS -> bmContainer.cancelDurationFRFS
        CREATE_ORDER_FRFS -> bmContainer.createOrderDurationFRFS
      redisExTime = getSeconds bmContainer.searchDurationTimeout
  endTime <- getCurrentTime
  Redis.whenWithLockRedis (durationLockKey txnId action) redisExTime $ do
    Redis.get (durationKey txnId action) >>= \case
      Just startTime -> do
        void $ Redis.del (durationKey txnId action)
        putDuration durationHistogram merchantName version merchantOperatingCityId . realToFrac . diffUTCTime endTime $ startTime
      Nothing -> return ()

incrementFRFSSearchCount :: HasBAPMetrics m r => Text -> Text -> Text -> m ()
incrementFRFSSearchCount merchantId merchantOperatingCityId vehicleCategory = do
  bmContainer <- asks (.bapMetrics)
  version <- asks (.version)
  liftIO $ P.withLabel bmContainer.frfsSearchCounter (merchantId, version.getDeploymentVersion, merchantOperatingCityId, vehicleCategory) P.incCounter

incrementFRFSBookingCount :: HasBAPMetrics m r => Text -> Text -> Text -> Text -> Text -> m ()
incrementFRFSBookingCount merchantId merchantOperatingCityId vehicleCategory status reason = do
  bmContainer <- asks (.bapMetrics)
  version <- asks (.version)
  liftIO $ P.withLabel bmContainer.frfsBookingCounter (merchantId, version.getDeploymentVersion, merchantOperatingCityId, vehicleCategory, status, reason) P.incCounter

incrementFRFSPassPaymentCount :: HasBAPMetrics m r => Text -> Text -> Text -> Text -> m ()
incrementFRFSPassPaymentCount merchantId merchantOperatingCityId passType status = do
  bmContainer <- asks (.bapMetrics)
  version <- asks (.version)
  liftIO $ P.withLabel bmContainer.frfsPassPaymentCounter (merchantId, version.getDeploymentVersion, merchantOperatingCityId, passType, status) P.incCounter

data FRFSExternalBppOutcome = FRFSBppSucceeded | FRFSBppEmpty | FRFSBppFailed

frfsExternalBppOutcomeLabel :: FRFSExternalBppOutcome -> Text
frfsExternalBppOutcomeLabel = \case
  FRFSBppSucceeded -> "SUCCESS"
  FRFSBppEmpty -> "EMPTY"
  FRFSBppFailed -> "FAILED"

incrementExternalBppApiCallCount :: HasBAPMetrics m r => Text -> Text -> Text -> m ()
incrementExternalBppApiCallCount provider api outcome = do
  bmContainer <- asks (.bapMetrics)
  version <- asks (.version)
  liftIO $ P.withLabel bmContainer.externalBppApiCallCounter (version.getDeploymentVersion, provider, api, outcome) P.incCounter

-- | Which provider call this is. A label rather than a metric per operation, so adding STATUS or
-- VERIFY later costs one constructor instead of a new metric, container field and helper.
data FRFSExternalBppApi = FRFSBppSearch | FRFSBppOrder

frfsExternalBppApiLabel :: FRFSExternalBppApi -> Text
frfsExternalBppApiLabel = \case
  FRFSBppSearch -> "SEARCH"
  FRFSBppOrder -> "ORDER"

incrementFRFSExternalBppCount :: HasBAPMetrics m r => Text -> Text -> Text -> Text -> FRFSExternalBppApi -> FRFSExternalBppOutcome -> m ()
incrementFRFSExternalBppCount merchantId merchantOperatingCityId vehicleCategory provider api outcome = do
  bmContainer <- asks (.bapMetrics)
  version <- asks (.version)
  liftIO $ P.withLabel bmContainer.frfsExternalBppCounter (merchantId, version.getDeploymentVersion, merchantOperatingCityId, vehicleCategory, provider, frfsExternalBppApiLabel api, frfsExternalBppOutcomeLabel outcome) P.incCounter

incrementFRFSBookingPaymentCount :: HasBAPMetrics m r => Text -> Text -> Text -> Text -> Text -> m ()
incrementFRFSBookingPaymentCount merchantId merchantOperatingCityId vehicleCategory status reason = do
  bmContainer <- asks (.bapMetrics)
  version <- asks (.version)
  liftIO $ P.withLabel bmContainer.frfsBookingPaymentCounter (merchantId, version.getDeploymentVersion, merchantOperatingCityId, vehicleCategory, status, reason) P.incCounter

incrementExternalProviderFailure ::
  (Redis.HedisFlow m r, HasBAPMetrics m r) =>
  Text ->
  Text ->
  Text ->
  m ()
incrementExternalProviderFailure provider operation failureKind = do
  bmContainer <- asks (.bapMetrics)
  liftIO $ P.withLabel bmContainer.externalProviderFailureCounter (provider, operation, failureKind) P.incCounter
