module SharedLogic.FavouriteBusLive.Watcher
  ( reviveStalledRoutes,
    resetStalledGauge,
  )
where

import Data.List (nub)
import qualified Data.Map.Strict as Map
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.RiderConfig (RiderConfig (..))
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Prometheus as P
import SharedLogic.FavouriteBusLive.Store (bucketSize, dropLiveRoute, liveRoutesDueBy, markRouteLive, takeTicker)
import SharedLogic.FavouriteBusLive.Types
import qualified Storage.ConfigPilot.Config.RiderConfig as SCRC

{-# NOINLINE stalledRouteShardsGauge #-}
stalledRouteShardsGauge :: P.Gauge
stalledRouteShardsGauge = P.unsafeRegister . P.gauge $ P.Info "fav_bus_stalled_route_shards" ""

{-# NOINLINE routeRevivedCounter #-}
routeRevivedCounter :: P.Vector P.Label3 P.Counter
routeRevivedCounter = P.unsafeRegister . P.vector ("merchantOperatingCityId", "route", "shard") . P.counter $ P.Info "fav_bus_route_revived_total" ""

{-# NOINLINE routeReviveFailedCounter #-}
routeReviveFailedCounter :: P.Vector P.Label3 P.Counter
routeReviveFailedCounter = P.unsafeRegister . P.vector ("merchantOperatingCityId", "route", "shard") . P.counter $ P.Info "fav_bus_route_revive_failed_total" ""

reviveStalledRoutes :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Integer -> (LiveRoute -> Text -> m ()) -> m ()
reviveStalledRoutes batch revive = do
  now <- getCurrentTime
  candidates <- liveRoutesDueBy now batch
  settingsByCity <- Map.fromList <$> forM (nub (map ((.cityId) . fst) candidates)) (\cityId -> (cityId,) <$> citySettings cityId)
  stalled <- fmap (length . filter identity) . forM candidates $ \(route, dueAt) -> do
    let settings = Map.findWithDefault defaultLiveSettings route.cityId settingsByCity
    withTryCatch "FavouriteBusWatcher:route" (reviveRoute settings route dueAt)
      >>= either (\err -> liftIO (P.withLabel routeReviveFailedCounter (route.cityId.getId, route.routeCode, show route.shard) P.incCounter) >> logError ("FAV_BUS_ROUTE_REVIVE_FAILED route=" <> route.routeCode <> " shard=" <> show route.shard <> " err=" <> show err) >> pure True) pure
  liftIO $ P.setGauge stalledRouteShardsGauge (fromIntegral stalled)
  where
    reviveRoute settings route dueAt = do
      remaining <- bucketSize route.integratedBppConfigId route.routeCode route.shard
      if remaining == 0
        then do
          dropLiveRoute route
          rejoined <- bucketSize route.integratedBppConfigId route.routeCode route.shard
          when (rejoined > 0) $ markRouteLive settings.stallAlertSecs route
          pure False
        else do
          chainId <- generateGUID
          won <- takeTicker settings.tickerLockSecs route.integratedBppConfigId route.routeCode route.shard chainId
          when won $ do
            revive route chainId
            markRouteLive settings.stallAlertSecs route
            liftIO $ P.withLabel routeRevivedCounter (route.cityId.getId, route.routeCode, show route.shard) P.incCounter
            logError $ "FAV_BUS_ROUTE_STALLED route=" <> route.routeCode <> " shard=" <> show route.shard <> " city=" <> route.cityId.getId <> " dueAt=" <> show dueAt <> " chain=" <> chainId
          unless won $ markRouteLive settings.tickerLockSecs route
          pure True

resetStalledGauge :: MonadIO m => m ()
resetStalledGauge = liftIO $ P.setGauge stalledRouteShardsGauge 0

citySettings :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> m LiveSettings
citySettings cityId =
  either (const defaultLiveSettings) (\mbConfig -> liveSettings (mbConfig >>= (.favouriteBusConfig)))
    <$> withTryCatch "FavouriteBusWatcher:riderConfig" (getConfig (SCRC.RiderConfigDimensions {merchantOperatingCityId = cityId.getId}) Nothing)
