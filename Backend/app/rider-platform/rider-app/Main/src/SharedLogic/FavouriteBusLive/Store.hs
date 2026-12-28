module SharedLogic.FavouriteBusLive.Store
  ( claimShard,
    addLiveRider,
    modifyLiveRider,
    removeLiveRider,
    readRoute,
    writeRouteResults,
    stillEndingRiders,
    currentRunRiders,
    takeTicker,
    renewTicker,
    releaseTicker,
    releaseRouteLock,
    bucketSize,
    markRouteLive,
    dropLiveRoute,
    liveRoutesDueBy,
    syncShardCount,
    withLock,
  )
where

import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as BSL
import qualified Data.Map.Strict as Map
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.SavedReqLocation as DSRL
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Error (GenericError (InternalError))
import Kernel.Types.Id
import Kernel.Utils.Common (MonadFlow, addUTCTime, getCurrentTime, logError, throwError, withTryCatch)
import SharedLogic.FavouriteBusLive.Plan (openShards, sameRun, stillEnding)
import SharedLogic.FavouriteBusLive.Types

claimShard :: (MonadFlow m, Redis.HedisFlow m r) => Id DIBC.IntegratedBPPConfig -> Text -> Maybe Int -> Maybe Int -> Int -> m Int
claimShard integratedBppConfigId routeCode mbBatchSize mbMaxShards maxWindowSecs = do
  let shards = [0 .. shardLimit - 1]
  (found :: [(Text, Int)]) <- Redis.mGetClusterWithKeys (map countKey shards)
  let counts = Map.fromList [(shard, count) | shard <- shards, Just count <- [lookup (countKey shard) found]]
  claimFirst (openShards batchSize shards counts)
  where
    batchSize = fromMaybe defaultRouteBatchSize mbBatchSize
    shardLimit = fromMaybe maxShards (find (> 0) mbMaxShards)
    ttl = maxWindowSecs + bucketGraceSecs
    countKey = shardCountKey integratedBppConfigId routeCode
    claimFirst [] = do
      let shard = shardLimit - 1
      logError $ "FAV_BUS_ROUTE_SHARDS_FULL route=" <> routeCode <> " shard=" <> show shard
      void $ Redis.incrby Redis.StrictCounter (countKey shard) 1
      Redis.expire (countKey shard) ttl
      pure shard
    claimFirst (shard : rest) = do
      taken <- Redis.incrby Redis.StrictCounter (countKey shard) 1
      if taken <= toInteger batchSize
        then Redis.expire (countKey shard) ttl >> pure shard
        else Redis.decrby Redis.StrictCounter (countKey shard) 1 >> claimFirst rest

addLiveRider :: (MonadFlow m, Redis.HedisFlow m r) => Id DIBC.IntegratedBPPConfig -> Text -> Int -> Int -> LiveRider -> m ()
addLiveRider integratedBppConfigId routeCode shard maxWindowSecs rider =
  Redis.hSetExp (bucketKey integratedBppConfigId routeCode shard) (riderField rider.reminderId) rider (maxWindowSecs + bucketGraceSecs)

syncShardCount :: (MonadFlow m, Redis.HedisFlow m r) => Id DIBC.IntegratedBPPConfig -> Text -> Int -> m ()
syncShardCount integratedBppConfigId routeCode shard = do
  (fields :: [(Text, Aeson.Value)]) <- Redis.hGetAll (bucketKey integratedBppConfigId routeCode shard)
  let riders = length [() | (field, _) <- fields, Just (RiderField _) <- [parseField field]]
      countKey = shardCountKey integratedBppConfigId routeCode shard
  if riders == 0
    then Redis.del countKey
    else Redis.setExp countKey riders bucketGraceSecs

modifyLiveRider :: (MonadFlow m, Redis.HedisFlow m r) => Id DIBC.IntegratedBPPConfig -> Text -> Int -> Id DSRL.SavedReqLocation -> (LiveRider -> LiveRider) -> m Bool
modifyLiveRider integratedBppConfigId routeCode shard reminderId change = withRiderLock integratedBppConfigId routeCode reminderId $ do
  let key = bucketKey integratedBppConfigId routeCode shard
      field = riderField reminderId
  mbRider <- Redis.hGet key field
  case mbRider of
    Nothing -> pure False
    Just rider -> do
      Redis.hSetExpIfNoTtl key field (change rider) bucketGraceSecs
      pure True

removeLiveRider :: (MonadFlow m, Redis.HedisFlow m r) => Id DIBC.IntegratedBPPConfig -> Text -> Int -> Id DSRL.SavedReqLocation -> m ()
removeLiveRider integratedBppConfigId routeCode shard reminderId =
  withRiderLock integratedBppConfigId routeCode reminderId $ do
    let key = bucketKey integratedBppConfigId routeCode shard
    (existing :: Maybe LiveRider) <- Redis.hGet key (riderField reminderId)
    Redis.hDel key [riderField reminderId, runField reminderId]
    when (isJust existing) $ void $ Redis.decrby Redis.StrictCounter (shardCountKey integratedBppConfigId routeCode shard) 1

withRiderLock :: (MonadFlow m, Redis.HedisFlow m r) => Id DIBC.IntegratedBPPConfig -> Text -> Id DSRL.SavedReqLocation -> m a -> m a
withRiderLock integratedBppConfigId routeCode reminderId =
  withLock (riderLockKey integratedBppConfigId routeCode reminderId.getId) ("FAV_BUS_RIDER_LOCK_BUSY favourite=" <> reminderId.getId)

withLock :: (MonadFlow m, Redis.HedisFlow m r) => Text -> Text -> m a -> m a
withLock lockKey busyError action = do
  let acquire triesLeft = do
        locked <- Redis.tryLockRedis lockKey riderLockSecs
        if locked || triesLeft <= 0 then pure locked else threadDelay 50000 >> acquire (triesLeft - 1)
  locked <- acquire (20 :: Int)
  unless locked $ throwError (InternalError busyError)
  result <- withTryCatch "FavouriteBusLive:withRiderLock" action
  Redis.unlockRedis lockKey
  either throwM pure result

readRoute :: (MonadFlow m, Redis.HedisFlow m r) => Int -> Id DIBC.IntegratedBPPConfig -> Text -> Int -> Text -> m (Maybe Text, Bool, [(Text, Aeson.Value)])
readRoute routeLockSecs integratedBppConfigId routeCode shard chainId = do
  ticker <- Redis.get (routeTickerKey integratedBppConfigId routeCode shard)
  lockWon <- Redis.setNxExpire (routeLockKey integratedBppConfigId routeCode shard) routeLockSecs chainId
  fields <- Redis.hGetAll (bucketKey integratedBppConfigId routeCode shard)
  pure (ticker, lockWon, fields)

writeRouteResults ::
  (MonadFlow m, Redis.HedisFlow m r) =>
  Id DIBC.IntegratedBPPConfig ->
  Text ->
  Int ->
  UTCTime ->
  [(Id DSRL.SavedReqLocation, RunState)] ->
  [LiveRider] ->
  [LiveRider] ->
  [Text] ->
  m ()
writeRouteResults integratedBppConfigId routeCode shard now runs ended dropped orphans = do
  let key = bucketKey integratedBppConfigId routeCode shard
  forM_ runs $ \(reminderId, run) -> Redis.hSetExpIfNoTtl key (runField reminderId) run bucketGraceSecs
  Redis.hDel key orphans
  currentEnded <- currentRiders key ended
  currentDropped <- currentRiders key dropped
  let confirmed =
        [rider | (rider, current) <- zip ended currentEnded, stillEnding now rider current]
          <> [rider | (rider, current) <- zip dropped currentDropped, sameRun rider current]
  Redis.hDel key (concat [[riderField rider.reminderId, runField rider.reminderId] | rider <- confirmed])

stillEndingRiders :: (MonadFlow m, Redis.HedisFlow m r) => Id DIBC.IntegratedBPPConfig -> Text -> Int -> UTCTime -> [LiveRider] -> m [LiveRider]
stillEndingRiders integratedBppConfigId routeCode shard now ended = do
  current <- currentRiders (bucketKey integratedBppConfigId routeCode shard) ended
  pure [rider | (rider, cur) <- zip ended current, stillEnding now rider cur]

currentRunRiders :: (MonadFlow m, Redis.HedisFlow m r) => Id DIBC.IntegratedBPPConfig -> Text -> Int -> [LiveRider] -> m [LiveRider]
currentRunRiders integratedBppConfigId routeCode shard riders = do
  current <- currentRiders (bucketKey integratedBppConfigId routeCode shard) riders
  pure [rider | (rider, cur) <- zip riders current, sameRun rider cur]

currentRiders :: (MonadFlow m, Redis.HedisFlow m r) => Text -> [LiveRider] -> m [Maybe LiveRider]
currentRiders key riders = Redis.hmGet key (map (riderField . (.reminderId)) riders)

takeTicker :: (MonadFlow m, Redis.HedisFlow m r) => Int -> Id DIBC.IntegratedBPPConfig -> Text -> Int -> Text -> m Bool
takeTicker tickerLockSecs integratedBppConfigId routeCode shard chainId = Redis.setNxExpire (routeTickerKey integratedBppConfigId routeCode shard) tickerLockSecs chainId

renewTicker :: (MonadFlow m, Redis.HedisFlow m r) => Int -> Id DIBC.IntegratedBPPConfig -> Text -> Int -> Text -> m ()
renewTicker tickerLockSecs integratedBppConfigId routeCode shard chainId = do
  let key = routeTickerKey integratedBppConfigId routeCode shard
  current <- Redis.get key
  when (maybe True (== chainId) current) $ Redis.setExp key chainId tickerLockSecs

releaseTicker :: (MonadFlow m, Redis.HedisFlow m r) => Id DIBC.IntegratedBPPConfig -> Text -> Int -> Text -> m ()
releaseTicker integratedBppConfigId routeCode shard chainId = do
  let key = routeTickerKey integratedBppConfigId routeCode shard
  current <- Redis.get key
  when (current == Just chainId) $ Redis.del key

releaseRouteLock :: (MonadFlow m, Redis.HedisFlow m r) => Id DIBC.IntegratedBPPConfig -> Text -> Int -> Text -> m ()
releaseRouteLock integratedBppConfigId routeCode shard chainId = do
  let key = routeLockKey integratedBppConfigId routeCode shard
  current <- Redis.get key
  when (current == Just chainId) $ Redis.del key

bucketSize :: (MonadFlow m, Redis.HedisFlow m r) => Id DIBC.IntegratedBPPConfig -> Text -> Int -> m Integer
bucketSize integratedBppConfigId routeCode shard = Redis.hLen (bucketKey integratedBppConfigId routeCode shard)

markRouteLive :: (MonadFlow m, Redis.HedisFlow m r) => Int -> LiveRoute -> m ()
markRouteLive stallSecs route = do
  now <- getCurrentTime
  Redis.zAdd liveRoutesKey [(realToFrac (utcTimeToPOSIXSeconds (addUTCTime (fromIntegral stallSecs) now)), route)]

dropLiveRoute :: (MonadFlow m, Redis.HedisFlow m r) => LiveRoute -> m ()
dropLiveRoute route = void $ Redis.zRem liveRoutesKey [routeMember route]

liveRoutesDueBy :: (MonadFlow m, Redis.HedisFlow m r) => UTCTime -> Integer -> m [(LiveRoute, UTCTime)]
liveRoutesDueBy cutoff limit = do
  members <- Redis.zRangeByScoreByCount liveRoutesKey 0 (realToFrac (utcTimeToPOSIXSeconds cutoff)) 0 limit
  fmap catMaybes . forM (mapMaybe Aeson.decodeStrict members) $ \route ->
    fmap (\score -> (route, posixSecondsToUTCTime (realToFrac score))) <$> Redis.zScore liveRoutesKey (routeMember route)

routeMember :: LiveRoute -> Text
routeMember = TE.decodeUtf8 . BSL.toStrict . Aeson.encode
