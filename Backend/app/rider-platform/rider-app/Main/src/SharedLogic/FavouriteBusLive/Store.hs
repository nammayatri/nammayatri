module SharedLogic.FavouriteBusLive.Store
  ( addLiveRider,
    modifyLiveRider,
    removeLiveRider,
    readRoute,
    writeRouteResults,
    stillEndingRiders,
    takeTicker,
    renewTicker,
    releaseTicker,
    releaseRouteLock,
    bucketSize,
  )
where

import qualified Data.Aeson as Aeson
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.SavedReqLocation as DSRL
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Error (GenericError (InternalError))
import Kernel.Types.Id
import Kernel.Utils.Common (MonadFlow, throwError, withTryCatch)
import SharedLogic.FavouriteBusLive.Plan (sameRun, stillEnding)
import SharedLogic.FavouriteBusLive.Types

addLiveRider :: (MonadFlow m, Redis.HedisFlow m r) => Id DIBC.IntegratedBPPConfig -> Text -> Int -> LiveRider -> m ()
addLiveRider integratedBppConfigId routeCode maxWindowSecs rider = do
  Redis.hSetExp (bucketKey integratedBppConfigId routeCode) (riderField rider.reminderId) rider (maxWindowSecs + bucketGraceSecs)

modifyLiveRider :: (MonadFlow m, Redis.HedisFlow m r) => Id DIBC.IntegratedBPPConfig -> Text -> Id DSRL.SavedReqLocation -> (LiveRider -> LiveRider) -> m Bool
modifyLiveRider integratedBppConfigId routeCode reminderId change = withRiderLock integratedBppConfigId routeCode reminderId $ do
  let key = bucketKey integratedBppConfigId routeCode
      field = riderField reminderId
  mbRider <- Redis.hGet key field
  case mbRider of
    Nothing -> pure False
    Just rider -> do
      Redis.hSetExpIfNoTtl key field (change rider) bucketGraceSecs
      pure True

removeLiveRider :: (MonadFlow m, Redis.HedisFlow m r) => Id DIBC.IntegratedBPPConfig -> Text -> Id DSRL.SavedReqLocation -> m ()
removeLiveRider integratedBppConfigId routeCode reminderId =
  withRiderLock integratedBppConfigId routeCode reminderId $
    Redis.hDel (bucketKey integratedBppConfigId routeCode) [riderField reminderId, runField reminderId]

withRiderLock :: (MonadFlow m, Redis.HedisFlow m r) => Id DIBC.IntegratedBPPConfig -> Text -> Id DSRL.SavedReqLocation -> m a -> m a
withRiderLock integratedBppConfigId routeCode reminderId action = do
  let lockKey = riderLockKey integratedBppConfigId routeCode reminderId.getId
      acquire triesLeft = do
        locked <- Redis.tryLockRedis lockKey riderLockSecs
        if locked || triesLeft <= 0 then pure locked else threadDelay 50000 >> acquire (triesLeft - 1)
  locked <- acquire (20 :: Int)
  unless locked $ throwError (InternalError $ "FAV_BUS_RIDER_LOCK_BUSY favourite=" <> reminderId.getId)
  result <- withTryCatch "FavouriteBusLive:withRiderLock" action
  Redis.unlockRedis lockKey
  either throwM pure result

readRoute :: (MonadFlow m, Redis.HedisFlow m r) => Id DIBC.IntegratedBPPConfig -> Text -> Text -> m (Maybe Text, Bool, [(Text, Aeson.Value)])
readRoute integratedBppConfigId routeCode chainId = do
  ticker <- Redis.get (routeTickerKey integratedBppConfigId routeCode)
  lockWon <- Redis.setNxExpire (routeLockKey integratedBppConfigId routeCode) routeLockSecs chainId
  fields <- Redis.hGetAll (bucketKey integratedBppConfigId routeCode)
  pure (ticker, lockWon, fields)

writeRouteResults ::
  (MonadFlow m, Redis.HedisFlow m r) =>
  Id DIBC.IntegratedBPPConfig ->
  Text ->
  UTCTime ->
  [(Id DSRL.SavedReqLocation, RunState)] ->
  [LiveRider] ->
  [LiveRider] ->
  [Text] ->
  m ()
writeRouteResults integratedBppConfigId routeCode now runs ended dropped orphans = do
  let key = bucketKey integratedBppConfigId routeCode
  forM_ runs $ \(reminderId, run) -> Redis.hSetExpIfNoTtl key (runField reminderId) run bucketGraceSecs
  Redis.hDel key orphans
  currentEnded <- currentRiders key ended
  currentDropped <- currentRiders key dropped
  let confirmed =
        [rider | (rider, current) <- zip ended currentEnded, stillEnding now rider current]
          <> [rider | (rider, current) <- zip dropped currentDropped, sameRun rider current]
  Redis.hDel key (concat [[riderField rider.reminderId, runField rider.reminderId] | rider <- confirmed])

stillEndingRiders :: (MonadFlow m, Redis.HedisFlow m r) => Id DIBC.IntegratedBPPConfig -> Text -> UTCTime -> [LiveRider] -> m [LiveRider]
stillEndingRiders integratedBppConfigId routeCode now ended = do
  current <- currentRiders (bucketKey integratedBppConfigId routeCode) ended
  pure [rider | (rider, cur) <- zip ended current, stillEnding now rider cur]

currentRiders :: (MonadFlow m, Redis.HedisFlow m r) => Text -> [LiveRider] -> m [Maybe LiveRider]
currentRiders key riders = Redis.hmGet key (map (riderField . (.reminderId)) riders)

takeTicker :: (MonadFlow m, Redis.HedisFlow m r) => Id DIBC.IntegratedBPPConfig -> Text -> Text -> m Bool
takeTicker integratedBppConfigId routeCode chainId = Redis.setNxExpire (routeTickerKey integratedBppConfigId routeCode) tickerLockSecs chainId

renewTicker :: (MonadFlow m, Redis.HedisFlow m r) => Id DIBC.IntegratedBPPConfig -> Text -> Text -> m ()
renewTicker integratedBppConfigId routeCode chainId = do
  let key = routeTickerKey integratedBppConfigId routeCode
  current <- Redis.get key
  when (maybe True (== chainId) current) $ Redis.setExp key chainId tickerLockSecs

releaseTicker :: (MonadFlow m, Redis.HedisFlow m r) => Id DIBC.IntegratedBPPConfig -> Text -> Text -> m ()
releaseTicker integratedBppConfigId routeCode chainId = do
  let key = routeTickerKey integratedBppConfigId routeCode
  current <- Redis.get key
  when (current == Just chainId) $ Redis.del key

releaseRouteLock :: (MonadFlow m, Redis.HedisFlow m r) => Id DIBC.IntegratedBPPConfig -> Text -> Text -> m ()
releaseRouteLock integratedBppConfigId routeCode chainId = do
  let key = routeLockKey integratedBppConfigId routeCode
  current <- Redis.get key
  when (current == Just chainId) $ Redis.del key

bucketSize :: (MonadFlow m, Redis.HedisFlow m r) => Id DIBC.IntegratedBPPConfig -> Text -> m Integer
bucketSize integratedBppConfigId routeCode = Redis.hLen (bucketKey integratedBppConfigId routeCode)
