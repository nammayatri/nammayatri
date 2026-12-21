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
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import qualified Database.Redis as RawRedis
import qualified Domain.Types.SavedReqLocation as DSRL
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Error (GenericError (InternalError))
import Kernel.Types.Id
import Kernel.Utils.Common (MonadFlow, throwError, withTryCatch)
import SharedLogic.FavouriteBusLive.Plan (sameRun, stillEnding)
import SharedLogic.FavouriteBusLive.Types

addLiveRider :: (MonadFlow m, Redis.HedisFlow m r) => Text -> Text -> Int -> LiveRider -> m ()
addLiveRider busConfigId routeCode maxWindowSecs rider = do
  key <- Redis.buildKey (bucketKey busConfigId routeCode)
  void . Redis.runHedisTransaction $ do
    void $ RawRedis.hset key (toField (riderField rider.reminderId)) (encodeJson rider)
    RawRedis.expire key (toInteger (maxWindowSecs + bucketGraceSecs))

modifyLiveRider :: (MonadFlow m, Redis.HedisFlow m r) => Text -> Text -> Id DSRL.SavedReqLocation -> (LiveRider -> LiveRider) -> m Bool
modifyLiveRider busConfigId routeCode reminderId change = withRiderLock busConfigId routeCode reminderId $ do
  key <- Redis.buildKey (bucketKey busConfigId routeCode)
  let field = toField (riderField reminderId)
  mbRider <- (>>= Aeson.decodeStrict) <$> Redis.runHedis (RawRedis.hget key field)
  case mbRider of
    Nothing -> pure False
    Just rider -> do
      void . Redis.runHedis $ RawRedis.hset key field (encodeJson (change rider))
      pure True

removeLiveRider :: (MonadFlow m, Redis.HedisFlow m r) => Text -> Text -> Id DSRL.SavedReqLocation -> m ()
removeLiveRider busConfigId routeCode reminderId = withRiderLock busConfigId routeCode reminderId $ do
  key <- Redis.buildKey (bucketKey busConfigId routeCode)
  void . Redis.runHedis $ RawRedis.hdel key [toField (riderField reminderId), toField (runField reminderId)]

withRiderLock :: (MonadFlow m, Redis.HedisFlow m r) => Text -> Text -> Id DSRL.SavedReqLocation -> m a -> m a
withRiderLock busConfigId routeCode reminderId action = do
  let lockKey = riderLockKey busConfigId routeCode reminderId.getId
      acquire triesLeft = do
        locked <- Redis.tryLockRedis lockKey riderLockSecs
        if locked || triesLeft <= 0 then pure locked else threadDelay 50000 >> acquire (triesLeft - 1)
  locked <- acquire (20 :: Int)
  unless locked $ throwError (InternalError $ "FAV_BUS_RIDER_LOCK_BUSY favourite=" <> reminderId.getId)
  result <- withTryCatch "FavouriteBusLive:withRiderLock" action
  Redis.unlockRedis lockKey
  either throwM pure result

readRoute :: (MonadFlow m, Redis.HedisFlow m r) => Text -> Text -> Text -> m (Maybe Text, Bool, [(Text, Aeson.Value)])
readRoute busConfigId routeCode chainId = do
  tickerKey <- Redis.buildKey (routeTickerKey busConfigId routeCode)
  lockKey <- Redis.buildKey (routeLockKey busConfigId routeCode)
  key <- Redis.buildKey (bucketKey busConfigId routeCode)
  (ticker, lockWon, fields) <- Redis.runHedis $ do
    ticker <- RawRedis.get tickerKey
    lock <- RawRedis.setOpts lockKey (encodeJson chainId) (RawRedis.SetOpts (Just (toInteger routeLockSecs)) Nothing (Just RawRedis.Nx))
    fields <- RawRedis.hgetall key
    pure $ (,,) <$> ticker <*> Right (isOk lock) <*> fields
  pure
    ( ticker >>= Aeson.decodeStrict,
      lockWon,
      [(fromField f, v) | (f, bs) <- fields, Just v <- [Aeson.decodeStrict bs]]
    )
  where
    isOk (Right RawRedis.Ok) = True
    isOk _ = False

writeRouteResults ::
  (MonadFlow m, Redis.HedisFlow m r) =>
  Text ->
  Text ->
  UTCTime ->
  [(Id DSRL.SavedReqLocation, RunState)] ->
  [LiveRider] ->
  [LiveRider] ->
  [Text] ->
  m ()
writeRouteResults busConfigId routeCode now runs ended dropped orphans = do
  key <- Redis.buildKey (bucketKey busConfigId routeCode)
  void . Redis.runHedis $ do
    written <- mapM (\(reminderId, run) -> RawRedis.hset key (toField (runField reminderId)) (encodeJson run)) runs
    cleared <- if null orphans then pure (Right 0) else RawRedis.hdel key (map toField orphans)
    pure $ sequence_ written >> void cleared
  currentEnded <- currentRiders key ended
  currentDropped <- currentRiders key dropped
  let confirmed =
        [rider | (rider, current) <- zip ended currentEnded, stillEnding now rider current]
          <> [rider | (rider, current) <- zip dropped currentDropped, sameRun rider current]
  unless (null confirmed) . void . Redis.runHedis $
    RawRedis.hdel key (concat [[toField (riderField rider.reminderId), toField (runField rider.reminderId)] | rider <- confirmed])

stillEndingRiders :: (MonadFlow m, Redis.HedisFlow m r) => Text -> Text -> UTCTime -> [LiveRider] -> m [LiveRider]
stillEndingRiders busConfigId routeCode now ended = do
  key <- Redis.buildKey (bucketKey busConfigId routeCode)
  current <- currentRiders key ended
  pure [rider | (rider, cur) <- zip ended current, stillEnding now rider cur]

currentRiders :: (MonadFlow m, Redis.HedisFlow m r) => BS.ByteString -> [LiveRider] -> m [Maybe LiveRider]
currentRiders _ [] = pure []
currentRiders key riders =
  map (>>= Aeson.decodeStrict) <$> Redis.runHedis (sequence <$> mapM (\rider -> RawRedis.hget key (toField (riderField rider.reminderId))) riders)

takeTicker :: (MonadFlow m, Redis.HedisFlow m r) => Text -> Text -> Text -> m Bool
takeTicker busConfigId routeCode chainId = Redis.setNxExpire (routeTickerKey busConfigId routeCode) tickerLockSecs chainId

renewTicker :: (MonadFlow m, Redis.HedisFlow m r) => Text -> Text -> Text -> m ()
renewTicker busConfigId routeCode chainId = do
  let key = routeTickerKey busConfigId routeCode
  current <- Redis.get key
  when (maybe True (== chainId) current) $ Redis.setExp key chainId tickerLockSecs

releaseTicker :: (MonadFlow m, Redis.HedisFlow m r) => Text -> Text -> Text -> m ()
releaseTicker busConfigId routeCode chainId = do
  let key = routeTickerKey busConfigId routeCode
  current <- Redis.get key
  when (current == Just chainId) $ Redis.del key

releaseRouteLock :: (MonadFlow m, Redis.HedisFlow m r) => Text -> Text -> Text -> m ()
releaseRouteLock busConfigId routeCode chainId = do
  let key = routeLockKey busConfigId routeCode
  current <- Redis.get key
  when (current == Just chainId) $ Redis.del key

bucketSize :: (MonadFlow m, Redis.HedisFlow m r) => Text -> Text -> m Integer
bucketSize busConfigId routeCode = Redis.hLen (bucketKey busConfigId routeCode)

encodeJson :: ToJSON a => a -> BS.ByteString
encodeJson = BSL.toStrict . Aeson.encode

toField :: Text -> BS.ByteString
toField = TE.encodeUtf8

fromField :: BS.ByteString -> Text
fromField = TE.decodeUtf8With TEE.lenientDecode
