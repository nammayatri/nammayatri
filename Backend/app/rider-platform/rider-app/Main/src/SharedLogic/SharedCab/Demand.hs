module SharedLogic.SharedCab.Demand
  ( recordSearch,
    recordWaitHit,
    markSessionSeen,
    recentMembers,
    waitHitsAtStops,
    searchedAtStops,
    StandDemand (..),
    nearbyStandDemand,
    routeStandDemand,
    activeDemandRoutesKey,
    sessionSeenKey,
  )
where

import qualified Data.Aeson as A
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BSL
import Data.Either (lefts)
import Data.List (nub, nubBy)
import qualified Data.Set as Set
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import qualified Database.Redis as RawRedis
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Utils.Common
import SharedLogic.SharedCab.Booking (shared)
import qualified SharedLogic.SharedCab.Config as Config

bucketSec, bucketCount, bucketTtlSec :: Int
bucketSec = 300
bucketCount = 3
bucketTtlSec = 20 * 60

bucketOf :: UTCTime -> Int
bucketOf now = floor (utcTimeToPOSIXSeconds now) `div` bucketSec

-- | A rider was shown a shared cab boarding at `stopCode`. Sets of rider ids, not events: the read subtracts the riders already waiting.
recordSearch :: (Redis.HedisFlow m r, MonadFlow m) => Text -> Text -> Text -> Maybe LatLong -> m ()
recordSearch cityId riderId stopCode mbStopPoint = do
  now <- getCurrentTime
  let bucket = bucketOf now
  Redis.withMasterRedis $ do
    Redis.sAddExp (demandKey cityId stopCode bucket) [riderId] bucketTtlSec
    whenJust mbStopPoint $ \point -> do
      let member = BSL.toStrict (A.encode (DemandStand stopCode point.lat point.lon))
      void $ Redis.geoAdd (demandStandsKey cityId bucket) [(point.lon, point.lat, member)]
      Redis.expire (demandStandsKey cityId bucket) bucketTtlSec

data DemandStand = DemandStand {stopCode :: Text, lat :: Double, lon :: Double}
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data StandDemand = StandDemand {stopCode :: Text, point :: LatLong, searching :: Int}
  deriving (Show, Eq, Generic)

nearbyStandDemand :: (CacheFlow m r, MonadFlow m) => Config.SharedCabTunables -> Text -> LatLong -> m [StandDemand]
nearbyStandDemand cfg cityId center = do
  now <- getCurrentTime
  stands :: [DemandStand] <-
    take cfg.maxNearbyDemandStands . nubBy (\a b -> a.stopCode == b.stopCode) . concat
      <$> Redis.withMasterRedis
        ( forM [0 .. bucketCount - 1] $ \i ->
            Redis.geoSearchDecoded (demandStandsKey cityId (bucketOf now - i)) (Redis.FromLonLat center.lon center.lat) (Redis.ByRadius (fromIntegral cfg.nearbyDemandRadiusM) "m")
        )
  if null stands
    then pure []
    else do
      searched <- searchedAtStops cityId now (map (.stopCode) stands)
      pure
        [ StandDemand {stopCode = stand.stopCode, point = LatLong stand.lat stand.lon, searching = Set.size riders}
          | (stand, (_, riders)) <- zip stands searched,
            not (Set.null riders)
        ]

routeStandDemand :: (CacheFlow m r, MonadFlow m) => Text -> [(Text, LatLong)] -> m [StandDemand]
routeStandDemand cityId stops = do
  now <- getCurrentTime
  let uniqueStops = nubBy (\a b -> fst a == fst b) stops
  searched <- searchedAtStops cityId now (map fst uniqueStops)
  pure
    [ StandDemand {stopCode, point, searching = Set.size riders}
      | ((stopCode, point), (_, riders)) <- zip uniqueStops searched,
        not (Set.null riders)
    ]

posixScore :: UTCTime -> Double
posixScore = realToFrac . utcTimeToPOSIXSeconds

expireAsCount :: RawRedis.Redis (Either RawRedis.Reply Bool) -> RawRedis.Redis (Either RawRedis.Reply Integer)
expireAsCount = fmap (fmap (\set -> if set then 1 else 0))

logPipelineFailure :: (MonadFlow m) => Text -> Either SomeException [Either RawRedis.Reply a] -> m ()
logPipelineFailure what = \case
  Left err -> logError (what <> show err)
  Right replies -> whenJust (listToMaybe (lefts replies)) $ \reply -> logError (what <> show reply)

recordWaitHit :: (Redis.HedisFlow m r, MonadFlow m) => Config.SharedCabTunables -> Text -> Text -> [Text] -> Text -> m Bool
recordWaitHit cfg cityId stopCode routeCodes riderId
  | not cfg.demandNudgeEnabled = pure False
  | otherwise = do
    now <- getCurrentTime
    let ttl = toInteger (cfg.nudgeWindowSec + bucketSec)
    shared $ do
      hitsKey <- Redis.buildKey (waitHitsKey cityId stopCode (bucketOf now))
      routesKey <- Redis.buildKey (activeDemandRoutesKey cityId)
      let routeOps =
            if null routeCodes
              then []
              else [RawRedis.zadd routesKey [(posixScore now, TE.encodeUtf8 r) | r <- nub routeCodes], expireAsCount (RawRedis.expire routesKey ttl)]
      res <- Redis.runPipelined "sharedCabWaitHits" identity ([RawRedis.hincrby hitsKey (TE.encodeUtf8 riderId) 1, expireAsCount (RawRedis.expire hitsKey ttl)] <> routeOps)
      logPipelineFailure "shared-cab wait hit not recorded: " res
      pure $ case res of
        Right (Right 1 : _) -> True
        _ -> False

markSessionSeen :: (Redis.HedisFlow m r, MonadFlow m) => Config.SharedCabTunables -> Text -> Text -> m ()
markSessionSeen cfg cityId plate = when cfg.demandNudgeEnabled $ do
  now <- getCurrentTime
  let score = posixScore now
  shared $ do
    key <- Redis.buildKey (sessionSeenKey cityId)
    res <-
      Redis.runPipelined
        "sharedCabSessionSeen"
        identity
        [ RawRedis.zadd key [(score, TE.encodeUtf8 plate)],
          RawRedis.zremrangebyscore key 0 (score - fromIntegral cfg.nudgeSessionSeenSec),
          expireAsCount (RawRedis.expire key (toInteger (2 * cfg.nudgeSessionSeenSec)))
        ]
    logPipelineFailure "shared-cab session seen not recorded: " res

recentMembers :: (Redis.HedisFlow m r, MonadFlow m) => Text -> Int -> UTCTime -> m [Text]
recentMembers key windowSec now = shared $ do
  let end = posixScore now
      start = end - fromIntegral windowSec
  prefixed <- Redis.buildKey key
  res <-
    Redis.runPipelined
      "sharedCabRecentMembers"
      identity
      [ fmap (const []) <$> RawRedis.zremrangebyscore prefixed 0 (start - 0.001),
        RawRedis.zrangebyscore prefixed start end
      ]
  logPipelineFailure "shared-cab recent members not read: " res
  pure $ case res of
    Right [_, Right members] -> map TE.decodeUtf8 members
    _ -> []

waitHitsAtStops :: (Redis.HedisFlow m r, MonadFlow m) => Int -> Text -> UTCTime -> [Text] -> m [(Text, Text, Int)]
waitHitsAtStops windowSec cityId now stopCodes = do
  let buckets = max 1 (ceiling (fromIntegral windowSec / fromIntegral bucketSec :: Double))
      keys = [(stopCode, waitHitsKey cityId stopCode (bucketOf now - i)) | stopCode <- stopCodes, i <- [0 .. buckets - 1]]
  res <- shared $ do
    prefixed <- traverse (Redis.buildKey . snd) keys
    Redis.runPipelined "sharedCabWaitHitsRead" RawRedis.hgetall prefixed
  logPipelineFailure "shared-cab wait hits not read: " res
  pure $ case res of
    Right replies ->
      [ (stopCode, TE.decodeUtf8 rider, hits)
        | ((stopCode, _), Right fields) <- zip keys replies,
          (rider, count) <- fields,
          Just hits <- [readMaybe (BS8.unpack count)]
      ]
    Left _ -> []

-- | Every stop's search buckets in one pipelined round trip; a failed read counts no searches.
searchedAtStops :: (CacheFlow m r, MonadFlow m) => Text -> UTCTime -> [Text] -> m [(Text, Set.Set Text)]
searchedAtStops cityId now stopCodes = do
  let keys = [(stopCode, demandKey cityId stopCode (bucketOf now - i)) | stopCode <- stopCodes, i <- [0 .. bucketCount - 1]]
  replies <- Redis.withMasterRedis $ do
    prefixed <- traverse (Redis.buildKey . snd) keys
    Redis.runPipelined "sharedCabDemandSearches" RawRedis.smembers prefixed
  let members = either (const (map (const []) keys)) (map (either (const []) (mapMaybe A.decodeStrict))) replies
  pure [(stopCode, Set.unions [Set.fromList ms | ((code, _), ms) <- zip keys members, code == stopCode]) | stopCode <- stopCodes]

demandKey :: Text -> Text -> Int -> Text
demandKey cityId stopCode bucket = "sharedcab:demand:" <> cityId <> ":" <> stopCode <> ":" <> show bucket

demandStandsKey :: Text -> Int -> Text
demandStandsKey cityId bucket = "sharedcab:demand:stands:" <> cityId <> ":" <> show bucket

waitHitsKey :: Text -> Text -> Int -> Text
waitHitsKey cityId stopCode bucket = "sharedcab:waithits:" <> cityId <> ":" <> stopCode <> ":" <> show bucket

activeDemandRoutesKey :: Text -> Text
activeDemandRoutesKey cityId = "sharedcab:demand:active:" <> cityId

sessionSeenKey :: Text -> Text
sessionSeenKey cityId = "sharedcab:sessionseen:" <> cityId
