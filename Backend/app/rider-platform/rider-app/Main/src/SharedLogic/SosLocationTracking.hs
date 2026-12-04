{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.SosLocationTracking where

import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as BSL
import qualified Data.List as List
import qualified Database.Redis as RawRedis
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude
import Kernel.Storage.Hedis (HedisFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import qualified Safety.Domain.Types.Sos as SafetyDSos

data SosLocationData = SosLocationData
  { lat :: Double,
    lon :: Double,
    timestamp :: UTCTime,
    accuracy :: Maybe Double
  }
  deriving (Generic, Show, ToJSON, FromJSON)

makeSosLocationRedisKey :: Id SafetyDSos.Sos -> Text
makeSosLocationRedisKey sosId = "sos-rider-location:" <> sosId.getId

makeSosTrailRedisKey :: Id SafetyDSos.Sos -> Text
makeSosTrailRedisKey sosId = "sos-rider-trail:" <> sosId.getId

makeSosTrailLockKey :: Id SafetyDSos.Sos -> Text
makeSosTrailLockKey sosId = "sos-rider-trail-lock:" <> sosId.getId

-- | A point joins the trail once this much time has passed since the last saved point ...
sosTrailMinIntervalSeconds :: NominalDiffTime
sosTrailMinIntervalSeconds = 30

-- | ... or once the rider has moved this far from it.
sosTrailMinDistanceMeters :: HighPrecMeters
sosTrailMinDistanceMeters = 15

-- | A trail longer than this is thinned.
sosTrailMaxPoints :: Int
sosTrailMaxPoints = 2000

-- | The newest points, which thinning never removes.
sosTrailKeepNewestPoints :: Int
sosTrailKeepNewestPoints = 500

sosLocationExpirySeconds :: UTCTime -> Maybe UTCTime -> Int
sosLocationExpirySeconds now = maybe 3600 (\expiry -> max 1 $ floor $ diffUTCTime expiry now)

updateSosRiderLocation ::
  (HedisFlow m env) =>
  Id SafetyDSos.Sos ->
  LatLong ->
  Maybe Double ->
  Maybe UTCTime ->
  m ()
updateSosRiderLocation sosId LatLong {..} mbAccuracy mbExpiryTimeStamp = do
  now <- getCurrentTime
  let locationData =
        SosLocationData
          { lat,
            lon,
            timestamp = now,
            accuracy = mbAccuracy
          }
  let key = makeSosLocationRedisKey sosId
  Redis.setExp key locationData (sosLocationExpirySeconds now mbExpiryTimeStamp)

getSosRiderLocation ::
  (HedisFlow m env) =>
  Id SafetyDSos.Sos ->
  m (Maybe SosLocationData)
getSosRiderLocation sosId = do
  let key = makeSosLocationRedisKey sosId
  Redis.safeGet key

-- | Deletes the latest location and the trail.
clearSosRiderLocation ::
  (HedisFlow m env, MonadMask m) =>
  Id SafetyDSos.Sos ->
  m ()
clearSosRiderLocation sosId = do
  Redis.del (makeSosLocationRedisKey sosId)
  let trailKey = makeSosTrailRedisKey sosId
  -- Delete under the lock, so that an append already running cannot write the trail back.
  withTryCatch "clearSosTrail" (withSosTrailLock sosId $ Redis.del trailKey) >>= \case
    Left err -> logError $ "SOS trail: locked delete failed for sosId=" <> sosId.getId <> ": " <> show err
    Right () -> pure ()
  -- Delete again without it: the locked delete is skipped when the lock stays busy.
  Redis.del trailKey

shouldSaveSosTrailPoint :: Maybe SosLocationData -> SosLocationData -> Bool
shouldSaveSosTrailPoint Nothing _ = True
shouldSaveSosTrailPoint (Just lastSaved) new =
  diffUTCTime new.timestamp lastSaved.timestamp
    >= sosTrailMinIntervalSeconds
    || distanceBetweenInMeters (toLatLong lastSaved) (toLatLong new)
    >= sosTrailMinDistanceMeters
  where
    toLatLong :: SosLocationData -> LatLong
    toLatLong point = LatLong point.lat point.lon

-- | Once there are more than @maxPoints@, keeps the first point and the newest @keepNewest@,
-- and drops every second point of those in between. Order is preserved. This is a single pass:
-- it brings the list back within @maxPoints@ only when enough points lie in between.
thinSosTrail :: Int -> Int -> [a] -> [a]
thinSosTrail maxPoints keepNewest points
  | List.length points <= maxPoints = points
  | otherwise = case points of
    [] -> []
    (firstPoint : rest) ->
      let (middle, newest) = List.splitAt (List.length rest - keepNewest) rest
       in firstPoint : everySecond middle <> newest
  where
    everySecond :: [b] -> [b]
    everySecond (kept : _ : others) = kept : everySecond others
    everySecond others = others

-- | Every change to a trail goes through this lock. @action@ is skipped if the lock is still
-- busy after 2 seconds; the lock itself expires after 10.
withSosTrailLock ::
  (HedisFlow m env, MonadMask m) =>
  Id SafetyDSos.Sos ->
  m () ->
  m ()
withSosTrailLock sosId = Redis.withWaitAndLockRedisWithTimeout (makeSosTrailLockKey sosId) 10 2 50000

-- | Adds a point to the trail of a non-ride SOS; other SOS records get no trail.
-- Failures are logged and never reach the caller.
recordSosTrailPoint ::
  (HedisFlow m env, MonadMask m) =>
  SafetyDSos.Sos ->
  LatLong ->
  Maybe Double ->
  Maybe UTCTime ->
  m ()
recordSosTrailPoint sos LatLong {..} mbAccuracy mbExpiryTimeStamp =
  when (sos.entityType == Just SafetyDSos.NonRide) $
    withTryCatch "recordSosTrailPoint" (withSosTrailLock sos.id appendPoint)
      >>= \case
        Left err -> logError $ "SOS trail: could not save point for sosId=" <> sos.id.getId <> ": " <> show err
        Right () -> pure ()
  where
    appendPoint = do
      -- Read the clock inside the lock, so that points are stored in time order.
      now <- getCurrentTime
      let key = makeSosTrailRedisKey sos.id
          expirySeconds = sosLocationExpirySeconds now mbExpiryTimeStamp
          point = SosLocationData {lat, lon, timestamp = now, accuracy = mbAccuracy}
      mbLastSaved <- listToMaybe <$> Redis.lRange key (-1) (-1)
      when (shouldSaveSosTrailPoint mbLastSaved point) $ do
        Redis.rPushExp key [point] expirySeconds
        pointCount <- Redis.lLen key
        when (pointCount > fromIntegral sosTrailMaxPoints) $ do
          points :: [SosLocationData] <- Redis.lRange key 0 (-1)
          replaceSosTrail key (thinSosTrail sosTrailMaxPoints sosTrailKeepNewestPoints points) expirySeconds

-- | Swaps the whole list in one Redis transaction: a reader sees the old trail or the new one,
-- and a failure never leaves it empty or without an expiry.
replaceSosTrail ::
  (HedisFlow m env) =>
  Text ->
  [SosLocationData] ->
  Int ->
  m ()
replaceSosTrail key points expirySeconds =
  unless (null points) $ do
    prefixedKey <- Redis.buildKey key
    void . Redis.runHedisTransaction $ do
      void $ RawRedis.del [prefixedKey]
      void $ RawRedis.rpush prefixedKey (map (BSL.toStrict . A.encode) points)
      RawRedis.expire prefixedKey (toInteger expirySeconds)

-- | Oldest first. With @mbSince@, only the points saved after that time.
getSosTrailPoints ::
  (HedisFlow m env) =>
  Id SafetyDSos.Sos ->
  Maybe UTCTime ->
  m [SosLocationData]
getSosTrailPoints sosId mbSince = do
  points <- Redis.lRange (makeSosTrailRedisKey sosId) 0 (-1)
  pure $ maybe points (\since -> filter (\point -> point.timestamp > since) points) mbSince

-- | Moves the trail's expiry when the session's end time changes. Failures are only logged.
refreshSosTrailExpiry ::
  (HedisFlow m env, MonadMask m) =>
  Id SafetyDSos.Sos ->
  UTCTime ->
  m ()
refreshSosTrailExpiry sosId expiry =
  withTryCatch "refreshSosTrailExpiry" (withSosTrailLock sosId setExpiry) >>= \case
    Left err -> logError $ "SOS trail: could not move expiry for sosId=" <> sosId.getId <> ": " <> show err
    Right () -> pure ()
  where
    setExpiry = do
      now <- getCurrentTime
      Redis.expire (makeSosTrailRedisKey sosId) (sosLocationExpirySeconds now (Just expiry))
