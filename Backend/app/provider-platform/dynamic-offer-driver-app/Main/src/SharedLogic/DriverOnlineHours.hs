{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | A driver's online time from the LTS per-day hash. LTS keeps, per merchant-local day, the
-- total online seconds and the same seconds split into local-hour buckets; each bucket becomes
-- one interval from the top of its hour, which is exact for hour-aligned campaign timeBounds.
module SharedLogic.DriverOnlineHours
  ( LtsDayOnlineTime (..),
    getLtsDayOnlineTime,
    parseLtsDayOnlineTime,
    hourBucketIntervals,
  )
where

import Data.Aeson.Types (parseMaybe)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Time as Time
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Person as DP
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Storage.Hedis.Config (HedisLTSFlowEnv)
import Kernel.Types.Id
import Kernel.Utils.Common

data LtsDayOnlineTime = LtsDayOnlineTime
  { onlineSeconds :: Int,
    -- | Local hour (0..23) -> online seconds in that hour.
    hourlySeconds :: Map.Map Int Int,
    lastUpdatedAt :: Maybe UTCTime
  }
  deriving (Show, Eq)

-- | Reads the LTS hash @lts:driver_online_time:{merchantId}:{driverId}:{YYYY-MM-DD}@ (fields
-- @online_secs@, @hours@ a JSON array of 24 seconds counts indexed by local hour, and
-- @last_updated_at@ in epoch secs). A missing key is a day with no online time; LTS keeps each
-- day for 7 days.
getLtsDayOnlineTime ::
  (MonadFlow m, Redis.HedisFlow m r, HedisLTSFlowEnv r) =>
  Id DM.Merchant ->
  Id DP.Person ->
  Time.Day ->
  m LtsDayOnlineTime
getLtsDayOnlineTime merchantId driverId day =
  parseLtsDayOnlineTime <$> Redis.withLTSRedis (Redis.withCrossAppRedis (Redis.hGetAll key))
  where
    key = "lts:driver_online_time:" <> merchantId.getId <> ":" <> driverId.getId <> ":" <> T.pack (Time.showGregorian day)

-- | Fields are JSON-decoded one by one, so a field of the wrong shape reads as absent.
parseLtsDayOnlineTime :: [(Text, Value)] -> LtsDayOnlineTime
parseLtsDayOnlineTime fields =
  LtsDayOnlineTime
    { onlineSeconds = fromMaybe 0 (field "online_secs"),
      hourlySeconds = Map.fromList (filter ((> 0) . snd) (zip [0 .. 23] (fromMaybe [] (field "hours")))),
      lastUpdatedAt = posixSecondsToUTCTime . fromIntegral @Int <$> field "last_updated_at"
    }
  where
    field :: FromJSON a => Text -> Maybe a
    field name = lookup name fields >>= parseMaybe parseJSON

-- | One merchant-local interval per hour bucket, starting at the top of the hour.
hourBucketIntervals :: Time.Day -> Map.Map Int Int -> [(UTCTime, UTCTime)]
hourBucketIntervals day hourlySeconds =
  [ (hourStart, addUTCTime (fromIntegral (min 3600 secs)) hourStart)
    | (hour, secs) <- Map.toAscList hourlySeconds,
      secs > 0,
      let hourStart = Time.UTCTime day (fromIntegral (hour * 3600))
  ]
