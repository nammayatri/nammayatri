{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Shared logic for computing a driver's REAL online time from the raw
-- location-ping stream (ClickHouse @atlas_kafka.driver_eda_kafka@), instead of
-- the gameable ONLINE/OFFLINE toggle. Online time is the sum of gaps between
-- consecutive pings, crediting a gap only when it is short (<= maxGap) or the
-- driver was on a ride/pickup across it; long idle gaps are excluded.
--
-- Both the dashboard reporting endpoint and the driver-app refresh endpoint
-- call 'computeDriverOnlineTime' so the math stays in one place.
module SharedLogic.DriverOnlineTime
  ( OnlineTimeResult (..),
    computeDriverOnlineTime,
    resolveDateWindow,
    cacheRealOnlineResult,
    getRealOnlineResult,
    defaultMaxGapSeconds,
  )
where

import qualified Data.Time as Time
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.TransporterConfig as DTC
import qualified Environment
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Storage.Clickhouse.DriverEdaKafka as CHDriverEda
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import Tools.Error

-- | Neutral domain result; each handler maps it into its own API response type.
data OnlineTimeResult = OnlineTimeResult
  { onlineSeconds :: Int,
    onlineHours :: Double,
    onRideSeconds :: Int,
    excludedGapSeconds :: Int,
    pingCount :: Int,
    firstPingAt :: Maybe UTCTime,
    lastPingAt :: Maybe UTCTime
  }
  deriving (Generic, Show, Eq, ToJSON, FromJSON)

-- | Default grace: gaps shorter than this still count as online (normal ping cadence / brief hiccups).
defaultMaxGapSeconds :: Int
defaultMaxGapSeconds = 600

-- | Safety cap on pings pulled per driver from ClickHouse (~23 days at a 10s cadence).
pingFetchLimit :: Int
pingFetchLimit = 200000

-- | Resolve a single (merchant-local) calendar date into the UTC window that covers it,
-- using the operating city's timeDiffFromUtc. Date defaults to the local "today".
-- Returns the resolved local date plus the [from, to) UTC window and the grace threshold.
resolveDateWindow :: Id DMOC.MerchantOperatingCity -> Maybe Time.Day -> Maybe Int -> Environment.Flow (Time.Day, UTCTime, UTCTime, Int)
resolveDateWindow merchantOpCityId mbDate mbMaxGap = do
  transporterConfig <-
    getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
      >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  now <- getCurrentTime
  let tz = secondsToNominalDiffTime (DTC.timeDiffFromUtc transporterConfig)
      localToday = Time.utctDay (addUTCTime tz now)
      day = fromMaybe localToday mbDate
      fromDate = addUTCTime (negate tz) (Time.UTCTime day 0)
      toDate = addUTCTime (negate tz) (Time.UTCTime (Time.addDays 1 day) 0)
      maxGapSeconds = max 0 (fromMaybe defaultMaxGapSeconds mbMaxGap)
  pure (day, fromDate, toDate, maxGapSeconds)

-- | Fetch a driver's pings over a window from ClickHouse and compute real online time.
computeDriverOnlineTime :: Id DP.Person -> UTCTime -> UTCTime -> Int -> Environment.Flow OnlineTimeResult
computeDriverOnlineTime driverId fromDate toDate maxGapSeconds = do
  pings <- CHDriverEda.findAllTupleByTimestamp fromDate toDate (cast driverId) pingFetchLimit
  pure $ computeFromPings maxGapSeconds pings

computeFromPings ::
  Int ->
  [(Maybe Double, Maybe Double, UTCTime, Maybe Double, Maybe CHDriverEda.Status)] ->
  OnlineTimeResult
computeFromPings maxGapSeconds pings =
  let samples = map (\(_, _, ts, _, st) -> (ts, st)) pings
      pairs = zip samples (drop 1 samples)
      (onlineSec, onRideSec, excludedSec) = foldl' step (0, 0, 0) pairs
   in OnlineTimeResult
        { onlineSeconds = round onlineSec,
          onlineHours = onlineSec / 3600,
          onRideSeconds = round onRideSec,
          excludedGapSeconds = round excludedSec,
          pingCount = length samples,
          firstPingAt = fst <$> listToMaybe samples,
          lastPingAt = case samples of [] -> Nothing; xs -> Just (fst (last xs))
        }
  where
    step :: (Double, Double, Double) -> ((UTCTime, Maybe CHDriverEda.Status), (UTCTime, Maybe CHDriverEda.Status)) -> (Double, Double, Double)
    step (online, onRide, excluded) ((ts1, st1), (ts2, _)) =
      let gap = max 0 (realToFrac (diffUTCTime ts2 ts1)) :: Double
          maxGap = fromIntegral maxGapSeconds :: Double
          isShort = gap <= maxGap
          onRideNow = isOnRide st1
       in if isShort || onRideNow
            then (online + gap, if onRideNow then onRide + gap else onRide, excluded)
            else (online, onRide, excluded + gap)

    isOnRide :: Maybe CHDriverEda.Status -> Bool
    isOnRide (Just CHDriverEda.ON_RIDE) = True
    isOnRide (Just CHDriverEda.ON_PICKUP) = True
    isOnRide _ = False

-- Shadow store: keep the ping-based result separate from the toggle-based
-- DriverStats/DailyStats so incentives are untouched while the two are compared.

realOnlineKeyExpiry :: Redis.ExpirationTime
realOnlineKeyExpiry = 604800 -- 7 days

mkRealOnlineKey :: Id DP.Person -> Time.Day -> Text
mkRealOnlineKey driverId day = "driver-offer:RealOnlineHours:{" <> driverId.getId <> "}:" <> show day

cacheRealOnlineResult :: Id DP.Person -> Time.Day -> OnlineTimeResult -> Environment.Flow ()
cacheRealOnlineResult driverId day res =
  Redis.setExp (mkRealOnlineKey driverId day) res realOnlineKeyExpiry

getRealOnlineResult :: Id DP.Person -> Time.Day -> Environment.Flow (Maybe OnlineTimeResult)
getRealOnlineResult driverId day = Redis.safeGet (mkRealOnlineKey driverId day)
