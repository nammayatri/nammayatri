{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Shared logic for computing a driver's REAL online time from the raw location-ping
-- stream (ClickHouse @atlas_kafka.driver_eda_kafka@), instead of the gameable
-- ONLINE/OFFLINE toggle. Online time = sum of gaps between consecutive pings, crediting a
-- gap only when it is short (<= maxGap) or the driver was on a ride/pickup across it; long
-- idle gaps are excluded.
--
-- Entry points:
--   * computeDriverOnlineTime     - one driver, a UTC window (single dashboard endpoint)
--   * computeManyDriversOnlineTime - many drivers in ONE ClickHouse query (bulk endpoint)
--   * refreshDriverOnlineTime     - incremental today / frozen past (dashboard; totals only)
--   * refreshDriverOnlineTimeWithIntervals - Saarthi UI: one CH window → totals + local intervals
--   * pingOnlineIntervalsForPeriodKey - MG closed-period settle: credited local intervals
--   * pingOnlineIntervalsForUtcWindow - credited local intervals for a UTC window (settle / helpers)
--   * sessionWindowForOnlineMinutesBanking - toggle OFFLINE: ping [start,end] or wall-clock fallback
module SharedLogic.DriverOnlineTime
  ( OnlineTimeResult (..),
    computeDriverOnlineTime,
    computeManyDriversOnlineTime,
    refreshDriverOnlineTime,
    refreshDriverOnlineTimeWithIntervals,
    peekCachedRealOnlineResult,
    emptyOnlineTimeResult,
    pingOnlineIntervalsForPeriodKey,
    pingOnlineIntervalsForUtcWindow,
    sessionWindowForOnlineMinutesBanking,
    resolveDateWindow,
    defaultMaxGapSeconds,
  )
where

import qualified Data.Map.Strict as Map
import qualified Data.Time as Time
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.TransporterConfig as DTC
import qualified Environment
import Kernel.Prelude
import qualified Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.IncentiveJourney.Period as Period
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

-- | Row cap for a single-driver window fetch (~23 days at a 10s cadence).
pingFetchLimit :: Int
pingFetchLimit = 200000

-- | Row cap for a bulk (many-driver) window fetch. A day of 500 drivers at 10s is ~4.3M rows.
bulkPingFetchLimit :: Int
bulkPingFetchLimit = 10000000

-- | Resolve a single (merchant-local) calendar date into the UTC window that covers it, using the
-- operating city's timeDiffFromUtc. Date defaults to the local "today". For the current day the
-- window end is clamped to "now". Returns (local date, from, to, grace seconds, isToday).
resolveDateWindow :: Id DMOC.MerchantOperatingCity -> Maybe Time.Day -> Maybe Int -> Environment.Flow (Time.Day, UTCTime, UTCTime, Int, Bool)
resolveDateWindow merchantOpCityId mbDate mbMaxGap = do
  transporterConfig <-
    getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
      >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  now <- getCurrentTime
  let tz = secondsToNominalDiffTime (DTC.timeDiffFromUtc transporterConfig)
      localToday = Time.utctDay (addUTCTime tz now)
      day = fromMaybe localToday mbDate
      isToday = day == localToday
      dayStart = addUTCTime (negate tz) (Time.UTCTime day 0)
      dayEnd = addUTCTime (negate tz) (Time.UTCTime (Time.addDays 1 day) 0)
      toDate = if isToday then min dayEnd now else dayEnd
      maxGapSeconds = max 0 (fromMaybe defaultMaxGapSeconds mbMaxGap)
  pure (day, dayStart, toDate, maxGapSeconds, isToday)

-- | One driver, a UTC window.
computeDriverOnlineTime :: Id DP.Person -> UTCTime -> UTCTime -> Int -> Environment.Flow OnlineTimeResult
computeDriverOnlineTime driverId fromDate toDate maxGapSeconds = do
  rows <- CHDriverEda.findDriverStatusPings [cast driverId] fromDate toDate pingFetchLimit
  pure $ computeFromPings maxGapSeconds (map (\(_, ts, st) -> (ts, st)) rows)

-- | Toggle OFFLINE banking window: ping gaps for [sessionStart, sessionEnd].
-- On CH success with pings: shrink end so duration = ping online seconds (never above wall-clock).
-- On CH error / empty pings: keep full wall-clock window (legacy fallback).
sessionWindowForOnlineMinutesBanking ::
  ( MonadFlow m,
    CH.HasClickhouseEnv CH.ATLAS_KAFKA m
  ) =>
  Id DP.Person ->
  UTCTime ->
  UTCTime ->
  m (UTCTime, UTCTime)
sessionWindowForOnlineMinutesBanking driverId sessionStart sessionEnd
  | sessionEnd <= sessionStart = pure (sessionStart, sessionEnd)
  | otherwise = do
    let toggleSecs = diffUTCTime sessionEnd sessionStart
    result <- try @_ @SomeException $ do
      rows <- CHDriverEda.findDriverStatusPings [cast driverId] sessionStart sessionEnd pingFetchLimit
      pure $ computeFromPings defaultMaxGapSeconds (map (\(_, ts, st) -> (ts, st)) rows)
    pure $ case result of
      Left (_ :: SomeException) -> (sessionStart, sessionEnd)
      Right pingRes | pingRes.pingCount <= 0 -> (sessionStart, sessionEnd)
      Right pingRes ->
        let pingSecs = fromIntegral (max 0 pingRes.onlineSeconds) :: NominalDiffTime
            creditedSecs = min toggleSecs pingSecs
         in (sessionStart, addUTCTime creditedSecs sessionStart)

-- | Closed-period settle: ping-credited online intervals for [periodStart, periodEnd) as
-- merchant-local times (for Window timeBounds inside/outside split). Nothing on parse
-- failure, CH error, or empty pings so settle keeps the banked bag.
pingOnlineIntervalsForPeriodKey ::
  ( MonadFlow m,
    CH.HasClickhouseEnv CH.ATLAS_KAFKA m
  ) =>
  Id DP.Person ->
  UTCTime -> -- cjm.startDate (local-naive)
  Text -> -- periodKey
  Seconds -> -- timeDiffFromUtc
  m (Maybe [(UTCTime, UTCTime)])
pingOnlineIntervalsForPeriodKey driverId campaignStartDate periodKey timeDiffFromUtc =
  case (Period.periodInclusiveStartFromKey periodKey, Period.periodExclusiveEndFromKeyForCampaign campaignStartDate periodKey) of
    (Just startLocal, Just endLocalExclusive)
      | endLocalExclusive > startLocal -> do
        let tz = secondsToNominalDiffTime timeDiffFromUtc
            fromUtc = addUTCTime (negate tz) startLocal
            toUtc = addUTCTime (negate tz) endLocalExclusive
        pingOnlineIntervalsForUtcWindow driverId fromUtc toUtc timeDiffFromUtc
    _ -> pure Nothing

-- | Credited online intervals (merchant-local) from the ping stream in a UTC window.
-- Nothing on CH error / empty pings / no credited gaps.
pingOnlineIntervalsForUtcWindow ::
  ( MonadFlow m,
    CH.HasClickhouseEnv CH.ATLAS_KAFKA m
  ) =>
  Id DP.Person ->
  UTCTime ->
  UTCTime ->
  Seconds -> -- timeDiffFromUtc (intervals returned in local time)
  m (Maybe [(UTCTime, UTCTime)])
pingOnlineIntervalsForUtcWindow driverId fromUtc toUtc timeDiffFromUtc
  | toUtc <= fromUtc = pure Nothing
  | otherwise = do
    result <- try @_ @SomeException $ do
      rows <- CHDriverEda.findDriverStatusPings [cast driverId] fromUtc toUtc pingFetchLimit
      pure $ creditedOnlineIntervalsUtc defaultMaxGapSeconds (map (\(_, ts, st) -> (ts, st)) rows)
    pure $ case result of
      Left (_ :: SomeException) -> Nothing
      Right [] -> Nothing
      Right ivalsUtc ->
        let tz = secondsToNominalDiffTime timeDiffFromUtc
            toLocal (s, e) = (addUTCTime tz s, addUTCTime tz e)
         in Just (map toLocal ivalsUtc)

-- | Many drivers in a SINGLE ClickHouse query; rows are grouped by driver in-process and each
-- driver gets its own gap computation. Drivers with no pings in the window map to a zero result.
computeManyDriversOnlineTime :: [Id DP.Person] -> UTCTime -> UTCTime -> Int -> Environment.Flow (Map.Map (Id DP.Person) OnlineTimeResult)
computeManyDriversOnlineTime driverIds fromDate toDate maxGapSeconds
  | null driverIds = pure Map.empty
  | otherwise = do
    rows <- CHDriverEda.findDriverStatusPings (map cast driverIds) fromDate toDate bulkPingFetchLimit
    let grouped = foldr (\(d, ts, st) -> Map.insertWith (++) (cast d :: Id DP.Person) [(ts, st)]) Map.empty rows
    pure $ Map.fromList [(pid, computeFromPings maxGapSeconds (Map.findWithDefault [] pid grouped)) | pid <- driverIds]

-- | Cached RealOnlineHours only (no CH). Used so /onlineTime/refresh can ACK without blocking.
peekCachedRealOnlineResult :: Id DP.Person -> Time.Day -> Environment.Flow (Maybe OnlineTimeResult)
peekCachedRealOnlineResult = getRealOnlineResult

emptyOnlineTimeResult :: OnlineTimeResult
emptyOnlineTimeResult =
  OnlineTimeResult
    { onlineSeconds = 0,
      onlineHours = 0,
      onRideSeconds = 0,
      excludedGapSeconds = 0,
      pingCount = 0,
      firstPingAt = Nothing,
      lastPingAt = Nothing
    }

-- | Driver-app refresh. For a past date: compute once and cache (frozen). For today: incremental —
-- recompute only the slice since the cached watermark (last ping) and merge into the cached totals,
-- so repeated refreshes scan minutes of pings, not the whole day. Returns (local date, result).
refreshDriverOnlineTime :: Id DP.Person -> Id DMOC.MerchantOperatingCity -> Maybe Time.Day -> Maybe Int -> Environment.Flow (Time.Day, OnlineTimeResult)
refreshDriverOnlineTime driverId merchantOpCityId mbDate mbMaxGap = do
  (day, fromDate, toDate, maxGapSeconds, isToday) <- resolveDateWindow merchantOpCityId mbDate mbMaxGap
  mbCached <- getRealOnlineResult driverId day
  result <- case (isToday, mbCached) of
    -- past date already computed: return the frozen value
    (False, Just cached) -> pure cached
    -- today, with a prior watermark: recompute only [watermark, toDate] and merge
    (True, Just cached) | Just watermark <- cached.lastPingAt -> do
      slice <- computeDriverOnlineTime driverId watermark toDate maxGapSeconds
      pure $ mergeResults cached slice
    -- first computation for this (driver, date)
    _ -> computeDriverOnlineTime driverId fromDate toDate maxGapSeconds
  cacheRealOnlineResult driverId day result
  pure (day, result)

-- | Saarthi /onlineTime/refresh: one CH fetch for the date window → response totals + local
-- credited intervals (same stream). Intervals feed campaign stats sync without a second CH.
-- Past date with cache: frozen totals, no intervals (no mid-period IJ sync).
refreshDriverOnlineTimeWithIntervals ::
  Id DP.Person ->
  Id DMOC.MerchantOperatingCity ->
  Maybe Time.Day ->
  Maybe Int ->
  Seconds -> -- timeDiffFromUtc (intervals in merchant-local time)
  Environment.Flow (Time.Day, OnlineTimeResult, Maybe [(UTCTime, UTCTime)])
refreshDriverOnlineTimeWithIntervals driverId merchantOpCityId mbDate mbMaxGap timeDiffFromUtc = do
  (day, fromDate, toDate, maxGapSeconds, isToday) <- resolveDateWindow merchantOpCityId mbDate mbMaxGap
  mbCached <- getRealOnlineResult driverId day
  case (isToday, mbCached) of
    (False, Just cached) -> pure (day, cached, Nothing)
    _ -> do
      rows <- CHDriverEda.findDriverStatusPings [cast driverId] fromDate toDate pingFetchLimit
      let samples = map (\(_, ts, st) -> (ts, st)) rows
          result = computeFromPings maxGapSeconds samples
          ivalsUtc = creditedOnlineIntervalsUtc maxGapSeconds samples
          tz = secondsToNominalDiffTime timeDiffFromUtc
          toLocal (s, e) = (addUTCTime tz s, addUTCTime tz e)
          mbIntervals = case ivalsUtc of
            [] -> Nothing
            xs -> Just (map toLocal xs)
      cacheRealOnlineResult driverId day result
      pure (day, result, mbIntervals)

-- | Merge an incremental slice into the cached running total. The slice is fetched starting AT the
-- cached watermark (inclusive) so the gap across the seam is counted exactly once; the watermark ping
-- itself was already counted, hence (slicePingCount - 1).
mergeResults :: OnlineTimeResult -> OnlineTimeResult -> OnlineTimeResult
mergeResults cached slice =
  let onlineS = cached.onlineSeconds + slice.onlineSeconds
   in OnlineTimeResult
        { onlineSeconds = onlineS,
          onlineHours = fromIntegral onlineS / 3600,
          onRideSeconds = cached.onRideSeconds + slice.onRideSeconds,
          excludedGapSeconds = cached.excludedGapSeconds + slice.excludedGapSeconds,
          pingCount = cached.pingCount + max 0 (slice.pingCount - 1),
          firstPingAt = maybe slice.firstPingAt Just cached.firstPingAt,
          lastPingAt = maybe cached.lastPingAt Just slice.lastPingAt
        }

-- | Pure gap-sum over a driver's ts-ascending (timestamp, rideStatus) pings.
computeFromPings :: Int -> [(UTCTime, Maybe CHDriverEda.Status)] -> OnlineTimeResult
computeFromPings maxGapSeconds samples =
  let pairs = zip samples (drop 1 samples)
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

-- | Credited online gaps as UTC intervals (same short-gap / on-ride rule as computeFromPings).
-- Used so settle/refresh can split minutes by milestone timeBounds into Inside/OutsideTimebound.
creditedOnlineIntervalsUtc :: Int -> [(UTCTime, Maybe CHDriverEda.Status)] -> [(UTCTime, UTCTime)]
creditedOnlineIntervalsUtc maxGapSeconds samples =
  let pairs = zip samples (drop 1 samples)
   in mapMaybe credited pairs
  where
    credited :: ((UTCTime, Maybe CHDriverEda.Status), (UTCTime, Maybe CHDriverEda.Status)) -> Maybe (UTCTime, UTCTime)
    credited ((ts1, st1), (ts2, _)) =
      let gap = max 0 (diffUTCTime ts2 ts1)
          maxGap = fromIntegral maxGapSeconds :: NominalDiffTime
          isShort = gap <= maxGap
          onRideNow = isOnRide st1
       in if (isShort || onRideNow) && ts2 > ts1
            then Just (ts1, ts2)
            else Nothing

isOnRide :: Maybe CHDriverEda.Status -> Bool
isOnRide (Just CHDriverEda.ON_RIDE) = True
isOnRide (Just CHDriverEda.ON_PICKUP) = True
isOnRide _ = False

-- Shadow store: keep the ping-based result separate from the toggle-based DriverStats/DailyStats
-- so incentives are untouched while the two are compared. Also serves as the refresh watermark.

realOnlineKeyExpiry :: Redis.ExpirationTime
realOnlineKeyExpiry = 604800 -- 7 days

mkRealOnlineKey :: Id DP.Person -> Time.Day -> Text
mkRealOnlineKey driverId day = "driver-offer:RealOnlineHours:{" <> driverId.getId <> "}:" <> show day

cacheRealOnlineResult :: Id DP.Person -> Time.Day -> OnlineTimeResult -> Environment.Flow ()
cacheRealOnlineResult driverId day res =
  Redis.setExp (mkRealOnlineKey driverId day) res realOnlineKeyExpiry

getRealOnlineResult :: Id DP.Person -> Time.Day -> Environment.Flow (Maybe OnlineTimeResult)
getRealOnlineResult driverId day = Redis.safeGet (mkRealOnlineKey driverId day)
