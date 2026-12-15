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
--   * refreshDriverOnlineTimeWithIntervals - Saarthi UI: totals + new local intervals; only
--                                   pings since the driver's last fetched ping
--   * unionCampaignPeriodIntervalsStored - per-period interval union the campaign sync counts from
--   * pingOnlineIntervalsForPeriodKey - Daily closed-period settle: one-day CH intervals (Week/Month: Nothing)
--
-- Campaign onlineMinutes come only from this ping stream: Saarthi refresh banks the live period;
-- Daily settle may overwrite from a one-day CH fetch; Weekly/Monthly settle keeps the banked bag
-- (no multi-day CH). The ONLINE/OFFLINE toggle does not write them. It does not replace
-- toggle-based DriverStats/DailyStats.onlineDuration.
module SharedLogic.DriverOnlineTime
  ( OnlineTimeResult (..),
    computeDriverOnlineTime,
    computeManyDriversOnlineTime,
    refreshDriverOnlineTimeWithIntervals,
    pingOnlineIntervalsForPeriodKey,
    unionCampaignPeriodIntervalsStored,
    setOnlinePingWatermark,
    resolveDateWindow,
    defaultMaxGapSeconds,
  )
where

import Data.Bifunctor (bimap)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Time as Time
import qualified Domain.Types.Person as DP
import qualified Environment
import Kernel.Prelude
import qualified Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Error (GenericError (InternalError))
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.IncentiveJourney.Period as Period
import qualified Lib.IncentiveJourney.Window as Window
import qualified Storage.Clickhouse.DriverEdaKafka as CHDriverEda

-- | Neutral domain result; each handler maps it into its own API response type.
data OnlineTimeResult = OnlineTimeResult
  { onlineSeconds :: Int,
    onlineHours :: Double,
    onRideSeconds :: Int,
    excludedGapSeconds :: Int,
    pingCount :: Int,
    firstPingAt :: Maybe UTCTime,
    lastPingAt :: Maybe UTCTime,
    -- | When the refresh last recomputed this value (Nothing outside the refresh cache).
    lastUpdatedAt :: Maybe UTCTime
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

-- | Resolve a single (merchant-local) calendar date into the UTC window that covers it.
-- Date defaults to the local "today". For the current day the window end is clamped to now.
-- Returns (local date, from, to, grace seconds, isToday).
resolveDateWindow ::
  Seconds -> -- timeDiffFromUtc
  UTCTime -> -- now
  Maybe Time.Day ->
  Maybe Int ->
  (Time.Day, UTCTime, UTCTime, Int, Bool)
resolveDateWindow timeDiffFromUtc now mbDate mbMaxGap =
  let tz = secondsToNominalDiffTime timeDiffFromUtc
      localToday = Time.utctDay (addUTCTime tz now)
      day = fromMaybe localToday mbDate
      isToday = day == localToday
      dayStart = addUTCTime (negate tz) (Time.UTCTime day 0)
      dayEnd = addUTCTime (negate tz) (Time.UTCTime (Time.addDays 1 day) 0)
      toDate = if isToday then min dayEnd now else dayEnd
      maxGapSeconds = max 0 (fromMaybe defaultMaxGapSeconds mbMaxGap)
   in (day, dayStart, toDate, maxGapSeconds, isToday)

-- | One driver, a UTC window.
computeDriverOnlineTime :: Id DP.Person -> UTCTime -> UTCTime -> Int -> Environment.Flow OnlineTimeResult
computeDriverOnlineTime driverId fromDate toDate maxGapSeconds = do
  rows <- CHDriverEda.findDriverStatusPings [cast driverId] fromDate toDate pingFetchLimit
  pure $ computeFromPings maxGapSeconds (map (\(_, ts, st) -> (ts, st)) rows)

-- | Closed-period settle → credited local intervals (for the Window timeBounds inside/outside
-- split; settle writes raise-only).
--
--   * Daily — one full-day CH fetch (≤1 day).
--   * Weekly / Monthly — no CH. Saarthi refresh already banked onlineMinutes into stats / ij:bm
--     for the live period; settle keeps that bag (@Nothing@ → Evaluate leaves currentMetrics).
--     A multi-day CH sweep at settle would be too heavy and is not the source of truth here.
--
-- Nothing on parse failure or no credited intervals, so settle keeps the banked bag; a CH error
-- on Daily just adds nothing for that day.
pingOnlineIntervalsForPeriodKey ::
  ( MonadFlow m,
    CH.HasClickhouseEnv CH.ATLAS_KAFKA m,
    Redis.HedisFlow m r
  ) =>
  Id DP.Person ->
  UTCTime -> -- cjm.startDate (local-naive)
  Text -> -- periodKey
  Seconds -> -- timeDiffFromUtc
  m (Maybe [(UTCTime, UTCTime)])
pingOnlineIntervalsForPeriodKey driverId _campaignStartDate periodKey timeDiffFromUtc
  -- Week/Month: rely on refresh-banked currentMetrics only (no CH).
  | not ("Day:" `T.isPrefixOf` periodKey) = pure Nothing
  | otherwise =
    case Period.periodInclusiveStartFromKey periodKey of
      Just startLocal -> do
        let tz = secondsToNominalDiffTime timeDiffFromUtc
            endLocalExclusive = addUTCTime (86400 :: NominalDiffTime) startLocal
            fromUtc = addUTCTime (negate tz) startLocal
            toUtc = addUTCTime (negate tz) endLocalExclusive
            clipToPeriod (s, e) =
              let s' = max s startLocal
                  e' = min e endLocalExclusive
               in if s' < e' then Just (s', e') else Nothing
        result <- try @_ @SomeException $ fetchDriverStatusPingsDayBounded [cast driverId] fromUtc toUtc
        let ivals = case result of
              Left _ -> []
              Right (samples, _) ->
                mapMaybe (clipToPeriod . bimap (addUTCTime tz) (addUTCTime tz)) $
                  creditedOnlineIntervalsUtc defaultMaxGapSeconds samples
        pure $ if null ivals then Nothing else Just ivals
      Nothing -> pure Nothing

-- | ClickHouse reads for online pings never span more than one UTC day of wall time.
-- Multi-day ranges are fetched as consecutive ≤86400s windows, then concatenated so gap math
-- still credits a stretch that crosses a chunk boundary.
fetchDriverStatusPingsDayBounded ::
  (MonadFlow m, CH.HasClickhouseEnv CH.ATLAS_KAFKA m) =>
  [Id DP.Person] ->
  UTCTime ->
  UTCTime ->
  m ([(UTCTime, Maybe CHDriverEda.Status)], Bool)
fetchDriverStatusPingsDayBounded driverIds from to = go [] True (dayBoundedUtcWindows from to)
  where
    go acc complete [] = pure (acc, complete)
    go acc complete ((wFrom, wTo) : rest) = do
      rows <- CHDriverEda.findDriverStatusPings driverIds wFrom wTo pingFetchLimit
      let samples = map (\(_, ts, st) -> (ts, st)) rows
          chunkComplete = length rows < pingFetchLimit
          acc' = acc <> samples
      if chunkComplete
        then go acc' (complete && chunkComplete) rest
        else -- Cap hit mid-day (ts ascending): stop so the caller can continue from the last ping.
          pure (acc', False)

-- | Consecutive half-open windows [from, to) each at most 24h long.
dayBoundedUtcWindows :: UTCTime -> UTCTime -> [(UTCTime, UTCTime)]
dayBoundedUtcWindows from to
  | from >= to = []
  | otherwise =
    let chunkEnd = min to (addUTCTime 86400 from)
     in (from, chunkEnd) : dayBoundedUtcWindows chunkEnd to

-- | Many drivers in a SINGLE ClickHouse query; rows are grouped by driver in-process and each
-- driver gets its own gap computation. Drivers with no pings in the window map to a zero result.
computeManyDriversOnlineTime :: [Id DP.Person] -> UTCTime -> UTCTime -> Int -> Environment.Flow (Map.Map (Id DP.Person) OnlineTimeResult)
computeManyDriversOnlineTime driverIds fromDate toDate maxGapSeconds
  | null driverIds = pure Map.empty
  | otherwise = do
    rows <- CHDriverEda.findDriverStatusPings (map cast driverIds) fromDate toDate bulkPingFetchLimit
    let grouped = foldr (\(d, ts, st) -> Map.insertWith (++) (cast d :: Id DP.Person) [(ts, st)]) Map.empty rows
    pure $ Map.fromList [(pid, computeFromPings maxGapSeconds (Map.findWithDefault [] pid grouped)) | pid <- driverIds]

-- | Saarthi /onlineTime/refresh → today's response totals + new credited local intervals for
-- the campaign sync. Past date: computed once, then frozen (no campaign intervals).
-- Today only: at most one CH read of today's window (from the ping watermark when it is still
-- today, else from local midnight). Missed earlier days are not backfilled here — Daily settle
-- recovers a closed day with its own one-day CH fetch; Weekly/Monthly keep whatever refresh
-- already banked. Cache, watermark and campaign credit use the default gap policy only.
-- The ping watermark advances only after the forked campaign sync stores the slice (or
-- immediately when there is nothing to sync).
-- Caller supplies timeDiffFromUtc + now (no config/clock fetch here).
--
-- Campaign slice: (new local intervals, Maybe watermark UTC to set after a successful sync).
-- When intervals are empty the watermark is set on this thread.
refreshDriverOnlineTimeWithIntervals ::
  Id DP.Person ->
  Maybe Time.Day ->
  Maybe Int ->
  Seconds -> -- timeDiffFromUtc (intervals in merchant-local time)
  UTCTime -> -- now
  Environment.Flow (Time.Day, OnlineTimeResult, Maybe ([(UTCTime, UTCTime)], Maybe UTCTime), Bool)
refreshDriverOnlineTimeWithIntervals driverId mbDate mbMaxGap timeDiffFromUtc now = do
  let (day, fromDate, toDate, maxGapSeconds, isToday) = resolveDateWindow timeDiffFromUtc now mbDate mbMaxGap
      tz = secondsToNominalDiffTime timeDiffFromUtc
      toLocal = bimap (addUTCTime tz) (addUTCTime tz)
      fetchSamples from to
        | from >= to = pure ([], True)
        | otherwise = fetchDriverStatusPingsDayBounded [cast driverId] from to
  if maxGapSeconds /= defaultMaxGapSeconds
    then do
      -- Custom maxGapSeconds (request body): one-off totals for the response only. Never reads
      -- or writes the cache / watermark and never feeds campaign credit.
      (samples, _) <- fetchSamples fromDate toDate
      pure (day, (computeFromPings maxGapSeconds samples) {lastUpdatedAt = Just now}, Nothing, isToday)
    else do
      mbCached <- getRealOnlineResult driverId day
      if not isToday
        then case mbCached of
          Just cached -> pure (day, cached, Nothing, False)
          Nothing -> do
            (samples, _) <- fetchSamples fromDate toDate
            let result = (computeFromPings maxGapSeconds samples) {lastUpdatedAt = Just now}
            cacheRealOnlineResult driverId day result
            pure (day, result, Nothing, False)
        else do
          mbWatermark <- getOnlinePingWatermark driverId
          let cachedLastPing = mbCached >>= (.lastPingAt)
              -- Only continue from the watermark when it is still inside today; an older
              -- watermark means earlier days were missed — leave them missed.
              continuesToday =
                isJust cachedLastPing
                  && maybe False (>= fromDate) mbWatermark
                  && mbWatermark == cachedLastPing
              sliceFrom = case mbWatermark of
                Just watermark | continuesToday -> watermark
                _ -> fromDate
          -- Slice starts AT the watermark ping so the seam gap is counted exactly once.
          (samples, _) <- fetchSamples sliceFrom toDate
          let todaySamples = filter ((>= fromDate) . fst) samples
              sliceIvals = creditedOnlineIntervalsUtc maxGapSeconds samples
              todayBase = if continuesToday && Just sliceFrom == cachedLastPing then mbCached else Nothing
              todayComputed = computeFromPings maxGapSeconds todaySamples
              result = (maybe todayComputed (`mergeResults` todayComputed) todayBase) {lastUpdatedAt = Just now}
              mbLastPing = fst <$> listToMaybe (reverse samples)
              mbWatermarkAfterSync = if null sliceIvals then Nothing else mbLastPing
          cacheRealOnlineResult driverId day result
          when (null sliceIvals) $ whenJust mbLastPing $ setOnlinePingWatermark driverId
          pure (day, result, Just (map toLocal sliceIvals, mbWatermarkAfterSync), True)

-- | Extend the cached running total with an incremental slice fetched from the cached watermark
-- (inclusive): the watermark ping itself was already counted, hence (slicePingCount - 1).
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
          lastPingAt = maybe cached.lastPingAt Just slice.lastPingAt,
          lastUpdatedAt = cached.lastUpdatedAt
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
          lastPingAt = case samples of [] -> Nothing; xs -> Just (fst (last xs)),
          lastUpdatedAt = Nothing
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

-- Redis cache for dashboard/UI refresh totals (and frozen past-date reads). Separate from
-- toggle-based DriverStats/DailyStats.onlineDuration. Campaign onlineMinutes banking/settle
-- read the ping stream directly — they do not depend on this cache alone.

realOnlineKeyExpiry :: Redis.ExpirationTime
realOnlineKeyExpiry = 604800 -- 7 days

mkRealOnlineKey :: Id DP.Person -> Time.Day -> Text
mkRealOnlineKey driverId day = "driver-offer:RealOnlineHours:{" <> driverId.getId <> "}:" <> show day

cacheRealOnlineResult :: Id DP.Person -> Time.Day -> OnlineTimeResult -> Environment.Flow ()
cacheRealOnlineResult driverId day res =
  Redis.setExp (mkRealOnlineKey driverId day) res realOnlineKeyExpiry

getRealOnlineResult :: Id DP.Person -> Time.Day -> Environment.Flow (Maybe OnlineTimeResult)
getRealOnlineResult driverId day = Redis.safeGet (mkRealOnlineKey driverId day)

-- Last ping fetched by any refresh (UTC), across days: the next refresh fetches only after it.

mkOnlinePingWatermarkKey :: Id DP.Person -> Text
mkOnlinePingWatermarkKey driverId = "driver-offer:OnlinePingWatermark:{" <> driverId.getId <> "}"

getOnlinePingWatermark :: Redis.HedisFlow m r => Id DP.Person -> m (Maybe UTCTime)
getOnlinePingWatermark driverId = Redis.safeGet (mkOnlinePingWatermarkKey driverId)

setOnlinePingWatermark :: Redis.HedisFlow m r => Id DP.Person -> UTCTime -> m ()
setOnlinePingWatermark driverId ts = Redis.setExp (mkOnlinePingWatermarkKey driverId) ts campaignIntervalsKeyExpiry

-- | Campaign period's credited local intervals so far (merged), keyed by its period key
-- (Day:/Week:/Month:…). Refresh unions only new pings in and recomputes minutes from the
-- union: a repeated slice changes nothing, and minutes are floored per continuous stretch
-- (adding per-refresh deltas would lose up to a minute at every refresh seam).
-- Stored as a Redis set (SADD is atomic); merged on read. The same key string can name different
-- windows for different campaigns (Month: anchors clamp to month end), so the result is clipped
-- to this campaign's own period window.
-- Throws when the new intervals did not reach Redis (sAddExp only logs a failed write), so the
-- sync fails and leaves the watermark unmoved instead of the next refresh skipping those pings.
unionCampaignPeriodIntervalsStored ::
  Redis.HedisFlow m r =>
  Id DP.Person ->
  UTCTime ->
  Text ->
  [(UTCTime, UTCTime)] ->
  m [(UTCTime, UTCTime)]
unionCampaignPeriodIntervalsStored driverId campaignStartDate periodKey newIvals = do
  (stored, ivals) <- unionCampaignPeriodIntervalsChecked driverId campaignStartDate periodKey newIvals
  unless stored $
    throwError $ InternalError ("Campaign online intervals not stored for " <> periodKey)
  pure ivals

-- | (new intervals are in the stored set, clipped union).
unionCampaignPeriodIntervalsChecked ::
  Redis.HedisFlow m r =>
  Id DP.Person ->
  UTCTime ->
  Text ->
  [(UTCTime, UTCTime)] ->
  m (Bool, [(UTCTime, UTCTime)])
unionCampaignPeriodIntervalsChecked driverId campaignStartDate periodKey newIvals = do
  let mbStart = Period.periodInclusiveStartFromKey periodKey
      -- Merged before storing: one member per continuous stretch, not per ping gap.
      newMerged = Window.mergeTouchingIntervals newIvals
  unless (null newMerged) $
    Redis.sAddExp (mkCampaignIntervalsKey driverId periodKey) newMerged campaignIntervalsKeyExpiry
  -- newMerged is unioned in locally too: sAddExp only logs a failed write.
  stored <- Redis.sMembers (mkCampaignIntervalsKey driverId periodKey)
  let storedMerged = Window.mergeTouchingIntervals stored
      merged = Window.mergeTouchingIntervals (stored <> newMerged)
      clipped = case (mbStart, Period.periodExclusiveEndFromKeyForCampaign campaignStartDate periodKey) of
        (Just startLocal, Just endLocalExclusive) ->
          mapMaybe
            ( \(s, e) ->
                let s' = max s startLocal
                    e' = min e endLocalExclusive
                 in if s' < e' then Just (s', e') else Nothing
            )
            merged
        _ -> merged
  pure (merged == storedMerged, clipped)

mkCampaignIntervalsKey :: Id DP.Person -> Text -> Text
mkCampaignIntervalsKey driverId periodKey = "driver-offer:CampaignOnlineIntervalSet:{" <> driverId.getId <> "}:" <> periodKey

campaignIntervalsKeyExpiry :: Redis.ExpirationTime
campaignIntervalsKeyExpiry = 3024000 -- 35 days (covers a monthly period)
