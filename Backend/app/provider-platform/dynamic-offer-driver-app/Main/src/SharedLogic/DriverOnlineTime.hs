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
--   * pingOnlineIntervalsForPeriodKey - MG closed Daily period settle: credited local intervals
--
-- Campaign onlineMinutes come only from this ping stream: Saarthi refresh for the live period,
-- closed-period settle for payout (the ONLINE/OFFLINE toggle does not write them). It does not
-- replace toggle-based DriverStats/DailyStats.onlineDuration.
module SharedLogic.DriverOnlineTime
  ( OnlineTimeResult (..),
    computeDriverOnlineTime,
    computeManyDriversOnlineTime,
    refreshDriverOnlineTimeWithIntervals,
    pingOnlineIntervalsForPeriodKey,
    unionCampaignPeriodIntervalsStored,
    rewindOnlinePingWatermark,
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
-- split; settle writes raise-only). Daily: one full-day CH fetch. Week/Month: the refresh sync
-- already holds the period's intervals from its covered-from point up to the driver's last
-- fetched ping, so only the uncovered head (period start → covered-from, e.g. days before the
-- driver's first refresh) and the tail (last fetched ping → period end) are fetched — the whole
-- period only when the sync never covered it. Nothing on parse failure or no credited
-- intervals, so settle keeps the banked bag; a CH error just adds nothing for that range.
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
pingOnlineIntervalsForPeriodKey driverId campaignStartDate periodKey timeDiffFromUtc =
  case (Period.periodInclusiveStartFromKey periodKey, Period.periodExclusiveEndFromKeyForCampaign campaignStartDate periodKey) of
    (Just startLocal, Just endLocalExclusive)
      | endLocalExclusive > startLocal -> do
        let tz = secondsToNominalDiffTime timeDiffFromUtc
            fromUtc = addUTCTime (negate tz) startLocal
            toUtc = addUTCTime (negate tz) endLocalExclusive
            clipToPeriod (s, e) =
              let s' = max s startLocal
                  e' = min e endLocalExclusive
               in if s' < e' then Just (s', e') else Nothing
            -- (intervals, complete): incomplete on CH error or when the row cap was hit, so the
            -- range is not marked covered and a later settle reads it again.
            fetchLocal from to
              | from >= to = pure ([], True)
              | otherwise = do
                result <- try @_ @SomeException $ CHDriverEda.findDriverStatusPings [cast driverId] from to pingFetchLimit
                pure $ case result of
                  Left _ -> ([], False)
                  Right rows ->
                    ( mapMaybe (clipToPeriod . bimap (addUTCTime tz) (addUTCTime tz)) $
                        creditedOnlineIntervalsUtc defaultMaxGapSeconds (map (\(_, ts, st) -> (ts, st)) rows),
                      length rows < pingFetchLimit
                    )
        ivals <-
          if "Day:" `T.isPrefixOf` periodKey
            then fst <$> fetchLocal fromUtc toUtc
            else do
              mbCoveredFrom <- campaignPeriodCoveredFrom driverId periodKey
              mbWatermark <- getOnlinePingWatermark driverId
              -- One max gap past covered-from so the stretch crossing it is credited (overlap merges).
              let headTo = maybe toUtc (min toUtc . addUTCTime (fromIntegral defaultMaxGapSeconds - tz)) mbCoveredFrom
              (headIvals, headComplete) <- fetchLocal fromUtc headTo
              (tailIvals, _) <-
                if isJust mbCoveredFrom
                  then fetchLocal (maybe fromUtc (max fromUtc) mbWatermark) toUtc
                  else pure ([], True)
              unionCampaignPeriodIntervals
                driverId
                campaignStartDate
                periodKey
                (if headComplete then Just startLocal else Nothing)
                (headIvals <> tailIvals)
        pure $ if null ivals then Nothing else Just ivals
    _ -> pure Nothing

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
-- Today: incremental across days — only pings after the driver's ping watermark (last ping
-- fetched by any earlier refresh, possibly yesterday) are fetched, so the tail of a day the
-- driver did not refresh again is still picked up. Today's totals are extended from their
-- cache when it continues from the watermark; otherwise today is recomputed from its start.
-- The campaign gets the new slice: its local start (pings are covered from there on) and its
-- credited local intervals. Cache, watermark and campaign credit use the default gap policy only.
-- Caller supplies timeDiffFromUtc + now (no config/clock fetch here).
refreshDriverOnlineTimeWithIntervals ::
  Id DP.Person ->
  Maybe Time.Day ->
  Maybe Int ->
  Seconds -> -- timeDiffFromUtc (intervals in merchant-local time)
  UTCTime -> -- now
  Environment.Flow (Time.Day, OnlineTimeResult, Maybe (UTCTime, [(UTCTime, UTCTime)]), Bool)
refreshDriverOnlineTimeWithIntervals driverId mbDate mbMaxGap timeDiffFromUtc now = do
  let (day, fromDate, toDate, maxGapSeconds, isToday) = resolveDateWindow timeDiffFromUtc now mbDate mbMaxGap
      tz = secondsToNominalDiffTime timeDiffFromUtc
      toLocal = bimap (addUTCTime tz) (addUTCTime tz)
      fetchSamples from
        | from >= toDate = pure []
        | otherwise = do
          rows <- CHDriverEda.findDriverStatusPings [cast driverId] from toDate pingFetchLimit
          pure $ map (\(_, ts, st) -> (ts, st)) rows
  if maxGapSeconds /= defaultMaxGapSeconds
    then do
      -- Custom maxGapSeconds (request body): one-off totals for the response only. Never reads
      -- or writes the cache / watermark and never feeds campaign credit.
      samples <- fetchSamples fromDate
      pure (day, (computeFromPings maxGapSeconds samples) {lastUpdatedAt = Just now}, Nothing, isToday)
    else do
      mbCached <- getRealOnlineResult driverId day
      if not isToday
        then case mbCached of
          Just cached -> pure (day, cached, Nothing, False)
          Nothing -> do
            samples <- fetchSamples fromDate
            let result = (computeFromPings maxGapSeconds samples) {lastUpdatedAt = Just now}
            cacheRealOnlineResult driverId day result
            pure (day, result, Nothing, False)
        else do
          mbWatermark <- getOnlinePingWatermark driverId
          let cachedLastPing = mbCached >>= (.lastPingAt)
              continuesToday = isJust cachedLastPing && mbWatermark == cachedLastPing
              sliceFrom = case mbWatermark of
                Just watermark
                  | watermark < fromDate -> max (addUTCTime (negate maxCatchUp) fromDate) watermark
                  | continuesToday -> watermark
                _ -> fromDate
          -- Slice starts AT the watermark ping so the seam gap is counted exactly once.
          samples <- fetchSamples sliceFrom
          -- A long catch-up can hit the row cap (ts ascending) before reaching today: the campaign
          -- slice and watermark stop at the last fetched ping (the next refresh continues from it),
          -- and today's totals come from their own fetch so the response is not short.
          todaySamples <-
            if sliceFrom < fromDate && length samples >= pingFetchLimit
              then fetchSamples fromDate
              else pure $ filter ((>= fromDate) . fst) samples
          let sliceIvals = creditedOnlineIntervalsUtc maxGapSeconds samples
              todayBase = if continuesToday && Just sliceFrom == cachedLastPing then mbCached else Nothing
              todayComputed = computeFromPings maxGapSeconds todaySamples
              result = (maybe todayComputed (`mergeResults` todayComputed) todayBase) {lastUpdatedAt = Just now}
              campaignSlice = (addUTCTime tz sliceFrom, map toLocal sliceIvals)
          cacheRealOnlineResult driverId day result
          whenJust (fst <$> listToMaybe (reverse samples)) $ setOnlinePingWatermark driverId
          pure (day, result, Just campaignSlice, True)

-- | Longest catch-up after a driver has not refreshed for a while (covers a monthly period).
maxCatchUp :: NominalDiffTime
maxCatchUp = 31 * 86400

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

-- | After a failed campaign sync: move the watermark back (never forward) so the next refresh
-- re-fetches those pings. Replaying is harmless: the period union is idempotent, campaign
-- writes are raise-only, and today's totals recompute from midnight when the watermark no
-- longer matches their cache.
rewindOnlinePingWatermark :: Redis.HedisFlow m r => Id DP.Person -> UTCTime -> m ()
rewindOnlinePingWatermark driverId ts = do
  current <- getOnlinePingWatermark driverId
  when (maybe True (> ts) current) $ setOnlinePingWatermark driverId ts

-- | Campaign period's credited local intervals so far (merged), keyed by its period key
-- (Day:/Week:/Month:…). Refresh unions only new pings in and recomputes minutes from the
-- union: a repeated slice changes nothing, and minutes are floored per continuous stretch
-- (adding per-refresh deltas would lose up to a minute at every refresh seam).
-- Stored as a Redis set (SADD is atomic, so refresh and settle can add concurrently without
-- losing each other's intervals); merged on read. A zero-length member (t, t) marks "every
-- ping from t on is in the set" (slices are contiguous from there via the ping watermark);
-- merging drops it, so it never adds minutes.
-- The same key string can name different windows for different campaigns (Month: anchors
-- clamp to month end), so the result is clipped to this campaign's own period window.
-- Settle uses this lenient form: the new intervals count even if the write failed.
unionCampaignPeriodIntervals ::
  Redis.HedisFlow m r =>
  Id DP.Person ->
  UTCTime -> -- cjm.startDate (local-naive)
  Text -> -- periodKey
  Maybe UTCTime -> -- local point from which this delivery covers every ping (Nothing: unknown)
  [(UTCTime, UTCTime)] -> -- new local intervals inside that period
  m [(UTCTime, UTCTime)]
unionCampaignPeriodIntervals driverId campaignStartDate periodKey mbCoveredFrom newIvals =
  snd <$> unionCampaignPeriodIntervalsChecked driverId campaignStartDate periodKey mbCoveredFrom newIvals

-- | Refresh sync form: throws when the new intervals did not reach Redis (sAddExp only logs a
-- failed write), so the sync fails and rewinds the watermark instead of the next refresh
-- skipping pings the set never stored.
unionCampaignPeriodIntervalsStored ::
  Redis.HedisFlow m r =>
  Id DP.Person ->
  UTCTime ->
  Text ->
  Maybe UTCTime ->
  [(UTCTime, UTCTime)] ->
  m [(UTCTime, UTCTime)]
unionCampaignPeriodIntervalsStored driverId campaignStartDate periodKey mbCoveredFrom newIvals = do
  (stored, ivals) <- unionCampaignPeriodIntervalsChecked driverId campaignStartDate periodKey mbCoveredFrom newIvals
  unless stored $
    throwError $ InternalError ("Campaign online intervals not stored for " <> periodKey)
  pure ivals

-- | (new intervals are in the stored set, clipped union).
unionCampaignPeriodIntervalsChecked ::
  Redis.HedisFlow m r =>
  Id DP.Person ->
  UTCTime ->
  Text ->
  Maybe UTCTime ->
  [(UTCTime, UTCTime)] ->
  m (Bool, [(UTCTime, UTCTime)])
unionCampaignPeriodIntervalsChecked driverId campaignStartDate periodKey mbCoveredFrom newIvals = do
  let mbStart = Period.periodInclusiveStartFromKey periodKey
      marker = (\c -> let c' = maybe c (max c) mbStart in (c', c')) <$> mbCoveredFrom
      -- Merged before storing: one member per continuous stretch, not per ping gap.
      newMerged = Window.mergeTouchingIntervals newIvals
      members = maybeToList marker <> newMerged
  unless (null members) $
    Redis.sAddExp (mkCampaignIntervalsKey driverId periodKey) members campaignIntervalsKeyExpiry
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

-- | Earliest local point from which the period's set holds every ping (see the marker above).
campaignPeriodCoveredFrom :: Redis.HedisFlow m r => Id DP.Person -> Text -> m (Maybe UTCTime)
campaignPeriodCoveredFrom driverId periodKey = do
  members <- Redis.sMembers (mkCampaignIntervalsKey driverId periodKey)
  pure $ case [s | (s, e) <- members, s == e] of
    [] -> Nothing
    markers -> Just (minimum markers)

mkCampaignIntervalsKey :: Id DP.Person -> Text -> Text
mkCampaignIntervalsKey driverId periodKey = "driver-offer:CampaignOnlineIntervalSet:{" <> driverId.getId <> "}:" <> periodKey

campaignIntervalsKeyExpiry :: Redis.ExpirationTime
campaignIntervalsKeyExpiry = 3024000 -- 35 days (covers a monthly period)
