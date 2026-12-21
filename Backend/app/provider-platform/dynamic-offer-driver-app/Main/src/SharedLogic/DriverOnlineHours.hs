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
    getLtsDayOnlineTimeIfPresent,
    parseLtsDayOnlineTime,
    hourBucketIntervals,
    ltsHoursMissing,
    unionLtsPeriodIntervalsStored,
    ltsOnlineIntervalsForClosedPeriod,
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
import Kernel.Storage.Hedis.Config (HedisFlow, HedisLTSFlowEnv)
import Kernel.Types.Error (GenericError (InternalError))
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.IncentiveJourney.Period as Period
import qualified Lib.IncentiveJourney.Window as Window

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
  parseLtsDayOnlineTime <$> readLtsDayHash merchantId driverId day

-- | Nothing when the LTS day key is absent. An empty hash is not treated as a zero day,
-- so a week/month fold can leave the stored row unchanged and retry while the key may still appear.
getLtsDayOnlineTimeIfPresent ::
  (MonadFlow m, Redis.HedisFlow m r, HedisLTSFlowEnv r) =>
  Id DM.Merchant ->
  Id DP.Person ->
  Time.Day ->
  m (Maybe LtsDayOnlineTime)
getLtsDayOnlineTimeIfPresent merchantId driverId day = do
  fields <- readLtsDayHash merchantId driverId day
  pure $ if null fields then Nothing else Just (parseLtsDayOnlineTime fields)

readLtsDayHash ::
  (Redis.HedisFlow m r, HedisLTSFlowEnv r) =>
  Id DM.Merchant ->
  Id DP.Person ->
  Time.Day ->
  m [(Text, Value)]
readLtsDayHash merchantId driverId day =
  Redis.withLTSRedis (Redis.withCrossAppRedis (Redis.hGetAll key))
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

-- | LTS wrote a day total but the hour array did not parse. Campaign sync needs the
-- hour split for inside/outside, so this is not a usable day.
ltsHoursMissing :: LtsDayOnlineTime -> Bool
ltsHoursMissing dayOnline = dayOnline.onlineSeconds > 0 && Map.null dayOnline.hourlySeconds

-- | Union today's LTS hour intervals into this driver's LTS-only period set.
-- Separate from the ClickHouse ping set so hour-start buckets never merge with
-- precise ping gaps (that merge would count the same minutes twice).
-- A later call whose hour totals grew lengthens the stored bucket; a repeat is a no-op.
-- Weekly / Monthly periods keep earlier days in the same set (35-day TTL).
unionLtsPeriodIntervalsStored ::
  (MonadFlow m, HedisFlow m r) =>
  Id DP.Person ->
  UTCTime ->
  Text ->
  [(UTCTime, UTCTime)] ->
  m [(UTCTime, UTCTime)]
unionLtsPeriodIntervalsStored driverId campaignStartDate periodKey newIvals = do
  let mbStart = Period.periodInclusiveStartFromKey periodKey
      newMerged = Window.mergeTouchingIntervals newIvals
      key = mkLtsCampaignIntervalsKey driverId periodKey
  unless (null newMerged) $
    Redis.sAddExp key newMerged ltsCampaignIntervalsKeyExpiry
  stored <- Redis.sMembers key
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
  unless (merged == storedMerged) $
    throwError $ InternalError ("LTS campaign online intervals not stored for " <> periodKey)
  pure clipped

-- | Daily closed-period settle source: that one LTS day key. Weekly / Monthly return
-- Nothing here; those rows are built by folding each closed day once, because LTS
-- keeps a day key for only 7 days and a month cannot be re-read at settle.
-- Nothing means no usable LTS day, so settle keeps the banked bag.
-- Intervals are absolute day totals, not a delta: settle writes them raise-only.
ltsOnlineIntervalsForClosedPeriod ::
  (MonadFlow m, Redis.HedisFlow m r, HedisLTSFlowEnv r) =>
  Id DM.Merchant ->
  Id DP.Person ->
  Text ->
  UTCTime ->
  m (Maybe [(UTCTime, UTCTime)])
ltsOnlineIntervalsForClosedPeriod merchantId driverId periodKey campaignStartDate
  | not ("Day:" `T.isPrefixOf` periodKey) = pure Nothing
  | otherwise =
    case (Period.periodInclusiveStartFromKey periodKey, Period.periodExclusiveEndFromKeyForCampaign campaignStartDate periodKey) of
      (Just startLocal, Just endLocalExclusive) -> do
        mbDay <- getLtsDayOnlineTimeIfPresent merchantId driverId (Time.utctDay startLocal)
        case mbDay of
          Nothing -> pure Nothing
          Just dayOnline
            | ltsHoursMissing dayOnline -> do
              logError $
                "LTS online hours missing hour buckets at settle driver="
                  <> driverId.getId
                  <> " day="
                  <> T.pack (Time.showGregorian (Time.utctDay startLocal))
              pure Nothing
            | otherwise ->
              let ivals =
                    mapMaybe
                      ( \(s, e) ->
                          let s' = max s (max startLocal campaignStartDate)
                              e' = min e endLocalExclusive
                           in if s' < e' then Just (s', e') else Nothing
                      )
                      (hourBucketIntervals (Time.utctDay startLocal) dayOnline.hourlySeconds)
               in pure $ if null ivals then Nothing else Just ivals
      _ -> pure Nothing

mkLtsCampaignIntervalsKey :: Id DP.Person -> Text -> Text
mkLtsCampaignIntervalsKey driverId periodKey =
  "driver-offer:LtsCampaignOnlineIntervalSet:{" <> driverId.getId <> "}:" <> periodKey

ltsCampaignIntervalsKeyExpiry :: Redis.ExpirationTime
ltsCampaignIntervalsKeyExpiry = 3024000 -- 35 days (covers a monthly period)
