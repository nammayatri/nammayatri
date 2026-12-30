module LoginLimit.Counters
  ( LimitUsage (..),
    phoneHashText,
    readPhoneLimit,
    resetPhoneLimit,
    readOtpLimit,
    resetOtpLimit,
  )
where

import qualified Data.Aeson as A
import Kernel.External.Encryption (DbHash)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.SlidingWindowCounters as SWT
import Kernel.Types.SlidingWindowLimiter (APIRateLimitOptions (..))
import Kernel.Utils.Common
import qualified Kernel.Utils.SlidingWindowCounters as SWC
import Kernel.Utils.SlidingWindowLimiter (slidingWindowLimiterPure)

data LimitUsage = LimitUsage
  { used :: Int,
    maxAllowed :: Int,
    blocked :: Bool,
    resetsAt :: Maybe UTCTime,
    periodType :: Maybe SWT.PeriodType,
    periodValue :: Int
  }

phoneHashText :: DbHash -> Maybe Text
phoneHashText hash = case A.toJSON hash of
  A.String text -> Just text
  _ -> Nothing

readPhoneBuckets :: (CacheFlow m r, MonadFlow m) => Text -> SWT.SlidingWindowOptions -> m [Integer]
readPhoneBuckets key window = Redis.withNonCriticalCrossAppRedis $ do
  values <- SWC.getCurrentWindowValuesWithTime key window
  pure $ map (\(_, value) -> fromMaybe 0 value) (values :: [(UTCTime, Maybe Integer)])

readPhoneLimit :: (CacheFlow m r, MonadFlow m) => Text -> SWT.SlidingWindowOptions -> Int -> m LimitUsage
readPhoneLimit key window threshold = do
  localBuckets <- readPhoneBuckets key window
  peerBuckets <- Redis.runOnAllPeerRedis "loginLimitPhoneRead" (readPhoneBuckets key window)
  now <- getCurrentTime
  let buckets = foldl' (\best other -> if sum other > sum best then other else best) localBuckets peerBuckets
      total = fromIntegral (sum buckets) :: Int
      isBlocked = total >= threshold
      periods = fromIntegral window.period :: Int
      boundaries = iterate (SWC.incrementPeriod window.periodType) now
      periodsToWait = find (\k -> sum (take (periods - k) buckets) < fromIntegral threshold) [1 .. periods]
  pure
    LimitUsage
      { used = total,
        maxAllowed = threshold,
        blocked = isBlocked,
        resetsAt = if isBlocked then periodsToWait >>= \k -> listToMaybe (drop k boundaries) else Nothing,
        periodType = Just window.periodType,
        periodValue = periods
      }

resetPhoneLimit :: (CacheFlow m r, MonadFlow m) => Text -> SWT.SlidingWindowOptions -> m ()
resetPhoneLimit key window =
  Redis.runInMultiCloudRedisWrite . Redis.withNonCriticalCrossAppRedis $ do
    SWC.deleteCurrentWindowValues key window
    Redis.del (key <> "-sliding-window-result")

readOtpHits :: (CacheFlow m r, MonadFlow m) => Text -> m [Integer]
readOtpHits key = fromMaybe [] <$> Redis.get key

readOtpLimit :: (CacheFlow m r, MonadFlow m) => Text -> APIRateLimitOptions -> m LimitUsage
readOtpLimit key options = do
  localHits <- readOtpHits key
  peerHits <- Redis.runOnAllPeerRedis "loginLimitOtpRead" (readOtpHits key)
  now <- getCurrentTime
  let allows hits threshold = snd (slidingWindowLimiterPure now hits threshold options.limitResetTimeInSec)
      usedIn hits = length (filter (not . allows hits) [1 .. options.limit])
      total = foldl' max (usedIn localHits) (map usedIn peerHits)
  pure
    LimitUsage
      { used = total,
        maxAllowed = options.limit,
        blocked = total >= options.limit,
        resetsAt = Nothing,
        periodType = Nothing,
        periodValue = options.limitResetTimeInSec
      }

resetOtpLimit :: (CacheFlow m r, MonadFlow m) => Text -> m ()
resetOtpLimit key = Redis.runInMultiCloudRedisWrite (Redis.del key)
