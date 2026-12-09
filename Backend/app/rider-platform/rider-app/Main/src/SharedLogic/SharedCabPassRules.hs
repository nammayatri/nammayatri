-- | Local-time helpers of the corporate shuttle, kept pure so they can be unit-tested
-- (test/SharedCabPassRulesTests.hs).
module SharedLogic.SharedCabPassRules
  ( localDay,
    localMidnightUtc,
    departureAt,
  )
where

import Data.Time (addUTCTime)
import qualified Data.Time as DT
import Kernel.Prelude
import Kernel.Types.Common (Seconds (..))

localDay :: Seconds -> UTCTime -> DT.Day
localDay timeDiff t = DT.utctDay $ addUTCTime (fromIntegral timeDiff.getSeconds) t

localMidnightUtc :: Seconds -> DT.Day -> UTCTime
localMidnightUtc timeDiff day = addUTCTime (negate $ fromIntegral timeDiff.getSeconds) (DT.UTCTime day 0)

-- | GTFS departure: seconds after local midnight of the service day (may exceed 24h for a late trip).
departureAt :: Seconds -> DT.Day -> Int -> UTCTime
departureAt timeDiff day secondsAfterMidnight = addUTCTime (fromIntegral secondsAfterMidnight) (localMidnightUtc timeDiff day)
