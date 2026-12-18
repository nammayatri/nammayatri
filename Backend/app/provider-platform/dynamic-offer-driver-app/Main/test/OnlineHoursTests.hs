{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | /driver/onlineHours: the LTS per-day hash (total + local-hour buckets) becomes hour intervals,
-- and a campaign's hour-aligned timeBounds count exactly the buckets inside them.
module OnlineHoursTests (tests) where

import Data.Aeson (Value (..), toJSON)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Time (TimeOfDay (..), UTCTime (..), fromGregorian)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import qualified "mobility-core" Kernel.Types.TimeBound as TB
import qualified "incentive-journey" Lib.IncentiveJourney as IJ
import SharedLogic.DriverOnlineHours (LtsDayOnlineTime (..), hourBucketIntervals, parseLtsDayOnlineTime)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

ltsHash :: [(Text, Value)]
ltsHash =
  [ ("online_secs", Number 1830),
    ("hours", toJSON ([0, 0, 0, 0, 0, 0, 0, 300, 1200, 330] <> replicate 14 (0 :: Int))),
    ("last_updated_at", Number 1797478530),
    ("unknown", String "ignored")
  ]

tests :: TestTree
tests =
  testGroup
    "OnlineHours"
    [ testCase "reads total, non-empty hour slots and last update; ignores other fields" $
        parseLtsDayOnlineTime ltsHash
          @?= LtsDayOnlineTime
            { onlineSeconds = 1830,
              hourlySeconds = Map.fromList [(7, 300), (8, 1200), (9, 330)],
              lastUpdatedAt = Just (posixSecondsToUTCTime 1797478530)
            },
      testCase "a malformed hours field reads as no hour buckets" $
        hourlySeconds (parseLtsDayOnlineTime [("online_secs", Number 60), ("hours", String "oops")]) @?= Map.empty,
      testCase "a missing key is a day with no online time" $
        parseLtsDayOnlineTime [] @?= LtsDayOnlineTime {onlineSeconds = 0, hourlySeconds = Map.empty, lastUpdatedAt = Nothing},
      testCase "each hour bucket becomes one interval from the top of its hour" $
        hourBucketIntervals today (Map.fromList [(8, 1200), (9, 0), (23, 4000)])
          @?= [ (at 8 0, at 8 20),
                (at 23 0, UTCTime (fromGregorian 2026 12 18) 0)
              ],
      testCase "an hour-aligned timeBound counts only the buckets inside it" $
        IJ.onlineMinutesInsideOutsideIntervals (Just morningPeak) intervals @?= (20, 10),
      testCase "no timeBound counts the whole day as inside" $
        IJ.onlineMinutesInsideOutsideIntervals Nothing intervals @?= (30, 0)
    ]
  where
    today = fromGregorian 2026 12 17
    at h m = UTCTime today (fromIntegral (h * 3600 + m * 60 :: Int))
    intervals = hourBucketIntervals today (Map.fromList [(7, 300), (8, 1200), (9, 330)])
    morningPeak = TB.BoundedByDay [(today, [(TimeOfDay 8 0 0, TimeOfDay 9 0 0)])]
