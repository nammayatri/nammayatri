{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | /driver/onlineHours: the LTS per-day hash (total + local-hour buckets) becomes hour intervals,
-- and a campaign's hour-aligned timeBounds count exactly the buckets inside them.
-- Campaign writes are raise-only, and LTS hour buckets must not be merged with ClickHouse ping gaps.
module OnlineHoursTests (tests) where

import Data.Aeson (Value (..), toJSON)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Time (TimeOfDay (..), UTCTime (..), addDays, fromGregorian)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import qualified "mobility-core" Kernel.Types.TimeBound as TB
import qualified "incentive-journey" Lib.IncentiveJourney as IJ
import qualified "incentive-journey" Lib.IncentiveJourney.Evaluation as Evaluation
import SharedLogic.DriverOnlineHours (LtsDayOnlineTime (..), hourBucketIntervals, ltsHoursMissing, parseLtsDayOnlineTime)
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
      testCase "a day total with no hour buckets is not usable for campaign sync" $
        ltsHoursMissing (parseLtsDayOnlineTime [("online_secs", Number 60), ("hours", String "oops")]) @?= True,
      testCase "a missing key is a day with no online time" $
        parseLtsDayOnlineTime [] @?= LtsDayOnlineTime {onlineSeconds = 0, hourlySeconds = Map.empty, lastUpdatedAt = Nothing},
      testCase "a missing key is not treated as a broken hour array" $
        ltsHoursMissing (parseLtsDayOnlineTime []) @?= False,
      testCase "each hour bucket becomes one interval from the top of its hour" $
        hourBucketIntervals today (Map.fromList [(8, 1200), (9, 0), (23, 4000)])
          @?= [ (at 8 0, at 8 20),
                (at 23 0, UTCTime (fromGregorian 2026 12 18) 0)
              ],
      testCase "an hour-aligned timeBound counts only the buckets inside it" $
        IJ.onlineMinutesInsideOutsideIntervals (Just morningPeak) intervals @?= (20, 10),
      testCase "no timeBound counts the whole day as inside" $
        IJ.onlineMinutesInsideOutsideIntervals Nothing intervals @?= (30, 0),
      testCase "hour-aligned peaks are accepted; a half-hour peak is not" $ do
        IJ.timeBoundsHourAligned (Just morningPeak) @?= True
        IJ.timeBoundsHourAligned (Just halfHourPeak) @?= False
        IJ.timeBoundsHourAligned Nothing @?= True,
      testCase "a half-hour peak mis-counts an hour bucket placed at the top of the hour" $
        -- 20 minutes stored in hour 8 become 08:00-08:20, which sits outside 08:30-09:30.
        IJ.onlineMinutesInsideOutsideIntervals (Just halfHourPeak) (hourBucketIntervals today (Map.fromList [(8, 1200)]))
          @?= (0, 20),
      testCase "folding a second closed day unions that day; repeating the same day does not add it again" $
        let day1 = hourBucketIntervals today (Map.fromList [(8, 1200)])
            day2 = hourBucketIntervals (addDays 1 today) (Map.fromList [(8, 600)])
            once = IJ.mergeTouchingIntervals (day1 <> day2)
            twice = IJ.mergeTouchingIntervals (once <> day1)
         in IJ.onlineMinutesInsideOutsideIntervals Nothing twice @?= (30, 0),
      testCase "a later LTS read that grew the same hour lengthens the bucket instead of adding a second one" $
        IJ.mergeTouchingIntervals
          ( hourBucketIntervals today (Map.fromList [(8, 600)])
              <> hourBucketIntervals today (Map.fromList [(8, 1200)])
          )
          @?= [(at 8 0, at 8 20)],
      testCase "merging an LTS hour bucket with a ClickHouse ping gap overcounts, so the two sets stay separate" $
        -- 20 real minutes at 08:10-08:30, stored by LTS as 08:00-08:20, union to 30 minutes.
        IJ.onlineMinutesInsideOutsideIntervals
          Nothing
          (IJ.mergeTouchingIntervals (hourBucketIntervals today (Map.fromList [(8, 1200)]) <> [(at 8 10, at 8 30)]))
          @?= (30, 0),
      testCase "settle split of a full LTS day is the same minutes as the live sync, not a second add" $
        let dayIntervals = hourBucketIntervals today (Map.fromList [(7, 300), (8, 1200), (9, 330)])
            (ins, out) = IJ.onlineMinutesInsideOutsideIntervals (Just morningPeak) dayIntervals
            live = Evaluation.setMetricCountSplitInCurrentMetrics Nothing "onlineMinutes" ins out
            settledAgain = Evaluation.setMetricCountSplitInCurrentMetrics live "onlineMinutes" ins out
         in ( Evaluation.lookupOnlineMinutes Evaluation.AllDayMetrics settledAgain mempty,
              Evaluation.lookupOnlineMinutes Evaluation.InsideTimeboundMetrics settledAgain mempty
            )
              @?= (30, 20),
      testCase "raise-only stats write keeps the higher online minutes" $
        let firstWrite = Evaluation.setMetricCountSplitInCurrentMetrics Nothing "onlineMinutes" 20 10
            laterLower = Evaluation.setMetricCountSplitInCurrentMetrics firstWrite "onlineMinutes" 5 0
         in ( Evaluation.lookupOnlineMinutes Evaluation.AllDayMetrics laterLower mempty,
              Evaluation.lookupOnlineMinutes Evaluation.InsideTimeboundMetrics laterLower mempty
            )
              @?= (30, 20)
    ]
  where
    today = fromGregorian 2026 12 17
    at h m = UTCTime today (fromIntegral (h * 3600 + m * 60 :: Int))
    intervals = hourBucketIntervals today (Map.fromList [(7, 300), (8, 1200), (9, 330)])
    morningPeak = TB.BoundedByDay [(today, [(TimeOfDay 8 0 0, TimeOfDay 9 0 0)])]
    halfHourPeak = TB.BoundedByDay [(today, [(TimeOfDay 8 30 0, TimeOfDay 9 30 0)])]
