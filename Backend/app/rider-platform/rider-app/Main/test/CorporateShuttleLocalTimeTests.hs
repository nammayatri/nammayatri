{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | The corporate shuttle's local-time rules (SharedLogic.CorporateShuttle.TripRules): local day, local midnight and GTFS
-- departure times.
module CorporateShuttleLocalTimeTests (tests) where

import qualified Data.Time as DT
import "mobility-core" Kernel.Prelude
import "mobility-core" Kernel.Types.Common (Seconds (..))
import qualified "rider-app" SharedLogic.CorporateShuttle.TripRules as R
import Test.Tasty
import Test.Tasty.HUnit

ist :: Seconds
ist = Seconds 19800

day0, dayPrev :: DT.Day
day0 = DT.fromGregorian 2026 11 25
dayPrev = DT.addDays (-1) day0

-- | Local IST wall-clock time on a day, as UTC.
localAt :: DT.Day -> Int -> Int -> UTCTime
localAt day h m = R.departureAt ist day (h * 3600 + m * 60)

utc :: Integer -> Int -> Int -> Int -> Int -> UTCTime
utc y mo d h mi = DT.UTCTime (DT.fromGregorian y mo d) (fromIntegral (h * 3600 + mi * 60))

-- The 08:00 slot of day0.
dep :: UTCTime
dep = localAt day0 8 0

tests :: TestTree
tests =
  testGroup
    "Shuttle local-time rules"
    [ testGroup
        "time"
        [ testCase "IST midnight of a day is 18:30 UTC the day before" $
            R.localMidnightUtc ist day0 @?= utc 2026 11 24 18 30,
          testCase "08:00 IST departure is 02:30 UTC" $
            dep @?= utc 2026 11 25 2 30,
          testCase "GTFS time past 24h lands on the next calendar day" $
            R.departureAt ist day0 (25 * 3600 + 30 * 60) @?= utc 2026 11 25 20 0,
          testCase "00:30 IST belongs to the new local day" $
            R.localDay ist (utc 2026 11 24 19 0) @?= day0,
          testCase "23:59 IST still belongs to the old local day" $
            R.localDay ist (utc 2026 11 24 18 29) @?= dayPrev,
          testCase "a session can be finalised late, until its day ends" $
            [R.sessionOver ist now day0 dep | now <- [localAt day0 7 0, localAt day0 9 0, localAt day0 23 59, localAt day0 24 1]] @?= [False, False, False, True]
        ]
    ]
