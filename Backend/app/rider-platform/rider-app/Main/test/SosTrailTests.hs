module SosTrailTests (tests) where

import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import SharedLogic.SosLocationTracking
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

-- | At most 6 points, the newest 2 untouched.
thin :: [Int] -> [Int]
thin = thinSosTrail 6 2

t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 12 1) 36000

-- | A point @sec@ seconds after 't0' and @north@ degrees of latitude away; 0.0001 is about 11 m.
pointAt :: Int -> Double -> SosLocationData
pointAt sec north = SosLocationData {lat = 12.9 + north, lon = 77.6, timestamp = addUTCTime (fromIntegral sec) t0, accuracy = Nothing}

tests :: TestTree
tests =
  testGroup
    "SOS location trail"
    [ testCase "a trail at the limit is left alone" $
        thin [1 .. 6] @?= [1 .. 6],
      testCase "over the limit: first and newest stay, every second point between them goes" $
        thin [1 .. 7] @?= [1, 2, 4, 6, 7],
      testCase "an odd number of points between keeps both ends of that stretch" $
        thin [1 .. 8] @?= [1, 2, 4, 6, 7, 8],
      testCase "thinning again and again stays within the limit, in order, with the first and newest points" $
        let trail = foldl (\points next -> thin (points ++ [next])) [] [1 .. 100]
         in (length trail <= 6, and (zipWith (<) trail (drop 1 trail)), take 1 trail, drop (length trail - 2) trail)
              @?= (True, True, [1], [99, 100]),
      testCase "with nothing between the first and the newest, nothing is removed" $
        thinSosTrail 2 5 [1 .. 4 :: Int] @?= [1 .. 4],
      testCase "the real limits turn 2001 points into 1251" $
        let thinned = thinSosTrail sosTrailMaxPoints sosTrailKeepNewestPoints [1 .. 2001 :: Int]
         in (length thinned, take 3 thinned, drop (length thinned - 500) thinned)
              @?= (1251, [1, 2, 4], [1502 .. 2001]),
      testCase "the first point is saved" $
        shouldSaveSosTrailPoint Nothing (pointAt 0 0) @?= True,
      testCase "soon and close is skipped" $
        shouldSaveSosTrailPoint (Just (pointAt 0 0)) (pointAt 10 0.00005) @?= False,
      testCase "30 s is enough without movement" $
        shouldSaveSosTrailPoint (Just (pointAt 0 0)) (pointAt 30 0) @?= True,
      testCase "15 m is enough without waiting" $
        shouldSaveSosTrailPoint (Just (pointAt 0 0)) (pointAt 5 0.0002) @?= True
    ]
