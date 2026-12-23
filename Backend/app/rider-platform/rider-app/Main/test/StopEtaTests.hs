{-# LANGUAGE PackageImports #-}

-- | The pickup ETA push rules (SharedLogic.SharedRoute.StopEta).
module StopEtaTests (tests) where

import "mobility-core" Kernel.Prelude
import qualified "rider-app" SharedLogic.SharedRoute.StopEta as E
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "StopEta"
    [ testCase "each stop's ETA adds the drives so far and the wait at each stop before it" $
        E.stopEtas 60 [300, 120, 240] @?= [300, 480, 780],
      testCase "no stops, no ETAs" $
        E.stopEtas 60 [] @?= [],
      testCase "the route ends at its last pickup" $ do
        E.upToLast even [1, 2, 3, 4, 5 :: Int] @?= [1, 2, 3, 4]
        E.upToLast even [1, 3 :: Int] @?= [],
      testCase "nothing is pushed above every threshold" $
        E.thresholdDue [15, 10, 5] Nothing (16 * 60) @?= Nothing,
      testCase "the lowest threshold crossed is pushed" $ do
        E.thresholdDue [15, 10, 5] Nothing (12 * 60) @?= Just 15
        E.thresholdDue [15, 10, 5] Nothing (7 * 60) @?= Just 10
        E.thresholdDue [5, 15, 10] Nothing (3 * 60) @?= Just 5,
      testCase "a threshold is pushed once, and not again when the ETA goes back up" $ do
        E.thresholdDue [15, 10, 5] (Just 10) (8 * 60) @?= Nothing
        E.thresholdDue [15, 10, 5] (Just 10) (14 * 60) @?= Nothing
        E.thresholdDue [15, 10, 5] (Just 10) (4 * 60) @?= Just 5,
      testCase "the ETA is rounded up to whole minutes, at least 1" $
        map E.etaMinutes [0, 30, 60, 61, 479] @?= [1, 1, 1, 2, 8]
    ]
