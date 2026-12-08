{-# LANGUAGE PackageImports #-}

module StopDistanceTests (tests) where

import "rider-app" Domain.Action.UI.Booking (isNewPointTooClose)
import Kernel.External.Maps (LatLong (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

tests :: TestTree
tests =
  testGroup
    "Minimum distance between stops"
    [ testCase "a new stop about 22 m from the point before or after it is too close" $
        map check [[old 0, new 2, old 100], [old 0, new 98, old 100]] @?= [True, True],
      testCase "a new stop about 86 m away is fine" $
        check [old 0, new 7.74, old 100] @?= False,
      testCase "points already on the trip are never compared" $
        check [old 0, old 1, new 50, old 100] @?= False,
      testCase "going back to an earlier point with another stop in between is fine" $
        check [old 0, old 50, new 0, old 100] @?= False,
      testCase "two new stops next to each other are compared" $
        check [old 0, new 50, new 51, old 100] @?= True
    ]
  where
    check = isNewPointTooClose 40
    old = point False
    new = point True
    -- 0.0001 degrees of latitude is about 11 m
    point :: Bool -> Double -> (Bool, LatLong)
    point isNew steps = (isNew, LatLong (12.9 + steps * 0.0001) 77.6)
