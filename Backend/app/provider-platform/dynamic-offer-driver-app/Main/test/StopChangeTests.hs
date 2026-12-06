{-# LANGUAGE PackageImports #-}

-- | Which requested stops the BPP treats as stops the driver already reached: only the last reached stops, in
-- the order reached, at the start of the BAP's list (sent because it hadn't heard yet that they were reached).
-- And the stops a ride gets when the driver accepts: those reached by then, then the request's stops to reach.
module StopChangeTests (tests) where

import "dynamic-offer-driver-app" SharedLogic.LocationMapping (dropStaleReachedStops, stopsOnAccept)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Prelude

tests :: TestTree
tests =
  testGroup
    "stop change"
    [staleReachedStops, onAccept]

staleReachedStops :: TestTree
staleReachedStops =
  testGroup
    "stale reached stops"
    [ testCase "nothing reached: the list is kept" $
        drop' [] "BC" @?= "BC",
      testCase "no reached stop in the list: the list is kept" $
        drop' "A" "BC" @?= "BC",
      testCase "the BAP hasn't heard the last stop was reached: it's dropped" $
        drop' "A" "ABC" @?= "BC",
      testCase "the BAP hasn't heard either reached stop: both are dropped" $
        drop' "AB" "ABC" @?= "C",
      testCase "the BAP heard about A, not B: only B is dropped" $
        drop' "AB" "BC" @?= "C",
      testCase "going back to a reached stop later in the list keeps it" $
        drop' "A" "BA" @?= "BA",
      testCase "an earlier reached stop first, without the last one, is a new stop" $
        drop' "AB" "AC" @?= "AC",
      testCase "reached stops out of order are new stops" $
        drop' "AB" "BAC" @?= "AC",
      testCase "only the reached stops: the list becomes empty" $
        drop' "AB" "AB" @?= ""
    ]
  where
    drop' :: String -> String -> String
    drop' = dropStaleReachedStops (==)

-- | A stop is (location id, spot). The request's stops still to reach have new location ids; reached stops kept
-- in it keep theirs.
onAccept :: TestTree
onAccept =
  testGroup
    "stops on accept"
    [ testCase "nothing reached since the preview: the request's list" $
        accept [('a', 'A')] [('a', 'A'), ('x', 'B')] @?= [('a', 'A'), ('x', 'B')],
      testCase "nothing reached at all: the request's list" $
        accept [] [('x', 'A'), ('y', 'B')] @?= [('x', 'A'), ('y', 'B')],
      testCase "a stop reached while the driver answered keeps its location and isn't visited again" $
        accept [('a', 'A')] [('x', 'A'), ('y', 'B')] @?= [('a', 'A'), ('y', 'B')],
      testCase "a reached stop the rider removed stays" $
        accept [('a', 'A')] [('y', 'B')] @?= [('a', 'A'), ('y', 'B')],
      testCase "going back to the reached spot later in the list is kept" $
        accept [('a', 'A')] [('y', 'B'), ('z', 'A')] @?= [('a', 'A'), ('y', 'B'), ('z', 'A')],
      testCase "one reached before the preview and one while answering" $
        accept [('a', 'A'), ('b', 'B')] [('a', 'A'), ('x', 'B'), ('y', 'C')] @?= [('a', 'A'), ('b', 'B'), ('y', 'C')],
      testCase "the rider removed every stop after one was reached while answering" $
        accept [('a', 'A')] [] @?= [('a', 'A')]
    ]
  where
    accept :: [(Char, Char)] -> [(Char, Char)] -> [(Char, Char)]
    accept = stopsOnAccept (\a b -> fst a == fst b) (\a b -> snd a == snd b)
