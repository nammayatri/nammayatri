{-# LANGUAGE PackageImports #-}

-- | Which requested stops the BPP treats as stops the driver already reached: only the last reached stops, in
-- the order reached, at the start of the BAP's list (sent because it hadn't heard yet that they were reached).
-- And the stops a ride gets when the driver accepts: those reached by then, then the request's stops to reach.
-- And what the driver's push keeps of the locations, and the overlay it uses.
module StopChangeTests (tests) where

import Data.Aeson (Key, Result (..), Value, fromJSON, object, toJSON, (.=))
import qualified Data.Aeson.KeyMap as AKM
import qualified Data.Text as T
import "dynamic-offer-driver-app" SharedLogic.LocationMapping (StopChangeOverlayKey (..), dropStaleReachedStops, stopChangeOverlayKey, stopsOnAccept)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import "dynamic-offer-driver-app" Tools.Notifications (trimStopChangeLocations)
import Prelude

tests :: TestTree
tests =
  testGroup
    "stop change"
    [staleReachedStops, onAccept, pushLocations, overlayKeys]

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

pushLocations :: TestTree
pushLocations =
  testGroup
    "push locations"
    [ testCase "stops and the drop keep coordinates, fullAddress, area and areaCode" $
        trimmed [("stops", [full (Just "Richmond Town")])] @?= [("stops", [kept ["fullAddress" .= text "Rhenius Street", "area" .= text "Richmond Town", "areaCode" .= text "560025"]])],
      testCase "old stops keep coordinates and area" $
        trimmed [("oldStops", [full (Just "Richmond Town")])] @?= [("oldStops", [kept ["area" .= text "Richmond Town"]])],
      testCase "an empty area is left out" $
        trimmed [("oldStops", [full Nothing])] @?= [("oldStops", [kept []])],
      testCase "other fields are kept" $
        trimStopChangeLocations (AKM.fromList [("changeType", "STOPS"), ("destination", full Nothing)])
          @?= AKM.fromList [("changeType", "STOPS"), ("destination", kept ["fullAddress" .= text "Rhenius Street", "areaCode" .= text "560025"])]
    ]
  where
    trimmed :: [(Key, [Value])] -> [(Key, [Value])]
    trimmed lists = [(key, values) | (key, list) <- AKM.toList (trimStopChangeLocations (AKM.fromList [(key, toJSON values) | (key, values) <- lists])), Success values <- [fromJSON list]]
    full :: Maybe T.Text -> Value
    full area = object ["id" .= text "loc", "lat" .= (12.9 :: Double), "lon" .= (77.6 :: Double), "address" .= object ["fullAddress" .= text "Rhenius Street", "area" .= area, "areaCode" .= text "560025", "street" .= text "Street"]]
    kept address = object ["lat" .= (12.9 :: Double), "lon" .= (77.6 :: Double), "address" .= object address]
    text :: T.Text -> T.Text
    text = id

-- | The stops still to reach, before and after the change.
overlayKeys :: TestTree
overlayKeys =
  testGroup
    "overlay key"
    [ testCase (show old <> " to " <> show new) $ stopChangeOverlayKey (==) old new @?= key
      | (old, new, key) <-
          [ ("", "A", UPDATE_STOPS_FCM_STOP_ADDED),
            ("", "AB", UPDATE_STOPS_FCM_TWO_STOPS_ADDED),
            ("A", "AB", UPDATE_STOPS_FCM_TWO_STOPS_ADDED),
            ("A", "BA", UPDATE_STOPS_FCM_TWO_STOPS_ADDED),
            ("A", "B", UPDATE_STOPS_FCM_STOP_EDITED),
            ("AB", "AC", UPDATE_STOPS_FCM_STOP_EDITED),
            ("AB", "CB", UPDATE_STOPS_FCM_STOP_EDITED),
            ("AB", "BA", UPDATE_STOPS_FCM_STOPS_SWITCHED),
            ("A", "", UPDATE_STOPS_FCM_STOP_REMOVED),
            ("AB", "", UPDATE_STOPS_FCM_BOTH_STOPS_REMOVED),
            ("AB", "B", UPDATE_STOPS_FCM_FIRST_STOP_REMOVED),
            ("AB", "A", UPDATE_STOPS_FCM_SECOND_STOP_REMOVED),
            ("A", "A", UPDATE_STOPS_FCM),
            ("A", "BC", UPDATE_STOPS_FCM),
            ("AB", "C", UPDATE_STOPS_FCM),
            ("AB", "BC", UPDATE_STOPS_FCM),
            ("AB", "CD", UPDATE_STOPS_FCM),
            ("AB", "ABC", UPDATE_STOPS_FCM)
          ]
    ]
