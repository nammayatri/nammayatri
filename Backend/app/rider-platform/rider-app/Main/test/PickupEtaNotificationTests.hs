{-# LANGUAGE PackageImports #-}

-- | The pickup ETA notification rules (SharedLogic.PickupEtaNotification).
module PickupEtaNotificationTests (tests) where

import qualified "beckn-spec" Domain.Types.Trip as Trip
import "mobility-core" Kernel.Prelude
import qualified "rider-app" SharedLogic.PickupEtaNotification as E
import qualified "rider-app" Storage.ConfigPilot.Config.RideRelatedNotificationConfig as RN
import Test.Tasty
import Test.Tasty.HUnit

-- a config row: its trip category and a tag to tell rows apart
data Row = Row {tripCategory :: Maybe Trip.TripCategory, tag :: Int}

tests :: TestTree
tests =
  testGroup
    "PickupEtaNotification"
    [ testCase "each stop's ETA adds the drives so far and the wait at each stop before it" $
        E.stopEtas 60 [300, 120, 240] @?= [300, 480, 780],
      testCase "no stops, no ETAs" $
        E.stopEtas 60 [] @?= [],
      testCase "the route ends at its last pickup" $ do
        E.upToLast even [1, 2, 3, 4, 5 :: Int] @?= [1, 2, 3, 4]
        E.upToLast even [1, 3 :: Int] @?= [],
      testCase "nothing is pushed above every threshold" $
        E.thresholdDue [900, 600, 300] Nothing 960 @?= Nothing,
      testCase "the lowest threshold crossed is pushed" $ do
        E.thresholdDue [900, 600, 300] Nothing 720 @?= Just 900
        E.thresholdDue [900, 600, 300] Nothing 420 @?= Just 600
        E.thresholdDue [300, 900, 600] Nothing 180 @?= Just 300,
      testCase "a threshold is pushed once, and not again when the ETA goes back up" $ do
        E.thresholdDue [900, 600, 300] (Just 600) 480 @?= Nothing
        E.thresholdDue [900, 600, 300] (Just 600) 840 @?= Nothing
        E.thresholdDue [900, 600, 300] (Just 600) 240 @?= Just 300,
      testCase "the trip category's rows replace the rows without one" $
        map (.tag) (RN.forTripCategory staticOffer [Row Nothing 1, Row staticOffer 2, Row dynamicOffer 3]) @?= [2],
      testCase "a trip category with no rows of its own gets the rows without one" $
        map (.tag) (RN.forTripCategory staticOffer [Row Nothing 1, Row dynamicOffer 3]) @?= [1],
      testCase "no trip category gets every row" $
        map (.tag) (RN.forTripCategory Nothing [Row Nothing 1, Row dynamicOffer 3]) @?= [1, 3],
      testCase "the ETA is rounded up to whole minutes, at least 1" $
        map E.etaMinutes [0, 30, 60, 61, 479] @?= [1, 1, 1, 2, 8],
      testCase "the ETA in minutes replaces every {#eta#} in the title and body" $ do
        E.fillEta 479 ("Shuttle in {#eta#} min", "About {#eta#} mins ({#eta#})") @?= ("Shuttle in 8 min", "About 8 mins (8)")
        E.fillEta 479 ("No placeholder", "") @?= ("No placeholder", "")
    ]
  where
    staticOffer = Just (Trip.OneWay Trip.OneWayOnDemandStaticOffer)
    dynamicOffer = Just (Trip.OneWay Trip.OneWayOnDemandDynamicOffer)
