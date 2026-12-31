{-# LANGUAGE PackageImports #-}

-- | The pickup ETA notification rules (SharedLogic.PickupEtaNotification), and the ETA they share with the rider's app
-- (SharedLogic.Ride): the waits at a run's stops, and how old a driver location may be.
module PickupEtaNotificationTests (tests) where

import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import qualified "beckn-spec" Domain.Types.Trip as Trip
import "mobility-core" Kernel.External.Maps.Types (LatLong (..))
import "mobility-core" Kernel.Prelude hiding (UTCTime)
import "rider-app" SharedLogic.CallBPP (GetLocationRes (..))
import qualified "rider-app" SharedLogic.PickupEtaNotification as E
import qualified "rider-app" SharedLogic.Ride as R
import qualified "rider-app" SharedLogic.ScheduledNotifications as SN
import Test.Tasty
import Test.Tasty.HUnit

-- a config row: its trip category and a tag to tell rows apart
data Row = Row {tripCategory :: Maybe Trip.TripCategory, tag :: Int}

tests :: TestTree
tests =
  testGroup
    "PickupEtaNotification"
    [ testCase "the ETA waits the whole time at each stop ahead" $ do
        R.stopWaitLeft 60 now 0 [] @?= 0
        R.stopWaitLeft 60 now 3 [] @?= 180,
      testCase "at a stop the driver is standing at, only the rest of the wait is left" $ do
        R.stopWaitLeft 60 now 0 [ago 20] @?= 40
        R.stopWaitLeft 60 now 2 [ago 20] @?= 160,
      testCase "a stop the driver has stood at past its wait, or that was never marked left, adds nothing" $
        R.stopWaitLeft 60 now 1 [ago 60, ago 900] @?= 60,
      testCase "a stop reached a moment ahead of our clock adds no more than its wait" $
        R.stopWaitLeft 60 now 0 [ago (-5)] @?= 60,
      testCase "no wait is added when none is set" $
        R.stopWaitLeft 0 now 3 [ago 20] @?= 0,
      testCase "a driver location is too old for an ETA past two minutes" $
        map (R.isLocationStale now . GetLocationRes stopA . ago) [0, 120, 121, 300] @?= [False, False, True, True],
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
        map (.tag) (SN.forTripCategory staticOffer [Row Nothing 1, Row staticOffer 2, Row dynamicOffer 3]) @?= [2],
      testCase "a trip category with no rows of its own, or none at all, gets the rows without one" $ do
        map (.tag) (SN.forTripCategory staticOffer [Row Nothing 1, Row dynamicOffer 3]) @?= [1]
        map (.tag) (SN.forTripCategory Nothing [Row Nothing 1, Row dynamicOffer 3]) @?= [1],
      testCase "the ETA is rounded up to whole minutes, at least 1" $
        map E.etaMinutes [0, 30, 60, 61, 479] @?= [1, 1, 1, 2, 8],
      testCase "the ETA in minutes replaces every {#eta#} in the title and body" $ do
        E.fillEta 479 ("Shuttle in {#eta#} min", "About {#eta#} mins ({#eta#})") @?= ("Shuttle in 8 min", "About 8 mins (8)")
        E.fillEta 479 ("No placeholder", "") @?= ("No placeholder", "")
    ]
  where
    now = UTCTime (fromGregorian 2026 12 31) 36000
    ago seconds = addUTCTime (negate seconds) now
    stopA = LatLong 12.92 77.6
    staticOffer = Just (Trip.OneWay Trip.OneWayOnDemandStaticOffer)
    dynamicOffer = Just (Trip.OneWay Trip.OneWayOnDemandDynamicOffer)
