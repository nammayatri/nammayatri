{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | A corporate shuttle rider's places each way (SharedLogic.CorporateShuttle.Places): one place both ways unless the
-- evening drop is another, the approved form kept while a change waits, and the planner's riders each way
-- (SharedLogic.CorporateShuttle.Planning.legRiders).
module CorporateShuttlePlacesTests (tests) where

import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Time as DT
import qualified "rider-app" Domain.Types.ShuttleInterest as DSI
import qualified "rider-app" Domain.Types.ShuttleTrip as DST
import "mobility-core" Kernel.External.Maps.Types (LatLong (..))
import "mobility-core" Kernel.Prelude
import "mobility-core" Kernel.Types.Id (Id (..))
import qualified "rider-app" SharedLogic.CorporateShuttle.Config as C
import qualified "rider-app" SharedLogic.CorporateShuttle.Places as Places
import qualified "rider-app" SharedLogic.CorporateShuttle.Planning as P
import Test.Tasty
import Test.Tasty.HUnit

stamp :: UTCTime
stamp = DT.UTCTime (DT.fromGregorian 2026 12 3) (8 * 3600)

-- a round-trip rider at their home with a GIMS stop, as the row's columns keep them
row :: DSI.ShuttleInterest
row =
  DSI.ShuttleInterest
    { companyDomain = "acme.example",
      createdAt = stamp,
      daysOfWeek = [DT.Monday .. DT.Friday],
      dropAccuracyMeters = Nothing,
      dropAddress = "Office",
      dropLat = 12.9,
      dropLocationSource = Nothing,
      dropLon = 77.6,
      dropTime = Nothing,
      merchantId = Id "m",
      merchantOperatingCityId = Id "c",
      passOrganizationId = Id "o",
      pausedFrom = Nothing,
      pausedUntil = Nothing,
      stopCode = Just "S1",
      stopName = Just "Stop one",
      stopLat = Just 12.951,
      stopLon = Just 77.651,
      stopStatus = Just DSI.APPROVED,
      stopRequestType = Just DSI.GIMS_STOP,
      stopReviewNote = Nothing,
      stopReviewedAt = Nothing,
      previousForm = Nothing,
      morningRouteId = Nothing,
      morningTripId = Nothing,
      morningStopCode = Nothing,
      eveningRouteId = Nothing,
      eveningTripId = Nothing,
      eveningStopCode = Nothing,
      morningOpsRouteId = Nothing,
      morningOpsStopCode = Nothing,
      eveningOpsRouteId = Nothing,
      eveningOpsStopCode = Nothing,
      personId = Id "p",
      pickupAccuracyMeters = Nothing,
      pickupAddress = "Home",
      pickupLat = 12.95,
      pickupLon = 77.65,
      pickupLocationSource = Nothing,
      pickupTime = Nothing,
      tripType = DSI.ROUND_TRIP,
      updatedAt = stamp
    }

home, elsewhere :: Places.Home
home = Places.Home {lat = 12.95, lon = 77.65, address = "Home"}
elsewhere = Places.Home {lat = 12.97, lon = 77.7, address = "Gym"}

stopOne, stopNine :: Places.Stop
stopOne = Places.Stop {code = "S1", name = "Stop one", lat = 12.951, lon = 77.651}
stopNine = Places.Stop {code = "S9", name = "Stop nine", lat = 12.971, lon = 77.701}

split :: Places.Places
split = Places.Places {morningHome = home, eveningHome = elsewhere, morningStop = Just stopOne, eveningStop = Just stopNine}

rider :: Text -> LatLong -> LatLong -> Maybe Int -> Maybe Int -> P.Rider
rider rid h e to from = P.Rider {riderId = rid, home = h, eveningHome = e, toOffice = to, fromOffice = from, riderDays = ["monday"]}

tests :: TestTree
tests =
  testGroup
    "corporate shuttle places"
    [ testCase "a row read from its columns has one place and one stop both ways" $ do
        let p = Places.fromColumns row
        p.morningHome @?= home
        p.eveningHome @?= home
        p.morningStop @?= Just stopOne
        p.eveningStop @?= Just stopOne
        Places.sameHome p @?= True
        Places.sameWay p @?= True,
      testCase "each way sees its own place and stop" $ do
        let evening = Places.sessionView DST.EVENING (row, split)
            morning = Places.sessionView DST.MORNING (row, split)
        (evening.pickupLat, evening.pickupLon, evening.pickupAddress, evening.stopCode) @?= (12.97, 77.7, "Gym", Just "S9")
        (morning.pickupLat, morning.pickupLon, morning.stopCode) @?= (12.95, 77.65, Just "S1")
        Places.pointOf DST.EVENING split @?= LatLong 12.971 77.701
        Places.pointOf DST.EVENING split {Places.eveningStop = Nothing} @?= LatLong 12.97 77.7
        Places.sameHome split @?= False,
      testCase "the row's columns copy the morning places" $ do
        let i = Places.withMorningColumns split row {DSI.stopCode = Nothing, DSI.pickupAddress = "old"}
        (i.pickupAddress, i.stopCode, i.stopName) @?= ("Home", Just "S1", Just "Stop one"),
      testCase "a waiting change rides on the approved form, both ways" $ do
        let waiting =
              row{DSI.stopStatus = Just DSI.PENDING_APPROVAL,
                  DSI.previousForm = Just (approvedForm split),
                  DSI.dropLat = 13.1,
                  DSI.tripType = DSI.TO_OFFICE,
                  DSI.pickupLat = 13.2,
                  DSI.stopCode = Just "S5"
                 }
            (i, p) = C.inEffect (waiting, Places.fromColumns waiting)
        p @?= split
        (i.dropLat, i.dropLon, i.dropAddress, i.tripType, i.stopStatus) @?= (12.9, 77.6, "Office", DSI.ROUND_TRIP, Just DSI.APPROVED)
        (i.pickupLat, i.pickupLon, i.stopCode) @?= (12.95, 77.65, Just "S1"),
      testCase "a rejected change rides on the approved form too" $ do
        let waiting = row {DSI.stopStatus = Just DSI.REJECTED, DSI.previousForm = Just (approvedForm split)}
        snd (C.inEffect (waiting, Places.fromColumns waiting)) @?= split,
      testCase "a kept form not marked approved is not ridden" $ do
        let notApproved = case approvedForm split of
              A.Object o -> A.Object (KM.delete "approved" o)
              other -> other
            waiting = row {DSI.stopStatus = Just DSI.PENDING_APPROVAL, DSI.previousForm = Just notApproved}
        snd (C.inEffect (waiting, home `bothWays` stopOne)) @?= home `bothWays` stopOne,
      testCase "an approved form is ridden as it is" $
        snd (C.inEffect (row, split))
          @?= split,
      testCase "a rider dropped where they are picked up is planned once, both ways" $ do
        let r = rider "a" (LatLong 1 1) (LatLong 1 1) (Just 540) (Just 1080)
        map (.riderId) (P.legRiders [r]) @?= ["a"],
      testCase "a rider dropped elsewhere is planned at each way's place" $ do
        let legs = P.legRiders [rider "a" (LatLong 1 1) (LatLong 2 2) (Just 540) (Just 1080)]
        map (\l -> (l.riderId, l.home, l.toOffice, l.fromOffice)) legs
          @?= [("a", LatLong 1 1, Just 540, Nothing), ("a#EVENING", LatLong 2 2, Nothing, Just 1080)]
        map (P.riderOfLeg . (.riderId)) legs @?= ["a", "a"],
      testCase "a rider riding one way is planned at that way's place" $ do
        map (.home) (P.legRiders [rider "a" (LatLong 1 1) (LatLong 2 2) Nothing (Just 1080)]) @?= [LatLong 2 2]
        map (.home) (P.legRiders [rider "a" (LatLong 1 1) (LatLong 2 2) (Just 540) Nothing]) @?= [LatLong 1 1]
    ]
  where
    bothWays h st = Places.Places {morningHome = h, eveningHome = h, morningStop = Just st, eveningStop = Just st}
    -- as the app's form keeps it in previousForm: its office and commute, the places each way, the mark of approval
    approvedForm places =
      A.Object $
        KM.fromList
          [ ("approved", A.Bool True),
            ("places", A.toJSON places),
            ("office", A.object [("lat", A.toJSON (12.9 :: Double)), ("lon", A.toJSON (77.6 :: Double)), ("address", A.String "Office")]),
            ("tripType", A.String "ROUND_TRIP"),
            ("daysOfWeek", A.toJSON [DT.Monday]),
            ("stopRequestType", A.String "GIMS_STOP")
          ]
