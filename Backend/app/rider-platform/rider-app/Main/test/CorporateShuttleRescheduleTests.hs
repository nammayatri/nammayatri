{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | Rescheduling a corporate shuttle trip before its session's plan is fixed
-- (Domain.Action.Dashboard.AppManagement.ShuttleInterest.baseTripOptions): which other base trips of the session the rider
-- can move to.
module CorporateShuttleRescheduleTests (tests) where

import qualified Data.Map.Strict as Map
import qualified Data.Time as DT
import qualified "rider-app" Domain.Action.Dashboard.AppManagement.ShuttleInterest as DS
import qualified "rider-app" Domain.Types.RiderConfig as DRC
import qualified "rider-app" Domain.Types.ShuttleTrip as DST
import "mobility-core" Kernel.Prelude
import "mobility-core" Kernel.Types.Id (Id (..))
import qualified "rider-app" SharedLogic.CorporateShuttle.TripStops as TS
import Test.Tasty
import Test.Tasty.HUnit

-- changes close 3 h before boarding; 6 seats a shuttle
cfg :: DRC.CorporateShuttleConfig
cfg =
  DRC.CorporateShuttleConfig
    { showRideBeforeSec = 3 * 3600,
      changeWindowSec = 3 * 3600,
      driverDetailsBeforeSec = 1800,
      seatsPerShuttle = 6,
      requireSubscription = False,
      bannerEnabled = True,
      bannerForUnverifiedRiders = False,
      bannerCompanyIds = Nothing,
      allowNewStops = True,
      stopSnapMeters = 150,
      nearestStopsCount = 3,
      confirmBeforeSec = Nothing,
      planner = Nothing
    }

serviceDate :: DT.Day
serviceDate = DT.fromGregorian 2026 12 8

-- the city's clock is UTC here
timeAt :: Int -> Int -> UTCTime
timeAt h m = DT.UTCTime serviceDate (fromIntegral (h * 3600 + m * 60))

-- a trip to the office: stops (code, minutes after midnight) then the office at the last minute given
toOffice :: Text -> Text -> [(Text, Int)] -> Int -> TS.ShuttleTripStops
toOffice tid company stops officeAt =
  TS.ShuttleTripStops
    { tripId = tid,
      routeCode = tid,
      company,
      toOffice = True,
      slot = officeAt,
      calls = [TS.TripStop {code, name = code, lat = 0, lon = 0, minutes, office = False} | (code, minutes) <- stops] <> [TS.TripStop {code = "OFFICE", name = "Office", lat = 0, lon = 0, minutes = officeAt, office = True}]
    }

-- the rider's own trip: at stop S at 07:50
mine :: TS.ShuttleTripStops
mine = toOffice "R1-0750" "acme" [("S", 470)] 480

trips :: [TS.ShuttleTripStops]
trips =
  [ mine,
    toOffice "R1-0820" "acme" [("S", 500)] 510, -- same stop, 08:20: 4 riders, 2 seats left
    toOffice "R1-0900" "acme" [("S", 540)] 550, -- same stop, 09:00: full
    toOffice "R1-1000" "acme" [("S", 600)] 610, -- same stop, 10:00: nobody rides it that day, so it does not run
    toOffice "R2-0830" "acme" [("T", 510)] 520, -- another stop
    toOffice "X1-0830" "other" [("S", 510)] 520, -- another company
    toOffice "R1-0655" "acme" [("S", 415)] 425 -- same stop, 06:55: too soon
  ]

-- riders holding a seat on each trip that day
taken :: Map.Map Text Int
taken = Map.fromList [("R1-0750", 3), ("R1-0820", 4), ("R1-0900", 6), ("R2-0830", 2), ("X1-0830", 1), ("R1-0655", 1)]

row :: DST.ShuttleTripStatus -> DST.ShuttleTrip
row status =
  DST.ShuttleTrip
    { id = Id "row-1",
      personId = Id "rider-1",
      serviceDate,
      session = DST.MORNING,
      status,
      stopCode = Just "S",
      stopName = Just "S",
      stopLat = Just 0,
      stopLon = Just 0,
      stopTime = Just "07:50",
      officeStopCode = Just "OFFICE",
      officeName = Just "Office",
      officeLat = Just 0,
      officeLon = Just 0,
      officeTime = Just "08:00",
      timeSlot = Just "08:00",
      routeId = Just "R1-0750",
      tripId = Just "R1-0750",
      chosenPlan = Nothing,
      bppRideId = Nothing,
      merchantId = Id "merchant",
      merchantOperatingCityId = Id "city",
      createdAt = timeAt 0 0,
      updatedAt = timeAt 0 0
    }

optionsAt :: UTCTime -> DST.ShuttleTripStatus -> [DS.TripOption]
optionsAt now status = DS.baseTripOptions cfg 0 now serviceDate trips taken (row status)

tripIdsAt :: UTCTime -> DST.ShuttleTripStatus -> [Text]
tripIdsAt now status = map (.optionTripId) (optionsAt now status)

tests :: TestTree
tests =
  testGroup
    "Corporate shuttle reschedule before the plan is fixed"
    [ testCase "offers the running trips at the rider's stop with a free seat, more than 3 h away" $ do
        let options = optionsAt (timeAt 4 0) DST.SCHEDULED
        map (.optionTripId) options @?= ["R1-0820"]
        map (.optionFreeSeats) options @?= [2]
        map (.optionBoardingAt) options @?= [timeAt 8 20]
        map (.optionArrivalAt) options @?= [timeAt 8 30],
      testCase "closes 3 h before the rider's own boarding" $ do
        tripIdsAt (timeAt 4 49) DST.SCHEDULED @?= ["R1-0820"]
        tripIdsAt (timeAt 4 50) DST.SCHEDULED @?= [],
      testCase "a time boarding within 3 h is not offered" $
        -- at 03:50 the 06:55 is 3 h 5 min away, so it is offered; at 04:00 it is under 3 h
        tripIdsAt (timeAt 3 50) DST.SCHEDULED @?= ["R1-0655", "R1-0820"],
      testCase "only a trip not yet confirmed is moved this way" $ do
        tripIdsAt (timeAt 4 0) DST.CONFIRMED @?= []
        tripIdsAt (timeAt 4 0) DST.CANCELLED @?= []
    ]
