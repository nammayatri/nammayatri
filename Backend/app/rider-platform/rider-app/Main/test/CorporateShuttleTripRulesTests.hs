{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | Boundaries of the corporate shuttle's ride card (SharedLogic.CorporateShuttle.TripRules): when the ride shows (X),
-- when cancel and reschedule close (Y), when the driver and vehicle show (K), free seats and config checks.
module CorporateShuttleTripRulesTests (tests) where

import qualified Data.Time as DT
import qualified "rider-app" Domain.Types.RiderConfig as DRC
import qualified "rider-app" Domain.Types.ShuttleInterest as DSI
import "mobility-core" Kernel.Prelude
import "mobility-core" Kernel.Types.Id (Id (..))
import qualified "shuttle-route-planner" Lib.ShuttleRoutePlanner.RoutePlanner as P
import qualified "rider-app" SharedLogic.CorporateShuttle.Planning as P
import qualified "rider-app" SharedLogic.CorporateShuttle.TripRules as R
import Test.Tasty
import Test.Tasty.HUnit

-- X 3h, Y 1h, K 30 min, 6 seats
cfg :: DRC.CorporateShuttleConfig
cfg =
  DRC.CorporateShuttleConfig
    { showRideBeforeSec = 3 * 3600,
      changeWindowSec = 3600,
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

-- a planner block with nothing in it
noSettings :: DRC.ShuttlePlannerConfig
noSettings =
  DRC.ShuttlePlannerConfig
    { maxWalkMeters = Nothing,
      isolatedMeters = Nothing,
      maxRideMinutes = Nothing,
      stopWaitSec = Nothing,
      minRidersPerShuttle = Nothing,
      autoSeats = Nothing,
      minRidersPerAuto = Nothing,
      sedanSeats = Nothing,
      minRidersPerSedan = Nothing,
      autoCount = Nothing,
      sedanCount = Nothing,
      suvCount = Nothing,
      extraRidePercent = Nothing,
      preferenceExtraRidePercent = Nothing,
      seatFare = Nothing,
      defaultPlan = Nothing,
      minRidersToRun = Nothing,
      maxPickupShiftMinutes = Nothing,
      bufferWarnMinutes = Nothing,
      bufferMaxMinutes = Nothing,
      slotGapMinutes = Nothing,
      mergeStopsMeters = Nothing,
      endStopDetourSec = Nothing,
      testMode = Nothing
    }

-- a weekday rider's form, paused as given
form :: Maybe DT.Day -> Maybe DT.Day -> DSI.ShuttleInterest
form from until' =
  DSI.ShuttleInterest
    { companyDomain = "acme.example",
      createdAt = boarding,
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
      pausedFrom = from,
      pausedUntil = until',
      startDate = Nothing,
      vehiclePreference = Nothing,
      stopCode = Nothing,
      stopName = Nothing,
      stopLat = Nothing,
      stopLon = Nothing,
      morningRouteId = Nothing,
      morningTripId = Nothing,
      morningStopCode = Nothing,
      eveningRouteId = Nothing,
      eveningTripId = Nothing,
      eveningStopCode = Nothing,
      stopStatus = Nothing,
      personId = Id "p",
      pickupAccuracyMeters = Nothing,
      pickupAddress = "Home",
      pickupLat = 12.95,
      pickupLon = 77.65,
      pickupLocationSource = Nothing,
      pickupTime = Nothing,
      tripType = DSI.TO_OFFICE,
      updatedAt = boarding
    }

day :: Int -> DT.Day
day = DT.fromGregorian 2026 12

boarding, arrival :: UTCTime
boarding = DT.UTCTime (DT.fromGregorian 2026 12 3) (8 * 3600)
arrival = DT.addUTCTime 2400 boarding

minutesBefore :: Int -> UTCTime
minutesBefore m = DT.addUTCTime (negate (fromIntegral (m * 60))) boarding

tests :: TestTree
tests =
  testGroup
    "CorporateShuttleTripRules"
    [ testCase "ride shows from X before boarding" $ do
        R.rideVisible cfg (minutesBefore 181) boarding arrival @?= False
        R.rideVisible cfg (minutesBefore 180) boarding arrival @?= True,
      testCase "ride stays shown until it arrives" $ do
        R.rideVisible cfg (DT.addUTCTime 2399 boarding) boarding arrival @?= True
        R.rideVisible cfg arrival boarding arrival @?= False,
      testCase "changes are open strictly before Y before boarding" $ do
        R.changeOpen cfg (minutesBefore 61) boarding @?= True
        R.changeOpen cfg (minutesBefore 60) boarding @?= False
        R.changeWindowClosesAt cfg boarding @?= minutesBefore 60,
      testCase "driver and vehicle show from K before boarding" $ do
        R.driverDetailsDue cfg (minutesBefore 31) boarding @?= False
        R.driverDetailsDue cfg (minutesBefore 30) boarding @?= True,
      testCase "plan is fixed X before the first departure" $
        R.planFixAt cfg boarding @?= minutesBefore 180,
      testCase "a plan nobody confirmed is confirmed two hours before the first departure, or as the city says" $ do
        R.confirmBy cfg boarding @?= minutesBefore 120
        R.confirmBy cfg {DRC.confirmBeforeSec = Just 1800} boarding @?= minutesBefore 30,
      testCase "a plan is never confirmed before its window closes" $ do
        R.confirmBy cfg {DRC.showRideBeforeSec = 3600} boarding @?= minutesBefore 60
        R.configProblems cfg {DRC.confirmBeforeSec = Just (4 * 3600)} @?= ["confirmBeforeSec must be from 0 to showRideBeforeSec"],
      testCase "free seats never go below zero" $ do
        R.freeSeats cfg 4 @?= 2
        R.freeSeats cfg 6 @?= 0
        R.freeSeats cfg 7 @?= 0,
      testCase "a sound config has no problems" $
        R.configProblems cfg @?= [],
      testCase "the change window may not outlast the ride card" $
        R.configProblems cfg {DRC.changeWindowSec = 4 * 3600} @?= ["changeWindowSec must not be more than showRideBeforeSec"],
      testCase "zero seats and a non-positive X are refused" $
        R.configProblems cfg {DRC.seatsPerShuttle = 0, DRC.showRideBeforeSec = 0, DRC.changeWindowSec = 0}
          @?= ["showRideBeforeSec must be positive", "seatsPerShuttle must be at least 1"],
      testCase "no planner block, or an empty one, plans by the defaults" $ do
        P.plannerConfigOf cfg @?= P.defaultPlannerConfig
        P.plannerConfigOf cfg {DRC.planner = Just noSettings} @?= P.defaultPlannerConfig,
      testCase "a planner setting changes only itself" $ do
        P.plannerConfigOf cfg {DRC.planner = Just noSettings {DRC.maxWalkMeters = Just 500}} @?= P.defaultPlannerConfig {P.walkMeters = 500}
        P.plannerConfigOf cfg {DRC.planner = Just noSettings {DRC.maxRideMinutes = Just 50}} @?= P.defaultPlannerConfig {P.maxRideSecs = 3000}
        P.plannerConfigOf cfg {DRC.planner = Just noSettings {DRC.stopWaitSec = Just 30}} @?= P.defaultPlannerConfig {P.stopSecs = 30},
      testCase "planner settings nobody could ride by are refused" $
        R.configProblems cfg {DRC.planner = Just noSettings {DRC.maxWalkMeters = Just 0, DRC.autoSeats = Just 1}}
          @?= ["planner.maxWalkMeters must be from 50 to 2000", "planner.minRidersPerAuto must be from 1 to planner.autoSeats"],
      testCase "a form with no pause is never paused" $
        R.pausedOn (day 3) (form Nothing Nothing) @?= False,
      testCase "a pause covers its first and last dates only" $ do
        let paused = form (Just (day 5)) (Just (day 9))
        map (\d -> R.pausedOn (day d) paused) [4, 5, 9, 10] @?= [False, True, True, False],
      testCase "a pause with no end stops the shuttle from its start" $ do
        let stopped = form (Just (day 5)) Nothing
        R.pausedOn (day 4) stopped @?= False
        R.pausedOn (DT.fromGregorian 2027 6 1) stopped @?= True,
      testCase "a rider who never subscribed has not started" $
        R.startedOn (day 7) (form Nothing Nothing) @?= False,
      testCase "a subscription counts from its start date on" $ do
        let subscribed = (form Nothing Nothing) {DSI.startDate = Just (day 7)}
        map (\d -> R.startedOn (day d) subscribed) [6, 7, 8] @?= [False, True, True]
    ]
