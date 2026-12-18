{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | Boundaries of the corporate shuttle's ride card (SharedLogic.CorporateShuttle.TripRules): when the ride shows (X),
-- when cancel and reschedule close (Y), when the driver and vehicle show (K), free seats and config checks.
module CorporateShuttleTripRulesTests (tests) where

import qualified Data.Time as DT
import qualified "rider-app" Domain.Types.RiderConfig as DRC
import qualified "beckn-spec" Domain.Types.ServiceTierType as DVST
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
      requireSubscription = False,
      bannerEnabled = True,
      bannerForUnverifiedRiders = False,
      bannerCompanyIds = Nothing,
      allowNewStops = True,
      stopSnapMeters = 150,
      nearestStopsCount = 3,
      confirmBeforeSec = Nothing,
      -- the planner's defaults: a 6-seat shuttle that runs with 4, a 3-seat auto that runs with 2
      vehicles = Just [DRC.ShuttleVehicle {serviceTier = DVST.AUTO_RICKSHAW, seats = 3, minRiders = 2, count = Nothing}, DRC.ShuttleVehicle {serviceTier = DVST.SUV, seats = 6, minRiders = 4, count = Nothing}],
      planner = Nothing
    }

-- a planner block with nothing in it
noSettings :: DRC.ShuttlePlannerConfig
noSettings =
  DRC.ShuttlePlannerConfig
    { maxWalkMeters = Nothing,
      maxRideMinutes = Nothing,
      stopWaitSec = Nothing,
      defaultPlan = Nothing,
      minRidersToRun = Nothing,
      maxPickupShiftMinutes = Nothing,
      bufferWarnMinutes = Nothing,
      bufferMaxMinutes = Nothing,
      slotGapMinutes = Nothing,
      mergeStopsMeters = Nothing,
      endStopDetourSec = Nothing,
      extraRidePercent = Nothing,
      loneRideExtraMinutes = Nothing,
      morningLeadMinutes = Nothing,
      farthestPickupMeters = Nothing,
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
      morningOpsRouteId = Nothing,
      morningOpsStopCode = Nothing,
      eveningOpsRouteId = Nothing,
      eveningOpsStopCode = Nothing,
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
        R.freeSeats 6 4 @?= 2
        R.freeSeats 6 6 @?= 0
        R.freeSeats 6 7 @?= 0,
      testCase "a sound config has no problems" $
        R.configProblems cfg @?= [],
      testCase "the change window may not outlast the ride card" $
        R.configProblems cfg {DRC.changeWindowSec = 4 * 3600} @?= ["changeWindowSec must not be more than showRideBeforeSec"],
      testCase "zero seats and a non-positive X are refused" $
        R.configProblems cfg {DRC.vehicles = Just [DRC.ShuttleVehicle {serviceTier = DVST.SUV, seats = 0, minRiders = 1, count = Nothing}], DRC.showRideBeforeSec = 0, DRC.changeWindowSec = 0}
          @?= ["showRideBeforeSec must be positive", "vehicles: every vehicle seats at least 1", "vehicles: every vehicle runs with at least 1 rider and no more than its seats"],
      testCase "at least one vehicle must be available" $
        R.configProblems cfg {DRC.vehicles = Just [DRC.ShuttleVehicle {serviceTier = DVST.SUV, seats = 6, minRiders = 4, count = Just 0}]} @?= ["vehicles: at least one must be available"],
      testCase "a vehicle takes from its fewest riders to its seats, while there is one" $ do
        let fleet = [DRC.ShuttleVehicle {serviceTier = DVST.SUV, seats = 6, minRiders = 5, count = Just 1}, DRC.ShuttleVehicle {serviceTier = DVST.SEDAN, seats = 5, minRiders = 3, count = Just 1}, DRC.ShuttleVehicle {serviceTier = DVST.AUTO_RICKSHAW, seats = 2, minRiders = 2, count = Just 0}]
            tierFor preferred riders = fst <$> R.takeVehicle preferred riders fleet
        map (tierFor Nothing) [1, 2, 3, 5, 6, 7] @?= [Nothing, Nothing, Just DVST.SEDAN, Just DVST.SEDAN, Just DVST.SUV, Nothing]
        tierFor (Just DVST.SUV) 5 @?= Just DVST.SUV
        (R.takeVehicle Nothing 6 fleet >>= R.takeVehicle Nothing 6 . snd) @?= Nothing,
      testCase "no planner block, or an empty one, plans by the defaults" $ do
        P.plannerConfigOf cfg @?= P.defaultPlannerConfig
        P.plannerConfigOf cfg {DRC.planner = Just noSettings} @?= P.defaultPlannerConfig,
      testCase "a planner setting changes only itself" $ do
        P.plannerConfigOf cfg {DRC.planner = Just noSettings {DRC.maxWalkMeters = Just 500}} @?= P.defaultPlannerConfig {P.walkMeters = 500}
        P.plannerConfigOf cfg {DRC.planner = Just noSettings {DRC.maxRideMinutes = Just 50}} @?= P.defaultPlannerConfig {P.maxRideSecs = 3000}
        P.plannerConfigOf cfg {DRC.planner = Just noSettings {DRC.stopWaitSec = Just 30}} @?= P.defaultPlannerConfig {P.stopSecs = 30},
      testCase "planner settings nobody could ride by are refused" $
        R.configProblems cfg {DRC.planner = Just noSettings {DRC.maxWalkMeters = Just 0}}
          @?= ["planner.maxWalkMeters must be from 50 to 2000"],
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
