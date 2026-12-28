{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | The corporate shuttle's pure rules (SharedLogic.CorporateShuttle.TripRules): when a session is finalised, free seats,
-- which vehicle takes a trip, config checks; and the recurring trip's pause and start rules.
module CorporateShuttleTripRulesTests (tests) where

import qualified Data.Time as DT
import qualified "rider-app" Domain.Types.RecurringTrip as DRT
import qualified "rider-app" Domain.Types.RecurringTripLeg as DRTL
import qualified "rider-app" Domain.Types.RiderConfig as DRC
import qualified "beckn-spec" Domain.Types.ServiceTierType as DVST
import "mobility-core" Kernel.External.Maps.Types (LatLong (..))
import "mobility-core" Kernel.Prelude
import "mobility-core" Kernel.Types.Id (Id (..))
import qualified "shuttle-route-planner" Lib.ShuttleRoutePlanner.RoutePlanner as P
import qualified "rider-app" SharedLogic.CorporateShuttle.Planning as P
import qualified "rider-app" SharedLogic.CorporateShuttle.TripRules as R
import qualified "rider-app" SharedLogic.RecurringTrip.Store as S
import Test.Tasty
import Test.Tasty.HUnit

-- finalised an hour before the first shuttle leaves
cfg :: DRC.CorporateShuttleConfig
cfg =
  DRC.CorporateShuttleConfig
    { finaliseBeforeSec = 3600,
      requireSubscription = False,
      allowNewStops = True,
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
      maxWalkMetersCap = Nothing,
      extraRidePercentCap = Nothing,
      testMode = Nothing
    }

-- a weekday rider's recurring trip, paused as given
form :: Maybe DT.Day -> Maybe DT.Day -> DRT.RecurringTrip
form from until' =
  DRT.RecurringTrip
    { activeFrom = Nothing,
      activeUntil = Nothing,
      committedAt = Nothing,
      createdAt = boarding,
      daysOfWeek = [DT.Monday .. DT.Friday],
      id = Id "trip",
      merchantId = Id "merchant",
      merchantOperatingCityId = Id "city",
      pausedFrom = from,
      pausedUntil = until',
      programId = Nothing,
      replaces = Nothing,
      reviewNote = Nothing,
      reviewedAt = Nothing,
      riderId = Id "rider",
      status = DRT.APPROVED,
      updatedAt = boarding,
      vehiclePreference = Nothing
    }

day :: Int -> DT.Day
day = DT.fromGregorian 2026 12

boarding :: UTCTime
boarding = DT.UTCTime (DT.fromGregorian 2026 12 3) (8 * 3600)

minutesBefore :: Int -> UTCTime
minutesBefore m = DT.addUTCTime (negate (fromIntegral (m * 60))) boarding

tests :: TestTree
tests =
  testGroup
    "CorporateShuttleTripRules"
    [ testCase "a session is finalised finaliseBeforeSec before its first departure" $ do
        R.finaliseAt cfg boarding @?= minutesBefore 60
        R.finaliseAt cfg {DRC.finaliseBeforeSec = 1800} boarding @?= minutesBefore 30,
      testCase "free seats never go below zero" $ do
        R.freeSeats 6 4 @?= 2
        R.freeSeats 6 6 @?= 0
        R.freeSeats 6 7 @?= 0,
      testCase "a sound config has no problems" $
        R.configProblems cfg @?= [],
      testCase "zero seats and a non-positive finalise time are refused" $
        R.configProblems cfg {DRC.vehicles = Just [DRC.ShuttleVehicle {serviceTier = DVST.SUV, seats = 0, minRiders = 1, count = Nothing}], DRC.finaliseBeforeSec = 0}
          @?= ["finaliseBeforeSec must be positive", "vehicles: every vehicle seats at least 1", "vehicles: every vehicle runs with at least 1 rider and no more than its seats"],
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
        S.pausedOn (day 3) (form Nothing Nothing) @?= False,
      testCase "a pause covers its first and last dates only" $ do
        let paused = form (Just (day 5)) (Just (day 9))
        map (\d -> S.pausedOn (day d) paused) [4, 5, 9, 10] @?= [False, True, True, False],
      testCase "a pause with no end stops the shuttle from its start" $ do
        let stopped = form (Just (day 5)) Nothing
        S.pausedOn (day 4) stopped @?= False
        S.pausedOn (DT.fromGregorian 2027 6 1) stopped @?= True,
      testCase "a rider who never subscribed has not started" $
        S.startedOn (day 7) (form Nothing Nothing) @?= False,
      testCase "a subscription counts from its start date on" $ do
        let subscribed = (form Nothing Nothing) {DRT.activeFrom = Just (day 7)}
        map (\d -> S.startedOn (day d) subscribed) [6, 7, 8] @?= [False, True, True],
      testCase "a leg with no stop is planned from the rider's own place" $ do
        S.chosenStop homeLeg @?= Nothing
        S.legPoint homeLeg @?= home,
      testCase "a stop the rider chose in GIMS is where their leg is planned from" $ do
        S.chosenStop (withStop DRTL.CHOSEN homeLeg) @?= Just ("S1", stopAt)
        S.legPoint (withStop DRTL.CHOSEN homeLeg) @?= stopAt,
      testCase "a stop the planner gave is its answer, not its input: the leg is still planned from home" $ do
        S.chosenStop (withStop DRTL.PLANNED homeLeg) @?= Nothing
        S.legPoint (withStop DRTL.PLANNED homeLeg) @?= home,
      testCase "a run with its driver is made again for another order, name or start, not for a stop more or less" $ do
        let was = [("S1", "One", 480), ("S2", "Two", 490), ("S3", "Three", 500)]
            remade after start = R.runRemade was after 480 start
        remade was 480 @?= False
        remade [("S1", "One", 480), ("S2", "Two", 490), ("NEW", "New", 495), ("S3", "Three", 502)] 480 @?= False
        remade [("S1", "One", 480), ("S3", "Three", 500)] 480 @?= False
        remade [("S1", "One", 480), ("S3", "Three", 490), ("S2", "Two", 500)] 480 @?= True
        remade [("S1", "First", 480), ("S2", "Two", 490), ("S3", "Three", 500)] 480 @?= True
        remade was 470 @?= True
        remade [] 480 @?= False,
      testCase "a new route never takes a code in use, nor one between them" $ do
        R.nextOwnCode "CORP-NY-X" ["CORP-NY-1", "CORP-NY-X1", "CORP-NY-X4", "CORP-ACME-X9"] @?= "CORP-NY-X5"
        R.nextOwnCode "CORP-NY-X" ["CORP-NY-7"] @?= "CORP-NY-X1"
    ]

home, stopAt :: LatLong
home = LatLong 12.9278 77.6222
stopAt = LatLong 12.9354 77.6246

-- a morning leg from home to the office, no stop yet
homeLeg :: S.Leg
homeLeg = S.Leg {S.leg = rawLeg, S.origin = S.Place home.lat home.lon "home", S.destination = S.Place 12.9421 77.6222 "office"}
  where
    rawLeg =
      DRTL.RecurringTripLeg
        { baseRouteCode = Nothing,
          baseStopCode = Nothing,
          baseTripId = Nothing,
          createdAt = DT.UTCTime (day 1) 0,
          departAt = DT.TimeOfDay 8 30 0,
          destinationLocationId = Id "office-location",
          direction = Just DRTL.TO_HUB,
          id = Id "leg",
          merchantId = Id "merchant",
          merchantOperatingCityId = Id "city",
          opsRouteCode = Nothing,
          opsStopCode = Nothing,
          originLocationId = Id "home-location",
          placeAccuracyMeters = Nothing,
          placeSource = Just DRTL.MANUAL,
          recurringTripId = Id "trip",
          stopCode = Nothing,
          stopLat = Nothing,
          stopLon = Nothing,
          stopName = Nothing,
          stopSource = Nothing,
          updatedAt = DT.UTCTime (day 1) 0
        }

-- the leg with a stop on it, chosen by the rider or given by the planner
withStop :: DRTL.StopSource -> S.Leg -> S.Leg
withStop source (S.Leg raw origin destination) =
  S.Leg raw {DRTL.stopCode = Just "S1", DRTL.stopName = Just "Stop", DRTL.stopLat = Just stopAt.lat, DRTL.stopLon = Just stopAt.lon, DRTL.stopSource = Just source} origin destination
