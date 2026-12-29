{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

module SharedRunPlanTests (tests) where

import Data.Text (Text)
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import "beckn-spec" Domain.Types.ServiceTierType (ServiceTierType (COMFY, ECO))
import "dynamic-offer-driver-app" Domain.Types.TransporterConfig (SharedRideConfig (..))
import Kernel.External.Maps.Types (LatLong (LatLong))
import Kernel.Types.Id (Id (..))
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import "dynamic-offer-driver-app" SharedLogic.SharedRoute.Plan (Insertion (..), InsertionInput (..), PlanStop (..), RunPlan (..), SeatRequest (..), SeatSpan (..), StopKind (..), applyInsertion, bestInsertion, newPlan, samplePolyline, seatSpans, settingsOf, stopOffsets)
import qualified "dynamic-offer-driver-app" SharedLogic.SharedRoute.Plan as Plan
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Prelude

tests :: TestTree
tests =
  testGroup
    "shared run plan"
    [offsets, insertion, candidates, planStops, polyline, settings]

t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 12 21) 0

far :: UTCTime
far = addUTCTime 86400 t0

riderA :: SeatSpan
riderA = SeatSpan {boardAt = 0, alightAt = 1, spanMaxRideSec = 780, spanPickupBy = far}

onRoute :: InsertionInput
onRoute =
  InsertionInput
    { legs = [600],
      dwellSec = 60,
      firstStopAt = t0,
      seatCapacity = 3,
      spans = [riderA],
      stopToP = [Just 120, Just 999],
      pToStop = [Just 500, Just 480],
      stopToQ = [Just 480, Just 700],
      qToStop = [Just 600, Just 120],
      direct = 360,
      riderPickupBy = far,
      factor = 1.3,
      alpha = 0.5,
      beta = 0.5
    }

boardsFirst :: InsertionInput
boardsFirst =
  onRoute
    { stopToP = [Just 200, Just 900],
      pToStop = [Just 60, Just 660],
      stopToQ = [Just 300, Just 500],
      qToStop = [Just 400, Just 300]
    }

pastTheEnd :: InsertionInput
pastTheEnd =
  onRoute
    { spans = [riderA {spanPickupBy = addUTCTime 300 t0}],
      stopToQ = [Just 660, Just 60],
      qToStop = [Just 700, Just 60],
      direct = 540
    }

insideA :: Insertion
insideA = Insertion {boardBefore = 1, alightBefore = 1, cost = 180, addedSec = 120, newLegs = [120, 360, 120]}

beforeA :: Insertion
beforeA = Insertion {boardBefore = 0, alightBefore = 0, cost = 1080, addedSec = 1080, newLegs = [360, 600, 600]}

afterA :: Insertion
afterA = Insertion {boardBefore = 1, alightBefore = 2, cost = 240, addedSec = 180, newLegs = [120, 480, 60]}

aroundAPickup :: Insertion
aroundAPickup = Insertion {boardBefore = 0, alightBefore = 1, cost = 240, addedSec = 180, newLegs = [60, 300, 300]}

offsets :: TestTree
offsets =
  testGroup
    "stop offsets"
    [ testCase "each stop is reached after the legs and the waits before it" $
        stopOffsets 60 [600, 300] @?= [0, 660, 1020],
      testCase "a single stop is reached at once" $
        stopOffsets 60 [] @?= [0]
    ]

insertion :: TestTree
insertion =
  testGroup
    "best insertion"
    [ testCase "a rider on the run's way rides inside the other rider's trip" $
        bestInsertion onRoute @?= Just insideA,
      testCase "a rider boarding before the first pickup and leaving midway boards first" $
        bestInsertion boardsFirst @?= Just aroundAPickup,
      testCase "no seat free on the shared stretch: only a trip outside it fits" $
        bestInsertion onRoute {seatCapacity = 1} @?= Just beforeA,
      testCase "the other rider's longest ride is kept" $
        bestInsertion onRoute {spans = [riderA {spanMaxRideSec = 700}]} @?= Just beforeA,
      testCase "the other rider's pickup time is kept" $
        bestInsertion onRoute {spans = [riderA {spanMaxRideSec = 700, spanPickupBy = addUTCTime 300 t0}]} @?= Nothing,
      testCase "the new rider's own pickup time is kept" $
        bestInsertion onRoute {riderPickupBy = addUTCTime 100 t0} @?= Just beforeA,
      testCase "a stop the road network can't reach is skipped" $
        bestInsertion onRoute {stopToP = [Nothing, Just 999]} @?= Just beforeA,
      testCase "a detour past the rider's limit is refused" $
        bestInsertion boardsFirst {factor = 1.1} @?= Just beforeA {cost = 880, addedSec = 880, newLegs = [360, 400, 600]},
      testCase "a run with no trip time is never joined" $
        bestInsertion onRoute {direct = 0} @?= Nothing,
      testCase "a rider leaving just past the run's end gets off after its last stop" $
        bestInsertion pastTheEnd @?= Just afterA,
      testCase "a drop past the run's end that takes the new rider too far out of their way is refused" $
        bestInsertion pastTheEnd {direct = 450} @?= Nothing
    ]

candidates :: TestTree
candidates =
  testGroup
    "run candidates"
    [ testCase "a run whose last stop is on the rider's way is offered for a drop 3 km past it" $
        Plan.lastStopOnTheWay 1.3 (LatLong 12.91 77.60) (LatLong 12.977 77.60) runOfA @?= True,
      testCase "a run whose last stop is off the rider's way is not offered for a drop past it" $
        Plan.lastStopOnTheWay 1.3 (LatLong 12.91 77.60) (LatLong 12.95 77.6277) runOfA @?= False
    ]
  where
    runOfA = newPlan (settingsOf Nothing) "run" (Id "city") COMFY "bap" 3 t0 (seatRequest "A" 600)

seatRequest :: Text -> Int -> SeatRequest
seatRequest key directSec =
  SeatRequest
    { requestSeatKey = key,
      pickupPoint = LatLong 12.90 77.60,
      dropPoint = LatLong 12.95 77.60,
      pickupLocationId = key <> "-pickup",
      dropLocationId = key <> "-drop",
      requestPickupBy = far,
      requestDirectSec = directSec
    }

planStops :: TestTree
planStops =
  testGroup
    "plan stops"
    [ testCase "a new run holds its first rider's pickup and drop" $ do
        let plan = runOfA
        map stopOf plan.stops @?= [("A", Boarding), ("A", Alighting)]
        plan.legSec @?= [600]
        plan.version @?= 1,
      testCase "a rider inside the other's trip sits between their stops" $ do
        let plan = applyInsertion (settingsOf Nothing) t0 (seatRequest "B" 360) insideA runOfA
        map stopOf plan.stops @?= [("A", Boarding), ("B", Boarding), ("B", Alighting), ("A", Alighting)]
        plan.legSec @?= [120, 360, 120]
        plan.version @?= 2
        map (\s -> (s.boardAt, s.alightAt)) (seatSpans t0 plan) @?= [(0, 3), (1, 2)],
      testCase "a rider boarding first and leaving midway wraps the other's pickup" $ do
        let plan = applyInsertion (settingsOf Nothing) t0 (seatRequest "B" 360) aroundAPickup runOfA
        map stopOf plan.stops @?= [("B", Boarding), ("A", Boarding), ("B", Alighting), ("A", Alighting)]
        length plan.stops @?= length plan.legSec + 1
        map (\s -> (s.boardAt, s.alightAt)) (seatSpans t0 plan) @?= [(1, 3), (0, 2)],
      testCase "a rider leaving past the run's end becomes its last stop" $ do
        let plan = applyInsertion (settingsOf Nothing) t0 (seatRequest "B" 540) afterA runOfA
        map stopOf plan.stops @?= [("A", Boarding), ("B", Boarding), ("A", Alighting), ("B", Alighting)]
        plan.legSec @?= [120, 480, 60]
        map (\s -> (s.boardAt, s.alightAt)) (seatSpans t0 plan) @?= [(0, 2), (1, 3)],
      testCase "a rider taken close to their limit is still within it in the plan that took them" $ do
        let nearLimit = Insertion {boardBefore = 1, alightBefore = 2, cost = 0, addedSec = 0, newLegs = [300, 300, 90]}
            plan = applyInsertion (settingsOf Nothing) t0 (seatRequest "B" 360) nearLimit runOfA
            reached = stopOffsets 60 plan.legSec
        map (\s -> (reached !! s.alightAt - reached !! s.boardAt, s.spanMaxRideSec)) (seatSpans t0 plan) @?= [(720, 840), (510, 528)],
      testCase "a reservation past its hold no longer counts" $
        seatSpans (addUTCTime 3600 t0) runOfA @?= [],
      testCase "a rider booking again finds their seat only in the same city and vehicle tier, while it is held" $ do
        Plan.holdsLiveSeat t0 "A" (Id "city") COMFY runOfA @?= True
        Plan.holdsLiveSeat t0 "B" (Id "city") COMFY runOfA @?= False
        Plan.holdsLiveSeat t0 "A" (Id "other") COMFY runOfA @?= False
        Plan.holdsLiveSeat t0 "A" (Id "city") ECO runOfA @?= False
        Plan.holdsLiveSeat (addUTCTime 3600 t0) "A" (Id "city") COMFY runOfA @?= False
    ]
  where
    runOfA = newPlan (settingsOf Nothing) "run" (Id "city") COMFY "bap" 3 t0 (seatRequest "A" 600)
    stopOf stop = (stop.stopSeatKey, stop.kind)

polyline :: TestTree
polyline =
  testGroup
    "polyline samples"
    [ testCase "no points give no samples" $
        samplePolyline 250 [] @?= [],
      testCase "one point is its own sample" $
        samplePolyline 250 [start] @?= [start],
      testCase "a straight road is sampled every step, ends included" $ do
        let samples = samplePolyline 250 [start, LatLong 12.9089 77.60]
        length samples @?= 5
        take 1 samples @?= [start]
        take 1 (reverse samples) @?= [LatLong 12.9089 77.60],
      testCase "samples follow the road through a bend, never further apart than a step" $ do
        let samples = samplePolyline 250 [start, LatLong 12.9036 77.60, LatLong 12.9036 77.6037]
        length samples @?= 5
        take 1 (reverse samples) @?= [LatLong 12.9036 77.6037]
        assertBool "a gap longer than the step" $ all (<= 251) (zipWith meters samples (drop 1 samples))
    ]
  where
    start = LatLong 12.90 77.60
    meters a b = realToFrac (distanceBetweenInMeters a b) :: Double

settings :: TestTree
settings =
  testGroup
    "shared ride settings"
    [ testCase "values a run cannot work with fall back to the defaults" $ do
        let cfg = unset {maxSeats = Just 0, windowSec = Just (-5), detourFactor = Just 0.8, maxCandidates = Just 0, poolSampleMeters = Just 10, stopWaitSec = Just (-1)}
            got = settingsOf (Just cfg)
        got.maxSeats @?= Nothing
        got.windowSec @?= 180
        got.detourFactor @?= 1
        got.maxCandidates @?= 8
        got.poolSampleMeters @?= 50
        got.stopWaitSec @?= 60,
      testCase "values ops set are kept" $ do
        let got = settingsOf (Just unset {maxSeats = Just 2, windowSec = Just 60, minWindowLeftSec = Just 0, extraTimeWeight = Just 0})
        got.maxSeats @?= Just 2
        got.windowSec @?= 60
        got.minWindowLeftSec @?= 0
        got.extraTimeWeight @?= 0,
      testCase "a run has no more seats than its vehicle" $ do
        Plan.runCapacity (settingsOf Nothing) (Just 4) @?= 3
        Plan.runCapacity (settingsOf (Just unset {maxSeats = Just 2})) (Just 4) @?= 2
        Plan.runCapacity (settingsOf (Just unset {maxSeats = Just 6})) (Just 4) @?= 4,
      testCase "a tier is shared only when ops list it" $ do
        Plan.sharedRideTierEnabled unset COMFY @?= False
        Plan.sharedRideTierEnabled unset {enabledTiers = Just [COMFY]} COMFY @?= True
    ]
  where
    unset =
      SharedRideConfig
        { detourFactor = Nothing,
          enabled = Nothing,
          enabledTiers = Nothing,
          extraTimeWeight = Nothing,
          firstPickupEtaSec = Nothing,
          joinCostShare = Nothing,
          joinRadiusMeters = Nothing,
          maxCandidates = Nothing,
          maxSeats = Nothing,
          maxWaitSec = Nothing,
          minWindowLeftSec = Nothing,
          ownDetourWeight = Nothing,
          poolSampleMeters = Nothing,
          reservationSec = Nothing,
          runLifetimeSec = Nothing,
          stopWaitSec = Nothing,
          windowSec = Nothing
        }
