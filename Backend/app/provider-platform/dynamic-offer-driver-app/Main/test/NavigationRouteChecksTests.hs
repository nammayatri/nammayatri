{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | What decides whether a route follows the quoted one: its length, how much of the quote it covers, and its loops.
module NavigationRouteChecksTests (tests) where

import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import "dynamic-offer-driver-app" Domain.Action.UI.Route (NavigationRouteRes (..))
import qualified "mobility-core" Kernel.External.Maps.Google.PolyLinePoints as PolyLine
import "mobility-core" Kernel.External.Maps.Interface.Types (TrafficSpeed (..))
import qualified "mobility-core" Kernel.External.Maps.OSRM.Config as OSRMConfig
import qualified "mobility-core" Kernel.External.Maps.OSRM.RoadsClient as OSRM
import "mobility-core" Kernel.External.Maps.Types (LatLong (..))
import "mobility-core" Kernel.Types.Common (Meters (..))
import "dynamic-offer-driver-app" SharedLogic.Navigation.RouteChecks
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, testCase, (@?=))
import Prelude

tests :: TestTree
tests =
  testGroup
    "navigation route checks"
    [ testCase "a route up to 50 m, or 10 % of the quote, longer than the quote is kept" $ do
        isTooLong (quoteOf 300) 350 @?= False
        isTooLong (quoteOf 5000) 5500 @?= False
        isTooLong (quoteOf 5000) 4800 @?= False,
      testCase "a route longer than the quote by more than that is dropped" $ do
        isTooLong (quoteOf 300) 351 @?= True
        isTooLong (quoteOf 5000) 5501 @?= True,
      testCase "the quote's length is the one cached with it when there is one" $
        quoteLength (Just (Meters 5000)) straight @?= 5000,
      testCase "without a cached length the quote's length is measured along its points" $
        isAbout 3000 (quoteLength Nothing straight),
      testCase "the same route covers all of the quote, a little beside it or with fewer points too" $ do
        coverage quote straight @?= 1
        coverage quote (walk (move start north 10) [(east, 3000)]) @?= 1
        coverage quote [start, move start east 3000] @?= 1,
      testCase "half the route covers half of the quote" $
        isAbout 50 (100 * coverage quote (walk start [(east, 1500)])),
      testCase "a route that leaves the quote covers less of it" $
        assertBool "covers under 80 %" $ coverage quote blockRound < 0.8,
      testCase "a route that drives back over itself covers less, although it never leaves the quote" $
        assertBool "covers under 90 %" $ coverage quote (walk start [(east, 2000), (west, 400), (east, 1400)]) < 0.9,
      testCase "a route along the quote has no loops and misses nothing" $ do
        findLoops quote [] straight @?= []
        missedStretches quote straight @?= [],
      testCase "a route that drives on, turns round and comes back has a loop" $ do
        let route = walk start [(east, 1000), (north, 300), (south, 300), (east, 2000)]
            loops = findLoops quote [] route
        assertBool ("found " <> show loops) $ TurnsBack `elem` loopKinds loops && DoublesBack `elem` loopKinds loops
        case loopExtents quote route loops of
          [(from, to)] -> assertBool ("the loop to cut is " <> show (from, to)) $ from > 970 && from <= 1000 && to >= 1600 && to < 1630
          extents -> assertBool ("the loop to cut is " <> show extents) False,
      testCase "a U-turn the quote makes too is not counted as an extra one" $ do
        let there = walk start [(east, 1000), (north, 300), (south, 300), (east, 500), (north, 300), (south, 300), (east, 1000)]
            kinds uTurnQuote = loopKinds (findLoops uTurnQuote [] there)
        assertBool "two more U-turns than a straight quote" $ UTurns `elem` kinds quote
        assertBool "as many as the same quote" $ UTurns `notElem` kinds SearchRoute {quotedPoints = there, quotedMeters = 3700, quotedSeconds = Nothing},
      testCase "a detour that drives over itself between two quoted points is a loop" $ do
        let route = walk start [(east, 1000), (north, 150), (south, 150), (east, 2000)]
            sent = [start, move start east 900, move start east 1100, move start east 3000]
        assertBool "a detour is found" $ Detour `elem` loopKinds (findLoops quote (zip sent (map Just sent)) route),
      testCase "a missed part of the quote is found with the points around it" $
        case missedStretches quote blockRound of
          [gap] -> isAbout 1050 (metersBetween start (gapStart gap)) >> isAbout 1950 (metersBetween start (gapEnd gap))
          gaps -> assertBool ("found " <> show (length gaps) <> " gaps") False,
      testCase "a way round off the quote is found from where the route leaves it to where it rejoins it" $
        case offQuoteStretches quote blockRound of
          [off] -> do
            assertBool ("leaves at " <> show off.routeFrom) $ off.routeFrom > 950 && off.routeFrom < 1050
            assertBool ("rejoins at " <> show (off.routeTo, off.quoteTo)) $ off.routeTo > 2550 && off.routeTo < 2650 && off.quoteTo > 1950 && off.quoteTo < 2050
            assertBool ("drives further by " <> show off.extraMeters) $ off.extraMeters > 550 && off.extraMeters < 650
          stretches -> assertBool ("found " <> show stretches) False,
      testCase "a route along the quote is never off it" $
        offQuoteStretches quote straight @?= [],
      testCase "the part of a line between two distances is taken with both ends" $ do
        let part = lineBetween quote 1000 1500 straight
        isAbout 500 (lineMeters part)
        map (metersBetween start) (take 1 part <> take 1 (reverse part)) `isAboutAll` [1000, 1500],
      testCase "a line is spread into evenly spaced points, with both ends" $ do
        let spread = resampleLine quote 40 400 [start, move start east 1020]
        length spread @?= 26
        map (metersBetween start) (take 1 (drop 1 spread) <> take 1 (reverse spread)) `isAboutAll` [40.8, 1020]
        length (resampleLine quote 40 10 straight) @?= 10,
      testCase "simplifying keeps the bends and drops the straights" $
        length (simplifyLine 12 (walk start [(east, 1000), (north, 500), (east, 1000)])) @?= 4,
      testCase "thinning keeps both ends" $ do
        thinTo 4 [1 .. 10 :: Int] @?= [1, 4, 7, 10]
        thinTo 20 [1 .. 10 :: Int] @?= [1 .. 10],
      testCase "points too close together, or near the ends, are dropped, but never the ends" $ do
        length (dropCloserThan 25 straight) @?= 101
        let kept = dropNearEnds 55 straight
        length kept @?= 291
        (take 1 kept, take 1 (reverse kept)) @?= (take 1 straight, take 1 (reverse straight)),
      testCase "a line is split at a distance along it" $ do
        let (before, after) = splitAtMeters quote 1234 straight
        isAbout 1234 (lineMeters before)
        isAbout 1766 (lineMeters after)
        take 1 (reverse before) @?= take 1 after,
      testCase "a driver beside a line anywhere along it is as far from it as from the line" $
        metersFromLine (move (move start east 1000) north 40) straight `isAboutMaybe` 40,
      testCase "a line of fewer than two points has nothing to be near" $
        metersFromLine start [start] @?= Nothing,
      testCase "a driver on a route part-way along it joins it where they are" $
        case joinPoints 150 (Just east) (move start east 1000) turningRoute of
          [joinPoint] -> do
            assertBool ("off by " <> show joinPoint.metersOff) $ joinPoint.metersOff < 1
            isAbout 1000 joinPoint.alongMeters
            (joinPoint.stepIndex, joinPoint.againstHeading) @?= (0, False)
          joins -> assertBool ("found " <> show joins) False,
      testCase "a route running against the driver's heading is joined against it" $
        map (.againstHeading) (joinPoints 150 (Just west) (move start east 1000) turningRoute) @?= [True],
      testCase "a route that passes the driver twice can be joined on either pass, in route order" $
        map (.alongMeters) (joinPoints 150 Nothing (move (move start east 500) north 100) uTurnRoute) `isAboutAll` [500, 1700],
      testCase "a route joined part-way starts there as a departure, with the rest of it unchanged" $ do
        let route = turningRoute
        case joinPoints 150 Nothing (move start east 1000) route of
          [joinPoint] -> do
            let joined = cutRouteAt joinPoint route
            isAbout 1500 joined.distance
            case concatMap (.steps) joined.legs of
              first : rest -> do
                isAbout 500 first.distance
                first.maneuver.maneuverType @?= "depart"
                isAbout 90 first.maneuver.bearingAfter
                rest @?= drop 1 (concatMap (.steps) route.legs)
              [] -> assertBool "no steps" False
            map (maybe 0 sum . (.distance)) (mapMaybe (.annotation) joined.legs) `isAboutAll` [1500]
            isAbout 1500 (lineMeters (routeLine joined))
          joins -> assertBool ("found " <> show joins) False,
      testCase "a route joined at its start is unchanged" $
        case joinPoints 150 Nothing start turningRoute of
          joinPoint : _ -> cutRouteAt joinPoint turningRoute @?= turningRoute
          [] -> assertBool "no join" False,
      testCase "a route to a stop part-way along it ends at the stop, with an arrival there" $ do
        let stopAt = move (move start east 1500) north 500
        case endRouteAt stopAt turningRoute of
          Just ended -> do
            isAbout 2000 ended.distance
            case (concatMap (.steps) ended.legs, concatMap (.steps) turningRoute.legs, reverse (routeLine ended)) of
              ([first, second, arrival], original : _, lastPoint : _) -> do
                first @?= original
                isAbout 500 second.distance
                arrival.maneuver.maneuverType @?= "arrive"
                isAbout 0 (metersBetween stopAt lastPoint)
              (steps, _, _) -> assertBool ("got " <> show (length steps) <> " steps") False
            map (maybe 0 sum . (.distance)) (mapMaybe (.annotation) ended.legs) `isAboutAll` [2000]
            isAbout 2000 (lineMeters (routeLine ended))
          Nothing -> assertBool "the stop is on the route" False,
      testCase "a route that never passes within 50 m of the stop is not ended there" $
        endRouteAt (move (move start east 700) north 60) turningRoute @?= Nothing,
      testCase "a route that passes a stop twice ends at the first pass" $
        case endRouteAt (move (move start east 500) north 20) backAlongRoute of
          Just ended -> isAbout 500 ended.distance
          Nothing -> assertBool "the stop is on the route" False,
      testCase "a stop across a divided road is reached after the U-turn, on its side, not on the far side first" $
        case endRouteAt pharmacy dividerRoute of
          Just ended -> do
            -- far side passes 20 m from it at 500 m; the way back passes 5 m from it at 1115 m
            isAbout 1115 ended.distance
            case reverse (routeLine ended) of
              lastPoint : _ -> isAbout 5 (metersBetween pharmacy lastPoint)
              [] -> assertBool "no line" False
          Nothing -> assertBool "the stop is on the route" False,
      testCase "the leg after a stop across a divided road starts on the stop's side" $
        case previousStopOn [pharmacy, move start north 15] (move start north 15) dividerRoute of
          Just (Just stopBefore) -> isAbout 1115 stopBefore.alongMeters
          found -> assertBool ("found " <> show found) False,
      testCase "a closer pass of a stop much later along the route, on another leg, is not where it is reached" $
        -- 8 m from it at 100 m; 2 m from it at 3910 m, beyond 1.5 km on
        fmap (.alongMeters) (stopOnRoute 0 (move (move start east 100) north 8) longBackRoute) `isAboutMaybe` 100,
      testCase "a ride's first leg starts at the route's start: nothing is cut" $
        fmap (fmap (.alongMeters)) (previousStopOn [stopB, stopC] stopB backAlongRoute) @?= Just Nothing,
      testCase "a later leg starts where the route reaches the stop before it" $
        case previousStopOn [stopB, stopC] stopC backAlongRoute of
          Just (Just stopBefore) -> do
            isAbout 1020 stopBefore.alongMeters
            assertBool "at B" $ metersBetween stopB stopBefore.point < 1
          found -> assertBool ("found " <> show found) False,
      testCase "a driver with no heading, on a road the route takes to B and back, joins the leg to C on the way back" $ do
        let driver = move (move start east 500) north 20
        map (.alongMeters) (joinPoints 150 Nothing driver backAlongRoute) `isAboutAll` [500, 1540]
        case previousStopOn [stopB, stopC] stopC backAlongRoute of
          Just (Just stopBefore) -> do
            let leg = cutRouteAt stopBefore backAlongRoute
            isAbout 1020 leg.distance
            -- one pass left, the way back: 520 m on from B
            map (.alongMeters) (joinPoints 150 Nothing driver leg) `isAboutAll` [520]
          found -> assertBool ("found " <> show found) False,
      testCase "a stop that is none of the ride's has no leg" $
        fmap (fmap (.alongMeters)) (previousStopOn [stopB, stopC] (move start east 3000) backAlongRoute) @?= Nothing,
      testCase "the rest of a route starts at the stop asked for and has each place after it, in order" $ do
        let second = move (move start east 1500) north 500
            legEnds = [move start east 600, second, move second north 500]
        case restAfterStop legEnds (move start east 600) turningRoute of
          Just (rest, placesOnRest) -> do
            isAbout 1900 rest.distance
            isAbout 1900 (lineMeters (routeLine rest))
            map (metersBetween (move start east 600)) (take 1 (routeLine rest)) `isAboutAll` [0]
            zipWith metersBetween placesOnRest (drop 1 legEnds) `isAboutAll` [0, 0]
          Nothing -> assertBool "the route passes every stop" False
        case restAfterStop legEnds second turningRoute of
          Just (rest, placesOnRest) -> do
            isAbout 500 rest.distance
            length placesOnRest @?= 1
          Nothing -> assertBool "the route passes every stop" False,
      testCase "a route that misses a stop still ahead, such as one added later, has no rest" $
        fmap snd (restAfterStop [stopB, move start north 540, stopC] stopB backAlongRoute) @?= Nothing,
      testCase "the rest after a stop where the route turns back is the way back" $
        case restAfterStop [stopB, move (move start east 500) north 40, stopC] stopB backAlongRoute of
          Just (rest, placesOnRest) -> do
            isAbout 1020 rest.distance
            -- the stop on the way back is on the way back, not beside it on the way out
            map (metersBetween (move (move start east 500) north 40)) (take 1 placesOnRest) `isAboutAll` [0]
            length placesOnRest @?= 2
          Nothing -> assertBool "the route passes every stop" False,
      testCase "there is no rest after the drop, or after a stop that is none of the ride's" $ do
        fmap snd (restAfterStop [stopB, stopC] stopC backAlongRoute) @?= Nothing
        fmap snd (restAfterStop [stopB, stopC] (move start east 3000) backAlongRoute) @?= Nothing,
      testCase "a quote gives its time for what is left of it on the route, never more than all of it, with its length" $ do
        fmap roundBoth (quoteSecondsFor (timedQuote 10000 2100) (routeOf [[start, move start east 4000]])) @?= Just (840, 10000)
        fmap roundBoth (quoteSecondsFor (timedQuote 10000 2100) (routeOf [[start, move start east 10500]])) @?= Just (2100, 10000)
        fmap roundBoth (quoteSecondsFor (timedQuote 3000 600) (routeOf [[start, move start east 3000]])) @?= Just (600, 3000),
      testCase "a quote with no time gives none" $
        quoteSecondsFor (quoteOf 10000) (routeOf [[start, move start east 4000]]) @?= Nothing,
      testCase "a quote is told from another by its points and length" $ do
        quoteFingerprint quote @?= quoteFingerprint (quoteOf 3000)
        assertBool "another length" $ quoteFingerprint quote /= quoteFingerprint (quoteOf 3100)
        assertBool "other points" $ quoteFingerprint quote /= quoteFingerprint SearchRoute {quotedPoints = blockRound, quotedMeters = 3000, quotedSeconds = Nothing},
      testCase "the navigation route reads as OSRM's route with the lead-in added" $ do
        let osrm = OSRM.NavigationRouteResp {code = "Ok", routes = [], tollsAvoided = False, followsSearchRoute = True}
            withLead mbLeadIn = A.toJSON NavigationRouteRes {code = "Ok", routes = [], tollsAvoided = False, followsSearchRoute = True, leadIn = mbLeadIn, traffic = Nothing, trafficAsOf = Nothing, googleSeconds = Nothing, quoteMeters = Nothing, laterRoute = Nothing}
        case (A.toJSON osrm, withLead Nothing, withLead (Just [start])) of
          (A.Object old, A.Object none, A.Object some) -> do
            foldr KM.delete none ["leadIn", "traffic", "trafficAsOf", "googleSeconds", "quoteMeters", "laterRoute"] @?= old
            KM.lookup "leadIn" some @?= Just (A.toJSON [start])
          _ -> assertBool "not JSON objects" False,
      testCase "a route's slow and jammed stretches go by its speeds and the tier of each step's road" $
        -- 1.5 km of main road at 25 km/h (slow there), then 1 km of residential road: 300 m at 5 km/h (a jam), the
        -- rest at 30 km/h
        case routeTraffic trafficConfig (withTraffic [Just "main", Just "residential"] (replicate 150 (kmph 25) <> replicate 30 (kmph 5) <> replicate 70 (kmph 30)) turningRoute) of
          [(slowFrom, slowTo, TrafficSlow), (jamFrom, jamTo, TrafficJam)] -> do
            isAbout 0 slowFrom
            isAbout 1500 slowTo
            isAbout 1500 jamFrom
            isAbout 1800 jamTo
          stretches -> assertBool ("found " <> show stretches) False,
      testCase "a road of no known tier goes by the default speeds, and a short stretch is left out" $
        -- 100 m at 10 km/h (slow by default), 50 m at 3 km/h (a jam, but under 80 m), the rest at 40 km/h
        case routeTraffic trafficConfig (withTraffic [] (replicate 10 (kmph 10) <> replicate 5 (kmph 3) <> replicate 235 (kmph 40)) turningRoute) of
          [(slowFrom, slowTo, TrafficSlow)] -> isAbout 0 slowFrom >> isAbout 100 slowTo
          stretches -> assertBool ("found " <> show stretches) False,
      testCase "a route at normal speed has no traffic" $
        routeTraffic trafficConfig turningRoute @?= [],
      testCase "a route joined part-way keeps the road class of the step it is joined on" $ do
        let route = withTraffic [Just "main"] (replicate 250 10) turningRoute
        case joinPoints 150 Nothing (move start east 1000) route of
          [joinPoint] -> case concatMap (.steps) (cutRouteAt joinPoint route).legs of
            first : _ -> (NE.head first.intersections).classes @?= Just ["main"]
            [] -> assertBool "no steps" False
          joins -> assertBool ("found " <> show joins) False,
      testCase "a road whose class changes at a junction part-way along a step is judged by each class in turn" $
        -- 9 km/h is a jam on the main road up to 100 m, and slow on the residential road after it
        routeTraffic junctionTrafficConfig junctionRoute `isAboutStretches` [(0, 100, TrafficJam), (100, 300, TrafficSlow)],
      testCase "a route joined past that junction is all on the road from the junction" $
        trafficJoinedAt 150 [(0, 150, TrafficSlow)],
      testCase "a route joined before that junction keeps it, and the road changes there" $
        trafficJoinedAt 50 [(0, 50, TrafficJam), (50, 250, TrafficSlow)]
    ]

-- | Speeds below these are slow or a jam: 12 and 8 km/h, and on main and residential roads their own.
trafficConfig :: OSRMConfig.OSRMTrafficConfig
trafficConfig =
  OSRMConfig.OSRMTrafficConfig
    { jamBelowKmph = 8,
      slowBelowKmph = 12,
      minSegmentLengthMeters = 80,
      tierThresholds =
        Just $
          Map.fromList
            [ (OSRMConfig.Main, OSRMConfig.OSRMTrafficThresholds {jamBelowKmph = 19, slowBelowKmph = 28}),
              (OSRMConfig.Residential, OSRMConfig.OSRMTrafficThresholds {jamBelowKmph = 7, slowBelowKmph = 10})
            ]
    }

kmph :: Double -> Double
kmph = (/ 3.6)

-- | The route with its steps on roads of these classes, in step order (the rest of no class), and these speeds for
-- its pieces in metres a second.
withTraffic :: [Maybe Text] -> [Double] -> OSRM.NavigationRoute -> OSRM.NavigationRoute
withTraffic stepClasses speeds route =
  OSRM.NavigationRoute {geometry = route.geometry, distance = route.distance, duration = route.duration, legs = map onLeg route.legs}
  where
    onLeg leg =
      OSRM.NavigationRouteLeg
        { distance = leg.distance,
          duration = leg.duration,
          steps = zipWith onStep (stepClasses <> repeat Nothing) leg.steps,
          annotation = (\a -> OSRM.NavigationAnnotation {distance = a.distance, duration = a.duration, speed = Just speeds, nodes = a.nodes}) <$> leg.annotation
        }
    onStep className step =
      OSRM.NavigationStep
        { geometry = step.geometry,
          distance = step.distance,
          duration = step.duration,
          name = step.name,
          maneuver = step.maneuver,
          intersections = (\i -> OSRM.NavigationIntersection {location = i.location, classes = (: []) <$> className}) <$> step.intersections
        }

-- | One 300 m step east from 'start' on a road that is main up to a junction 100 m along it and residential after it,
-- driven at 9 km/h.
junctionRoute :: OSRM.NavigationRoute
junctionRoute = OSRM.NavigationRoute {geometry = route.geometry, distance = route.distance, duration = route.duration, legs = map onLeg route.legs}
  where
    route = withTraffic [] (replicate 30 (kmph 9)) (routeOf [walk start [(east, 300)]])
    onLeg leg = OSRM.NavigationRouteLeg {distance = leg.distance, duration = leg.duration, steps = zipWith onStep [0 :: Int ..] leg.steps, annotation = leg.annotation}
    onStep stepAt step
      | stepAt == 0 =
        OSRM.NavigationStep
          { geometry = step.geometry,
            distance = step.distance,
            duration = step.duration,
            name = step.name,
            maneuver = step.maneuver,
            intersections = junctionAt 0 "main" NE.:| [junctionAt 100 "residential"]
          }
      | otherwise = step
    junctionAt meters roadClass = OSRM.NavigationIntersection {location = OSRM.Location (move start east meters), classes = Just [roadClass]}

-- | 'trafficConfig', keeping even the shortest stretch.
junctionTrafficConfig :: OSRMConfig.OSRMTrafficConfig
junctionTrafficConfig = OSRMConfig.OSRMTrafficConfig {jamBelowKmph = 8, slowBelowKmph = 12, minSegmentLengthMeters = 0, tierThresholds = trafficConfig.tierThresholds}

-- | The traffic on 'junctionRoute' for a driver joining it this far along, 5 m beside it.
trafficJoinedAt :: Double -> [(Double, Double, TrafficSpeed)] -> Assertion
trafficJoinedAt meters expected = case joinPoints 20 Nothing (move (move start east meters) north 5) junctionRoute of
  [joinPoint] -> routeTraffic junctionTrafficConfig (cutRouteAt joinPoint junctionRoute) `isAboutStretches` expected
  joins -> assertBool ("found " <> show joins) False

isAboutStretches :: [(Double, Double, TrafficSpeed)] -> [(Double, Double, TrafficSpeed)] -> Assertion
isAboutStretches actual expected = do
  map (\(_, _, level) -> level) actual @?= map (\(_, _, level) -> level) expected
  sequence_ (zipWith (\(fromA, toA, _) (fromE, toE, _) -> isAbout fromE fromA >> isAbout toE toA) actual expected)

-- | Within 1 %, and at least 5.
isAbout :: Double -> Double -> Assertion
isAbout expected actual = assertBool ("expected about " <> show expected <> ", got " <> show actual) $ abs (actual - expected) <= max 5 (0.01 * expected)

isAboutMaybe :: Maybe Double -> Double -> Assertion
isAboutMaybe actual expected = maybe (assertBool "no distance" False) (isAbout expected) actual

isAboutAll :: [Double] -> [Double] -> Assertion
isAboutAll actual expected = do
  length actual @?= length expected
  sequence_ (zipWith isAbout expected actual)

quote :: SearchRoute
quote = quoteOf 3000

roundBoth :: (Double, Double) -> (Int, Int)
roundBoth (seconds, meters) = (round seconds, round meters)

timedQuote :: Double -> Double -> SearchRoute
timedQuote meters seconds = (quoteOf meters) {quotedSeconds = Just seconds}

quoteOf :: Double -> SearchRoute
quoteOf meters = SearchRoute {quotedPoints = straight, quotedMeters = meters, quotedSeconds = Nothing}

-- | The quote, but round a block in the middle of it.
blockRound :: [LatLong]
blockRound = walk start [(east, 1000), (north, 300), (east, 1000), (south, 300), (east, 1000)]

start :: LatLong
start = LatLong 12.93 77.6

-- | 3 km due east from 'start'.
straight :: [LatLong]
straight = walk start [(east, 3000)]

east, north, south, west :: Double
east = 90
north = 0
south = 180
west = 270

-- | 1.5 km east from 'start', then 1 km north.
turningRoute :: OSRM.NavigationRoute
turningRoute = routeOf [walk start [(east, 1500)], walk (move start east 1500) [(north, 1000)]]

-- | 1 km east from 'start', 200 m north, and 1 km back west.
uTurnRoute :: OSRM.NavigationRoute
uTurnRoute = routeOf [walk start [(east, 1000)], walk (move start east 1000) [(north, 200)], walk (move (move start east 1000) north 200) [(west, 1000)]]

-- | 1 km east from 'start', 40 m north, and 1 km back west, close beside the way out.
backAlongRoute :: OSRM.NavigationRoute
backAlongRoute = routeOf [walk start [(east, 1000)], walk (move start east 1000) [(north, 40)], walk (move (move start east 1000) north 40) [(west, 1000)]]

-- | A ride A → B → C on 'backAlongRoute': B where it turns back, C at its end, beside where it started.
stopB, stopC :: LatLong
stopB = move (move start east 1000) north 20
stopC = move start north 40

-- | 800 m east on the far side of a divided road, across its 15 m at a gap, and 800 m back west on the near side.
dividerRoute :: OSRM.NavigationRoute
dividerRoute = routeOf [walk start [(east, 800)], walk (move start east 800) [(north, 15)], walk (move (move start east 800) north 15) [(west, 800)]]

-- | A stop on the near side of 'dividerRoute', 5 m from it and 20 m from the far side.
pharmacy :: LatLong
pharmacy = move (move start east 500) north 20

-- | 2 km east, 10 m north, and 2 km back west.
longBackRoute :: OSRM.NavigationRoute
longBackRoute = routeOf [walk start [(east, 2000)], walk (move start east 2000) [(north, 10)], walk (move (move start east 2000) north 10) [(west, 2000)]]

-- | A one-leg route with a step along each line, driven at 10 m/s, and an arrival.
routeOf :: [[LatLong]] -> OSRM.NavigationRoute
routeOf lines' =
  OSRM.NavigationRoute {geometry = polyline6 points, distance = total, duration = total / 10, legs = [leg]}
  where
    points = concat (zipWith (\i l -> if i == (0 :: Int) then l else drop 1 l) [0 ..] lines')
    pieces = concatMap (\l -> zipWith metersBetween l (drop 1 l)) lines'
    total = sum pieces
    leg = OSRM.NavigationRouteLeg {distance = total, duration = total / 10, steps = map stepOf (zip (0 : map lastHeading lines') lines') <> [arrival], annotation = Just OSRM.NavigationAnnotation {distance = Just pieces, duration = Just (map (/ 10) pieces), speed = Just (map (const 10) pieces), nodes = Nothing}}
    stepOf (before, l) = step l (lineMeters l) "turn" before (firstHeading l)
    arrival = step (take 1 (reverse points)) 0 "arrive" (lastHeading points) 0
    step l meters kind before after =
      OSRM.NavigationStep
        { geometry = polyline6 l,
          distance = meters,
          duration = meters / 10,
          name = Nothing,
          maneuver = OSRM.NavigationManeuver {location = OSRM.Location (firstOf l), bearingBefore = before, bearingAfter = after, maneuverType = kind, modifier = Nothing, exit = Nothing},
          intersections = OSRM.NavigationIntersection {location = OSRM.Location (firstOf l), classes = Nothing} NE.:| []
        }
    firstHeading l = case l of
      a : b : _ -> headingOf a b
      _ -> 0
    lastHeading = firstHeading . reverse . take 2 . reverse
    headingOf (LatLong la1 lo1) (LatLong la2 lo2) = let h = atan2 ((lo2 - lo1) * cos (la1 * pi / 180)) (la2 - la1) * 180 / pi in if h < 0 then h + 360 else h
    firstOf = \case
      p : _ -> p
      [] -> start
    polyline6 = PolyLine.encode . map (\(LatLong la lo) -> LatLong (grid la * 10) (grid lo * 10))
    grid x = fromIntegral (round (x * 1e6) :: Integer) / 1e6

-- | Points every 10 m from @from@ along each (heading in degrees, length in metres) leg in turn.
walk :: LatLong -> [(Double, Double)] -> [LatLong]
walk from legs = from : go from legs
  where
    go _ [] = []
    go p ((heading, len) : rest) =
      let steps = map (\i -> move p heading (fromIntegral i * 10)) [1 .. round (len / 10) :: Int]
       in steps ++ go (last (p : steps)) rest

move :: LatLong -> Double -> Double -> LatLong
move (LatLong la lo) heading m =
  LatLong (la + m * cos h / metersPerDegree) (lo + m * sin h / (metersPerDegree * cos (la * pi / 180)))
  where
    h = heading * pi / 180
    metersPerDegree = 111195
