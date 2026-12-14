{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | What decides whether a route follows the quoted one: its length, how much of the quote it covers, and its loops.
module NavigationRouteChecksTests (tests) where

import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import "dynamic-offer-driver-app" Domain.Action.UI.Route (NavigationRouteRes (..))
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
        assertBool "as many as the same quote" $ UTurns `notElem` kinds SearchRoute {quotedPoints = there, quotedMeters = 3700},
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
      testCase "a driver beside a route's start is as far from it as from the route" $
        metersFromLineStart 300 (move (move start east 100) north 40) straight `isAboutMaybe` 40,
      testCase "a driver further along a route than its start is as far from it as from the start's end" $
        metersFromLineStart 300 (move start east 1000) straight `isAboutMaybe` 700,
      testCase "a line of fewer than two points has no start to be near" $
        metersFromLineStart 300 start [start] @?= Nothing,
      testCase "a quote is told from another by its points and length" $ do
        quoteFingerprint quote @?= quoteFingerprint (quoteOf 3000)
        assertBool "another length" $ quoteFingerprint quote /= quoteFingerprint (quoteOf 3100)
        assertBool "other points" $ quoteFingerprint quote /= quoteFingerprint SearchRoute {quotedPoints = blockRound, quotedMeters = 3000},
      testCase "the navigation route reads as OSRM's route with the lead-in added" $ do
        let osrm = OSRM.NavigationRouteResp {code = "Ok", routes = [], tollsAvoided = False, followsSearchRoute = True}
            withLead mbLeadIn = A.toJSON NavigationRouteRes {code = "Ok", routes = [], tollsAvoided = False, followsSearchRoute = True, leadIn = mbLeadIn}
        case (A.toJSON osrm, withLead Nothing, withLead (Just [start])) of
          (A.Object old, A.Object none, A.Object some) -> do
            KM.delete "leadIn" none @?= old
            KM.lookup "leadIn" some @?= Just (A.toJSON [start])
          _ -> assertBool "not JSON objects" False
    ]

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

quoteOf :: Double -> SearchRoute
quoteOf meters = SearchRoute {quotedPoints = straight, quotedMeters = meters}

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
