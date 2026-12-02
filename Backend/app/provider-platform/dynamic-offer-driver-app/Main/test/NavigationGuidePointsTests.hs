{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | Guide points for the in-app navigation drop route: only where the quoted route leaves OSRM's own
-- route, and a guided route that comes out much longer than the quote is dropped.
module NavigationGuidePointsTests (tests) where

import "dynamic-offer-driver-app" Domain.Action.UI.Route (addsDetour, divergenceGuidePoints, matchWindow, maxMatchPoints, packWindows, quoteLength)
import "mobility-core" Kernel.External.Maps.OSRM.RoadsClient (NavigationRoute (..), NavigationRouteResp (..))
import "mobility-core" Kernel.External.Maps.Types (LatLong (..))
import "mobility-core" Kernel.Types.Common (Meters (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Prelude

tests :: TestTree
tests =
  testGroup
    "navigation guide points"
    [ testCase "no guide points where the quote and the plain route agree" $
        divergenceGuidePoints straight straight @?= [],
      testCase "one guide point on a stretch where the quote takes another road" $ do
        let points = divergenceGuidePoints (walk start [(east, 1000), (north, 300), (east, 1000), (south, 300), (east, 1000)]) straight
        length points @?= 1
        assertBool "the point is on the other road, 300 m north" $ all (\p -> lat p - lat start > 0.0025) points,
      testCase "one guide point for each stretch where the quote takes another road" $
        length (divergenceGuidePoints (walk start [(east, 500), (north, 200), (east, 500), (south, 200), (east, 500), (north, 200), (east, 500), (south, 200), (east, 1000)]) straight) @?= 2,
      testCase "no guide point where the quote leaves the plain route only near the destination" $
        divergenceGuidePoints (walk start [(east, 2900), (north, 150)]) (walk start [(east, 3000)]) @?= [],
      testCase "a guide point where the quote passes near the destination and comes back to it" $ do
        -- the drop is 1 km east, across a divided road; the plain route turns across at the drop, the quote
        -- drives on 180 m to turn back. Its points past the drop are within 200 m of it as the crow flies but
        -- over 200 m from it by road, so they are mid-trip and the furthest one is kept
        let quoted = walk start [(east, 1180), (north, 30), (west, 180)]
            plainLine = walk start [(east, 1000), (north, 30)]
            points = divergenceGuidePoints quoted plainLine
        length points @?= 1
        assertBool "the point is on the way out, past the drop" $ all (\p -> metersApart start p > 1150) points,
      testCase "a guide point where the plain route goes out and back and only later drives the quote's road" $ do
        -- the plain route goes 500 m north, turns back past the start and on south; the quote goes straight
        -- south. Every quoted point lies on the plain route's last leg, so measuring the whole plain route
        -- would find none off it, but the plain route only gets there after its 1 km out-and-back
        let quoted = walk start [(south, 1000)]
            plainLine = walk start [(north, 500), (south, 1500)]
        length (divergenceGuidePoints quoted plainLine) @?= 1,
      testCase "quoted points after a long detour still match the plain route although the two lengths differ" $
        -- the quote takes a road 600 m longer near the start; from then on both drive the same 8 km, with the
        -- quote 600 m further along at every point: still only the one stretch
        length (divergenceGuidePoints (walk start [(east, 500), (north, 300), (east, 500), (south, 300), (east, 8000)]) (walk start [(east, 9000)])) @?= 1,
      testCase "a route with fewer than two points gets no guide points" $ do
        divergenceGuidePoints [] straight @?= []
        divergenceGuidePoints straight [start] @?= [],
      testCase "a guided route up to 50 m, or 3 % of the quote, longer than the quote is kept" $ do
        addsDetour 1000 (routeOf 1050) @?= False
        addsDetour 5000 (routeOf 5150) @?= False
        addsDetour 5000 (routeOf 4800) @?= False,
      testCase "a guided route longer than the quote by more than that is dropped" $ do
        addsDetour 1000 (routeOf 1051) @?= True
        addsDetour 5000 (routeOf 5151) @?= True,
      testCase "the quote's length is the one cached with it when there is one" $
        quoteLength (Just (Meters 5000)) straight @?= 5000,
      testCase "without a cached length the quote's length is measured along its points" $
        assertBool "a 3 km straight quote measures about 3000 m" $ abs (quoteLength Nothing straight - 3000) < 5,
      testCase "without a cached length a guided route much longer than the quote's points is still dropped" $ do
        -- the case that used to skip the check: the quote's length comes from its points (3 km) instead
        addsDetour (quoteLength Nothing straight) (routeOf 3600) @?= True
        addsDetour (quoteLength Nothing straight) (routeOf 3050) @?= False,
      testCase "the /match window is the quoted route 200 m either side of the guide point, a point every 20 m" $ do
        -- two Google points 3 km apart, as Google draws a straight road; the guide point 1 km along it
        let quoted = [start, move start east 3000]
            along = [0, 3000]
            guide = move start east 1000
            (window, guideIndex) = matchWindow quoted along (guide, 1000)
        length window @?= 21
        guideIndex @?= 10
        window !! guideIndex @?= guide
        assertBool "every point is on the line, about 20 m from the next" $
          and (zipWith (\a b -> abs (metersApart a b - 20) < 0.5) window (drop 1 window)),
      testCase "one guide point's /match window always fits in a single /match call" $ do
        -- a guide point in the middle of a long route gets the largest window; packWindows cannot split a window,
        -- so a window over the server's limit would make every /match call for it fail with TooBig
        let quoted = [start, move start east 10000]
            (window, _) = matchWindow quoted [0, 10000] (move start east 5000, 5000)
        assertBool ("a window has " <> show (length window) <> " points, more than " <> show maxMatchPoints) $
          length window <= maxMatchPoints,
      testCase "near the start of the quoted route the /match window starts at the route's start" $ do
        let quoted = [start, move start east 3000]
            (window, guideIndex) = matchWindow quoted [0, 3000] (move start east 50, 50)
        guideIndex @?= 2
        length window @?= 13,
      testCase "the /match windows are sent in as few calls as fit 99 points each, in order" $ do
        let windows = [(replicate 21 'x', i) | i <- [0 .. 9 :: Int]]
            calls = packWindows windows
        map length calls @?= [4, 4, 2]
        concat calls @?= windows
        assertBool "no call has more than 99 points" $ all (\call -> sum (map (length . fst) call) <= 99) calls
    ]

-- | Straight-line metres between two nearby points, on a flat projection.
metersApart :: LatLong -> LatLong -> Double
metersApart (LatLong la1 lo1) (LatLong la2 lo2) =
  let k = 111195
   in sqrt (((la2 - la1) * k) ^ (2 :: Int) + ((lo2 - lo1) * k * cos (la1 * pi / 180)) ^ (2 :: Int))

start :: LatLong
start = LatLong 12.93 77.6

-- | 3 km due east from 'start': the plain route in these tests.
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

-- | A navigation response whose only route is @meters@ long.
routeOf :: Double -> NavigationRouteResp
routeOf meters = NavigationRouteResp "Ok" [NavigationRoute "" meters 0 []] False True
