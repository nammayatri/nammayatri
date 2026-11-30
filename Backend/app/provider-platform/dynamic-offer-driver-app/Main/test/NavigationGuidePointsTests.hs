{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}

-- | Guide points for the in-app navigation drop route: only where the quoted route leaves OSRM's own
-- route, and a guided route that comes out much longer than the quote is dropped.
module NavigationGuidePointsTests (tests) where

import "dynamic-offer-driver-app" Domain.Action.UI.Route (addsDetour, divergenceGuidePoints)
import "mobility-core" Kernel.External.Maps.OSRM.RoadsClient (NavigationRoute (..), NavigationRouteResp (..))
import "mobility-core" Kernel.External.Maps.Types (LatLong (..))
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
      testCase "a route with fewer than two points gets no guide points" $ do
        divergenceGuidePoints [] straight @?= []
        divergenceGuidePoints straight [start] @?= [],
      testCase "a guided route up to 50 m, or 3 % of the quote, longer than the quote is kept" $ do
        addsDetour (Just 1000) (routeOf 1050) @?= False
        addsDetour (Just 5000) (routeOf 5150) @?= False
        addsDetour (Just 5000) (routeOf 4800) @?= False,
      testCase "a guided route longer than the quote by more than that is dropped" $ do
        addsDetour (Just 1000) (routeOf 1051) @?= True
        addsDetour (Just 5000) (routeOf 5151) @?= True,
      testCase "without the quote's length a guided route is kept" $
        addsDetour Nothing (routeOf 9000) @?= False
    ]

start :: LatLong
start = LatLong 12.93 77.6

-- | 3 km due east from 'start': the plain route in these tests.
straight :: [LatLong]
straight = walk start [(east, 3000)]

east, north, south :: Double
east = 90
north = 0
south = 180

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
