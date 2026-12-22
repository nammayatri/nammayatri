-- | Pure route-scanning tests for Toll.SharedLogic.TollsDetector.scanRouteForTolls.
--
-- Guards against regression of #17955, where an unmatched start gate stopped the scan
-- early and silently dropped every later toll on the same route.
module TollScanTests (tests) where

import qualified Data.Aeson as Aeson
import Data.Time (UTCTime (..), fromGregorian)
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude
import Kernel.Types.Common (Currency (..), HighPrecMoney, mkPrice)
import Kernel.Types.Id (Id (..), getId)
import Kernel.Utils.ComputeIntersection (LineSegment (..))
import Test.Tasty
import Test.Tasty.HUnit
import Toll.Domain.Types.Toll (Toll (..))
import Toll.Domain.Types.TollGate (TollGate (..), lineSegmentToLineString)
import Toll.SharedLogic.TollsDetector (TollInfo (..), emptyTollInfo, scanRouteForTolls)

fixtureTime :: UTCTime
fixtureTime = UTCTime (fromGregorian 2026 11 30) 0

-- | A point on the horizontal test line lat = 1 at the given longitude.
pt :: Double -> LatLong
pt = LatLong 1

-- | A vertical line gate at the given longitude spanning lat in [0, 2].
lineGate :: Double -> TollGate
lineGate lon =
  LineGate $ lineSegmentToLineString $ LineSegment (LatLong 0 lon) (LatLong 2 lon)

-- | GeoJSON square polygon covering lon in [0, 2], lat in [0, 2].
polyGateStart :: TollGate
polyGateStart =
  fromMaybe (error "invalid test start polygon") $
    Aeson.decode "{\"type\":\"Polygon\",\"coordinates\":[[[0,0],[2,0],[2,2],[0,2],[0,0]]]}"

-- | GeoJSON square polygon far from the test route: lon in [10, 12], lat in [10, 12].
polyGateUnreachedEnd :: TollGate
polyGateUnreachedEnd =
  fromMaybe (error "invalid test end polygon") $
    Aeson.decode "{\"type\":\"Polygon\",\"coordinates\":[[[10,10],[12,10],[12,12],[10,12],[10,10]]]}"

mkToll :: Text -> Text -> HighPrecMoney -> [TollGate] -> [TollGate] -> Maybe Int -> Toll
mkToll tollId tollName amount startGates endGates maxCount =
  Toll
    { id = Id tollId,
      isAutoRickshawAllowed = True,
      isAutoRickshawTollChargeApplicable = Just False,
      isTwoWheelerAllowed = Just True,
      isTwoWheelerTollChargeApplicable = Just False,
      maxTollCountInRide = maxCount,
      name = tollName,
      price = mkPrice (Just INR) amount,
      tollEndGates = endGates,
      tollStartGates = startGates,
      merchantId = Nothing,
      merchantOperatingCityId = Nothing,
      createdAt = fixtureTime,
      updatedAt = fixtureTime
    }

pendingIds :: [Toll] -> [Text]
pendingIds = map (getId . (.id))

tests :: TestTree
tests =
  testGroup
    "Toll detector: scanRouteForTolls"
    [ testCase "unmatched start of A then full crossing of B bills B and keeps A pending" $
        let tollA = mkToll "toll-a" "Toll A" 50 [lineGate 1] [lineGate 99] Nothing
            tollB = mkToll "toll-b" "Toll B" 120 [lineGate 3] [lineGate 5] Nothing
            (info, pending) = scanRouteForTolls [] Nothing (map pt [0, 2, 4, 6]) [tollA, tollB] emptyTollInfo
         in do
              info.tollCharges @?= 120
              info.tollNames @?= ["Toll B"]
              info.tollIds @?= ["toll-b"]
              pendingIds pending @?= ["toll-a"],
      testCase "full crossings of A then B bills both with nothing pending" $
        let tollA = mkToll "toll-a" "Toll A" 50 [lineGate 1] [lineGate 3] Nothing
            tollB = mkToll "toll-b" "Toll B" 120 [lineGate 5] [lineGate 7] Nothing
            (info, pending) = scanRouteForTolls [] Nothing (map pt [0, 2, 4, 6, 8]) [tollA, tollB] emptyTollInfo
         in do
              info.tollCharges @?= 170
              info.tollNames @?= ["Toll A", "Toll B"]
              info.tollIds @?= ["toll-a", "toll-b"]
              pendingIds pending @?= [],
      testCase "same start and end gate crossed once is billed once" $
        let toll = mkToll "toll-a" "Toll A" 120 [lineGate 1] [lineGate 1] Nothing
            (info, pending) = scanRouteForTolls [] Nothing (map pt [0, 2, 4]) [toll] emptyTollInfo
         in do
              info.tollCharges @?= 120
              info.tollNames @?= ["Toll A"]
              info.tollIds @?= ["toll-a"]
              pendingIds pending @?= [],
      testCase "toll crossed twice with maxTollCountInRide = 1 is billed once" $
        let tollB = mkToll "toll-b" "Toll B" 120 [lineGate 1] [lineGate 1] (Just 1)
            (info, pending) = scanRouteForTolls [] Nothing (map pt [0, 2, 0]) [tollB] emptyTollInfo
         in do
              info.tollCharges @?= 120
              info.tollNames @?= ["Toll B"]
              info.tollIds @?= ["toll-b"]
              pendingIds pending @?= [],
      testCase "two tolls sharing a start gate with only one exit crossed bills that toll" $
        let toll1 = mkToll "toll-1" "Toll 1" 50 [lineGate 1] [lineGate 99] Nothing
            toll2 = mkToll "toll-2" "Toll 2" 80 [lineGate 1] [lineGate 3] Nothing
            (info, pending) = scanRouteForTolls [] Nothing (map pt [0, 2, 4]) [toll1, toll2] emptyTollInfo
         in do
              info.tollCharges @?= 80
              info.tollNames @?= ["Toll 2"]
              info.tollIds @?= ["toll-2"]
              pendingIds pending @?= [],
      testCase "polygon start with no exit then a line toll bills the line toll and keeps the polygon pending" $
        let polyToll = mkToll "poly-toll" "City Polygon Test" 5 [polyGateStart] [polyGateUnreachedEnd] Nothing
            lineToll = mkToll "line-toll" "Yerthiganahalli" 120 [lineGate 4] [lineGate 4] Nothing
            (info, pending) = scanRouteForTolls [] Nothing (map pt [0.5, 1.5, 3, 5]) [polyToll, lineToll] emptyTollInfo
         in do
              info.tollCharges @?= 120
              info.tollNames @?= ["Yerthiganahalli"]
              info.tollIds @?= ["line-toll"]
              pendingIds pending @?= ["poly-toll"]
    ]
