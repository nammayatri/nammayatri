-- | Collect-payment preview: distance driven so far (Domain.Action.UI.Ride.EndRide.DrivenSoFar).
--
-- End ride adds the driver's end point to the buffered GPS points before measuring, so the preview
-- must measure up to the driver's current location (the request's point) too. Without it the
-- preview left out the last stretch (sandbox ride a93af5cf: 23,124 m previewed, 24,442 m at end
-- ride) and, with only the trip start buffered, wrongly took end ride's failed-distance branch
-- (sandbox ride 4bd681ca: the car did not move, the preview billed a 266 m maps route, end ride 0 m).
module CollectPaymentDrivenDistanceTests (tests) where

import Domain.Action.UI.Ride.EndRide.DrivenSoFar
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMeters)
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Test.Tasty
import Test.Tasty.HUnit

-- | droppedPointsThreshold in the driver app config.
droppedPointsThreshold :: HighPrecMeters
droppedPointsThreshold = 2000

-- | Ride 4bd681ca: trip start (the only buffered point) and the point sent with collect payment.
stillStart, stillCurrent :: LatLong
stillStart = LatLong 12.9421871 77.6220463
stillCurrent = LatLong 12.9421872 77.6220451

-- | Ride a93af5cf: the last points buffered at the last collect payment, and the driver's location then.
movingBuffered :: [LatLong]
movingBuffered = [LatLong 13.1102 77.6056, LatLong 13.11617 77.60812, LatLong 13.12186 77.61073]

movingCurrent :: LatLong
movingCurrent = LatLong 13.1291354 77.6141719

pathLength :: [LatLong] -> HighPrecMeters
pathLength ps = sum (zipWith distanceBetweenInMeters ps (drop 1 ps))

approx :: HighPrecMeters -> HighPrecMeters -> Bool
approx a b = abs (a - b) < 0.01

tests :: TestTree
tests =
  testGroup
    "Collect payment: distance driven so far"
    [ testCase "ride 4bd681ca: only the trip start buffered and the car did not move -> GPS points, 0 m (as end ride)" $ do
        let res = drivenSoFarFromPoints droppedPointsThreshold 0 (Just stillStart) [stillStart] stillCurrent
        hasGpsPoints res @? "expected GPS points: end ride has the start and the end point"
        (distance res < 1) @? ("expected ~0 m, got " <> show (distance res)),
      testCase "ride a93af5cf: the path runs on to the driver's current location" $ do
        let res = drivenSoFarFromPoints droppedPointsThreshold 0 (Just (LatLong 13.1 77.6)) movingBuffered movingCurrent
            expected = pathLength (LatLong 13.1 77.6 : movingBuffered) + distanceBetweenInMeters (LatLong 13.12186 77.61073) movingCurrent
        hasGpsPoints res @? "expected GPS points"
        approx (distance res) expected @? ("expected " <> show expected <> ", got " <> show (distance res)),
      testCase "ride a93af5cf: the stretch after the last buffered point is the ~880 m end ride added" $ do
        let gap = distanceBetweenInMeters (LatLong 13.12186 77.61073) movingCurrent
        (gap > 850 && gap < 900) @? ("fixture: expected ~880 m, got " <> show gap),
      testCase "GPS off for the ride: only the trip start buffered, current location far away -> no GPS points (maps route branch)" $ do
        let res = drivenSoFarFromPoints droppedPointsThreshold 0 (Just stillStart) [stillStart] movingCurrent
        not (hasGpsPoints res) @? "expected no GPS points: end ride's snap of two distant points fails",
      testCase "nothing buffered and nothing snapped -> no GPS points" $
        hasGpsPoints (drivenSoFarFromPoints droppedPointsThreshold 0 (Just stillStart) [] stillCurrent) @?= False,
      testCase "batches snapped mid-ride: snapped distance plus the path from the last snapped point to the current location" $ do
        let lastSnapped = LatLong 13.12186 77.61073
            res = drivenSoFarFromPoints droppedPointsThreshold 5000 (Just lastSnapped) [] movingCurrent
        hasGpsPoints res @? "expected GPS points"
        approx (distance res) (5000 + distanceBetweenInMeters lastSnapped movingCurrent) @? ("got " <> show (distance res)),
      testCase "two or more buffered points keep GPS points even with a long last gap (unchanged)" $
        hasGpsPoints (drivenSoFarFromPoints droppedPointsThreshold 0 (Just stillStart) [stillStart, LatLong 12.943 77.623] (LatLong 13.2 77.7)) @?= True
    ]
