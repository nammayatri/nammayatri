{-# LANGUAGE OverloadedStrings #-}

-- | Per-batch toll check during a ride (Lib.LocationUpdates.withoutPreviousBatchSegment).
--
-- Each location batch reaches the toll check with the previous batch's last two points in front of
-- it (see Lib.LocationUpdates.Internal.recalcDistanceBatches). Scanning that repeated segment again
-- counted a toll crossed on it twice: two toll-crossed pushes and the collect-payment preview billing
-- the toll twice (sandbox ride 465016ee, Yerthiganahalli crossed once, billed Rs 240 in the preview).
-- The toll check must scan every segment of the trace exactly once.
module TollBatchOverlapTests (tests) where

import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude
import Kernel.Utils.ComputeIntersection (LineSegment (..), doIntersect)
import Lib.LocationUpdates (withoutPreviousBatchSegment)
import Test.Tasty
import Test.Tasty.HUnit

-- | Yerthiganahalli Toll Plaza (Airport): one line used as both start and end gate.
yerthiganahalliGate :: LineSegment
yerthiganahalliGate = LineSegment (LatLong 13.1939715410863 77.64957155047261) (LatLong 13.193148626817672 77.65017242085202)

-- | Three consecutive location batches of ride 465016ee (10:27:21, 10:27:57, 10:28:26).
batch1, batch2, batch3 :: [LatLong]
batch1 = [LatLong 13.16207 77.62737, LatLong 13.1672333 77.630805, LatLong 13.17279 77.6334, LatLong 13.1792433 77.6377]
batch2 = [LatLong 13.18416 77.6412483, LatLong 13.188955 77.64469, LatLong 13.19312 77.64882, LatLong 13.195325 77.6522]
batch3 = [LatLong 13.19808 77.65614, LatLong 13.2012 77.66126, LatLong 13.1983 77.666, LatLong 13.19828 77.67227]

lastTwo :: [a] -> [a]
lastTwo xs = drop (length xs - 2) xs

-- | What recalcDistanceBatches hands the deviation checks: the previous batch's last two points in
-- front of the batch, and the segment between them.
withPreviousPoints :: [LatLong] -> [LatLong] -> (Maybe LineSegment, [LatLong])
withPreviousPoints previousBatch batch = case lastTwo previousBatch of
  [a, b] -> (Just (LineSegment a b), [a, b] <> batch)
  prev -> (Nothing, prev <> batch)

segments :: [LatLong] -> [LineSegment]
segments ps = zipWith LineSegment ps (drop 1 ps)

-- | The routes the toll check scans for each batch of a ride.
tollCheckRoutes :: [[LatLong]] -> [[LatLong]]
tollCheckRoutes batches = zipWith route ([] : batches) batches
  where
    route previousBatch batch = uncurry withoutPreviousBatchSegment (withPreviousPoints previousBatch batch)

gateCrossings :: [[LatLong]] -> Int
gateCrossings routes = length [s | route <- routes, s <- segments route, doIntersect s yerthiganahalliGate]

tests :: TestTree
tests =
  testGroup
    "Per-batch toll check: batch overlap"
    [ testCase "first batch of a ride (no previous segment) is scanned as is" $
        withoutPreviousBatchSegment Nothing batch1 @?= batch1,
      testCase "batch starting with the previous segment drops only its first point" $
        let (prevSeg, route) = withPreviousPoints batch1 batch2
         in withoutPreviousBatchSegment prevSeg route @?= (LatLong 13.1792433 77.6377 : batch2),
      testCase "batch not starting with the previous segment is scanned as is" $
        withoutPreviousBatchSegment (Just (LineSegment (LatLong 1 1) (LatLong 2 2))) batch2 @?= batch2,
      testCase "previous segment with fewer than two points is scanned as is" $
        withoutPreviousBatchSegment (Just (LineSegment (LatLong 1 1) (LatLong 2 2))) [LatLong 1 1] @?= [LatLong 1 1],
      testCase "ride 465016ee: the toll is crossed on the last segment of a batch" $
        any (`doIntersect` yerthiganahalliGate) (segments batch2) && not (any (`doIntersect` yerthiganahalliGate) (segments batch3))
          @? "fixture: the gate is crossed on batch2's last segment only",
      testCase "ride 465016ee: with the repeated segment the toll was counted twice" $
        gateCrossings [snd (withPreviousPoints [] batch1), snd (withPreviousPoints batch1 batch2), snd (withPreviousPoints batch2 batch3)] @?= 2,
      testCase "ride 465016ee: the toll check now counts the toll once" $
        gateCrossings (tollCheckRoutes [batch1, batch2, batch3]) @?= 1,
      testCase "every segment of the trace is scanned exactly once, including the ones joining batches" $
        concatMap segments (tollCheckRoutes [batch1, batch2, batch3]) @?= segments (batch1 <> batch2 <> batch3)
    ]
