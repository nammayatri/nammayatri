{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Collect-payment preview: distance driven so far, as end ride would measure it when it snaps
-- the GPS points, without calling snap-to-road.
--
-- End ride first adds the driver's end point (with the points the location tracking service still
-- holds) to the buffered points, then measures. The preview has the driver's current location from
-- the request but not the points still held by the location tracking service, so it measures the
-- buffered points and then a straight line to the current location.
module Domain.Action.UI.Ride.EndRide.DrivenSoFar
  ( DrivenSoFar (..),
    drivenSoFarFromPoints,
    pathLength,
    pathNotSnappedYet,
  )
where

import Control.Applicative ((<|>))
import qualified Domain.Types.Booking as SRB
import qualified Domain.Types.Ride as DRide
import Kernel.External.Maps.HasCoordinates (getCoordinates)
import Kernel.External.Maps.Types (LatLong)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Common (HighPrecMeters)
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common (CacheFlow)
import qualified Lib.LocationUpdates.Internal as LocUpdInternal

data DrivenSoFar = DrivenSoFar
  { distance :: HighPrecMeters,
    -- | False when end ride's final snap would fail for lack of GPS points: it then bills the
    -- approximate (maps) route from the trip start to the end point.
    hasGpsPoints :: Bool
  }
  deriving (Show, Eq)

-- | Batches already snapped mid-ride (deviated rides) are in the snapped distance. The points
-- still buffered for the next batch are added as a path from the last snapped point (or the trip
-- start when nothing has been snapped), and the path ends at the driver's current location, as
-- end ride's does.
--
-- With only one buffered point (the trip start), end ride still has two points once it adds the
-- end point, so its snap succeeds: the driver has not moved, or has moved a short way. When the
-- current location is at least the dropped-points threshold away from that point, GPS was off
-- for the ride and end ride's snap fails, so the preview reports no GPS points.
drivenSoFarFromPoints ::
  -- | Dropped-points threshold: a gap from the last known point this long means GPS points were lost.
  HighPrecMeters ->
  -- | Distance already snapped mid-ride (ride.traveledDistance).
  HighPrecMeters ->
  -- | Where the buffered path starts: the last snapped point, or the trip start when nothing has been snapped.
  Maybe LatLong ->
  -- | Points buffered for the next snap batch.
  [LatLong] ->
  -- | Driver's current location (the collect-payment request's point).
  LatLong ->
  DrivenSoFar
drivenSoFarFromPoints droppedPointsThreshold snappedDistance mbStartPoint bufferedPoints currentPoint =
  DrivenSoFar
    { distance = snappedDistance + pathLength (knownPoints <> [currentPoint]),
      hasGpsPoints = snappedDistance > 0 || length bufferedPoints >= 2 || (length bufferedPoints == 1 && currentPointNearLastKnown)
    }
  where
    knownPoints = maybeToList mbStartPoint <> bufferedPoints
    currentPointNearLastKnown = maybe True (\lastKnown -> distanceBetweenInMeters lastKnown currentPoint < droppedPointsThreshold) (listToMaybe (reverse knownPoints))

-- | The length of a path of points, joined by straight lines.
pathLength :: [LatLong] -> HighPrecMeters
pathLength path = sum (zipWith distanceBetweenInMeters path (drop 1 path))

-- | The driven path not measured yet: where it starts (the last snapped point, or the trip start when nothing has been
-- snapped) and the points buffered for the next snap batch.
pathNotSnappedYet :: CacheFlow m r => SRB.Booking -> DRide.Ride -> m (Maybe LatLong, [LatLong])
pathNotSnappedYet booking ride = do
  bufferedPoints <- LocUpdInternal.getAllWaypointsImplementation ride.driverId
  mbSnapState :: Maybe LocUpdInternal.SnapToRoadState <- Redis.safeGet (LocUpdInternal.onRideSnapToRoadStateKey ride.driverId)
  let lastSnappedPoint = mbSnapState >>= (.distanceCalcReferencePoint)
      tripStart = ride.tripStartPos <|> Just (getCoordinates booking.fromLocation)
      startPoint = lastSnappedPoint <|> (if ride.traveledDistance > 0 then Nothing else tripStart)
  pure (startPoint, bufferedPoints)
