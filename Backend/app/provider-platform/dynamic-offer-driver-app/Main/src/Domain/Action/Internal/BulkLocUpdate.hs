{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Internal.BulkLocUpdate where

import qualified Data.List.NonEmpty as NE
import Data.Maybe (fromJust)
import Data.OpenApi (ToSchema)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Domain.Action.UI.Ride.EndRide.Internal (getRouteInfoWithShortestDuration)
import qualified Domain.Types as DC
import qualified Domain.Types.Booking as Fields
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import Environment
import EulerHS.Prelude
import Kernel.External.Maps.Types
import Kernel.Types.APISuccess
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Kernel.Utils.DatastoreLatencyCalculator (withTimeAPI)
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.LocationUpdates
import qualified Lib.LocationUpdates as LocUpd
import qualified Lib.LocationUpdates.Internal as LUI
import qualified SharedLogic.CallBAP as CallBAP
import qualified SharedLogic.External.LocationTrackingService.Types as LTS
import SharedLogic.Ride as SRide
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.Ride as QRide
import qualified Tools.Fields as Fields
import qualified Tools.Maps as TM
import Tools.Utils (isDropInsideThreshold)

data BulkLocUpdateReq = BulkLocUpdateReq
  { rideId :: Id DRide.Ride,
    driverId :: Id DP.Person,
    loc :: NonEmpty LTS.LocationUpdate
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

bulkLocUpdate :: BulkLocUpdateReq -> Flow APISuccess
bulkLocUpdate req = withTimeAPI "bulkLocUpdate" "total" $ do
  ride <- withTimeAPI "bulkLocUpdate" "findRide" $ QRide.findById req.rideId >>= fromMaybeM (RideNotFound req.rideId.getId)
  -- The location service only sends a ride's own driver, while the ride is on. NEW is kept because the service
  -- is told the ride started just before the ride row is set to INPROGRESS.
  unless (ride.driverId == req.driverId) $ throwError NotAnExecutor
  if ride.status `elem` [DRide.NEW, DRide.INPROGRESS]
    then addRideLocations req ride
    else do
      logInfo $ "BulkLocUpdate skipped for ride " <> ride.id.getId <> " in status " <> show ride.status
      pure Success

addRideLocations :: BulkLocUpdateReq -> DRide.Ride -> Flow APISuccess
addRideLocations req ride = do
  let driverId = req.driverId
      rideId = req.rideId
      loc = req.loc
      accLoc = NE.filter (\w -> maybe True (< 50) w.acc) loc
      accPoints = map (\w -> LatLong w.lat w.lon) accLoc
  logDebug $ "BulkLocUpdate = " <> show rideId <> " " <> show driverId <> " " <> show loc
  transportConfig <- withTimeAPI "bulkLocUpdate" "getTransporterConfig" $ getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = ride.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound ride.merchantOperatingCityId.getId)
  booking <- withTimeAPI "bulkLocUpdate" "findBooking" $ QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
  merchantId <- fromMaybeM (InternalError "Ride does not have a merchantId") $ ride.merchantId
  let minUpdatesToTriggerSnapToRoad = getMinLocUpdateCountForDistanceCalculation transportConfig ride.tripCategory
  defaultRideInterpolationHandler <- timedInterpolationHandler <$> withTimeAPI "bulkLocUpdate" "buildInterpolationHandler" (LocUpd.buildRideInterpolationHandler merchantId ride.merchantOperatingCityId (Just rideId) False (Just minUpdatesToTriggerSnapToRoad) Nothing)
  rectificationServiceConfig <-
    if DC.shouldRectifyDistantPointsSnapToRoadFailure booking.tripCategory
      then Just <$> withTimeAPI "bulkLocUpdate" "getRectificationServiceConfig" (TM.getServiceConfigForRectifyingSnapToRoadDistantPointsFailure booking.providerId booking.merchantOperatingCityId)
      else pure Nothing
  let isTollApplicable = DC.isTollApplicableForTrip booking.vehicleServiceTier booking.tripCategory
  let passedThroughDrop = any (isDropInsideThreshold booking transportConfig) accPoints
  logDebug $ "Did we passed through drop yet in bulkLocation  " <> show passedThroughDrop <> " and points: " <> show accPoints
  currentTime <- getCurrentTime
  let nowTs = floor $ utcTimeToPOSIXSeconds currentTime
      mkWaypointWithTime w = (LatLong w.lat w.lon, fromMaybe nowTs w.ts)
      allWaypointsWithTime = fmap mkWaypointWithTime loc
      accWaypointsWithTime = map mkWaypointWithTime accLoc
  _ <- withTimeAPI "bulkLocUpdate" "addIntermediateRoutePoints" $ addIntermediateRoutePoints defaultRideInterpolationHandler rectificationServiceConfig isTollApplicable transportConfig.enableTollCrossedNotifications rideId driverId passedThroughDrop (booking.tripCategory == DC.OneWay DC.MeterRide) accWaypointsWithTime allWaypointsWithTime

  let buffertime' = getArrivalTimeBufferOfVehicle transportConfig.arrivalTimeBufferOfVehicle booking.vehicleServiceTier
  whenJust (nonEmpty accPoints) $ \accPointsNE ->
    when (isJust buffertime' && ride.status == DRide.INPROGRESS && isJust ride.estimatedEndTimeRange && isJust ride.toLocation) $ do
      now <- getCurrentTime
      let buffertime = fromJust buffertime'
      let endTimeRange = fromJust ride.estimatedEndTimeRange
      when (now > addUTCTime (secondsToNominalDiffTime (div buffertime 2)) endTimeRange.start && not passedThroughDrop) $
        fork "update estimated end time" $ do
          logDebug $ "Updating estimated end time for ride " <> show rideId
          let toLocation = fromJust ride.toLocation
              currentLatLong = NE.last accPointsNE
              dropLatLong = TM.LatLong {lat = toLocation.lat, lon = toLocation.lon}
          routeResponse <-
            TM.getRoutes merchantId booking.merchantOperatingCityId (Just rideId.getId) $
              TM.GetRoutesReq
                { waypoints = NE.fromList [currentLatLong, dropLatLong],
                  mode = Just TM.CAR,
                  calcPoints = True
                }
          shortestRoute <- getRouteInfoWithShortestDuration routeResponse & fromMaybeM (InternalError "No route found for latlongs")
          (duration :: Seconds) <- shortestRoute.duration & fromMaybeM (InternalError "No duration found for new route")
          let newEstimatedEndTimeRange = SRide.calculateEstimatedEndTimeRange now duration transportConfig.arrivalTimeBufferOfVehicle booking.vehicleServiceTier
          let updatedRide = ride {DRide.estimatedEndTimeRange = newEstimatedEndTimeRange}
          QRide.updateEstimatedEndTimeRange newEstimatedEndTimeRange rideId
          CallBAP.sendRideEstimatedEndTimeRangeUpdateToBAP booking updatedRide
  pure Success
  where
    -- Times the handler's Redis and maps steps under "bulkLocUpdate", so the cost inside
    -- 'addIntermediateRoutePoints' splits into point bookkeeping, snap-to-road and the DB writes.
    timedInterpolationHandler ih =
      ih
        { LUI.addPoints = \driverId points -> withTimeAPI "bulkLocUpdate" "ih.addPoints" $ ih.addPoints driverId points,
          LUI.getWaypointsNumber = withTimeAPI "bulkLocUpdate" "ih.getWaypointsNumber" . ih.getWaypointsNumber,
          LUI.getFirstNwaypoints = \driverId n -> withTimeAPI "bulkLocUpdate" "ih.getFirstNwaypoints" $ ih.getFirstNwaypoints driverId n,
          LUI.deleteFirstNwaypoints = \driverId n -> withTimeAPI "bulkLocUpdate" "ih.deleteFirstNwaypoints" $ ih.deleteFirstNwaypoints driverId n,
          LUI.interpolatePointsAndCalculateDistanceAndToll = \a b c d e f -> withTimeAPI "bulkLocUpdate" "ih.snapToRoadDistanceAndToll" $ ih.interpolatePointsAndCalculateDistanceAndToll a b c d e f,
          LUI.wrapDistanceCalculation = \driverId action -> withTimeAPI "bulkLocUpdate" "ih.wrapDistanceCalculation" $ ih.wrapDistanceCalculation driverId action,
          LUI.updateDistance = \a b c d e f -> withTimeAPI "bulkLocUpdate" "ih.updateDistance" $ ih.updateDistance a b c d e f,
          LUI.updateTollChargesAndNamesAndIds = \a b c d -> withTimeAPI "bulkLocUpdate" "ih.updateTollCharges" $ ih.updateTollChargesAndNamesAndIds a b c d,
          LUI.updateRouteDeviation = \a b c d -> withTimeAPI "bulkLocUpdate" "ih.updateRouteDeviation" $ ih.updateRouteDeviation a b c d
        }
    getMinLocUpdateCountForDistanceCalculation transporterConfig tripCategory =
      case tripCategory of
        (DC.OneWay DC.MeterRide) -> transporterConfig.meterRideBulkLocUpdateBatchSize
        _ -> transporterConfig.normalRideBulkLocUpdateBatchSize
