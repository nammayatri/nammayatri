module Domain.Action.UI.NearestRoad
  ( postNearestRoad,
    getNearestWaypoints,
    validateWaypointsCount,
  )
where

import qualified API.Types.UI.NearestRoad as API
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as Person
import qualified Environment
import EulerHS.Prelude hiding (id)
import Kernel.External.Maps.Types (LatLong)
import qualified Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Tools.Error
import qualified Tools.Maps as Maps

-- | Snaps the given coordinate to the nearest road segment.
postNearestRoad ::
  ( Kernel.Prelude.Maybe (Id Person.Person),
    Id Domain.Types.Merchant.Merchant
  ) ->
  API.NearestRoadReq ->
  Environment.Flow API.NearestRoadResp
postNearestRoad (mbPersonId, merchantId) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  validateWaypointsCount req.number
  merchantOperatingCityId <- Maps.getMerchantOperatingCityId personId Nothing
  waypoints <- getNearestWaypoints personId merchantId merchantOperatingCityId req.location req.number
  pure $ API.NearestRoadResp {waypoints}

validateWaypointsCount :: (MonadThrow m, Log m) => Kernel.Prelude.Maybe Int -> m ()
validateWaypointsCount mbNumber =
  whenJust mbNumber $ \number ->
    when (number < 1) $ throwError (InvalidRequest "number must be at least 1")

-- | Nearest road points to the given location, from the OSRM service of the given city. It takes
-- the city rather than reading the person's, so it never touches the person's city cache.
getNearestWaypoints ::
  Id Person.Person ->
  Id Domain.Types.Merchant.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  LatLong ->
  Kernel.Prelude.Maybe Int ->
  Environment.Flow [API.NearestRoadWaypoint]
getNearestWaypoints personId merchantId merchantOperatingCityId location number = do
  response <-
    Maps.getNearestPoints merchantId merchantOperatingCityId (Just personId.getId) $
      Maps.GetNearestPointsReq {point = location, number}
  pure $ map mkWaypoint response.waypoints
  where
    mkWaypoint waypoint =
      API.NearestRoadWaypoint
        { location = waypoint.location,
          name = waypoint.roadName,
          distance = waypoint.distance
        }
