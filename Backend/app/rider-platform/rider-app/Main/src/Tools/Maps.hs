{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Tools.Maps
  ( module Reexport,
    autoComplete,
    getDistance,
    getDistances,
    getPlaceDetails,
    getPlaceName,
    searchDestinations,
    getRoutes,
    getFrfsAutocompleteDistances,
    snapToRoad,
    getPickupRoutes,
    getTripRoutes,
    getDistanceForCancelRide,
    getDistanceForScheduledRides,
    getRoutesForScheduledRides,
    getDistanceViaOSRM,
    getMerchantOperatingCityId,
    getMultimodalWalkDistance,
    getMultimodalJourneyDistances,
    getBetterPointWalkDistance,
    getInstructionRoute,
    getMapsServiceOverrideFromTags,
    getRoutesForService,
    getNearestPoints,
    getRoadsNear,
    getRoadDetails,
    getRouteAtDeparture,
  )
where

import qualified Data.Text as T
import Data.Time (defaultTimeLocale, formatTime)
import qualified Domain.Action.UI.Person as Fields
import Domain.Types.Merchant
import Domain.Types.MerchantOperatingCity (MerchantOperatingCity (..))
import qualified Domain.Types.MerchantServiceConfig as DMSC
import Domain.Types.MerchantServiceUsageConfig (MerchantServiceUsageConfig)
import qualified Domain.Types.MerchantServiceUsageConfig as Fields
import Domain.Types.Person (Person)
import Kernel.External.Encryption (decrypt)
import Kernel.External.Maps as Reexport hiding
  ( autoComplete,
    getDistance,
    getDistances,
    getPlaceDetails,
    getPlaceName,
    getRoutes,
    searchDestinations,
    snapToRoad,
  )
import qualified Kernel.External.Maps as Maps
import qualified Kernel.External.Maps.Google.MapsClient as GoogleMaps
import qualified Kernel.External.Maps.Google.PolyLinePoints as PolyLinePoints
import qualified Kernel.External.Maps.Interface.OSRM as OSRM
import qualified Kernel.External.Maps.OSRM.RoadsClient as OSRMRoads
import Kernel.External.Types (ServiceFlow)
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified Lib.Yudhishthira.Types as YTypes
import qualified Storage.CachedQueries.Merchant as SMerchant
import qualified Storage.CachedQueries.Person as CQP
import Storage.ConfigPilot.Config.MerchantServiceConfig (MerchantServiceConfigDimensions (..))
import Storage.ConfigPilot.Config.MerchantServiceUsageConfig (MerchantServiceUsageConfigDimensions (..))
import Tools.Error

getDistance ::
  ( ServiceFlow m r,
    HasCoordinates a,
    HasCoordinates b,
    ToJSON a,
    ToJSON b
  ) =>
  Id Merchant ->
  Id MerchantOperatingCity ->
  Maybe Text ->
  GetDistanceReq a b ->
  m (GetDistanceResp a b)
getDistance = runWithServiceConfig Maps.getDistance (.getDistances)

getDistanceForCancelRide ::
  ( ServiceFlow m r,
    HasCoordinates a,
    HasCoordinates b,
    ToJSON a,
    ToJSON b
  ) =>
  Id Merchant ->
  Id MerchantOperatingCity ->
  Maybe Text ->
  GetDistanceReq a b ->
  m (GetDistanceResp a b)
getDistanceForCancelRide = runWithServiceConfig Maps.getDistance (.getDistancesForCancelRide)

getDistanceViaOSRM ::
  ( ServiceFlow m r,
    HasCoordinates a,
    HasCoordinates b,
    ToJSON a,
    ToJSON b
  ) =>
  Id Merchant ->
  Id MerchantOperatingCity ->
  Maybe Text ->
  GetDistanceReq a b ->
  m (GetDistanceResp a b)
getDistanceViaOSRM merchantId merchantOperatingCityId = runWithExplicitServiceConfig Maps.getDistance merchantId merchantOperatingCityId Maps.OSRM

getDistanceForScheduledRides ::
  ( ServiceFlow m r,
    HasCoordinates a,
    HasCoordinates b,
    ToJSON a,
    ToJSON b
  ) =>
  Id Merchant ->
  Id MerchantOperatingCity ->
  Maybe Text ->
  GetDistanceReq a b ->
  m (GetDistanceResp a b)
getDistanceForScheduledRides = runWithServiceConfig Maps.getDistance (.getDistancesForScheduledRides)

getRoutesForScheduledRides :: (ServiceFlow m r) => Id Merchant -> Id MerchantOperatingCity -> Maybe Text -> GetRoutesReq -> m GetRoutesResp
getRoutesForScheduledRides merchantId merchantOperatingCityId entityId req = do
  merchant <- SMerchant.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  runWithServiceConfig (callGetRoutesWrapper merchant.isAvoidToll) (.getDistancesForScheduledRides) merchantId merchantOperatingCityId entityId req

getDistances ::
  ( ServiceFlow m r,
    HasCoordinates a,
    HasCoordinates b,
    ToJSON a,
    ToJSON b
  ) =>
  Id Merchant ->
  Id MerchantOperatingCity ->
  Maybe Text ->
  GetDistancesReq a b ->
  m (GetDistancesResp a b)
getDistances = runWithServiceConfig Maps.getDistances (.getDistances)

getMultimodalWalkDistance ::
  ( ServiceFlow m r,
    HasCoordinates a,
    HasCoordinates b,
    ToJSON a,
    ToJSON b
  ) =>
  Id Merchant ->
  Id MerchantOperatingCity ->
  Maybe Text ->
  GetDistanceReq a b ->
  m (GetDistanceResp a b)
getMultimodalWalkDistance = runWithServiceConfig Maps.getDistance (.getMultimodalWalkDistance)

getMultimodalJourneyDistances ::
  ( ServiceFlow m r,
    HasCoordinates a,
    HasCoordinates b,
    ToJSON a,
    ToJSON b
  ) =>
  Id Merchant ->
  Id MerchantOperatingCity ->
  Maybe Text ->
  GetDistancesReq a b ->
  m (GetDistancesResp a b)
getMultimodalJourneyDistances = runWithServiceConfig Maps.getDistances (.getMultimodalWalkDistance)

-- | The walk to a walk-and-save pickup/drop, on its own provider slot so a city can pick
-- which provider pays for it.
getBetterPointWalkDistance ::
  ( ServiceFlow m r,
    HasCoordinates a,
    HasCoordinates b,
    ToJSON a,
    ToJSON b
  ) =>
  Id Merchant ->
  Id MerchantOperatingCity ->
  Maybe Text ->
  GetDistanceReq a b ->
  m (GetDistanceResp a b)
getBetterPointWalkDistance = runWithServiceConfig Maps.getDistance (.getBetterPointWalkDistance)

getRoutes :: (ServiceFlow m r) => Maybe Bool -> Id Person -> Id Merchant -> Maybe (Id MerchantOperatingCity) -> Maybe Text -> GetRoutesReq -> m GetRoutesResp
getRoutes isAvoidToll personId merchantId mbMOCId entityId req = do
  merchant <- SMerchant.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  mOCId <- getMerchantOperatingCityId personId mbMOCId
  runWithServiceConfig (callGetRoutesWrapper $ fromMaybe merchant.isAvoidToll isAvoidToll) (.getRoutes) merchantId mOCId entityId req

getPickupRoutes :: (ServiceFlow m r) => Id Merchant -> Id MerchantOperatingCity -> MapsService -> Maybe Text -> GetRoutesReq -> m GetRoutesResp
getPickupRoutes merchantId merchantOperatingCityId service entityId req = do
  merchant <- SMerchant.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  merchantMapsServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, merchantId = merchantId.getId, serviceName = Just (DMSC.MapsService service)}) Nothing
      >>= fromMaybeM (MerchantServiceConfigNotFound merchantId.getId "Maps" (show service))
  case merchantMapsServiceConfig.serviceConfig of
    DMSC.MapsServiceConfig msc -> Maps.getRoutes entityId (Just merchantOperatingCityId.getId) merchant.isAvoidToll msc req
    _ -> throwError $ InternalError "Unknown Service Config"

getRoutesForService :: (ServiceFlow m r) => Id Merchant -> Id MerchantOperatingCity -> MapsService -> Maybe Text -> GetRoutesReq -> m GetRoutesResp
getRoutesForService merchantId merchantOperatingCityId service entityId req = do
  merchant <- SMerchant.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  runWithExplicitServiceConfig (callGetRoutesWrapper merchant.isAvoidToll) merchantId merchantOperatingCityId service entityId req

runWithExplicitServiceConfig ::
  (ServiceFlow m r) =>
  (Maybe Text -> Maybe Text -> MapsServiceConfig -> req -> m resp) ->
  Id Merchant ->
  Id MerchantOperatingCity ->
  MapsService ->
  Maybe Text ->
  req ->
  m resp
runWithExplicitServiceConfig mapsAction merchantId merchantOperatingCityId service entityId req = do
  merchantMapsServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, merchantId = merchantId.getId, serviceName = Just (DMSC.MapsService service)}) Nothing
      >>= fromMaybeM (MerchantServiceConfigNotFound merchantId.getId "Maps" (show service))
  case merchantMapsServiceConfig.serviceConfig of
    DMSC.MapsServiceConfig msc -> mapsAction entityId (Just merchantOperatingCityId.getId) msc req
    _ -> throwError $ InternalError "Unknown Service Config"

getMapsServiceOverrideFromTags :: Text -> Maybe [YTypes.TagNameValueExpiry] -> Maybe MapsService
getMapsServiceOverrideFromTags tagName mbTags = do
  tags <- mbTags
  tagText <- find (T.isPrefixOf (tagName <> "#") . YTypes.getTagNameValueExpiry) tags
  case T.splitOn "#" (YTypes.getTagNameValueExpiry tagText) of
    _ : value : _ -> readMaybe (T.unpack value)
    _ -> Nothing

getFrfsAutocompleteDistances ::
  ( ServiceFlow m r,
    HasCoordinates a,
    HasCoordinates b,
    ToJSON a,
    ToJSON b
  ) =>
  Id Merchant ->
  Id MerchantOperatingCity ->
  Maybe Text ->
  GetDistancesReq a b ->
  m (GetDistancesResp a b)
getFrfsAutocompleteDistances = runWithServiceConfig Maps.getDistances (.getFrfsAutocompleteDistances)

getTripRoutes :: (ServiceFlow m r) => Id Person -> Id Merchant -> Maybe (Id MerchantOperatingCity) -> Maybe Text -> GetRoutesReq -> m GetRoutesResp
getTripRoutes personId merchantId mbMOCId entityId req = do
  merchant <- SMerchant.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  mOCId <- getMerchantOperatingCityId personId mbMOCId
  runWithServiceConfig (callGetRoutesWrapper merchant.isAvoidToll) (.getTripRoutes) merchantId mOCId entityId req

getInstructionRoute :: (ServiceFlow m r) => Id Person -> Id Merchant -> Maybe (Id MerchantOperatingCity) -> Maybe Text -> GetRoutesReq -> m GetRoutesResp
getInstructionRoute personId merchantId mbMOCId entityId req = do
  mOCId <- getMerchantOperatingCityId personId mbMOCId
  runWithServiceConfig (callGetRoutesWrapper False) (.getInstructionRoute) merchantId mOCId entityId req

snapToRoad ::
  ( ServiceFlow m r
  ) =>
  Id Merchant ->
  Id MerchantOperatingCity ->
  Maybe Text ->
  SnapToRoadReq ->
  m SnapToRoadResp
snapToRoad = runWithServiceConfig Maps.snapToRoad (.snapToRoad)

autoComplete :: (ServiceFlow m r, HasShortDurationRetryCfg r c) => Id Merchant -> Id MerchantOperatingCity -> Maybe Text -> AutoCompleteReq -> m AutoCompleteResp
autoComplete = runWithServiceConfig Maps.autoComplete (.autoComplete)

getPlaceName :: (ServiceFlow m r) => Id Merchant -> Id MerchantOperatingCity -> Maybe Text -> GetPlaceNameReq -> m GetPlaceNameResp
getPlaceName = runWithServiceConfig Maps.getPlaceName (.getPlaceName)

getPlaceDetails :: (ServiceFlow m r) => Id Merchant -> Id MerchantOperatingCity -> Maybe Text -> GetPlaceDetailsReq -> m GetPlaceDetailsResp
getPlaceDetails = runWithServiceConfig Maps.getPlaceDetails (.getPlaceDetails)

-- | Google Geocoding v4 "search for destinations". Google-only; routed via the
-- same provider slot as getPlaceName (geocoding).
searchDestinations :: (ServiceFlow m r) => Id Merchant -> Id MerchantOperatingCity -> Maybe Text -> SearchDestinationsReq -> m SearchDestinationsResp
searchDestinations = runWithServiceConfig Maps.searchDestinations (.getPlaceName)

getNearestPoints :: (ServiceFlow m r) => Id Merchant -> Id MerchantOperatingCity -> Maybe Text -> GetNearestPointsReq -> m GetNearestPointsResp
getNearestPoints merchantId merchantOperatingCityId entityId req = do
  merchantMapsServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, merchantId = merchantId.getId, serviceName = Just (DMSC.MapsService Maps.OSRM)}) Nothing
      >>= fromMaybeM (MerchantServiceConfigNotFound merchantId.getId "Maps" (show Maps.OSRM))
  case merchantMapsServiceConfig.serviceConfig of
    DMSC.MapsServiceConfig (OSRMConfig osrmCfg) -> OSRM.getNearestPoints entityId (Just merchantOperatingCityId.getId) osrmCfg req
    _ -> throwError $ InternalError "OSRM maps service config expected for nearest API"

-- | Nearest roads to a point from the city's own maps (OSRM or Disha), for shuttle stops.
getRoadsNear :: (ServiceFlow m r) => Id Merchant -> Id MerchantOperatingCity -> Maybe Text -> GetNearestPointsReq -> m GetNearestPointsResp
getRoadsNear = runWithServiceConfig nearest (.getDistances)
  where
    nearest :: (ServiceFlow m r) => Maybe Text -> Maybe Text -> MapsServiceConfig -> GetNearestPointsReq -> m GetNearestPointsResp
    nearest entityId cityId config req = case config of
      OSRMConfig cfg -> OSRM.getNearestPoints entityId cityId cfg req
      DishaConfig cfg -> OSRM.getNearestPoints entityId cityId cfg req
      _ -> throwError $ InternalError "getDistances must name OSRM or Disha for the nearest-roads API"

-- | Road route through points from the city's own maps (OSRM or Disha): the line, road classes and speeds; Nothing if none.
getRoadDetails :: (ServiceFlow m r) => Id Merchant -> Id MerchantOperatingCity -> NonEmpty LatLong -> m (Maybe OSRMRoads.OSRMRouteRoutes)
getRoadDetails merchantId merchantOperatingCityId = runWithServiceConfig roadDetails (.getDistances) merchantId merchantOperatingCityId Nothing
  where
    roadDetails :: (ServiceFlow m r) => Maybe Text -> Maybe Text -> MapsServiceConfig -> NonEmpty LatLong -> m (Maybe OSRMRoads.OSRMRouteRoutes)
    roadDetails entityId cityId config points = case config of
      OSRMConfig cfg -> roadDetailsFrom cfg entityId cityId points
      DishaConfig cfg -> roadDetailsFrom cfg entityId cityId points
      _ -> throwError $ InternalError "getDistances must name OSRM or Disha for road details"

-- | getRoadDetails from this server: the city's OSRM, or Disha, which answers as OSRM does.
roadDetailsFrom :: (ServiceFlow m r) => OSRMCfg -> Maybe Text -> Maybe Text -> NonEmpty LatLong -> m (Maybe OSRMRoads.OSRMRouteRoutes)
roadDetailsFrom cfg entityId cityId points = do
  resp <- OSRMRoads.callOsrmRouteAPI entityId cityId (Maps.GetRoutesReq points (Just Maps.CAR) True) cfg.osrmUrl Maps.CAR (OSRMRoads.PointsList (toList points)) True
  pure (listToMaybe resp.routes)

-- | The way from one point to another, from the provider the city's MerchantServiceUsageConfig.getRouteAtDeparture names:
-- (seconds, metres, road line); Nothing when it has none. Leaving at a time: driving, with the traffic then by Google, with
-- the traffic right now by Disha (it takes no departure time), as OSRM has it (no traffic) by OSRM. Without one: walking,
-- on the streets and paths people can walk, by Google only (OSRM and Disha know only a car's roads). The kernel's
-- transit request is its only Google request with a departure time; it takes any travel mode.
getRouteAtDeparture :: (ServiceFlow m r) => Id Merchant -> Id MerchantOperatingCity -> Maybe UTCTime -> (LatLong, LatLong) -> m (Maybe (Int, Int, [LatLong]))
getRouteAtDeparture merchantId merchantOperatingCityId mbDepartAt = runWithServiceConfig route (.getRouteAtDeparture) merchantId merchantOperatingCityId Nothing
  where
    waypoint p = GoogleMaps.WayPointV2 (GoogleMaps.LocationV2 (GoogleMaps.LatLngV2 p.lat p.lon))
    departureTime = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" <$> mbDepartAt
    -- Google refuses a routing preference for a walk
    (mode, preference) = if isJust mbDepartAt then (GoogleMaps.DRIVE, GoogleMaps.TRAFFIC_AWARE) else (GoogleMaps.WALK, GoogleMaps.ROUTING_PREFERENCE_UNSPECIFIED)
    route entityId cityId config (from, to) = case config of
      GoogleConfig cfg -> do
        key <- decrypt cfg.googleKey
        resp <- GoogleMaps.transitDirectionsAPI entityId cityId cfg.googleRouteConfig.url key (waypoint from) (waypoint to) (Just mode) False preference Nothing Nothing departureTime
        pure $ do
          found <- listToMaybe resp.routes
          secs <- readMaybe (T.unpack (T.dropWhileEnd (== 's') found.duration)) :: Maybe Double
          pure (round secs, found.distanceMeters, concat [PolyLinePoints.decode step.polyline.encodedPolyline | leg <- found.legs, step <- leg.steps])
      OSRMConfig cfg -> drivenBy cfg entityId cityId from to
      DishaConfig cfg -> drivenBy cfg entityId cityId from to
      _ -> throwError $ InternalError "Google, OSRM or Disha maps service config expected for getRouteAtDeparture"
    drivenBy cfg entityId cityId from to
      | isJust mbDepartAt = do
        mbRoute <- roadDetailsFrom cfg entityId cityId (from :| [to])
        pure $ (\found -> (round found.duration, round found.distance, map (.getLatLong) found.geometry.coordinates)) <$> mbRoute
      | otherwise = pure Nothing

callGetRoutesWrapper :: (ServiceFlow m r) => Bool -> Maybe Text -> Maybe Text -> MapsServiceConfig -> GetRoutesReq -> m GetRoutesResp
callGetRoutesWrapper isAvoidToll entityId merchantCityId = Maps.getRoutes entityId merchantCityId isAvoidToll

runWithServiceConfig ::
  (ServiceFlow m r) =>
  (Maybe Text -> Maybe Text -> MapsServiceConfig -> req -> m resp) ->
  (MerchantServiceUsageConfig -> MapsService) ->
  Id Merchant ->
  Id MerchantOperatingCity ->
  Maybe Text ->
  req ->
  m resp
runWithServiceConfig func getCfg merchantId merchantOperatingCityId entityId req = do
  merchantConfig <- getConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOperatingCityId.getId)
  merchantMapsServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, merchantId = merchantId.getId, serviceName = Just (DMSC.MapsService $ getCfg merchantConfig)}) Nothing
      >>= fromMaybeM (MerchantServiceConfigNotFound merchantId.getId "Maps" (show $ getCfg merchantConfig))
  case merchantMapsServiceConfig.serviceConfig of
    DMSC.MapsServiceConfig msc -> func entityId (Just merchantOperatingCityId.getId) msc req
    _ -> throwError $ InternalError "Unknown Service Config"

getMerchantOperatingCityId :: (ServiceFlow m r) => Id Person -> Maybe (Id MerchantOperatingCity) -> m (Id MerchantOperatingCity)
getMerchantOperatingCityId personId = \case
  Just mOprCityId -> pure mOprCityId
  Nothing -> CQP.findCityInfoById personId >>= fmap (.merchantOperatingCityId) . fromMaybeM (PersonCityInformationNotFound personId.getId)
