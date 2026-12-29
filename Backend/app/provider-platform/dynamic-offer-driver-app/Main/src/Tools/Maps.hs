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
    getEstimatedPickupDistances,
    getDistances,
    getPlaceDetails,
    getPlaceName,
    getRoutes,
    snapToRoad,
    snapToRoadWithFallback,
    snapToRoadOSRMOnly,
    getDistancesOSRMOnly,
    getRoutesOSRMOnly,
    getPickupRoutes,
    getTripRoutes,
    getDashboardRoutes,
    getDistanceForCancelRide,
    getServiceConfigForRectifyingSnapToRoadDistantPointsFailure,
    getDistanceForScheduledRides,
    getDistancesForScheduledRides,
    getDynamicPickupDistances,
    getNavigationRoutingConfig,
  )
where

import Data.List (nub)
import Domain.Types.Merchant
import Domain.Types.MerchantOperatingCity
import qualified Domain.Types.MerchantServiceConfig as DOSC
import Domain.Types.MerchantServiceUsageConfig (MerchantServiceUsageConfig)
import qualified Kernel.External.Maps as Maps
import Kernel.External.Maps.Utils as Reexport hiding
  ( autoComplete,
    getDistance,
    getDistances,
    getPlaceDetails,
    getPlaceName,
    getRoutes,
    snapToRoad,
    snapToRoadWithFallback,
  )
import Kernel.External.Types (ServiceFlow)
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Storage.ConfigPilot.Config.MerchantServiceConfig (MerchantServiceConfigDimensions (..))
import Storage.ConfigPilot.Config.MerchantServiceUsageConfig (MerchantServiceUsageConfigDimensions (..))
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import Tools.Error
import qualified Tools.Fields as Fields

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

getEstimatedPickupDistances ::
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
getEstimatedPickupDistances _merchantId merchantOpCityId entityId req = do
  merchantServiceUsageConfig <- getOneConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOpCityId.getId)
  let mapsProvidersPriorityList = nub $ merchantServiceUsageConfig.getEstimatedPickupDistances : fromMaybe [] merchantServiceUsageConfig.getEstimatedPickupDistancesFallback
  runWithProvidersFallback "getEstimatedPickupDistances" (getMapsServiceConfig merchantOpCityId) mapsProvidersPriorityList $ \msc ->
    Maps.getDistances entityId (Just merchantOpCityId.getId) msc req

dynamicPickupDistancesProvider :: MapsService
dynamicPickupDistancesProvider = Maps.Disha -- our maps.

getDynamicPickupDistances ::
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
getDynamicPickupDistances _merchantId merchantOpCityId entityId req = do
  serviceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, merchantId = Nothing, serviceName = Just (DOSC.MapsService dynamicPickupDistancesProvider)}) Nothing
      >>= fromMaybeM (MerchantServiceConfigNotFound merchantOpCityId.getId "Maps" (show dynamicPickupDistancesProvider))
  case serviceConfig.serviceConfig of
    DOSC.MapsServiceConfig msc -> Maps.getDistances entityId (Just merchantOpCityId.getId) msc req
    _ -> throwError $ InternalError "Unknown Service Config"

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

getDistancesForScheduledRides ::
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
getDistancesForScheduledRides = runWithServiceConfig Maps.getDistances (.getDistancesForScheduledRides)

getRoutes :: (ServiceFlow m r) => Id Merchant -> Id MerchantOperatingCity -> Maybe Text -> GetRoutesReq -> m GetRoutesResp
getRoutes merchantId merchantOpCityId entityId req = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (MerchantNotFound merchantOpCityId.getId)
  runWithServiceConfig (callGetRoutesWrapper transporterConfig.isAvoidToll) (.getRoutes) merchantId merchantOpCityId entityId req

getPickupRoutes :: (ServiceFlow m r) => Id Merchant -> Id MerchantOperatingCity -> Maybe Text -> GetRoutesReq -> m GetRoutesResp
getPickupRoutes merchantId merchantOpCityId entityId req = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (MerchantNotFound merchantOpCityId.getId)
  runWithServiceConfig (callGetRoutesWrapper transporterConfig.isAvoidToll) (.getPickupRoutes) merchantId merchantOpCityId entityId req

getTripRoutes :: (ServiceFlow m r) => Id Merchant -> Id MerchantOperatingCity -> Maybe Text -> GetRoutesReq -> m GetRoutesResp
getTripRoutes merchantId merchantOpCityId entityId req = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (MerchantNotFound merchantOpCityId.getId)
  runWithServiceConfig (callGetRoutesWrapper transporterConfig.isAvoidToll) (.getTripRoutes) merchantId merchantOpCityId entityId req

getDashboardRoutes :: (ServiceFlow m r) => Id Merchant -> Id MerchantOperatingCity -> Maybe Text -> GetRoutesReq -> m GetRoutesResp
getDashboardRoutes merchantId merchantOpCityId entityId req = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (MerchantNotFound merchantOpCityId.getId)
  runWithServiceConfig (callGetRoutesWrapper transporterConfig.isAvoidToll) (\cfg -> fromMaybe cfg.getTripRoutes cfg.getDashboardRoutes) merchantId merchantOpCityId entityId req

snapToRoad ::
  ( ServiceFlow m r
  ) =>
  Id Merchant ->
  Id MerchantOperatingCity ->
  Maybe Text ->
  SnapToRoadReq ->
  m SnapToRoadResp
snapToRoad = runWithServiceConfig Maps.snapToRoad (.snapToRoad)

snapToRoadOSRMOnly ::
  ServiceFlow m r =>
  Id MerchantOperatingCity ->
  Maybe Text ->
  SnapToRoadReq ->
  m ([Maps.MapsService], Either String SnapToRoadResp)
snapToRoadOSRMOnly merchantOpCityId entityId req = do
  result <- withTryCatch "snapToRoadOSRMOnly" $ do
    osrmServiceConfig <-
      getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, merchantId = Nothing, serviceName = Just (DOSC.MapsService Maps.OSRM)}) Nothing
        >>= fromMaybeM (MerchantServiceConfigNotFound merchantOpCityId.getId "Maps" (show Maps.OSRM))
    case osrmServiceConfig.serviceConfig of
      DOSC.MapsServiceConfig msc -> Maps.snapToRoad entityId (Just merchantOpCityId.getId) msc req
      _ -> throwError $ InternalError "Unknown Service Config"
  case result of
    Right resp -> pure ([Maps.OSRM], Right resp)
    Left err -> pure ([], Left (show err))

getDistancesOSRMOnly ::
  ( ServiceFlow m r,
    HasCoordinates a,
    HasCoordinates b,
    ToJSON a,
    ToJSON b
  ) =>
  Id MerchantOperatingCity ->
  Maybe Text ->
  GetDistancesReq a b ->
  m (GetDistancesResp a b)
getDistancesOSRMOnly merchantOpCityId entityId req = do
  osrmServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, merchantId = Nothing, serviceName = Just (DOSC.MapsService Maps.OSRM)}) Nothing
      >>= fromMaybeM (MerchantServiceConfigNotFound merchantOpCityId.getId "Maps" (show Maps.OSRM))
  case osrmServiceConfig.serviceConfig of
    DOSC.MapsServiceConfig msc -> Maps.getDistances entityId (Just merchantOpCityId.getId) msc req
    _ -> throwError $ InternalError "Unknown Service Config"

getRoutesOSRMOnly :: ServiceFlow m r => Id MerchantOperatingCity -> Maybe Text -> GetRoutesReq -> m GetRoutesResp
getRoutesOSRMOnly merchantOpCityId entityId req = do
  msc <- getMapsServiceConfig merchantOpCityId Maps.OSRM
  callGetRoutesWrapper False entityId (Just merchantOpCityId.getId) msc req

autoComplete :: (ServiceFlow m r, HasShortDurationRetryCfg r c) => Id Merchant -> Id MerchantOperatingCity -> Maybe Text -> AutoCompleteReq -> m AutoCompleteResp
autoComplete = runWithServiceConfig Maps.autoComplete (.autoComplete)

getPlaceName :: ServiceFlow m r => Id Merchant -> Id MerchantOperatingCity -> Maybe Text -> GetPlaceNameReq -> m GetPlaceNameResp
getPlaceName = runWithServiceConfig Maps.getPlaceName (.getPlaceName)

getPlaceDetails :: ServiceFlow m r => Id Merchant -> Id MerchantOperatingCity -> Maybe Text -> GetPlaceDetailsReq -> m GetPlaceDetailsResp
getPlaceDetails = runWithServiceConfig Maps.getPlaceDetails (.getPlaceDetails)

snapToRoadWithFallback ::
  ( ServiceFlow m r,
    HasFlowEnv m r '["snapToRoadSnippetThreshold" ::: HighPrecMeters],
    HasFlowEnv m r '["droppedPointsThreshold" ::: HighPrecMeters],
    HasFlowEnv m r '["maxStraightLineRectificationThreshold" ::: HighPrecMeters],
    HasFlowEnv m r '["osrmMatchThreshold" ::: HighPrecMeters]
  ) =>
  Maybe MapsServiceConfig ->
  Id Merchant ->
  Id MerchantOperatingCity ->
  Bool ->
  Maybe Text ->
  SnapToRoadReq ->
  m ([Maps.MapsService], Either String SnapToRoadResp)
snapToRoadWithFallback rectifyDistantPointsFailureUsing _merchantId merchantOperatingCityId includeRectifiedDistance entityId = Maps.snapToRoadWithFallback entityId (Just merchantOperatingCityId.getId) rectifyDistantPointsFailureUsing includeRectifiedDistance handler
  where
    handler = Maps.SnapToRoadHandler {..}

    getConfidenceThreshold = do
      transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (MerchantNotFound merchantOperatingCityId.getId)
      pure $ transporterConfig.snapToRoadConfidenceThreshold

    getProvidersList = do
      merchantConfig <- getOneConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOperatingCityId.getId)
      let snapToRoadProvidersList = merchantConfig.snapToRoadProvidersList
      when (null snapToRoadProvidersList) $ throwError $ InternalError ("No snap to road service provider configured for the merchant, merchantOperatingCityId:" <> merchantOperatingCityId.getId)
      pure snapToRoadProvidersList

    getProviderConfig provider = do
      merchantMapsServiceConfig <-
        getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, merchantId = Nothing, serviceName = Just (DOSC.MapsService provider)}) Nothing
          >>= fromMaybeM (MerchantServiceConfigNotFound merchantOperatingCityId.getId "Maps" (show provider))
      case merchantMapsServiceConfig.serviceConfig of
        DOSC.MapsServiceConfig msc -> pure msc
        _ -> throwError $ InternalError "Unknown Service Config"

callGetRoutesWrapper :: ServiceFlow m r => Bool -> Maybe Text -> Maybe Text -> MapsServiceConfig -> GetRoutesReq -> m GetRoutesResp
callGetRoutesWrapper isAvoidToll entityId merchantCityId = Maps.getRoutes entityId merchantCityId isAvoidToll

getServiceConfigForRectifyingSnapToRoadDistantPointsFailure ::
  ServiceFlow m r =>
  Id Merchant ->
  Id MerchantOperatingCity ->
  m MapsServiceConfig
getServiceConfigForRectifyingSnapToRoadDistantPointsFailure _merchantId merchantOpCityId = do
  orgMapsConfig <- getOneConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOpCityId.getId)
  orgMapsServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, merchantId = Nothing, serviceName = Just (DOSC.MapsService orgMapsConfig.rectifyDistantPointsFailure)}) Nothing
      >>= fromMaybeM (MerchantServiceConfigNotFound merchantOpCityId.getId "Maps" (show orgMapsConfig.rectifyDistantPointsFailure))
  case orgMapsServiceConfig.serviceConfig of
    DOSC.MapsServiceConfig msc -> return msc
    _ -> throwError $ InternalError "Unknown Service Config"

runWithServiceConfig ::
  ServiceFlow m r =>
  (Maybe Text -> Maybe Text -> MapsServiceConfig -> req -> m resp) ->
  (MerchantServiceUsageConfig -> MapsService) ->
  Id Merchant ->
  Id MerchantOperatingCity ->
  Maybe Text ->
  req ->
  m resp
runWithServiceConfig func getCfg _merchantId merchantOpCityId entityId req = do
  orgMapsConfig <- getOneConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (MerchantServiceUsageConfigNotFound merchantOpCityId.getId)
  msc <- getMapsServiceConfig merchantOpCityId (getCfg orgMapsConfig)
  func entityId (Just merchantOpCityId.getId) msc req

-- | This city's routing server for turn-by-turn navigation routes, which talk to it directly instead
-- of through the provider-agnostic interface: Disha (OSRM with live traffic and road blocks) when the
-- city has a Disha maps service config, else its OSRM one.
getNavigationRoutingConfig :: ServiceFlow m r => Id MerchantOperatingCity -> m OSRMCfg
getNavigationRoutingConfig merchantOpCityId =
  findMapsServiceConfig Maps.Disha >>= \case
    Just (Maps.DishaConfig dishaCfg) -> do
      logInfo "Navigation routing: Disha"
      pure dishaCfg
    _ ->
      findMapsServiceConfig Maps.OSRM >>= \case
        Just (Maps.OSRMConfig osrmCfg) -> do
          logInfo "Navigation routing: OSRM"
          pure osrmCfg
        _ -> throwError $ MerchantServiceConfigNotFound merchantOpCityId.getId "Maps" "Disha or OSRM"
  where
    findMapsServiceConfig mapsService = do
      mbConfig <- getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, merchantId = Nothing, serviceName = Just (DOSC.MapsService mapsService)}) Nothing
      pure $ case (.serviceConfig) <$> mbConfig of
        Just (DOSC.MapsServiceConfig msc) -> Just msc
        _ -> Nothing

getMapsServiceConfig :: ServiceFlow m r => Id MerchantOperatingCity -> MapsService -> m MapsServiceConfig
getMapsServiceConfig merchantOpCityId mapsService = do
  merchantServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, merchantId = Nothing, serviceName = Just (DOSC.MapsService mapsService)}) Nothing
      >>= fromMaybeM (MerchantServiceConfigNotFound merchantOpCityId.getId "Maps" (show mapsService))
  case merchantServiceConfig.serviceConfig of
    DOSC.MapsServiceConfig msc -> pure msc
    _ -> throwError $ InternalError "Unknown Service Config"
