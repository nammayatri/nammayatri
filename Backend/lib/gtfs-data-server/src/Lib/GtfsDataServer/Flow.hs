module Lib.GtfsDataServer.Flow where

import Data.Aeson (object, (.=))
import qualified Data.Aeson as A
import qualified Data.Text as T
import Data.Time (Day, defaultTimeLocale, formatTime)
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Error
import Kernel.Utils.Common
import qualified Lib.GtfsDataServer.API.Nandi as NandiAPI
import Lib.GtfsDataServer.Types
import Network.HTTP.Types (Status (..))
import Servant.Client (ClientError (..), ResponseF (..))

isNotFoundResponse :: ClientError -> Bool
isNotFoundResponse (FailureResponse _ res) = statusCode (responseStatusCode res) == 404
isNotFoundResponse _ = False

getRouteStopMappingByRouteCode :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> Text -> m [RouteStopMappingInMemoryServer]
getRouteStopMappingByRouteCode baseUrl gtfsId routeCode =
  withShortRetry $ callAPI baseUrl (NandiAPI.getNandiGetRouteStopMappingByRouteId gtfsId routeCode) "getRouteStopMappingByRouteCode" NandiAPI.nandiGetRouteStopMappingByRouteIdAPI >>= fromEitherM (ExternalAPICallError (Just "UNABLE_TO_CALL_NANDI_GET_ROUTE_STOP_MAPPING_BY_ROUTE_CODE_API") baseUrl)

getRouteStopMappingByStopCode :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> Text -> m [RouteStopMappingInMemoryServer]
getRouteStopMappingByStopCode baseUrl gtfsId stopCode =
  withShortRetry $ callAPI baseUrl (NandiAPI.getNandiGetRouteStopMappingByStopCode gtfsId stopCode) "getRouteStopMappingByStopCode" NandiAPI.nandiGetRouteStopMappingByStopCodeAPI >>= fromEitherM (ExternalAPICallError (Just "UNABLE_TO_CALL_NANDI_GET_ROUTE_STOP_MAPPING_BY_STOP_CODE_API") baseUrl)

getRouteByRouteId :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> Text -> m (Maybe RouteInfoNandi)
getRouteByRouteId baseUrl gtfsId routeId =
  withShortRetry $
    callAPI baseUrl (NandiAPI.getNandiRouteByRouteId gtfsId routeId) "getRouteByRouteId" NandiAPI.nandiRouteByRouteIdAPI >>= \case
      Right route -> pure (Just route)
      Left err -> do
        logError $ "Error getting route by route id: " <> show err
        pure Nothing

getRoutesByGtfsId :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> m [RouteInfoNandi]
getRoutesByGtfsId baseUrl gtfsId =
  withShortRetry $ callAPI baseUrl (NandiAPI.getNandiRoutesByGtfsId gtfsId) "getRoutesByGtfsId" NandiAPI.nandiRoutesByGtfsIdAPI >>= fromEitherM (ExternalAPICallError (Just "UNABLE_TO_CALL_NANDI_GET_ROUTES_BY_GTFS_ID_API") baseUrl)

getStopsByGtfsId :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> m [StopInMemoryServer]
getStopsByGtfsId baseUrl gtfsId =
  withShortRetry $ callAPI baseUrl (NandiAPI.getNandiStopsByGtfsId gtfsId) "getStopsByGtfsId" NandiAPI.nandiStopsByGtfsIdAPI >>= fromEitherM (ExternalAPICallError (Just "UNABLE_TO_CALL_NANDI_GET_STOPS_BY_GTFS_ID_API") baseUrl)

getGtfsVersion :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> m Text
getGtfsVersion baseUrl gtfsId =
  withShortRetry $ callAPI baseUrl (NandiAPI.getNandiGtfsVersion gtfsId) "getGtfsVersion" NandiAPI.nandiGtfsVersionAPI >>= fromEitherM (ExternalAPICallError (Just ("UNABLE_TO_CALL_NANDI_GET_GTFS_VERSION_API:" <> show gtfsId)) baseUrl)

getRouteStopMappingInMemoryServer :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> Maybe Text -> Maybe Text -> m [RouteStopMappingInMemoryServer]
getRouteStopMappingInMemoryServer baseUrl gtfsId routeCode' stopCode' =
  case (routeCode', stopCode') of
    (Just routeCode, Just stopCode) -> do
      rsm <- getRouteStopMappingByRouteCode baseUrl gtfsId routeCode
      return $ filter (\r -> r.stopCode == stopCode) rsm
    (Just routeCode, Nothing) -> getRouteStopMappingByRouteCode baseUrl gtfsId routeCode
    (Nothing, Just stopCode) -> getRouteStopMappingByStopCode baseUrl gtfsId stopCode
    (Nothing, Nothing) -> do
      logError $ "routeCode or stopCode is not provided, skipping gtfs inmemory server rest api calls" <> show (baseUrl, gtfsId)
      throwError $ InternalError "routeCode or stopCode is not provided"

getExampleTrip :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> Text -> m (Maybe TripDetails)
getExampleTrip baseUrl gtfsId routeId =
  withShortRetry $
    callAPI baseUrl (NandiAPI.getNandiExampleTrip gtfsId routeId) "getExampleTrip" NandiAPI.nandiExampleTripAPI >>= \case
      Right response -> pure (Just response)
      Left err -> do
        logError $ "Error getting example trip: " <> show err
        pure Nothing

getBusTripSchedule :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> Text -> Int -> Text -> m BusScheduleDetails
getBusTripSchedule baseUrl gtfsId waybillNo tripNumber routeId =
  withShortRetry $ callAPI baseUrl (NandiAPI.getNandiBusTripSchedule gtfsId waybillNo tripNumber routeId) "getBusTripSchedule" NandiAPI.nandiBusTripScheduleAPI >>= fromEitherM (ExternalAPICallError (Just "UNABLE_TO_CALL_NANDI_GET_BUS_TRIP_SCHEDULE_API") baseUrl)

gimsCurrentOperation :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> GimsOperationAnchor -> m GimsCurrentOperationResp
gimsCurrentOperation baseUrl gtfsId req =
  withShortRetry $ callAPI baseUrl (NandiAPI.postOperatorCurrentOperation gtfsId req) "gimsCurrentOperation" NandiAPI.operatorCurrentOperationAPI >>= fromEitherM (ExternalAPICallError (Just "UNABLE_TO_CALL_GIMS_CURRENT_OPERATION_API") baseUrl)

gimsTripAction :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> GimsTripActionReq -> m Value
gimsTripAction baseUrl gtfsId req =
  withShortRetry $ callAPI baseUrl (NandiAPI.postOperatorTripAction gtfsId req) "gimsTripAction" NandiAPI.operatorTripActionAPI >>= fromEitherM (ExternalAPICallError (Just "UNABLE_TO_CALL_GIMS_TRIP_ACTION_API") baseUrl)

gimsCurrentTripDetails :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> GimsCurrentTripDetailsReq -> m GimsCurrentTripDetailsResp
gimsCurrentTripDetails baseUrl gtfsId req =
  withShortRetry $ callAPI baseUrl (NandiAPI.postOperatorCurrentTripDetails gtfsId req) "gimsCurrentTripDetails" NandiAPI.operatorCurrentTripDetailsAPI >>= fromEitherM (ExternalAPICallError (Just "UNABLE_TO_CALL_GIMS_CURRENT_TRIP_DETAILS_API") baseUrl)

gimsCurrentTripDetailsIfOnline :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> GimsCurrentTripDetailsReq -> m (Maybe GimsCurrentTripDetailsResp)
gimsCurrentTripDetailsIfOnline baseUrl gtfsId req =
  withShortRetry $
    callAPI baseUrl (NandiAPI.postOperatorCurrentTripDetails gtfsId req) "gimsCurrentTripDetails" NandiAPI.operatorCurrentTripDetailsAPI >>= \case
      Right resp -> pure (Just resp)
      Left err
        | isNotFoundResponse err -> pure Nothing
        | otherwise -> throwError $ ExternalAPICallError (Just "UNABLE_TO_CALL_GIMS_CURRENT_TRIP_DETAILS_API") baseUrl err

-- | Fails open (Nothing) rather than throwing -- callers fall back to a client-supplied tripId/routeId
-- when GIMS is slow/unreachable, so a GIMS blip degrades to stale-but-working, not broken.
gimsActiveTrip :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> GimsOperationAnchor -> m (Maybe GimsActiveTripResp)
gimsActiveTrip baseUrl gtfsId req =
  withShortRetry $
    callAPI baseUrl (NandiAPI.postOperatorActiveTrip gtfsId req) "gimsActiveTrip" NandiAPI.operatorActiveTripAPI >>= \case
      Right resp -> pure (Just resp)
      Left err -> do
        logError $ "Error getting active trip: " <> show err
        pure Nothing

gimsEmployeeLogin :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> GimsEmployeeLoginReq -> m GimsEmployeeLoginResp
gimsEmployeeLogin baseUrl gtfsId req =
  withShortRetry $ callAPI baseUrl (NandiAPI.postOperatorEmployeeLogin gtfsId req) "gimsEmployeeLogin" NandiAPI.operatorEmployeeLoginAPI >>= fromEitherM (ExternalAPICallError (Just "UNABLE_TO_CALL_GIMS_EMPLOYEE_LOGIN_API") baseUrl)

getStopChildren :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> Text -> m [Text]
getStopChildren baseUrl gtfsId stopCode =
  withShortRetry $ callAPI baseUrl (NandiAPI.getNandiStopChildren gtfsId stopCode) "getStopChildren" NandiAPI.stopChildrenAPI >>= fromEitherM (ExternalAPICallError (Just "UNABLE_TO_CALL_NANDI_GET_STOP_CHILDREN_API") baseUrl)

getStopCode :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> Text -> m (Maybe StopCodeResponse)
getStopCode baseUrl gtfsId providerStopCode =
  withShortRetry $
    callAPI baseUrl (NandiAPI.getNandiStopCode gtfsId providerStopCode) "getStopCode" NandiAPI.stopCodeAPI >>= \case
      Right response -> pure (Just response)
      Left err -> do
        logError $ "Error getting stop code: " <> show err
        pure Nothing

gimsVerifyConductor :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> GimsVerifyReq -> m GimsVerifyResp
gimsVerifyConductor baseUrl gtfsId req =
  withShortRetry $ callAPI baseUrl (NandiAPI.postOperatorVerify gtfsId req) "gimsVerifyConductor" NandiAPI.operatorVerifyAPI >>= fromEitherM (ExternalAPICallError (Just "UNABLE_TO_CALL_GIMS_VERIFY_CONDUCTOR_API") baseUrl)

-- Nothing on a 404: GIMS distinguishes FEED_NOT_FOUND / FLEET_NOT_FOUND there, and callers turn
-- the absence into their own domain error.
getFleetOperationV2 :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> Text -> m (Maybe FleetOperationInfo)
getFleetOperationV2 baseUrl gtfsId fleetNo =
  withShortRetry $
    callAPI baseUrl (NandiAPI.getNandiFleetOperationV2 gtfsId fleetNo) "getFleetOperationV2" NandiAPI.nandiFleetOperationV2API >>= \case
      Right response -> pure (Just response)
      Left err
        | isNotFoundResponse err -> pure Nothing
        | otherwise -> throwError $ ExternalAPICallError (Just "UNABLE_TO_CALL_NANDI_GET_FLEET_OPERATION_V2_API") baseUrl err

getDepotsV2 :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> m [DepotInfo]
getDepotsV2 baseUrl gtfsId =
  withShortRetry $ callAPI baseUrl (NandiAPI.getNandiDepotsV2 gtfsId) "getDepotsV2" NandiAPI.nandiDepotsV2API >>= fromEitherM (ExternalAPICallError (Just "UNABLE_TO_CALL_NANDI_GET_DEPOTS_V2_API") baseUrl)

getDepotByIdV2 :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> Text -> m (Maybe DepotInfo)
getDepotByIdV2 baseUrl gtfsId depotId =
  withShortRetry $
    callAPI baseUrl (NandiAPI.getNandiDepotByIdV2 gtfsId depotId) "getDepotByIdV2" NandiAPI.nandiDepotByIdV2API >>= \case
      Right response -> pure (Just response)
      Left err
        | isNotFoundResponse err -> pure Nothing
        | otherwise -> throwError $ ExternalAPICallError (Just "UNABLE_TO_CALL_NANDI_GET_DEPOT_BY_ID_V2_API") baseUrl err

getDepotVehiclesV2 :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> Text -> Maybe Text -> m [DepotVehicleInfo]
getDepotVehiclesV2 baseUrl gtfsId depotId mbStatus =
  withShortRetry $ callAPI baseUrl (NandiAPI.getNandiDepotVehiclesV2 gtfsId depotId mbStatus) "getDepotVehiclesV2" NandiAPI.nandiDepotVehiclesV2API >>= fromEitherM (ExternalAPICallError (Just "UNABLE_TO_CALL_NANDI_GET_DEPOT_VEHICLES_V2_API") baseUrl)

getFleetVehiclesV2 :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> Maybe Text -> m [DepotVehicleInfo]
getFleetVehiclesV2 baseUrl gtfsId mbStatus =
  withShortRetry $ callAPI baseUrl (NandiAPI.getNandiFleetVehiclesV2 gtfsId mbStatus) "getFleetVehiclesV2" NandiAPI.nandiFleetVehiclesV2API >>= fromEitherM (ExternalAPICallError (Just "UNABLE_TO_CALL_NANDI_GET_FLEET_VEHICLES_V2_API") baseUrl)

getDepotWaybillsV2 :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> Text -> Day -> Maybe Int -> Maybe Int -> Maybe Text -> m MonitoringAssignments
getDepotWaybillsV2 baseUrl gtfsId depotId serviceDate page pageSize query =
  withShortRetry $ callAPI baseUrl (NandiAPI.getNandiDepotWaybillsV2 gtfsId depotId serviceDate page pageSize query) "getDepotWaybillsV2" NandiAPI.nandiDepotWaybillsV2API >>= fromEitherM (ExternalAPICallError (Just "UNABLE_TO_CALL_NANDI_GET_DEPOT_WAYBILLS_V2_API") baseUrl)

getDepotRoutesV2 :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> Text -> Day -> Maybe Int -> Maybe Int -> Maybe Text -> m MonitoringRoutes
getDepotRoutesV2 baseUrl gtfsId depotId serviceDate page pageSize query =
  withShortRetry $ callAPI baseUrl (NandiAPI.getNandiDepotRoutesV2 gtfsId depotId serviceDate page pageSize query) "getDepotRoutesV2" NandiAPI.nandiDepotRoutesV2API >>= fromEitherM (ExternalAPICallError (Just "UNABLE_TO_CALL_NANDI_GET_DEPOT_ROUTES_V2_API") baseUrl)

getDepotCrewV2 :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> Text -> Day -> Maybe Int -> Maybe Int -> Maybe Text -> m MonitoringCrewPage
getDepotCrewV2 baseUrl gtfsId depotId serviceDate page pageSize query =
  withShortRetry $ callAPI baseUrl (NandiAPI.getNandiDepotCrewV2 gtfsId depotId serviceDate page pageSize query) "getDepotCrewV2" NandiAPI.nandiDepotCrewV2API >>= fromEitherM (ExternalAPICallError (Just "UNABLE_TO_CALL_NANDI_GET_DEPOT_CREW_V2_API") baseUrl)

getDepotOverviewV2 :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> Text -> Day -> m MonitoringOverview
getDepotOverviewV2 baseUrl gtfsId depotId serviceDate =
  withShortRetry $ callAPI baseUrl (NandiAPI.getNandiDepotOverviewV2 gtfsId depotId serviceDate) "getDepotOverviewV2" NandiAPI.nandiDepotOverviewV2API >>= fromEitherM (ExternalAPICallError (Just "UNABLE_TO_CALL_NANDI_GET_DEPOT_OVERVIEW_V2_API") baseUrl)

-- | Every route of a feed with the trips its calendar runs on @serviceDay@ and their stop times, in one GraphQL query
-- through GIMS to OTP. The shared-run materialiser's one read of the timetable.
getFeedTimetableForDate :: (CoreMetrics m, MonadFlow m, MonadReader r m, HasShortDurationRetryCfg r c, HasRequestId r) => BaseUrl -> Text -> Day -> m [GtfsTimetableRoute]
getFeedTimetableForDate baseUrl gtfsId serviceDay = do
  let req =
        GtfsGraphQLRequest
          { query = timetableQuery,
            variables = Just (object ["feeds" .= [gtfsId], "serviceDate" .= formatTime defaultTimeLocale "%Y%m%d" serviceDay]),
            operation_name = Just "SharedRunTimetable",
            city = Nothing,
            gtfs_id = Just gtfsId
          }
  raw <- withShortRetry $ callAPI baseUrl (NandiAPI.postNandiGtfsGraphQL req) "getFeedTimetableForDate" NandiAPI.nandiGtfsGraphQLAPI >>= fromEitherM (ExternalAPICallError (Just "UNABLE_TO_CALL_NANDI_GTFS_GRAPHQL_API") baseUrl)
  case A.fromJSON raw of
    A.Success (GtfsTimetableResp routes) -> pure routes
    A.Error err -> throwError $ InternalError ("GTFS timetable for feed " <> gtfsId <> " on " <> show serviceDay <> " could not be read: " <> T.pack err)
  where
    timetableQuery =
      "query SharedRunTimetable($feeds: [String], $serviceDate: String!) {\
      \ routes(feeds: $feeds) { gtfsId shortName longName\
      \   patterns { tripsForDate(serviceDate: $serviceDate) { gtfsId tripHeadsign\
      \     stoptimes { scheduledArrival scheduledDeparture stopPosition stop { gtfsId code name lat lon } } } } } }"
