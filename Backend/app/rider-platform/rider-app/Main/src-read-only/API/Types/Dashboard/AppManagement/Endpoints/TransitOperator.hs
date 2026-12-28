{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.Dashboard.AppManagement.Endpoints.TransitOperator where

import qualified "beckn-spec" BecknV2.OnDemand.Enums
import qualified Data.Aeson
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Data.Time
import EulerHS.Prelude hiding (id, state)
import qualified EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.ServantMultipart
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import qualified Kernel.Types.HideSecrets
import qualified Lib.GtfsDataServer.Types
import Servant
import qualified "this" SharedLogic.External.Nandi.Types

data DeviceVehicleMappingItem = DeviceVehicleMappingItem {createdAt :: Kernel.Prelude.UTCTime, deviceId :: Kernel.Prelude.Text, gtfsId :: Kernel.Prelude.Text, updatedAt :: Kernel.Prelude.UTCTime, vehicleNo :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DeviceVehicleMappingListRes = DeviceVehicleMappingListRes {mappings :: [DeviceVehicleMappingItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

newtype UpsertDeviceVehicleMappingReq = UpsertDeviceVehicleMappingReq {file :: EulerHS.Prelude.FilePath}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpsertDeviceVehicleMappingReq where
  hideSecrets = Kernel.Prelude.identity

data UpsertDeviceVehicleMappingResp = UpsertDeviceVehicleMappingResp {success :: Kernel.Prelude.Text, unprocessedEntries :: [Kernel.Prelude.Text]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type TransitOperatorGetRow =
  "row" :> QueryParam "column" Kernel.Prelude.Text :> MandatoryQueryParam "table" SharedLogic.External.Nandi.Types.NandiTable
    :> MandatoryQueryParam
         "vehicleCategory"
         BecknV2.OnDemand.Enums.VehicleCategory
    :> Get '[JSON] SharedLogic.External.Nandi.Types.NandiRow

type TransitOperatorGetAllRows =
  "allRows" :> QueryParam "limit" Kernel.Prelude.Int :> QueryParam "offset" Kernel.Prelude.Int
    :> MandatoryQueryParam
         "table"
         SharedLogic.External.Nandi.Types.NandiTable
    :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory
    :> Get
         '[JSON]
         [SharedLogic.External.Nandi.Types.NandiRow]

type TransitOperatorDeleteRow =
  "row" :> MandatoryQueryParam "table" SharedLogic.External.Nandi.Types.NandiTable
    :> MandatoryQueryParam
         "vehicleCategory"
         BecknV2.OnDemand.Enums.VehicleCategory
    :> ReqBody '[JSON] Data.Aeson.Value
    :> Delete '[JSON] SharedLogic.External.Nandi.Types.RowsAffectedResp

type TransitOperatorUpsertRow =
  "row" :> QueryParam "toRegen" Kernel.Prelude.Text :> MandatoryQueryParam "table" SharedLogic.External.Nandi.Types.NandiTable
    :> MandatoryQueryParam
         "vehicleCategory"
         BecknV2.OnDemand.Enums.VehicleCategory
    :> ReqBody '[JSON] Data.Aeson.Value
    :> Post
         '[JSON]
         SharedLogic.External.Nandi.Types.NandiRow

type TransitOperatorUpsertRows =
  "rows" :> QueryParam "toRegen" Kernel.Prelude.Text
    :> MandatoryQueryParam
         "table"
         SharedLogic.External.Nandi.Types.NandiTable
    :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory
    :> ReqBody '[JSON] [Data.Aeson.Value]
    :> Post
         '[JSON]
         [SharedLogic.External.Nandi.Types.NandiRow]

type TransitOperatorQueryRows =
  "queryRow" :> MandatoryQueryParam "table" SharedLogic.External.Nandi.Types.NandiTable
    :> MandatoryQueryParam
         "vehicleCategory"
         BecknV2.OnDemand.Enums.VehicleCategory
    :> ReqBody '[JSON] SharedLogic.External.Nandi.Types.QueryBody
    :> Post
         '[JSON]
         [SharedLogic.External.Nandi.Types.NandiRow]

type TransitOperatorGetServiceTypes = "serviceTypes" :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory :> Get '[JSON] [SharedLogic.External.Nandi.Types.ServiceType]

type TransitOperatorGetRoutes = "routes" :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory :> Get '[JSON] [SharedLogic.External.Nandi.Types.NandiRoute]

type TransitOperatorGetDepots = "depots" :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory :> Get '[JSON] [SharedLogic.External.Nandi.Types.Depot]

type TransitOperatorGetShiftTypes = "shiftTypes" :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory :> Get '[JSON] [SharedLogic.External.Nandi.Types.ShiftType]

type TransitOperatorGetScheduleNumbers =
  "scheduleNumbers" :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory
    :> Get
         '[JSON]
         [SharedLogic.External.Nandi.Types.ScheduleNumber]

type TransitOperatorGetDayTypes = "dayTypes" :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory :> Get '[JSON] [SharedLogic.External.Nandi.Types.DayType]

type TransitOperatorGetTripTypes = "tripTypes" :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory :> Get '[JSON] [SharedLogic.External.Nandi.Types.TripType]

type TransitOperatorGetBreakTypes = "breakTypes" :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory :> Get '[JSON] [SharedLogic.External.Nandi.Types.BreakType]

type TransitOperatorGetTripDetails =
  "tripDetails" :> MandatoryQueryParam "scheduleNumber" Kernel.Prelude.Text
    :> MandatoryQueryParam
         "vehicleCategory"
         BecknV2.OnDemand.Enums.VehicleCategory
    :> Get '[JSON] [SharedLogic.External.Nandi.Types.NandiTripDetail]

type TransitOperatorGetFleets =
  "fleets" :> QueryParam "limit" Kernel.Prelude.Int :> QueryParam "offset" Kernel.Prelude.Int
    :> MandatoryQueryParam
         "vehicleCategory"
         BecknV2.OnDemand.Enums.VehicleCategory
    :> Get '[JSON] [SharedLogic.External.Nandi.Types.Fleet]

type TransitOperatorGetConductor =
  "conductor" :> MandatoryQueryParam "token" Kernel.Prelude.Text :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory
    :> Get
         '[JSON]
         SharedLogic.External.Nandi.Types.Employee

type TransitOperatorGetDriver =
  "driver" :> MandatoryQueryParam "token" Kernel.Prelude.Text :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory
    :> Get
         '[JSON]
         SharedLogic.External.Nandi.Types.Employee

type TransitOperatorGetDeviceIds = "deviceIds" :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory :> Get '[JSON] [Kernel.Prelude.Text]

type TransitOperatorGetTabletIds = "tabletIds" :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory :> Get '[JSON] [Kernel.Prelude.Text]

type TransitOperatorGetOperators =
  "operators" :> MandatoryQueryParam "role" SharedLogic.External.Nandi.Types.OperatorRole
    :> MandatoryQueryParam
         "vehicleCategory"
         BecknV2.OnDemand.Enums.VehicleCategory
    :> Get '[JSON] [SharedLogic.External.Nandi.Types.Employee]

type TransitOperatorUpdateWaybillStatus =
  "waybillStatus" :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory
    :> ReqBody
         '[JSON]
         SharedLogic.External.Nandi.Types.UpdateWaybillStatusReq
    :> Post '[JSON] SharedLogic.External.Nandi.Types.RowsAffectedResp

type TransitOperatorUpdateWaybillFleet =
  "waybillFleet" :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory
    :> ReqBody
         '[JSON]
         SharedLogic.External.Nandi.Types.UpdateWaybillFleetReq
    :> Post '[JSON] SharedLogic.External.Nandi.Types.RowsAffectedResp

type TransitOperatorUpdateWaybillDetails =
  "waybillDetails" :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory
    :> ReqBody
         '[JSON]
         SharedLogic.External.Nandi.Types.UpdateWaybillDetailsReq
    :> Post '[JSON] SharedLogic.External.Nandi.Types.RowsAffectedResp

type TransitOperatorUpdateWaybillTablet =
  "waybillTablet" :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory
    :> ReqBody
         '[JSON]
         SharedLogic.External.Nandi.Types.UpdateWaybillTabletReq
    :> Post '[JSON] SharedLogic.External.Nandi.Types.RowsAffectedResp

type TransitOperatorGetWaybills =
  "waybills" :> QueryParam "limit" Kernel.Prelude.Int :> QueryParam "offset" Kernel.Prelude.Int
    :> MandatoryQueryParam
         "vehicleCategory"
         BecknV2.OnDemand.Enums.VehicleCategory
    :> Get '[JSON] [SharedLogic.External.Nandi.Types.NandiWaybillRow]

type TransitOperatorGetDeviceVehicleMappingList = "deviceVehicleMapping" :> "list" :> Get '[JSON] DeviceVehicleMappingListRes

type TransitOperatorUpsertDeviceVehicleMapping =
  "deviceVehicleMapping" :> "upsert"
    :> Kernel.ServantMultipart.MultipartForm
         Kernel.ServantMultipart.Tmp
         UpsertDeviceVehicleMappingReq
    :> Post '[JSON] UpsertDeviceVehicleMappingResp

type TransitOperatorUnblockBus = "bus" :> Capture "vehicleNumber" Kernel.Prelude.Text :> "unblock" :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type TransitOperatorSearchStops =
  "stops" :> "search" :> QueryParam "limit" Kernel.Prelude.Int :> QueryParam "withRoutes" Kernel.Prelude.Bool
    :> MandatoryQueryParam
         "q"
         Kernel.Prelude.Text
    :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory
    :> Get
         '[JSON]
         [SharedLogic.External.Nandi.Types.EnrichedStop]

type TransitOperatorNearbyStops =
  "stops" :> "nearby" :> QueryParam "limit" Kernel.Prelude.Int :> QueryParam "radius" Kernel.Prelude.Double
    :> QueryParam
         "withRoutes"
         Kernel.Prelude.Bool
    :> MandatoryQueryParam "lat" Kernel.Prelude.Double
    :> MandatoryQueryParam
         "lon"
         Kernel.Prelude.Double
    :> MandatoryQueryParam
         "vehicleCategory"
         BecknV2.OnDemand.Enums.VehicleCategory
    :> Get
         '[JSON]
         [SharedLogic.External.Nandi.Types.EnrichedStop]

type TransitOperatorBulkReplaceStops =
  "stops" :> "bulkReplace" :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory
    :> ReqBody
         '[JSON]
         SharedLogic.External.Nandi.Types.BulkReplaceReq
    :> Post '[JSON] SharedLogic.External.Nandi.Types.BulkReplaceResult

type TransitOperatorRouteStops =
  "routeStops" :> MandatoryQueryParam "routeId" Kernel.Prelude.Text :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory
    :> Get
         '[JSON]
         SharedLogic.External.Nandi.Types.RouteStopsResponse

type TransitOperatorInsertRouteStop =
  "routeStops" :> "insert" :> MandatoryQueryParam "routeId" Kernel.Prelude.Text
    :> MandatoryQueryParam
         "vehicleCategory"
         BecknV2.OnDemand.Enums.VehicleCategory
    :> ReqBody '[JSON] SharedLogic.External.Nandi.Types.InsertRouteStopReq
    :> Post
         '[JSON]
         SharedLogic.External.Nandi.Types.InsertRouteStopResp

type TransitOperatorReprocessRoutes =
  "routes" :> "reprocess" :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory
    :> ReqBody
         '[JSON]
         SharedLogic.External.Nandi.Types.ReprocessReq
    :> Post '[JSON] [SharedLogic.External.Nandi.Types.ReprocessResult]

type TransitOperatorExportRouteStopMapping =
  "routeStopMapping" :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory
    :> Get
         '[JSON]
         [SharedLogic.External.Nandi.Types.RouteStopMappingExport]

type TransitOperatorQueryVehicle =
  "queryVehicle" :> QueryParam "fleetNo" Kernel.Prelude.Text :> QueryParam "tagNumber" Kernel.Prelude.Text
    :> QueryParam
         "vehicleNo"
         Kernel.Prelude.Text
    :> QueryParam "vehicleTag" Kernel.Prelude.Text
    :> MandatoryQueryParam
         "vehicleCategory"
         BecknV2.OnDemand.Enums.VehicleCategory
    :> Get
         '[JSON]
         [SharedLogic.External.Nandi.Types.Fleet]

type TransitOperatorUpsertVehicles =
  "upsertVehicles" :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory
    :> ReqBody
         '[JSON]
         [SharedLogic.External.Nandi.Types.VehicleUpsertRequest]
    :> Post '[JSON] [SharedLogic.External.Nandi.Types.Fleet]

type TransitOperatorDeleteVehicle =
  "deleteVehicle" :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory
    :> MandatoryQueryParam
         "vehicleId"
         Kernel.Prelude.Text
    :> Delete '[JSON] SharedLogic.External.Nandi.Types.RowsAffectedResp

type TransitOperatorGetScheduleTripRepeat =
  "scheduleTrip" :> Capture "scheduleTripId" Kernel.Prelude.Text :> "repeat"
    :> MandatoryQueryParam
         "vehicleCategory"
         BecknV2.OnDemand.Enums.VehicleCategory
    :> Get '[JSON] SharedLogic.External.Nandi.Types.ScheduleTripRepeatConfig

type TransitOperatorSetScheduleTripRepeat =
  "scheduleTrip" :> Capture "scheduleTripId" Kernel.Prelude.Text :> "repeat"
    :> MandatoryQueryParam
         "vehicleCategory"
         BecknV2.OnDemand.Enums.VehicleCategory
    :> ReqBody '[JSON] SharedLogic.External.Nandi.Types.SetScheduleTripRepeatReq
    :> Post
         '[JSON]
         SharedLogic.External.Nandi.Types.ScheduleTripRepeatConfig

type TransitOperatorGetDepotsV2 = "v2" :> "depots" :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory :> Get '[JSON] [Lib.GtfsDataServer.Types.DepotInfo]

type TransitOperatorGetDepotVehicles =
  "depot" :> Capture "depotId" Kernel.Prelude.Text :> "vehicles"
    :> MandatoryQueryParam
         "vehicleCategory"
         BecknV2.OnDemand.Enums.VehicleCategory
    :> Get '[JSON] [Lib.GtfsDataServer.Types.DepotVehicleInfo]

type TransitOperatorGetFleetVehiclesV2 =
  "v2" :> "vehicles" :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory
    :> Get
         '[JSON]
         [Lib.GtfsDataServer.Types.DepotVehicleInfo]

type TransitOperatorGetDepotWaybills =
  "depot" :> Capture "depotId" Kernel.Prelude.Text :> "waybills" :> QueryParam "page" Kernel.Prelude.Int
    :> QueryParam
         "pageSize"
         Kernel.Prelude.Int
    :> QueryParam "q" Kernel.Prelude.Text
    :> MandatoryQueryParam
         "serviceDate"
         Data.Time.Day
    :> MandatoryQueryParam
         "vehicleCategory"
         BecknV2.OnDemand.Enums.VehicleCategory
    :> Get
         '[JSON]
         Lib.GtfsDataServer.Types.MonitoringAssignments

type TransitOperatorGetDepotOverview =
  "depot" :> Capture "depotId" Kernel.Prelude.Text :> "overview" :> MandatoryQueryParam "serviceDate" Data.Time.Day
    :> MandatoryQueryParam
         "vehicleCategory"
         BecknV2.OnDemand.Enums.VehicleCategory
    :> Get '[JSON] Lib.GtfsDataServer.Types.MonitoringOverview

type TransitOperatorGetDepotRoutes =
  "depot" :> Capture "depotId" Kernel.Prelude.Text :> "routes" :> QueryParam "page" Kernel.Prelude.Int
    :> QueryParam
         "pageSize"
         Kernel.Prelude.Int
    :> QueryParam "q" Kernel.Prelude.Text
    :> MandatoryQueryParam
         "serviceDate"
         Data.Time.Day
    :> MandatoryQueryParam
         "vehicleCategory"
         BecknV2.OnDemand.Enums.VehicleCategory
    :> Get
         '[JSON]
         Lib.GtfsDataServer.Types.MonitoringRoutes

type TransitOperatorGetDepotCrew =
  "depot" :> Capture "depotId" Kernel.Prelude.Text :> "crew" :> QueryParam "page" Kernel.Prelude.Int :> QueryParam "pageSize" Kernel.Prelude.Int
    :> QueryParam
         "q"
         Kernel.Prelude.Text
    :> MandatoryQueryParam
         "serviceDate"
         Data.Time.Day
    :> MandatoryQueryParam
         "vehicleCategory"
         BecknV2.OnDemand.Enums.VehicleCategory
    :> Get
         '[JSON]
         Lib.GtfsDataServer.Types.MonitoringCrewPage

data TransitOperatorUserActionType
  = TRANSIT_OPERATOR_GET_ROW
  | TRANSIT_OPERATOR_GET_ALL_ROWS
  | TRANSIT_OPERATOR_DELETE_ROW
  | TRANSIT_OPERATOR_UPSERT_ROW
  | TRANSIT_OPERATOR_UPSERT_ROWS
  | TRANSIT_OPERATOR_QUERY_ROWS
  | TRANSIT_OPERATOR_GET_SERVICE_TYPES
  | TRANSIT_OPERATOR_GET_ROUTES
  | TRANSIT_OPERATOR_GET_DEPOTS
  | TRANSIT_OPERATOR_GET_SHIFT_TYPES
  | TRANSIT_OPERATOR_GET_SCHEDULE_NUMBERS
  | TRANSIT_OPERATOR_GET_DAY_TYPES
  | TRANSIT_OPERATOR_GET_TRIP_TYPES
  | TRANSIT_OPERATOR_GET_BREAK_TYPES
  | TRANSIT_OPERATOR_GET_TRIP_DETAILS
  | TRANSIT_OPERATOR_GET_FLEETS
  | TRANSIT_OPERATOR_GET_CONDUCTOR
  | TRANSIT_OPERATOR_GET_DRIVER
  | TRANSIT_OPERATOR_GET_DEVICE_IDS
  | TRANSIT_OPERATOR_GET_TABLET_IDS
  | TRANSIT_OPERATOR_GET_OPERATORS
  | TRANSIT_OPERATOR_UPDATE_WAYBILL_STATUS
  | TRANSIT_OPERATOR_UPDATE_WAYBILL_FLEET
  | TRANSIT_OPERATOR_UPDATE_WAYBILL_DETAILS
  | TRANSIT_OPERATOR_UPDATE_WAYBILL_TABLET
  | TRANSIT_OPERATOR_GET_WAYBILLS
  | TRANSIT_OPERATOR_GET_DEVICE_VEHICLE_MAPPING_LIST
  | TRANSIT_OPERATOR_UPSERT_DEVICE_VEHICLE_MAPPING
  | TRANSIT_OPERATOR_UNBLOCK_BUS
  | TRANSIT_OPERATOR_SEARCH_STOPS
  | TRANSIT_OPERATOR_NEARBY_STOPS
  | TRANSIT_OPERATOR_BULK_REPLACE_STOPS
  | TRANSIT_OPERATOR_ROUTE_STOPS
  | TRANSIT_OPERATOR_INSERT_ROUTE_STOP
  | TRANSIT_OPERATOR_REPROCESS_ROUTES
  | TRANSIT_OPERATOR_EXPORT_ROUTE_STOP_MAPPING
  | TRANSIT_OPERATOR_QUERY_VEHICLE
  | TRANSIT_OPERATOR_UPSERT_VEHICLES
  | TRANSIT_OPERATOR_DELETE_VEHICLE
  | TRANSIT_OPERATOR_GET_SCHEDULE_TRIP_REPEAT
  | TRANSIT_OPERATOR_SET_SCHEDULE_TRIP_REPEAT
  | TRANSIT_OPERATOR_GET_DEPOTS_V2
  | TRANSIT_OPERATOR_GET_DEPOT_VEHICLES
  | TRANSIT_OPERATOR_GET_FLEET_VEHICLES_V2
  | TRANSIT_OPERATOR_GET_DEPOT_WAYBILLS
  | TRANSIT_OPERATOR_GET_DEPOT_OVERVIEW
  | TRANSIT_OPERATOR_GET_DEPOT_ROUTES
  | TRANSIT_OPERATOR_GET_DEPOT_CREW
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''TransitOperatorUserActionType])
