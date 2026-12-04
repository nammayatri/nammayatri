{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.AppManagement.TransitOperator
  ( API,
    handler,
  )
where

import qualified API.Types.Dashboard.AppManagement.TransitOperator
import qualified "beckn-spec" BecknV2.OnDemand.Enums
import qualified Control.Lens
import qualified Data.Aeson
import qualified Data.Time
import qualified Domain.Action.Dashboard.AppManagement.TransitOperator
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (sortOn)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.GtfsDataServer.Types
import Servant
import qualified "this" SharedLogic.External.Nandi.Types
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "transitOperator" :> (TransitOperatorGetRow :<|> TransitOperatorGetAllRows :<|> TransitOperatorDeleteRow :<|> TransitOperatorUpsertRow :<|> TransitOperatorUpsertRows :<|> TransitOperatorQueryRows :<|> TransitOperatorGetServiceTypes :<|> TransitOperatorGetRoutes :<|> TransitOperatorGetDepots :<|> TransitOperatorGetShiftTypes :<|> TransitOperatorGetScheduleNumbers :<|> TransitOperatorGetDayTypes :<|> TransitOperatorGetTripTypes :<|> TransitOperatorGetBreakTypes :<|> TransitOperatorGetTripDetails :<|> TransitOperatorGetFleets :<|> TransitOperatorGetConductor :<|> TransitOperatorGetDriver :<|> TransitOperatorGetDeviceIds :<|> TransitOperatorGetTabletIds :<|> TransitOperatorGetOperators :<|> TransitOperatorUpdateWaybillStatus :<|> TransitOperatorUpdateWaybillFleet :<|> TransitOperatorUpdateWaybillDetails :<|> TransitOperatorUpdateWaybillTablet :<|> TransitOperatorGetWaybills :<|> TransitOperatorGetDeviceVehicleMappingList :<|> TransitOperatorUpsertDeviceVehicleMapping :<|> TransitOperatorUnblockBus :<|> TransitOperatorSearchStops :<|> TransitOperatorNearbyStops :<|> TransitOperatorBulkReplaceStops :<|> TransitOperatorRouteStops :<|> TransitOperatorInsertRouteStop :<|> TransitOperatorReprocessRoutes :<|> TransitOperatorExportRouteStopMapping :<|> TransitOperatorQueryVehicle :<|> TransitOperatorUpsertVehicles :<|> TransitOperatorDeleteVehicle :<|> TransitOperatorGetScheduleTripRepeat :<|> TransitOperatorSetScheduleTripRepeat :<|> TransitOperatorGetDepotsV2 :<|> TransitOperatorGetDepotVehicles :<|> TransitOperatorGetFleetVehiclesV2 :<|> TransitOperatorGetDepotWaybills :<|> TransitOperatorGetDepotOverview :<|> TransitOperatorGetDepotRoutes :<|> TransitOperatorGetDepotCrew)

type TransitOperatorGetRow =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_ROW"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetRow

type TransitOperatorGetAllRows =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_ALL_ROWS"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetAllRows

type TransitOperatorDeleteRow =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_DELETE_ROW"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorDeleteRow

type TransitOperatorUpsertRow =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_UPSERT_ROW"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorUpsertRow

type TransitOperatorUpsertRows =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_UPSERT_ROWS"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorUpsertRows

type TransitOperatorQueryRows =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_QUERY_ROWS"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorQueryRows

type TransitOperatorGetServiceTypes =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_SERVICE_TYPES"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetServiceTypes

type TransitOperatorGetRoutes =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_ROUTES"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetRoutes

type TransitOperatorGetDepots =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_DEPOTS"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetDepots

type TransitOperatorGetShiftTypes =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_SHIFT_TYPES"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetShiftTypes

type TransitOperatorGetScheduleNumbers =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_SCHEDULE_NUMBERS"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetScheduleNumbers

type TransitOperatorGetDayTypes =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_DAY_TYPES"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetDayTypes

type TransitOperatorGetTripTypes =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_TRIP_TYPES"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetTripTypes

type TransitOperatorGetBreakTypes =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_BREAK_TYPES"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetBreakTypes

type TransitOperatorGetTripDetails =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_TRIP_DETAILS"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetTripDetails

type TransitOperatorGetFleets =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_FLEETS"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetFleets

type TransitOperatorGetConductor =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_CONDUCTOR"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetConductor

type TransitOperatorGetDriver =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_DRIVER"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetDriver

type TransitOperatorGetDeviceIds =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_DEVICE_IDS"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetDeviceIds

type TransitOperatorGetTabletIds =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_TABLET_IDS"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetTabletIds

type TransitOperatorGetOperators =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_OPERATORS"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetOperators

type TransitOperatorUpdateWaybillStatus =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_UPDATE_WAYBILL_STATUS"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorUpdateWaybillStatus

type TransitOperatorUpdateWaybillFleet =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_UPDATE_WAYBILL_FLEET"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorUpdateWaybillFleet

type TransitOperatorUpdateWaybillDetails =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_UPDATE_WAYBILL_DETAILS"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorUpdateWaybillDetails

type TransitOperatorUpdateWaybillTablet =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_UPDATE_WAYBILL_TABLET"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorUpdateWaybillTablet

type TransitOperatorGetWaybills =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_WAYBILLS"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetWaybills

type TransitOperatorGetDeviceVehicleMappingList =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_DEVICE_VEHICLE_MAPPING_LIST"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetDeviceVehicleMappingList

type TransitOperatorUpsertDeviceVehicleMapping =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_UPSERT_DEVICE_VEHICLE_MAPPING"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorUpsertDeviceVehicleMapping

type TransitOperatorUnblockBus =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_UNBLOCK_BUS"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorUnblockBus

type TransitOperatorSearchStops =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_SEARCH_STOPS"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorSearchStops

type TransitOperatorNearbyStops =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_NEARBY_STOPS"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorNearbyStops

type TransitOperatorBulkReplaceStops =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_BULK_REPLACE_STOPS"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorBulkReplaceStops

type TransitOperatorRouteStops =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_ROUTE_STOPS"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorRouteStops

type TransitOperatorInsertRouteStop =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_INSERT_ROUTE_STOP"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorInsertRouteStop

type TransitOperatorReprocessRoutes =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_REPROCESS_ROUTES"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorReprocessRoutes

type TransitOperatorExportRouteStopMapping =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_EXPORT_ROUTE_STOP_MAPPING"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorExportRouteStopMapping

type TransitOperatorQueryVehicle =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_QUERY_VEHICLE"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorQueryVehicle

type TransitOperatorUpsertVehicles =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_UPSERT_VEHICLES"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorUpsertVehicles

type TransitOperatorDeleteVehicle =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_DELETE_VEHICLE"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorDeleteVehicle

type TransitOperatorGetScheduleTripRepeat =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_SCHEDULE_TRIP_REPEAT"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetScheduleTripRepeat

type TransitOperatorSetScheduleTripRepeat =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_SET_SCHEDULE_TRIP_REPEAT"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorSetScheduleTripRepeat

type TransitOperatorGetDepotsV2 =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_DEPOTS_V2"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetDepotsV2

type TransitOperatorGetDepotVehicles =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_DEPOT_VEHICLES"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetDepotVehicles

type TransitOperatorGetFleetVehiclesV2 =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_FLEET_VEHICLES_V2"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetFleetVehiclesV2

type TransitOperatorGetDepotWaybills =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_DEPOT_WAYBILLS"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetDepotWaybills

type TransitOperatorGetDepotOverview =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_DEPOT_OVERVIEW"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetDepotOverview

type TransitOperatorGetDepotRoutes =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_DEPOT_ROUTES"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetDepotRoutes

type TransitOperatorGetDepotCrew =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_GET_DEPOT_CREW"
    :> API.Types.Dashboard.AppManagement.TransitOperator.TransitOperatorGetDepotCrew

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = transitOperatorGetRow merchantId city :<|> transitOperatorGetAllRows merchantId city :<|> transitOperatorDeleteRow merchantId city :<|> transitOperatorUpsertRow merchantId city :<|> transitOperatorUpsertRows merchantId city :<|> transitOperatorQueryRows merchantId city :<|> transitOperatorGetServiceTypes merchantId city :<|> transitOperatorGetRoutes merchantId city :<|> transitOperatorGetDepots merchantId city :<|> transitOperatorGetShiftTypes merchantId city :<|> transitOperatorGetScheduleNumbers merchantId city :<|> transitOperatorGetDayTypes merchantId city :<|> transitOperatorGetTripTypes merchantId city :<|> transitOperatorGetBreakTypes merchantId city :<|> transitOperatorGetTripDetails merchantId city :<|> transitOperatorGetFleets merchantId city :<|> transitOperatorGetConductor merchantId city :<|> transitOperatorGetDriver merchantId city :<|> transitOperatorGetDeviceIds merchantId city :<|> transitOperatorGetTabletIds merchantId city :<|> transitOperatorGetOperators merchantId city :<|> transitOperatorUpdateWaybillStatus merchantId city :<|> transitOperatorUpdateWaybillFleet merchantId city :<|> transitOperatorUpdateWaybillDetails merchantId city :<|> transitOperatorUpdateWaybillTablet merchantId city :<|> transitOperatorGetWaybills merchantId city :<|> transitOperatorGetDeviceVehicleMappingList merchantId city :<|> transitOperatorUpsertDeviceVehicleMapping merchantId city :<|> transitOperatorUnblockBus merchantId city :<|> transitOperatorSearchStops merchantId city :<|> transitOperatorNearbyStops merchantId city :<|> transitOperatorBulkReplaceStops merchantId city :<|> transitOperatorRouteStops merchantId city :<|> transitOperatorInsertRouteStop merchantId city :<|> transitOperatorReprocessRoutes merchantId city :<|> transitOperatorExportRouteStopMapping merchantId city :<|> transitOperatorQueryVehicle merchantId city :<|> transitOperatorUpsertVehicles merchantId city :<|> transitOperatorDeleteVehicle merchantId city :<|> transitOperatorGetScheduleTripRepeat merchantId city :<|> transitOperatorSetScheduleTripRepeat merchantId city :<|> transitOperatorGetDepotsV2 merchantId city :<|> transitOperatorGetDepotVehicles merchantId city :<|> transitOperatorGetFleetVehiclesV2 merchantId city :<|> transitOperatorGetDepotWaybills merchantId city :<|> transitOperatorGetDepotOverview merchantId city :<|> transitOperatorGetDepotRoutes merchantId city :<|> transitOperatorGetDepotCrew merchantId city

transitOperatorGetRow :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (SharedLogic.External.Nandi.Types.NandiTable -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler SharedLogic.External.Nandi.Types.NandiRow)))))
transitOperatorGetRow merchantShortId opCity dashboardUser column table vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetRow merchantShortId opCity column table vehicleCategory
    )

transitOperatorGetAllRows :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (SharedLogic.External.Nandi.Types.NandiTable -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler [SharedLogic.External.Nandi.Types.NandiRow]))))))
transitOperatorGetAllRows merchantShortId opCity dashboardUser limit offset table vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetAllRows merchantShortId opCity limit offset table vehicleCategory
    )

transitOperatorDeleteRow :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (SharedLogic.External.Nandi.Types.NandiTable -> (BecknV2.OnDemand.Enums.VehicleCategory -> (Data.Aeson.Value -> Environment.FlowHandler SharedLogic.External.Nandi.Types.RowsAffectedResp)))))
transitOperatorDeleteRow merchantShortId opCity dashboardUser table vehicleCategory req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_DELETE_ROW" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorDeleteRow merchantShortId opCity table vehicleCategory req
    )

transitOperatorUpsertRow :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (SharedLogic.External.Nandi.Types.NandiTable -> (BecknV2.OnDemand.Enums.VehicleCategory -> (Data.Aeson.Value -> Environment.FlowHandler SharedLogic.External.Nandi.Types.NandiRow))))))
transitOperatorUpsertRow merchantShortId opCity dashboardUser toRegen table vehicleCategory req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_UPSERT_ROW" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorUpsertRow merchantShortId opCity toRegen table vehicleCategory req
    )

transitOperatorUpsertRows :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (SharedLogic.External.Nandi.Types.NandiTable -> (BecknV2.OnDemand.Enums.VehicleCategory -> ([Data.Aeson.Value] -> Environment.FlowHandler [SharedLogic.External.Nandi.Types.NandiRow]))))))
transitOperatorUpsertRows merchantShortId opCity dashboardUser toRegen table vehicleCategory req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_UPSERT_ROWS" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorUpsertRows merchantShortId opCity toRegen table vehicleCategory req
    )

transitOperatorQueryRows :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (SharedLogic.External.Nandi.Types.NandiTable -> (BecknV2.OnDemand.Enums.VehicleCategory -> (SharedLogic.External.Nandi.Types.QueryBody -> Environment.FlowHandler [SharedLogic.External.Nandi.Types.NandiRow])))))
transitOperatorQueryRows merchantShortId opCity dashboardUser table vehicleCategory req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_QUERY_ROWS" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorQueryRows merchantShortId opCity table vehicleCategory req
    )

transitOperatorGetServiceTypes :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler [SharedLogic.External.Nandi.Types.ServiceType])))
transitOperatorGetServiceTypes merchantShortId opCity dashboardUser vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetServiceTypes merchantShortId opCity vehicleCategory
    )

transitOperatorGetRoutes :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler [SharedLogic.External.Nandi.Types.NandiRoute])))
transitOperatorGetRoutes merchantShortId opCity dashboardUser vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetRoutes merchantShortId opCity vehicleCategory
    )

transitOperatorGetDepots :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler [SharedLogic.External.Nandi.Types.Depot])))
transitOperatorGetDepots merchantShortId opCity dashboardUser vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetDepots merchantShortId opCity vehicleCategory
    )

transitOperatorGetShiftTypes :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler [SharedLogic.External.Nandi.Types.ShiftType])))
transitOperatorGetShiftTypes merchantShortId opCity dashboardUser vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetShiftTypes merchantShortId opCity vehicleCategory
    )

transitOperatorGetScheduleNumbers :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler [SharedLogic.External.Nandi.Types.ScheduleNumber])))
transitOperatorGetScheduleNumbers merchantShortId opCity dashboardUser vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetScheduleNumbers merchantShortId opCity vehicleCategory
    )

transitOperatorGetDayTypes :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler [SharedLogic.External.Nandi.Types.DayType])))
transitOperatorGetDayTypes merchantShortId opCity dashboardUser vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetDayTypes merchantShortId opCity vehicleCategory
    )

transitOperatorGetTripTypes :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler [SharedLogic.External.Nandi.Types.TripType])))
transitOperatorGetTripTypes merchantShortId opCity dashboardUser vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetTripTypes merchantShortId opCity vehicleCategory
    )

transitOperatorGetBreakTypes :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler [SharedLogic.External.Nandi.Types.BreakType])))
transitOperatorGetBreakTypes merchantShortId opCity dashboardUser vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetBreakTypes merchantShortId opCity vehicleCategory
    )

transitOperatorGetTripDetails :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler [SharedLogic.External.Nandi.Types.NandiTripDetail]))))
transitOperatorGetTripDetails merchantShortId opCity dashboardUser scheduleNumber vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetTripDetails merchantShortId opCity scheduleNumber vehicleCategory
    )

transitOperatorGetFleets :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler [SharedLogic.External.Nandi.Types.Fleet])))))
transitOperatorGetFleets merchantShortId opCity dashboardUser limit offset vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetFleets merchantShortId opCity limit offset vehicleCategory
    )

transitOperatorGetConductor :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler SharedLogic.External.Nandi.Types.Employee))))
transitOperatorGetConductor merchantShortId opCity dashboardUser token vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetConductor merchantShortId opCity token vehicleCategory
    )

transitOperatorGetDriver :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler SharedLogic.External.Nandi.Types.Employee))))
transitOperatorGetDriver merchantShortId opCity dashboardUser token vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetDriver merchantShortId opCity token vehicleCategory
    )

transitOperatorGetDeviceIds :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler [Kernel.Prelude.Text])))
transitOperatorGetDeviceIds merchantShortId opCity dashboardUser vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetDeviceIds merchantShortId opCity vehicleCategory
    )

transitOperatorGetTabletIds :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler [Kernel.Prelude.Text])))
transitOperatorGetTabletIds merchantShortId opCity dashboardUser vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetTabletIds merchantShortId opCity vehicleCategory
    )

transitOperatorGetOperators :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (SharedLogic.External.Nandi.Types.OperatorRole -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler [SharedLogic.External.Nandi.Types.Employee]))))
transitOperatorGetOperators merchantShortId opCity dashboardUser role vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetOperators merchantShortId opCity role vehicleCategory
    )

transitOperatorUpdateWaybillStatus :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (BecknV2.OnDemand.Enums.VehicleCategory -> (SharedLogic.External.Nandi.Types.UpdateWaybillStatusReq -> Environment.FlowHandler SharedLogic.External.Nandi.Types.RowsAffectedResp))))
transitOperatorUpdateWaybillStatus merchantShortId opCity dashboardUser vehicleCategory req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_UPDATE_WAYBILL_STATUS" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorUpdateWaybillStatus merchantShortId opCity vehicleCategory req
    )

transitOperatorUpdateWaybillFleet :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (BecknV2.OnDemand.Enums.VehicleCategory -> (SharedLogic.External.Nandi.Types.UpdateWaybillFleetReq -> Environment.FlowHandler SharedLogic.External.Nandi.Types.RowsAffectedResp))))
transitOperatorUpdateWaybillFleet merchantShortId opCity dashboardUser vehicleCategory req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_UPDATE_WAYBILL_FLEET" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorUpdateWaybillFleet merchantShortId opCity vehicleCategory req
    )

transitOperatorUpdateWaybillDetails :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (BecknV2.OnDemand.Enums.VehicleCategory -> (SharedLogic.External.Nandi.Types.UpdateWaybillDetailsReq -> Environment.FlowHandler SharedLogic.External.Nandi.Types.RowsAffectedResp))))
transitOperatorUpdateWaybillDetails merchantShortId opCity dashboardUser vehicleCategory req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_UPDATE_WAYBILL_DETAILS" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorUpdateWaybillDetails merchantShortId opCity vehicleCategory req
    )

transitOperatorUpdateWaybillTablet :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (BecknV2.OnDemand.Enums.VehicleCategory -> (SharedLogic.External.Nandi.Types.UpdateWaybillTabletReq -> Environment.FlowHandler SharedLogic.External.Nandi.Types.RowsAffectedResp))))
transitOperatorUpdateWaybillTablet merchantShortId opCity dashboardUser vehicleCategory req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_UPDATE_WAYBILL_TABLET" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorUpdateWaybillTablet merchantShortId opCity vehicleCategory req
    )

transitOperatorGetWaybills :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler [SharedLogic.External.Nandi.Types.NandiWaybillRow])))))
transitOperatorGetWaybills merchantShortId opCity dashboardUser limit offset vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetWaybills merchantShortId opCity limit offset vehicleCategory
    )

transitOperatorGetDeviceVehicleMappingList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> Environment.FlowHandler API.Types.Dashboard.AppManagement.TransitOperator.DeviceVehicleMappingListRes))
transitOperatorGetDeviceVehicleMappingList merchantShortId opCity dashboardUser =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetDeviceVehicleMappingList merchantShortId opCity
    )

transitOperatorUpsertDeviceVehicleMapping :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.Dashboard.AppManagement.TransitOperator.UpsertDeviceVehicleMappingReq -> Environment.FlowHandler API.Types.Dashboard.AppManagement.TransitOperator.UpsertDeviceVehicleMappingResp)))
transitOperatorUpsertDeviceVehicleMapping merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_UPSERT_DEVICE_VEHICLE_MAPPING" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorUpsertDeviceVehicleMapping merchantShortId opCity req
    )

transitOperatorUnblockBus :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
transitOperatorUnblockBus merchantShortId opCity dashboardUser vehicleNumber =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_UNBLOCK_BUS" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorUnblockBus merchantShortId opCity vehicleNumber
    )

transitOperatorSearchStops :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Text -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler [SharedLogic.External.Nandi.Types.EnrichedStop]))))))
transitOperatorSearchStops merchantShortId opCity dashboardUser limit withRoutes q vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorSearchStops merchantShortId opCity limit withRoutes q vehicleCategory
    )

transitOperatorNearbyStops :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Double -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Double -> (Kernel.Prelude.Double -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler [SharedLogic.External.Nandi.Types.EnrichedStop]))))))))
transitOperatorNearbyStops merchantShortId opCity dashboardUser limit radius withRoutes lat lon vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorNearbyStops merchantShortId opCity limit radius withRoutes lat lon vehicleCategory
    )

transitOperatorBulkReplaceStops :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (BecknV2.OnDemand.Enums.VehicleCategory -> (SharedLogic.External.Nandi.Types.BulkReplaceReq -> Environment.FlowHandler SharedLogic.External.Nandi.Types.BulkReplaceResult))))
transitOperatorBulkReplaceStops merchantShortId opCity dashboardUser vehicleCategory req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_BULK_REPLACE_STOPS" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorBulkReplaceStops merchantShortId opCity vehicleCategory req
    )

transitOperatorRouteStops :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler SharedLogic.External.Nandi.Types.RouteStopsResponse))))
transitOperatorRouteStops merchantShortId opCity dashboardUser routeId vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorRouteStops merchantShortId opCity routeId vehicleCategory
    )

transitOperatorInsertRouteStop :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (BecknV2.OnDemand.Enums.VehicleCategory -> (SharedLogic.External.Nandi.Types.InsertRouteStopReq -> Environment.FlowHandler SharedLogic.External.Nandi.Types.InsertRouteStopResp)))))
transitOperatorInsertRouteStop merchantShortId opCity dashboardUser routeId vehicleCategory req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_INSERT_ROUTE_STOP" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorInsertRouteStop merchantShortId opCity routeId vehicleCategory req
    )

transitOperatorReprocessRoutes :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (BecknV2.OnDemand.Enums.VehicleCategory -> (SharedLogic.External.Nandi.Types.ReprocessReq -> Environment.FlowHandler [SharedLogic.External.Nandi.Types.ReprocessResult]))))
transitOperatorReprocessRoutes merchantShortId opCity dashboardUser vehicleCategory req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_REPROCESS_ROUTES" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorReprocessRoutes merchantShortId opCity vehicleCategory req
    )

transitOperatorExportRouteStopMapping :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler [SharedLogic.External.Nandi.Types.RouteStopMappingExport])))
transitOperatorExportRouteStopMapping merchantShortId opCity dashboardUser vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorExportRouteStopMapping merchantShortId opCity vehicleCategory
    )

transitOperatorQueryVehicle :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler [SharedLogic.External.Nandi.Types.Fleet])))))))
transitOperatorQueryVehicle merchantShortId opCity dashboardUser fleetNo tagNumber vehicleNo vehicleTag vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorQueryVehicle merchantShortId opCity fleetNo tagNumber vehicleNo vehicleTag vehicleCategory
    )

transitOperatorUpsertVehicles :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (BecknV2.OnDemand.Enums.VehicleCategory -> ([SharedLogic.External.Nandi.Types.VehicleUpsertRequest] -> Environment.FlowHandler [SharedLogic.External.Nandi.Types.Fleet]))))
transitOperatorUpsertVehicles merchantShortId opCity dashboardUser vehicleCategory req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_UPSERT_VEHICLES" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorUpsertVehicles merchantShortId opCity vehicleCategory req
    )

transitOperatorDeleteVehicle :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (BecknV2.OnDemand.Enums.VehicleCategory -> (Kernel.Prelude.Text -> Environment.FlowHandler SharedLogic.External.Nandi.Types.RowsAffectedResp))))
transitOperatorDeleteVehicle merchantShortId opCity dashboardUser vehicleCategory vehicleId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_DELETE_VEHICLE" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorDeleteVehicle merchantShortId opCity vehicleCategory vehicleId
    )

transitOperatorGetScheduleTripRepeat :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler SharedLogic.External.Nandi.Types.ScheduleTripRepeatConfig))))
transitOperatorGetScheduleTripRepeat merchantShortId opCity dashboardUser scheduleTripId vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetScheduleTripRepeat merchantShortId opCity scheduleTripId vehicleCategory
    )

transitOperatorSetScheduleTripRepeat :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (BecknV2.OnDemand.Enums.VehicleCategory -> (SharedLogic.External.Nandi.Types.SetScheduleTripRepeatReq -> Environment.FlowHandler SharedLogic.External.Nandi.Types.ScheduleTripRepeatConfig)))))
transitOperatorSetScheduleTripRepeat merchantShortId opCity dashboardUser scheduleTripId vehicleCategory req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TRANSIT_OPERATOR/TRANSIT_OPERATOR_SET_SCHEDULE_TRIP_REPEAT" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorSetScheduleTripRepeat merchantShortId opCity scheduleTripId vehicleCategory req
    )

transitOperatorGetDepotsV2 :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler [Lib.GtfsDataServer.Types.DepotInfo])))
transitOperatorGetDepotsV2 merchantShortId opCity dashboardUser vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetDepotsV2 merchantShortId opCity vehicleCategory
    )

transitOperatorGetDepotVehicles :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler [Lib.GtfsDataServer.Types.DepotVehicleInfo]))))
transitOperatorGetDepotVehicles merchantShortId opCity dashboardUser depotId vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetDepotVehicles merchantShortId opCity depotId vehicleCategory
    )

transitOperatorGetFleetVehiclesV2 :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler [Lib.GtfsDataServer.Types.DepotVehicleInfo])))
transitOperatorGetFleetVehiclesV2 merchantShortId opCity dashboardUser vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetFleetVehiclesV2 merchantShortId opCity vehicleCategory
    )

transitOperatorGetDepotWaybills :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Data.Time.Day -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler Lib.GtfsDataServer.Types.MonitoringAssignments))))))))
transitOperatorGetDepotWaybills merchantShortId opCity dashboardUser depotId page pageSize q serviceDate vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetDepotWaybills merchantShortId opCity depotId page pageSize q serviceDate vehicleCategory
    )

transitOperatorGetDepotOverview :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (Data.Time.Day -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler Lib.GtfsDataServer.Types.MonitoringOverview)))))
transitOperatorGetDepotOverview merchantShortId opCity dashboardUser depotId serviceDate vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetDepotOverview merchantShortId opCity depotId serviceDate vehicleCategory
    )

transitOperatorGetDepotRoutes :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Data.Time.Day -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler Lib.GtfsDataServer.Types.MonitoringRoutes))))))))
transitOperatorGetDepotRoutes merchantShortId opCity dashboardUser depotId page pageSize q serviceDate vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetDepotRoutes merchantShortId opCity depotId page pageSize q serviceDate vehicleCategory
    )

transitOperatorGetDepotCrew :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Data.Time.Day -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler Lib.GtfsDataServer.Types.MonitoringCrewPage))))))))
transitOperatorGetDepotCrew merchantShortId opCity dashboardUser depotId page pageSize q serviceDate vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.TransitOperator.transitOperatorGetDepotCrew merchantShortId opCity depotId page pageSize q serviceDate vehicleCategory
    )
