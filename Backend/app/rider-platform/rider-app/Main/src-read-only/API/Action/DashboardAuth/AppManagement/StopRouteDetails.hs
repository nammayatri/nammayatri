{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.AppManagement.StopRouteDetails
  ( API,
    handler,
  )
where

import qualified API.Types.Dashboard.AppManagement.StopRouteDetails
import qualified "beckn-spec" BecknV2.OnDemand.Enums
import qualified Control.Lens
import qualified Domain.Action.Dashboard.AppManagement.StopRouteDetails
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified "this" Domain.Types.RouteStopMapping
import qualified "this" Domain.Types.Station
import qualified Environment
import EulerHS.Prelude hiding (sortOn)
import qualified Kernel.Prelude
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "stopRouteDetails" :> (StopRouteDetailsGetRoutes :<|> StopRouteDetailsGetStops :<|> StopRouteDetailsGetStop :<|> StopRouteDetailsGetRouteStopMappingByStop :<|> StopRouteDetailsGetRouteStopMappingByRoute)

type StopRouteDetailsGetRoutes =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/STOP_ROUTE_DETAILS/STOP_ROUTE_DETAILS_GET_ROUTES"
    :> API.Types.Dashboard.AppManagement.StopRouteDetails.StopRouteDetailsGetRoutes

type StopRouteDetailsGetStops =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/STOP_ROUTE_DETAILS/STOP_ROUTE_DETAILS_GET_STOPS"
    :> API.Types.Dashboard.AppManagement.StopRouteDetails.StopRouteDetailsGetStops

type StopRouteDetailsGetStop =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/STOP_ROUTE_DETAILS/STOP_ROUTE_DETAILS_GET_STOP"
    :> API.Types.Dashboard.AppManagement.StopRouteDetails.StopRouteDetailsGetStop

type StopRouteDetailsGetRouteStopMappingByStop =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/STOP_ROUTE_DETAILS/STOP_ROUTE_DETAILS_GET_ROUTE_STOP_MAPPING_BY_STOP"
    :> API.Types.Dashboard.AppManagement.StopRouteDetails.StopRouteDetailsGetRouteStopMappingByStop

type StopRouteDetailsGetRouteStopMappingByRoute =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/STOP_ROUTE_DETAILS/STOP_ROUTE_DETAILS_GET_ROUTE_STOP_MAPPING_BY_ROUTE"
    :> API.Types.Dashboard.AppManagement.StopRouteDetails.StopRouteDetailsGetRouteStopMappingByRoute

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = stopRouteDetailsGetRoutes merchantId city :<|> stopRouteDetailsGetStops merchantId city :<|> stopRouteDetailsGetStop merchantId city :<|> stopRouteDetailsGetRouteStopMappingByStop merchantId city :<|> stopRouteDetailsGetRouteStopMappingByRoute merchantId city

stopRouteDetailsGetRoutes :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler [API.Types.Dashboard.AppManagement.StopRouteDetails.StopRouteDetailsRoute]))))
stopRouteDetailsGetRoutes merchantShortId opCity dashboardUser includePolyline vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.StopRouteDetails.stopRouteDetailsGetRoutes merchantShortId opCity includePolyline vehicleCategory
    )

stopRouteDetailsGetStops :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler [Domain.Types.Station.Station]))))
stopRouteDetailsGetStops merchantShortId opCity dashboardUser includeClusterId vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.StopRouteDetails.stopRouteDetailsGetStops merchantShortId opCity includeClusterId vehicleCategory
    )

stopRouteDetailsGetStop :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler API.Types.Dashboard.AppManagement.StopRouteDetails.StationResp))))
stopRouteDetailsGetStop merchantShortId opCity dashboardUser stopCode vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.StopRouteDetails.stopRouteDetailsGetStop merchantShortId opCity stopCode vehicleCategory
    )

stopRouteDetailsGetRouteStopMappingByStop :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler [Domain.Types.RouteStopMapping.RouteStopMapping]))))
stopRouteDetailsGetRouteStopMappingByStop merchantShortId opCity dashboardUser stopCode vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.StopRouteDetails.stopRouteDetailsGetRouteStopMappingByStop merchantShortId opCity stopCode vehicleCategory
    )

stopRouteDetailsGetRouteStopMappingByRoute :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (BecknV2.OnDemand.Enums.VehicleCategory -> Environment.FlowHandler API.Types.Dashboard.AppManagement.StopRouteDetails.RouteStopMappingWithPolyline))))
stopRouteDetailsGetRouteStopMappingByRoute merchantShortId opCity dashboardUser routeCode vehicleCategory =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.StopRouteDetails.stopRouteDetailsGetRouteStopMappingByRoute merchantShortId opCity routeCode vehicleCategory
    )
