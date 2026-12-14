{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.Dashboard.AppManagement.Endpoints.StopRouteDetails where

import qualified BecknV2.FRFS.Enums
import qualified "beckn-spec" BecknV2.OnDemand.Enums
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified "this" Domain.Types.RouteStopMapping
import qualified "this" Domain.Types.Station
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.External.Maps.Types
import qualified Kernel.Prelude
import Kernel.Types.Common
import Servant

data RouteStopMappingWithPolyline = RouteStopMappingWithPolyline
  { polyline :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    routeLongName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    routeShortName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    routeStopMappings :: [Domain.Types.RouteStopMapping.RouteStopMapping]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data StationResp = StationResp {station :: Kernel.Prelude.Maybe Domain.Types.Station.Station}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data StopRouteDetailsRoute = StopRouteDetailsRoute
  { code :: Kernel.Prelude.Text,
    color :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    dailyTripCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    endPoint :: Kernel.External.Maps.Types.LatLong,
    longName :: Kernel.Prelude.Text,
    polyline :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    routeTag :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    serviceTierType :: Kernel.Prelude.Maybe BecknV2.FRFS.Enums.ServiceTierType,
    shortName :: Kernel.Prelude.Text,
    startPoint :: Kernel.External.Maps.Types.LatLong,
    stopCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type StopRouteDetailsGetRoutes =
  "routes" :> QueryParam "includePolyline" Kernel.Prelude.Bool :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory
    :> Get
         '[JSON]
         [StopRouteDetailsRoute]

type StopRouteDetailsGetStops =
  "stops" :> QueryParam "includeClusterId" Kernel.Prelude.Bool :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory
    :> Get
         '[JSON]
         [Domain.Types.Station.Station]

type StopRouteDetailsGetStop = "stop" :> Capture "stopCode" Kernel.Prelude.Text :> MandatoryQueryParam "vehicleCategory" BecknV2.OnDemand.Enums.VehicleCategory :> Get '[JSON] StationResp

type StopRouteDetailsGetRouteStopMappingByStop =
  "route-stop-mapping" :> "stop" :> Capture "stopCode" Kernel.Prelude.Text
    :> MandatoryQueryParam
         "vehicleCategory"
         BecknV2.OnDemand.Enums.VehicleCategory
    :> Get '[JSON] [Domain.Types.RouteStopMapping.RouteStopMapping]

type StopRouteDetailsGetRouteStopMappingByRoute =
  "route-stop-mapping" :> "route" :> Capture "routeCode" Kernel.Prelude.Text
    :> MandatoryQueryParam
         "vehicleCategory"
         BecknV2.OnDemand.Enums.VehicleCategory
    :> Get '[JSON] RouteStopMappingWithPolyline

data StopRouteDetailsUserActionType
  = STOP_ROUTE_DETAILS_GET_ROUTES
  | STOP_ROUTE_DETAILS_GET_STOPS
  | STOP_ROUTE_DETAILS_GET_STOP
  | STOP_ROUTE_DETAILS_GET_ROUTE_STOP_MAPPING_BY_STOP
  | STOP_ROUTE_DETAILS_GET_ROUTE_STOP_MAPPING_BY_ROUTE
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''StopRouteDetailsUserActionType])
