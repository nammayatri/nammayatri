{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Management.VehicleRouteMapping
  ( API,
    handler,
  )
where

import qualified API.Types.ProviderPlatform.Management.VehicleRouteMapping
import qualified Control.Lens
import qualified Domain.Action.Dashboard.Management.VehicleRouteMapping
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (sortBy, sortOn)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "vehicleRouteMapping" :> (PostVehicleRouteMappingAssign)

type PostVehicleRouteMappingAssign =
  DashboardUserAuth
    ('DRIVER_OFFER_BPP_MANAGEMENT)
    "PROVIDER_MANAGEMENT/VEHICLE_ROUTE_MAPPING/POST_VEHICLE_ROUTE_MAPPING_ASSIGN"
    :> API.Types.ProviderPlatform.Management.VehicleRouteMapping.PostVehicleRouteMappingAssign

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Environment.FlowServer API
handler merchantId city = postVehicleRouteMappingAssign merchantId city

postVehicleRouteMappingAssign :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.ProviderPlatform.Management.VehicleRouteMapping.VehicleRouteMappingAssignReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postVehicleRouteMappingAssign merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/VEHICLE_ROUTE_MAPPING/POST_VEHICLE_ROUTE_MAPPING_ASSIGN" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.VehicleRouteMapping.postVehicleRouteMappingAssign merchantShortId opCity req
    )
