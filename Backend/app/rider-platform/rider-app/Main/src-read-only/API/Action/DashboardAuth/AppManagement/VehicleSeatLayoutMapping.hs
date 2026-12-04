{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.AppManagement.VehicleSeatLayoutMapping
  ( API,
    handler,
  )
where

import qualified API.Types.Dashboard.AppManagement.VehicleSeatLayoutMapping
import qualified Control.Lens
import qualified Data.Text
import qualified Domain.Action.Dashboard.AppManagement.VehicleSeatLayoutMapping
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (sortOn)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "vehicleSeatLayoutMapping" :> (ListVehicleSeatLayoutMapping :<|> UpsertVehicleSeatLayoutMapping :<|> DeleteVehicleSeatLayoutMapping)

type ListVehicleSeatLayoutMapping =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/VEHICLE_SEAT_LAYOUT_MAPPING/LIST_VEHICLE_SEAT_LAYOUT_MAPPING"
    :> API.Types.Dashboard.AppManagement.VehicleSeatLayoutMapping.ListVehicleSeatLayoutMapping

type UpsertVehicleSeatLayoutMapping =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/VEHICLE_SEAT_LAYOUT_MAPPING/UPSERT_VEHICLE_SEAT_LAYOUT_MAPPING"
    :> API.Types.Dashboard.AppManagement.VehicleSeatLayoutMapping.UpsertVehicleSeatLayoutMapping

type DeleteVehicleSeatLayoutMapping =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/VEHICLE_SEAT_LAYOUT_MAPPING/DELETE_VEHICLE_SEAT_LAYOUT_MAPPING"
    :> API.Types.Dashboard.AppManagement.VehicleSeatLayoutMapping.DeleteVehicleSeatLayoutMapping

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = listVehicleSeatLayoutMapping merchantId city :<|> upsertVehicleSeatLayoutMapping merchantId city :<|> deleteVehicleSeatLayoutMapping merchantId city

listVehicleSeatLayoutMapping :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Data.Text.Text -> Environment.FlowHandler [API.Types.Dashboard.AppManagement.VehicleSeatLayoutMapping.VehicleSeatLayoutMappingItem])))))
listVehicleSeatLayoutMapping merchantShortId opCity dashboardUser limit offset gtfsId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.VehicleSeatLayoutMapping.listVehicleSeatLayoutMapping merchantShortId opCity limit offset gtfsId
    )

upsertVehicleSeatLayoutMapping :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.Dashboard.AppManagement.VehicleSeatLayoutMapping.VehicleSeatLayoutMappingUpsertReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
upsertVehicleSeatLayoutMapping merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/VEHICLE_SEAT_LAYOUT_MAPPING/UPSERT_VEHICLE_SEAT_LAYOUT_MAPPING" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.VehicleSeatLayoutMapping.upsertVehicleSeatLayoutMapping merchantShortId opCity req
    )

deleteVehicleSeatLayoutMapping :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Data.Text.Text -> (Data.Text.Text -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
deleteVehicleSeatLayoutMapping merchantShortId opCity dashboardUser vehicleNo gtfsId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/VEHICLE_SEAT_LAYOUT_MAPPING/DELETE_VEHICLE_SEAT_LAYOUT_MAPPING" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.VehicleSeatLayoutMapping.deleteVehicleSeatLayoutMapping merchantShortId opCity vehicleNo gtfsId
    )
