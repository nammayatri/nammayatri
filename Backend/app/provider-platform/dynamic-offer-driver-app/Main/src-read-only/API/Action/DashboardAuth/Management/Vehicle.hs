{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Management.Vehicle
  ( API,
    handler,
  )
where

import qualified API.Types.ProviderPlatform.Management.Vehicle
import qualified Control.Lens
import qualified Dashboard.Common.Driver
import qualified Domain.Action.Dashboard.Management.Vehicle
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

type API = "vehicle" :> (GetVehicleList :<|> PostVehicleParkingFeeExemption)

type GetVehicleList = DashboardUserAuth 'DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/VEHICLE/GET_VEHICLE_LIST" :> API.Types.ProviderPlatform.Management.Vehicle.GetVehicleList

type PostVehicleParkingFeeExemption =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/VEHICLE/POST_VEHICLE_PARKING_FEE_EXEMPTION"
    :> API.Types.ProviderPlatform.Management.Vehicle.PostVehicleParkingFeeExemption

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = getVehicleList merchantId city :<|> postVehicleParkingFeeExemption merchantId city

getVehicleList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Dashboard.Common.Driver.ApprovalStatusFilter -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Management.Vehicle.VehicleListRes)))))))))))
getVehicleList merchantShortId opCity dashboardUser limit offset fleetOwnerId vehicleNumber verified approvalStatus from to requestorId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.Vehicle.getVehicleList merchantShortId opCity limit offset fleetOwnerId vehicleNumber verified approvalStatus from to requestorId
    )

postVehicleParkingFeeExemption :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (API.Types.ProviderPlatform.Management.Vehicle.ParkingFeeExemptionReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postVehicleParkingFeeExemption merchantShortId opCity dashboardUser vehicleNumber req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/VEHICLE/POST_VEHICLE_PARKING_FEE_EXEMPTION" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.Vehicle.postVehicleParkingFeeExemption merchantShortId opCity vehicleNumber req
    )
