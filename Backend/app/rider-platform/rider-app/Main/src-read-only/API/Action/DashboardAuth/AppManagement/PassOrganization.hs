{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.AppManagement.PassOrganization
  ( API,
    handler,
  )
where

import qualified API.Types.Dashboard.AppManagement.PassOrganization
import qualified Control.Lens
import qualified Domain.Action.Dashboard.AppManagement.PassOrganization
import qualified Domain.Types.Merchant
import qualified "this" Domain.Types.Person
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "passOrganization" :> (GetPassOrganizationGetPassOrganization :<|> PostPassOrganizationUpdate :<|> GetPassOrganizationGetOrganizations)

type GetPassOrganizationGetPassOrganization =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/PASS_ORGANIZATION/GET_PASS_ORGANIZATION_GET_PASS_ORGANIZATION"
    :> API.Types.Dashboard.AppManagement.PassOrganization.GetPassOrganizationGetPassOrganization

type PostPassOrganizationUpdate =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/PASS_ORGANIZATION/POST_PASS_ORGANIZATION_UPDATE"
    :> API.Types.Dashboard.AppManagement.PassOrganization.PostPassOrganizationUpdate

type GetPassOrganizationGetOrganizations =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/PASS_ORGANIZATION/GET_PASS_ORGANIZATION_GET_ORGANIZATIONS"
    :> API.Types.Dashboard.AppManagement.PassOrganization.GetPassOrganizationGetOrganizations

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Environment.FlowServer API
handler merchantId city = getPassOrganizationGetPassOrganization merchantId city :<|> postPassOrganizationUpdate merchantId city :<|> getPassOrganizationGetOrganizations merchantId city

getPassOrganizationGetPassOrganization :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.Person.Person -> Environment.FlowHandler API.Types.Dashboard.AppManagement.PassOrganization.GetOrganizationResp
getPassOrganizationGetPassOrganization merchantShortId opCity dashboardUser personId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.PassOrganization.getPassOrganizationGetPassOrganization merchantShortId opCity personId
    )

postPassOrganizationUpdate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.Person.Person -> API.Types.Dashboard.AppManagement.PassOrganization.PassOrganizationUpdateReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postPassOrganizationUpdate merchantShortId opCity dashboardUser personId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/PASS_ORGANIZATION/POST_PASS_ORGANIZATION_UPDATE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.PassOrganization.postPassOrganizationUpdate merchantShortId opCity personId req
    )

getPassOrganizationGetOrganizations :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Text -> Environment.FlowHandler [API.Types.Dashboard.AppManagement.PassOrganization.GetOrganizationResp]
getPassOrganizationGetOrganizations merchantShortId opCity dashboardUser passEnum =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.PassOrganization.getPassOrganizationGetOrganizations merchantShortId opCity passEnum
    )
