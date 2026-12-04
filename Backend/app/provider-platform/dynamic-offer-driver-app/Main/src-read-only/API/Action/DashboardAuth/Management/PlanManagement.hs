{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Management.PlanManagement
  ( API,
    handler,
  )
where

import qualified API.Types.ProviderPlatform.Management.PlanManagement
import qualified Control.Lens
import qualified Domain.Action.Dashboard.Management.PlanManagement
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

type API = "planManagement" :> (PostPlanManagementCreate :<|> PostPlanManagementDeletePlan :<|> PostPlanManagementActivatePlan :<|> GetPlanManagementListPlans :<|> GetPlanManagementPlanTranslations)

type PostPlanManagementCreate =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/PLAN_MANAGEMENT/POST_PLAN_MANAGEMENT_CREATE"
    :> API.Types.ProviderPlatform.Management.PlanManagement.PostPlanManagementCreate

type PostPlanManagementDeletePlan =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/PLAN_MANAGEMENT/POST_PLAN_MANAGEMENT_DELETE_PLAN"
    :> API.Types.ProviderPlatform.Management.PlanManagement.PostPlanManagementDeletePlan

type PostPlanManagementActivatePlan =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/PLAN_MANAGEMENT/POST_PLAN_MANAGEMENT_ACTIVATE_PLAN"
    :> API.Types.ProviderPlatform.Management.PlanManagement.PostPlanManagementActivatePlan

type GetPlanManagementListPlans =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/PLAN_MANAGEMENT/GET_PLAN_MANAGEMENT_LIST_PLANS"
    :> API.Types.ProviderPlatform.Management.PlanManagement.GetPlanManagementListPlans

type GetPlanManagementPlanTranslations =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/PLAN_MANAGEMENT/GET_PLAN_MANAGEMENT_PLAN_TRANSLATIONS"
    :> API.Types.ProviderPlatform.Management.PlanManagement.GetPlanManagementPlanTranslations

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = postPlanManagementCreate merchantId city :<|> postPlanManagementDeletePlan merchantId city :<|> postPlanManagementActivatePlan merchantId city :<|> getPlanManagementListPlans merchantId city :<|> getPlanManagementPlanTranslations merchantId city

postPlanManagementCreate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Management.PlanManagement.CreatePlanReq -> Environment.FlowHandler API.Types.ProviderPlatform.Management.PlanManagement.CreatePlanResp)))
postPlanManagementCreate merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/PLAN_MANAGEMENT/POST_PLAN_MANAGEMENT_CREATE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.PlanManagement.postPlanManagementCreate merchantShortId opCity req
    )

postPlanManagementDeletePlan :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postPlanManagementDeletePlan merchantShortId opCity dashboardUser planId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/PLAN_MANAGEMENT/POST_PLAN_MANAGEMENT_DELETE_PLAN" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.PlanManagement.postPlanManagementDeletePlan merchantShortId opCity planId
    )

postPlanManagementActivatePlan :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postPlanManagementActivatePlan merchantShortId opCity dashboardUser planId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/PLAN_MANAGEMENT/POST_PLAN_MANAGEMENT_ACTIVATE_PLAN" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.PlanManagement.postPlanManagementActivatePlan merchantShortId opCity planId
    )

getPlanManagementListPlans :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Management.PlanManagement.ListPlansResp)))
getPlanManagementListPlans merchantShortId opCity dashboardUser serviceName =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.PlanManagement.getPlanManagementListPlans merchantShortId opCity serviceName
    )

getPlanManagementPlanTranslations :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler [API.Types.ProviderPlatform.Management.PlanManagement.PlanTranslationAPIEntity])))
getPlanManagementPlanTranslations merchantShortId opCity dashboardUser planId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.PlanManagement.getPlanManagementPlanTranslations merchantShortId opCity planId
    )
