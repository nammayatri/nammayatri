{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Permit.Permit
  ( API,
    handler,
  )
where

import qualified API.Types.ProviderPlatform.Permit.Permit
import qualified Control.Lens
import qualified Data.Time
import qualified Domain.Action.Dashboard.Permit.Permit
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Permit.Api.Types
import qualified Lib.Permit.Domain.Types.PermitApplication
import qualified Lib.Permit.Domain.Types.PermitApplicationDocument
import qualified Lib.Permit.Types
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "permit" :> (GetPermitApplicationList :<|> GetPermitApplication :<|> GetPermitApplicationDocument :<|> PostPermitApplicationDecision :<|> PostPermitApplicationDcDecision :<|> PostPermitPassVerify :<|> PostPermitPassReject)

type GetPermitApplicationList =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_PERMIT/PERMIT/GET_PERMIT_APPLICATION_LIST"
    :> API.Types.ProviderPlatform.Permit.Permit.GetPermitApplicationList

type GetPermitApplication = DashboardUserAuth 'DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_PERMIT/PERMIT/GET_PERMIT_APPLICATION" :> API.Types.ProviderPlatform.Permit.Permit.GetPermitApplication

type GetPermitApplicationDocument =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_PERMIT/PERMIT/GET_PERMIT_APPLICATION_DOCUMENT"
    :> API.Types.ProviderPlatform.Permit.Permit.GetPermitApplicationDocument

type PostPermitApplicationDecision =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_PERMIT/PERMIT/POST_PERMIT_APPLICATION_DECISION"
    :> API.Types.ProviderPlatform.Permit.Permit.PostPermitApplicationDecision

type PostPermitApplicationDcDecision =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_PERMIT/PERMIT/POST_PERMIT_APPLICATION_DC_DECISION"
    :> API.Types.ProviderPlatform.Permit.Permit.PostPermitApplicationDcDecision

type PostPermitPassVerify = DashboardUserAuth 'DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_PERMIT/PERMIT/POST_PERMIT_PASS_VERIFY" :> API.Types.ProviderPlatform.Permit.Permit.PostPermitPassVerify

type PostPermitPassReject = DashboardUserAuth 'DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_PERMIT/PERMIT/POST_PERMIT_PASS_REJECT" :> API.Types.ProviderPlatform.Permit.Permit.PostPermitPassReject

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = getPermitApplicationList merchantId city :<|> getPermitApplication merchantId city :<|> getPermitApplicationDocument merchantId city :<|> postPermitApplicationDecision merchantId city :<|> postPermitApplicationDcDecision merchantId city :<|> postPermitPassVerify merchantId city :<|> postPermitPassReject merchantId city

getPermitApplicationList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Lib.Permit.Domain.Types.PermitApplication.PermitStatus -> (Kernel.Prelude.Maybe Data.Time.Day -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Lib.Permit.Types.PermitType -> Environment.FlowHandler Lib.Permit.Api.Types.PermitApplicationListRes)))))))
getPermitApplicationList merchantShortId opCity dashboardUser status permitDate limit offset permitType =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Permit.Permit.getPermitApplicationList merchantShortId opCity status permitDate limit offset permitType
    )

getPermitApplication :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Lib.Permit.Domain.Types.PermitApplication.PermitApplication -> Environment.FlowHandler Lib.Permit.Api.Types.PermitApplicationDetailsRes)))
getPermitApplication merchantShortId opCity dashboardUser applicationId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Permit.Permit.getPermitApplication merchantShortId opCity applicationId (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) (Tools.Auth.DashboardUserAuth.dashboardRequestorName dashboardUser)
    )

getPermitApplicationDocument :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Lib.Permit.Domain.Types.PermitApplication.PermitApplication -> (Lib.Permit.Domain.Types.PermitApplicationDocument.PermitDocumentType -> Environment.FlowHandler Lib.Permit.Api.Types.PermitDocumentRes))))
getPermitApplicationDocument merchantShortId opCity dashboardUser applicationId documentType =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Permit.Permit.getPermitApplicationDocument merchantShortId opCity applicationId documentType (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) (Tools.Auth.DashboardUserAuth.dashboardRequestorName dashboardUser)
    )

postPermitApplicationDecision :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Lib.Permit.Domain.Types.PermitApplication.PermitApplication -> (Lib.Permit.Api.Types.PermitDecisionReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postPermitApplicationDecision merchantShortId opCity dashboardUser applicationId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_PERMIT/PERMIT/POST_PERMIT_APPLICATION_DECISION" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Permit.Permit.postPermitApplicationDecision merchantShortId opCity applicationId (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) (Tools.Auth.DashboardUserAuth.dashboardRequestorName dashboardUser) req
    )

postPermitApplicationDcDecision :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Lib.Permit.Domain.Types.PermitApplication.PermitApplication -> (Lib.Permit.Api.Types.PermitDecisionReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postPermitApplicationDcDecision merchantShortId opCity dashboardUser applicationId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_PERMIT/PERMIT/POST_PERMIT_APPLICATION_DC_DECISION" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Permit.Permit.postPermitApplicationDcDecision merchantShortId opCity applicationId (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) (Tools.Auth.DashboardUserAuth.dashboardRequestorName dashboardUser) req
    )

postPermitPassVerify :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Lib.Permit.Api.Types.PermitVerifyPassReq -> Environment.FlowHandler Lib.Permit.Api.Types.PermitVerifyPassRes)))
postPermitPassVerify merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_PERMIT/PERMIT/POST_PERMIT_PASS_VERIFY" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Permit.Permit.postPermitPassVerify merchantShortId opCity (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) (Tools.Auth.DashboardUserAuth.dashboardRequestorName dashboardUser) req
    )

postPermitPassReject :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Lib.Permit.Api.Types.PermitRejectPassReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postPermitPassReject merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_PERMIT/PERMIT/POST_PERMIT_PASS_REJECT" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Permit.Permit.postPermitPassReject merchantShortId opCity (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) (Tools.Auth.DashboardUserAuth.dashboardRequestorName dashboardUser) req
    )
