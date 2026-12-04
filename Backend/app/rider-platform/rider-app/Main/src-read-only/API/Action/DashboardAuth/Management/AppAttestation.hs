{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Management.AppAttestation
  ( API,
    handler,
  )
where

import qualified API.Types.RiderPlatform.Management.AppAttestation
import qualified AppAttestation.Admin
import qualified Control.Lens
import qualified Domain.Action.Dashboard.AppAttestation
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

type API = "appAttestation" :> (GetAppAttestationConfig :<|> PostAppAttestationConfig :<|> PostAppAttestationIosKeyRevoke)

type GetAppAttestationConfig =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/APP_ATTESTATION/GET_APP_ATTESTATION_CONFIG"
    :> API.Types.RiderPlatform.Management.AppAttestation.GetAppAttestationConfig

type PostAppAttestationConfig =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/APP_ATTESTATION/POST_APP_ATTESTATION_CONFIG"
    :> API.Types.RiderPlatform.Management.AppAttestation.PostAppAttestationConfig

type PostAppAttestationIosKeyRevoke =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/APP_ATTESTATION/POST_APP_ATTESTATION_IOS_KEY_REVOKE"
    :> API.Types.RiderPlatform.Management.AppAttestation.PostAppAttestationIosKeyRevoke

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = getAppAttestationConfig merchantId city :<|> postAppAttestationConfig merchantId city :<|> postAppAttestationIosKeyRevoke merchantId city

getAppAttestationConfig :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> Environment.FlowHandler AppAttestation.Admin.AttestationConfigRes))
getAppAttestationConfig merchantShortId opCity dashboardUser =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppAttestation.getAppAttestationConfig merchantShortId opCity
    )

postAppAttestationConfig :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (AppAttestation.Admin.AttestationConfigUpdateReq -> Environment.FlowHandler AppAttestation.Admin.AttestationConfigRes)))
postAppAttestationConfig merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/APP_ATTESTATION/POST_APP_ATTESTATION_CONFIG" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppAttestation.postAppAttestationConfig merchantShortId opCity req
    )

postAppAttestationIosKeyRevoke :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (AppAttestation.Admin.RevokeIosKeyReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postAppAttestationIosKeyRevoke merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/APP_ATTESTATION/POST_APP_ATTESTATION_IOS_KEY_REVOKE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppAttestation.postAppAttestationIosKeyRevoke merchantShortId opCity req
    )
