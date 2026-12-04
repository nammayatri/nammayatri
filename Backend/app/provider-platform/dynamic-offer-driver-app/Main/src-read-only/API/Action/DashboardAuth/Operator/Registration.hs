{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Operator.Registration
  ( API,
    handler,
  )
where

import qualified API.Types.ProviderPlatform.Operator.Registration
import qualified Control.Lens
import qualified Domain.Action.Dashboard.Operator.Registration
import qualified Domain.Action.DashboardAuth.Operator.Registration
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

type API = "operator" :> (PostOperatorRegister :<|> PostRegistrationDashboardRegister)

type PostOperatorRegister =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_OPERATOR/REGISTRATION/POST_OPERATOR_REGISTER"
    :> API.Types.ProviderPlatform.Operator.Registration.PostOperatorRegister

type PostRegistrationDashboardRegister =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_OPERATOR/REGISTRATION/POST_REGISTRATION_DASHBOARD_REGISTER"
    :> API.Types.ProviderPlatform.Operator.Registration.PostRegistrationDashboardRegister

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = postOperatorRegister merchantId city :<|> postRegistrationDashboardRegister merchantId city

postOperatorRegister :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Operator.Registration.OperatorRegisterReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postOperatorRegister merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_OPERATOR/REGISTRATION/POST_OPERATOR_REGISTER" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Operator.Registration.postOperatorRegister merchantShortId opCity dashboardUser req
    )

postRegistrationDashboardRegister :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Operator.Registration.CreateDashboardOperatorReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postRegistrationDashboardRegister merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_OPERATOR/REGISTRATION/POST_REGISTRATION_DASHBOARD_REGISTER" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Operator.Registration.postRegistrationDashboardRegister merchantShortId opCity dashboardUser req
    )
