{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Fleet.RegistrationV2
  ( API,
    handler,
  )
where

import qualified API.Types.ProviderPlatform.Fleet.RegistrationV2
import qualified Control.Lens
import qualified Domain.Action.Dashboard.Fleet.RegistrationV2
import qualified Domain.Action.DashboardAuth.Fleet.RegistrationV2
import qualified Domain.Types.InitiatedBy
import qualified Domain.Types.Merchant
import qualified Domain.Types.PaymentMode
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

type API = "fleet" :> (PostRegistrationV2LoginOtp :<|> PostRegistrationV2VerifyOtp :<|> PostRegistrationV2Register :<|> PostRegistrationV2CreateFleet :<|> GetRegistrationV2Contact :<|> PostRegistrationV2Contact :<|> PostRegistrationV2AcceptFleetAssignment :<|> PostRegistrationV2RegisterBankAccountLink :<|> GetRegistrationV2RegisterBankAccountStatus :<|> PutRegistrationV2ProfileLanguage :<|> GetRegistrationV2ProfileLanguage)

type PostRegistrationV2LoginOtp = API.Types.ProviderPlatform.Fleet.RegistrationV2.PostRegistrationV2LoginOtp

type PostRegistrationV2VerifyOtp = API.Types.ProviderPlatform.Fleet.RegistrationV2.PostRegistrationV2VerifyOtp

type PostRegistrationV2Register =
  DashboardUserAuth
    ('DRIVER_OFFER_BPP_MANAGEMENT)
    "PROVIDER_FLEET/REGISTRATION_V2/POST_REGISTRATION_V2_REGISTER"
    :> API.Types.ProviderPlatform.Fleet.RegistrationV2.PostRegistrationV2Register

type PostRegistrationV2CreateFleet =
  DashboardUserAuth
    ('DRIVER_OFFER_BPP_MANAGEMENT)
    "PROVIDER_FLEET/REGISTRATION_V2/POST_REGISTRATION_V2_CREATE_FLEET"
    :> API.Types.ProviderPlatform.Fleet.RegistrationV2.PostRegistrationV2CreateFleet

type GetRegistrationV2Contact =
  DashboardUserAuth
    ('DRIVER_OFFER_BPP_MANAGEMENT)
    "PROVIDER_FLEET/REGISTRATION_V2/GET_REGISTRATION_V2_CONTACT"
    :> API.Types.ProviderPlatform.Fleet.RegistrationV2.GetRegistrationV2Contact

type PostRegistrationV2Contact =
  DashboardUserAuth
    ('DRIVER_OFFER_BPP_MANAGEMENT)
    "PROVIDER_FLEET/REGISTRATION_V2/POST_REGISTRATION_V2_CONTACT"
    :> API.Types.ProviderPlatform.Fleet.RegistrationV2.PostRegistrationV2Contact

type PostRegistrationV2AcceptFleetAssignment =
  DashboardUserAuth
    ('DRIVER_OFFER_BPP_MANAGEMENT)
    "PROVIDER_FLEET/REGISTRATION_V2/POST_REGISTRATION_V2_ACCEPT_FLEET_ASSIGNMENT"
    :> API.Types.ProviderPlatform.Fleet.RegistrationV2.PostRegistrationV2AcceptFleetAssignment

type PostRegistrationV2RegisterBankAccountLink =
  DashboardUserAuth
    ('DRIVER_OFFER_BPP_MANAGEMENT)
    "PROVIDER_FLEET/REGISTRATION_V2/POST_REGISTRATION_V2_REGISTER_BANK_ACCOUNT_LINK"
    :> API.Types.ProviderPlatform.Fleet.RegistrationV2.PostRegistrationV2RegisterBankAccountLink

type GetRegistrationV2RegisterBankAccountStatus =
  DashboardUserAuth
    ('DRIVER_OFFER_BPP_MANAGEMENT)
    "PROVIDER_FLEET/REGISTRATION_V2/GET_REGISTRATION_V2_REGISTER_BANK_ACCOUNT_STATUS"
    :> API.Types.ProviderPlatform.Fleet.RegistrationV2.GetRegistrationV2RegisterBankAccountStatus

type PutRegistrationV2ProfileLanguage =
  DashboardUserAuth
    ('DRIVER_OFFER_BPP_MANAGEMENT)
    "PROVIDER_FLEET/REGISTRATION_V2/PUT_REGISTRATION_V2_PROFILE_LANGUAGE"
    :> API.Types.ProviderPlatform.Fleet.RegistrationV2.PutRegistrationV2ProfileLanguage

type GetRegistrationV2ProfileLanguage =
  DashboardUserAuth
    ('DRIVER_OFFER_BPP_MANAGEMENT)
    "PROVIDER_FLEET/REGISTRATION_V2/GET_REGISTRATION_V2_PROFILE_LANGUAGE"
    :> API.Types.ProviderPlatform.Fleet.RegistrationV2.GetRegistrationV2ProfileLanguage

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Environment.FlowServer API
handler merchantId city = postRegistrationV2LoginOtp merchantId city :<|> postRegistrationV2VerifyOtp merchantId city :<|> postRegistrationV2Register merchantId city :<|> postRegistrationV2CreateFleet merchantId city :<|> getRegistrationV2Contact merchantId city :<|> postRegistrationV2Contact merchantId city :<|> postRegistrationV2AcceptFleetAssignment merchantId city :<|> postRegistrationV2RegisterBankAccountLink merchantId city :<|> getRegistrationV2RegisterBankAccountStatus merchantId city :<|> putRegistrationV2ProfileLanguage merchantId city :<|> getRegistrationV2ProfileLanguage merchantId city

postRegistrationV2LoginOtp :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> API.Types.ProviderPlatform.Fleet.RegistrationV2.FleetOwnerLoginReqV2 -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postRegistrationV2LoginOtp merchantShortId opCity req = withDashboardFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.DashboardAuth.Fleet.RegistrationV2.postRegistrationV2LoginOtp merchantShortId opCity req

postRegistrationV2VerifyOtp :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> API.Types.ProviderPlatform.Fleet.RegistrationV2.FleetOwnerVerifyReqV2 -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.RegistrationV2.FleetOwnerVerifyResV2
postRegistrationV2VerifyOtp merchantShortId opCity req = withDashboardFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.DashboardAuth.Fleet.RegistrationV2.postRegistrationV2VerifyOtp merchantShortId opCity req

postRegistrationV2Register :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.ProviderPlatform.Fleet.RegistrationV2.FleetOwnerRegisterReqV2 -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postRegistrationV2Register merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/REGISTRATION_V2/POST_REGISTRATION_V2_REGISTER" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.RegistrationV2.postRegistrationV2Register merchantShortId opCity dashboardUser req
    )

postRegistrationV2CreateFleet :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.ProviderPlatform.Fleet.RegistrationV2.FleetCreateReqV2 -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.RegistrationV2.FleetCreateResV2
postRegistrationV2CreateFleet merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/REGISTRATION_V2/POST_REGISTRATION_V2_CREATE_FLEET" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.RegistrationV2.postRegistrationV2CreateFleet merchantShortId opCity dashboardUser req
    )

getRegistrationV2Contact :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.RegistrationV2.FleetContactRes
getRegistrationV2Contact merchantShortId opCity dashboardUser fleetOwnerId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.RegistrationV2.getRegistrationV2Contact merchantShortId opCity dashboardUser fleetOwnerId
    )

postRegistrationV2Contact :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.ProviderPlatform.Fleet.RegistrationV2.UpdateFleetContactReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postRegistrationV2Contact merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/REGISTRATION_V2/POST_REGISTRATION_V2_CONTACT" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.RegistrationV2.postRegistrationV2Contact merchantShortId opCity dashboardUser req
    )

postRegistrationV2AcceptFleetAssignment :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.ProviderPlatform.Fleet.RegistrationV2.AcceptFleetAssignmentReqV2 -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postRegistrationV2AcceptFleetAssignment merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/REGISTRATION_V2/POST_REGISTRATION_V2_ACCEPT_FLEET_ASSIGNMENT" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.RegistrationV2.postRegistrationV2AcceptFleetAssignment merchantShortId opCity dashboardUser req
    )

postRegistrationV2RegisterBankAccountLink :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Domain.Types.PaymentMode.PaymentMode -> Kernel.Prelude.Maybe Domain.Types.InitiatedBy.InitiatedBy -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.RegistrationV2.FleetBankAccountLinkResp
postRegistrationV2RegisterBankAccountLink merchantShortId opCity dashboardUser fleetOwnerId paymentMode initiatedBy returnUrlHost =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/REGISTRATION_V2/POST_REGISTRATION_V2_REGISTER_BANK_ACCOUNT_LINK" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.RegistrationV2.postRegistrationV2RegisterBankAccountLink merchantShortId opCity fleetOwnerId paymentMode initiatedBy returnUrlHost (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)
    )

getRegistrationV2RegisterBankAccountStatus :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.RegistrationV2.FleetBankAccountResp
getRegistrationV2RegisterBankAccountStatus merchantShortId opCity dashboardUser fleetOwnerId forceRefresh =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.RegistrationV2.getRegistrationV2RegisterBankAccountStatus merchantShortId opCity fleetOwnerId forceRefresh (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)
    )

putRegistrationV2ProfileLanguage :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.ProviderPlatform.Fleet.RegistrationV2.FleetOwnerUpdateLanguageReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
putRegistrationV2ProfileLanguage merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/REGISTRATION_V2/PUT_REGISTRATION_V2_PROFILE_LANGUAGE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.RegistrationV2.putRegistrationV2ProfileLanguage merchantShortId opCity dashboardUser req
    )

getRegistrationV2ProfileLanguage :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.RegistrationV2.FleetOwnerLanguageRes
getRegistrationV2ProfileLanguage merchantShortId opCity dashboardUser =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.RegistrationV2.getRegistrationV2ProfileLanguage merchantShortId opCity (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)
    )
