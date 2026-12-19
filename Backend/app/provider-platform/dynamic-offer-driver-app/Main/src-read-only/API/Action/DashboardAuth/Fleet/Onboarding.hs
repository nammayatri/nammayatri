{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Fleet.Onboarding
  ( API,
    handler,
  )
where

import qualified API.Types.ProviderPlatform.Fleet.Endpoints.OnboardingExtra
import qualified API.Types.ProviderPlatform.Fleet.Onboarding
import qualified API.Types.ProviderPlatform.Management.Endpoints.Account
import qualified Control.Lens
import qualified Dashboard.Common
import qualified Domain.Action.Dashboard.Fleet.Onboarding
import qualified Domain.Action.DashboardAuth.Fleet.Onboarding
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Domain.Types.VehicleCategory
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

type API = "onboarding" :> (GetOnboardingDocumentConfigs :<|> GetOnboardingDocumentFlows :<|> GetOnboardingFleetTypes :<|> GetOnboardingRegisterStatus :<|> GetOnboardingRegisterVehicleStatus :<|> PostOnboardingVerify :<|> GetOnboardingVehicleDocuments :<|> GetOnboardingGetReferralDetails)

type GetOnboardingDocumentConfigs =
  DashboardUserAuth
    ('DRIVER_OFFER_BPP_MANAGEMENT)
    "PROVIDER_FLEET/ONBOARDING/GET_ONBOARDING_DOCUMENT_CONFIGS"
    :> API.Types.ProviderPlatform.Fleet.Onboarding.GetOnboardingDocumentConfigs

type GetOnboardingDocumentFlows =
  DashboardUserAuth
    ('DRIVER_OFFER_BPP_MANAGEMENT)
    "PROVIDER_FLEET/ONBOARDING/GET_ONBOARDING_DOCUMENT_FLOWS"
    :> API.Types.ProviderPlatform.Fleet.Onboarding.GetOnboardingDocumentFlows

type GetOnboardingFleetTypes =
  DashboardUserAuth
    ('DRIVER_OFFER_BPP_MANAGEMENT)
    "PROVIDER_FLEET/ONBOARDING/GET_ONBOARDING_FLEET_TYPES"
    :> API.Types.ProviderPlatform.Fleet.Onboarding.GetOnboardingFleetTypes

type GetOnboardingRegisterStatus =
  DashboardUserAuth
    ('DRIVER_OFFER_BPP_MANAGEMENT)
    "PROVIDER_FLEET/ONBOARDING/GET_ONBOARDING_REGISTER_STATUS"
    :> API.Types.ProviderPlatform.Fleet.Onboarding.GetOnboardingRegisterStatus

type GetOnboardingRegisterVehicleStatus =
  DashboardUserAuth
    ('DRIVER_OFFER_BPP_MANAGEMENT)
    "PROVIDER_FLEET/ONBOARDING/GET_ONBOARDING_REGISTER_VEHICLE_STATUS"
    :> API.Types.ProviderPlatform.Fleet.Onboarding.GetOnboardingRegisterVehicleStatus

type PostOnboardingVerify = DashboardUserAuth ('DRIVER_OFFER_BPP_MANAGEMENT) "PROVIDER_FLEET/ONBOARDING/POST_ONBOARDING_VERIFY" :> API.Types.ProviderPlatform.Fleet.Onboarding.PostOnboardingVerify

type GetOnboardingVehicleDocuments =
  DashboardUserAuth
    ('DRIVER_OFFER_BPP_MANAGEMENT)
    "PROVIDER_FLEET/ONBOARDING/GET_ONBOARDING_VEHICLE_DOCUMENTS"
    :> API.Types.ProviderPlatform.Fleet.Onboarding.GetOnboardingVehicleDocuments

type GetOnboardingGetReferralDetails =
  DashboardUserAuth
    ('DRIVER_OFFER_BPP_MANAGEMENT)
    "PROVIDER_FLEET/ONBOARDING/GET_ONBOARDING_GET_REFERRAL_DETAILS"
    :> API.Types.ProviderPlatform.Fleet.Onboarding.GetOnboardingGetReferralDetails

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Environment.FlowServer API
handler merchantId city = getOnboardingDocumentConfigs merchantId city :<|> getOnboardingDocumentFlows merchantId city :<|> getOnboardingFleetTypes merchantId city :<|> getOnboardingRegisterStatus merchantId city :<|> getOnboardingRegisterVehicleStatus merchantId city :<|> postOnboardingVerify merchantId city :<|> getOnboardingVehicleDocuments merchantId city :<|> getOnboardingGetReferralDetails merchantId city

getOnboardingDocumentConfigs :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Driver) -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Prelude.Maybe API.Types.ProviderPlatform.Fleet.Onboarding.Role -> Kernel.Prelude.Maybe API.Types.ProviderPlatform.Fleet.Endpoints.OnboardingExtra.DocumentOnboardingStage -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Onboarding.DocumentVerificationConfigList
getOnboardingDocumentConfigs merchantShortId opCity dashboardUser driverId makeSelfieAadhaarPanMandatory onlyVehicle role documentOnboardingStage =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Onboarding.getOnboardingDocumentConfigs merchantShortId opCity dashboardUser driverId makeSelfieAadhaarPanMandatory onlyVehicle role documentOnboardingStage
    )

getOnboardingDocumentFlows :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Environment.FlowHandler [API.Types.ProviderPlatform.Fleet.Onboarding.OnboardingFlowAPIEntity]
getOnboardingDocumentFlows merchantShortId opCity dashboardUser =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Onboarding.getOnboardingDocumentFlows merchantShortId opCity dashboardUser
    )

getOnboardingFleetTypes :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Environment.FlowHandler [API.Types.ProviderPlatform.Fleet.Onboarding.FleetTypeAPIEntity]
getOnboardingFleetTypes merchantShortId opCity dashboardUser =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Onboarding.getOnboardingFleetTypes merchantShortId opCity dashboardUser
    )

getOnboardingRegisterStatus :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Driver) -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Prelude.Maybe Domain.Types.VehicleCategory.VehicleCategory -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Onboarding.StatusRes
getOnboardingRegisterStatus merchantShortId opCity dashboardUser driverId makeSelfieAadhaarPanMandatory onboardingVehicleCategory providePrefillDetails onlyMandatoryDocs enableDocumentMetadata rcNo =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Onboarding.getOnboardingRegisterStatus merchantShortId opCity dashboardUser driverId makeSelfieAadhaarPanMandatory onboardingVehicleCategory providePrefillDetails onlyMandatoryDocs enableDocumentMetadata rcNo
    )

getOnboardingRegisterVehicleStatus :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Onboarding.RcVerifyStatusResp
getOnboardingRegisterVehicleStatus merchantShortId opCity dashboardUser registrationNo rcId enableDocumentMetadata =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Onboarding.getOnboardingRegisterVehicleStatus merchantShortId opCity dashboardUser registrationNo rcId enableDocumentMetadata
    )

postOnboardingVerify :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.ProviderPlatform.Fleet.Onboarding.VerifyType -> API.Types.ProviderPlatform.Fleet.Onboarding.VerifyReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postOnboardingVerify merchantShortId opCity dashboardUser verifyType req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_FLEET/ONBOARDING/POST_ONBOARDING_VERIFY" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Onboarding.postOnboardingVerify merchantShortId opCity dashboardUser verifyType req
    )

getOnboardingVehicleDocuments :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Onboarding.VehicleDocumentStatusRes
getOnboardingVehicleDocuments merchantShortId opCity dashboardUser rcNo rcId enableDocumentMetadata =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Fleet.Onboarding.getOnboardingVehicleDocuments merchantShortId opCity dashboardUser rcNo rcId enableDocumentMetadata
    )

getOnboardingGetReferralDetails :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Fleet.Onboarding.ReferralInfoRes
getOnboardingGetReferralDetails merchantShortId opCity dashboardUser referralCode =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Fleet.Onboarding.getOnboardingGetReferralDetails merchantShortId opCity (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser) referralCode
    )
