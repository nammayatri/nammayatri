{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Fleet.Endpoints.RegistrationV2 where

import qualified Dashboard.Common
import qualified Dashboard.Common.Driver
import Data.Aeson
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Domain.Types.InitiatedBy
import qualified Domain.Types.PaymentMode
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.External.Payment.Interface.Types
import qualified Kernel.External.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import Kernel.Types.Common
import Kernel.Types.HideSecrets
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import Kernel.Utils.TH
import Servant

data AcceptFleetAssignmentReqV2 = AcceptFleetAssignmentReqV2 {assignmentId :: Kernel.Prelude.Text, useMyContact :: Kernel.Prelude.Maybe Kernel.Prelude.Bool}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets AcceptFleetAssignmentReqV2 where
  hideSecrets = Kernel.Prelude.identity

data FleetBankAccountLinkResp = FleetBankAccountLinkResp
  { chargesEnabled :: Kernel.Prelude.Bool,
    payoutsEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    detailsSubmitted :: Kernel.Prelude.Bool,
    accountLink :: Kernel.Prelude.BaseUrl,
    accountUrlExpiry :: Kernel.Prelude.UTCTime,
    paymentMode :: Domain.Types.PaymentMode.PaymentMode
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetBankAccountResp = FleetBankAccountResp
  { chargesEnabled :: Kernel.Prelude.Bool,
    payoutsEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    detailsSubmitted :: Kernel.Prelude.Bool,
    paymentMode :: Domain.Types.PaymentMode.PaymentMode,
    requirements :: Kernel.Prelude.Maybe Kernel.External.Payment.Interface.Types.RequirementsInfo,
    futureRequirements :: Kernel.Prelude.Maybe Kernel.External.Payment.Interface.Types.RequirementsInfo,
    stripeLegalEntityName :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetContactRes = FleetContactRes
  { contactMobileCountryCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    contactMobileNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    contactEmail :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    contactSetOnFleet :: Kernel.Prelude.Bool,
    fleetName :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetCreateReqV2 = FleetCreateReqV2
  { fleetName :: Kernel.Prelude.Text,
    fleetType :: Kernel.Prelude.Maybe FleetType,
    contactMobileCountryCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    contactMobileNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    contactEmail :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetCreateReqV2T = FleetCreateReqV2T {fleetName :: Kernel.Prelude.Text, fleetType :: Kernel.Prelude.Maybe FleetType, contactMobileCountryCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets FleetCreateReqV2 where
  type ReqWithoutSecrets FleetCreateReqV2 = FleetCreateReqV2T
  hideSecrets (FleetCreateReqV2 {..}) = (FleetCreateReqV2T {fleetType = hideSecrets <$> fleetType, ..})

newtype FleetCreateResV2 = FleetCreateResV2 {fleetId :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetOwnerLanguageRes = FleetOwnerLanguageRes {language :: Kernel.Prelude.Maybe Kernel.External.Types.Language}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetOwnerLoginReqV2 = FleetOwnerLoginReqV2 {mobileNumber :: Kernel.Prelude.Text, mobileCountryCode :: Kernel.Prelude.Text, fleetType :: Kernel.Prelude.Maybe FleetType}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetOwnerLoginReqV2T = FleetOwnerLoginReqV2T {mobileCountryCode :: Kernel.Prelude.Text, fleetType :: Kernel.Prelude.Maybe FleetType}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets FleetOwnerLoginReqV2 where
  type ReqWithoutSecrets FleetOwnerLoginReqV2 = FleetOwnerLoginReqV2T
  hideSecrets (FleetOwnerLoginReqV2 {..}) = (FleetOwnerLoginReqV2T {fleetType = hideSecrets <$> fleetType, ..})

newtype FleetOwnerLoginResV2 = FleetOwnerLoginResV2 {personId :: Kernel.Types.Id.Id Dashboard.Common.Person}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetOwnerRegisterReqV2 = FleetOwnerRegisterReqV2
  { firstName :: Kernel.Prelude.Text,
    lastName :: Kernel.Prelude.Text,
    personId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Person),
    email :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fleetType :: Kernel.Prelude.Maybe FleetType,
    businessLicenseNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    businessLicenseImage :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    operatorReferralCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    adminApprovalRequired :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    setIsEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    fleetName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    address :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    addressState :: Kernel.Prelude.Maybe Kernel.Types.Beckn.Context.IndianState,
    addressDocumentType :: Kernel.Prelude.Maybe Dashboard.Common.Driver.AddressDocumentType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

newtype FleetOwnerRegisterResV2 = FleetOwnerRegisterResV2 {enabled :: Kernel.Prelude.Bool}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetOwnerRegisterTReqV2 = FleetOwnerRegisterTReqV2
  { firstName :: Kernel.Prelude.Text,
    lastName :: Kernel.Prelude.Text,
    personId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Person),
    fleetType :: Kernel.Prelude.Maybe FleetType,
    operatorReferralCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    adminApprovalRequired :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    setIsEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetOwnerUpdateLanguageReq = FleetOwnerUpdateLanguageReq {language :: Kernel.External.Types.Language}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets FleetOwnerUpdateLanguageReq where
  hideSecrets = Kernel.Prelude.identity

data FleetOwnerVerifiedRes = FleetOwnerVerifiedRes {result :: Kernel.Prelude.Text, personId :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetOwnerVerifyReqV2 = FleetOwnerVerifyReqV2 {mobileNumber :: Kernel.Prelude.Text, mobileCountryCode :: Kernel.Prelude.Text, otp :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetOwnerVerifyReqV2T = FleetOwnerVerifyReqV2T {mobileCountryCode :: Kernel.Prelude.Text, otp :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets FleetOwnerVerifyReqV2 where
  type ReqWithoutSecrets FleetOwnerVerifyReqV2 = FleetOwnerVerifyReqV2T
  hideSecrets (FleetOwnerVerifyReqV2 {..}) = (FleetOwnerVerifyReqV2T {..})

newtype FleetOwnerVerifyResV2 = FleetOwnerVerifyResV2 {authToken :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetType
  = RENTAL_FLEET
  | NORMAL_FLEET
  | BUSINESS_FLEET
  | NORMAL_PRIVATE_VEHICLE_FLEET
  | DRIVER_PAID_FLEET
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

instance Kernel.Types.HideSecrets.HideSecrets FleetType where
  hideSecrets = Kernel.Prelude.identity

data UpdateFleetContactReq = UpdateFleetContactReq
  { fleetOwnerId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    contactMobileCountryCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    contactMobileNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    contactEmail :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data UpdateFleetContactTReq = UpdateFleetContactTReq {fleetOwnerId :: Kernel.Prelude.Maybe Kernel.Prelude.Text, contactMobileCountryCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets UpdateFleetContactReq where
  type ReqWithoutSecrets UpdateFleetContactReq = UpdateFleetContactTReq
  hideSecrets (UpdateFleetContactReq {..}) = (UpdateFleetContactTReq {..})

type PostRegistrationV2LoginOtp = "v2" :> "login" :> "otp" :> ReqBody '[JSON] FleetOwnerLoginReqV2 :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostRegistrationV2VerifyOtp = "v2" :> "verify" :> "otp" :> ReqBody '[JSON] FleetOwnerVerifyReqV2 :> Post '[JSON] FleetOwnerVerifyResV2

type PostRegistrationV2Register = "v2" :> "register" :> ReqBody '[JSON] FleetOwnerRegisterReqV2 :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostRegistrationV2CreateFleet = "v2" :> "create" :> ReqBody '[JSON] FleetCreateReqV2 :> Post '[JSON] FleetCreateResV2

type GetRegistrationV2Contact = "v2" :> "contact" :> QueryParam "fleetOwnerId" Kernel.Prelude.Text :> Get '[JSON] FleetContactRes

type PostRegistrationV2Contact = "v2" :> "contact" :> ReqBody '[JSON] UpdateFleetContactReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostRegistrationV2AcceptFleetAssignment = "v2" :> "assignment" :> "accept" :> ReqBody '[JSON] AcceptFleetAssignmentReqV2 :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostRegistrationV2RegisterBankAccountLink =
  "register" :> "bankAccount" :> "link" :> QueryParam "fleetOwnerId" Kernel.Prelude.Text
    :> QueryParam
         "paymentMode"
         Domain.Types.PaymentMode.PaymentMode
    :> QueryParam "initiatedBy" Domain.Types.InitiatedBy.InitiatedBy
    :> QueryParam
         "returnUrlHost"
         Kernel.Prelude.Text
    :> Post
         '[JSON]
         FleetBankAccountLinkResp

type GetRegistrationV2RegisterBankAccountStatus =
  "register" :> "bankAccount" :> "status" :> QueryParam "fleetOwnerId" Kernel.Prelude.Text
    :> QueryParam
         "forceRefresh"
         Kernel.Prelude.Bool
    :> Get '[JSON] FleetBankAccountResp

type PutRegistrationV2ProfileLanguage = "profile" :> "language" :> ReqBody '[JSON] FleetOwnerUpdateLanguageReq :> Put '[JSON] Kernel.Types.APISuccess.APISuccess

type GetRegistrationV2ProfileLanguage = "profile" :> "language" :> Get '[JSON] FleetOwnerLanguageRes

data RegistrationV2UserActionType
  = POST_REGISTRATION_V2_LOGIN_OTP
  | POST_REGISTRATION_V2_VERIFY_OTP
  | POST_REGISTRATION_V2_REGISTER
  | POST_REGISTRATION_V2_CREATE_FLEET
  | GET_REGISTRATION_V2_CONTACT
  | POST_REGISTRATION_V2_CONTACT
  | POST_REGISTRATION_V2_ACCEPT_FLEET_ASSIGNMENT
  | POST_REGISTRATION_V2_REGISTER_BANK_ACCOUNT_LINK
  | GET_REGISTRATION_V2_REGISTER_BANK_ACCOUNT_STATUS
  | PUT_REGISTRATION_V2_PROFILE_LANGUAGE
  | GET_REGISTRATION_V2_PROFILE_LANGUAGE
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(mkHttpInstancesForEnum ''FleetType)

$(Data.Singletons.TH.genSingletons [''RegistrationV2UserActionType])
