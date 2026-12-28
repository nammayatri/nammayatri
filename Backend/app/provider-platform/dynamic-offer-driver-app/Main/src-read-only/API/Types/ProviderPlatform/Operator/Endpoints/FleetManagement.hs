{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Operator.Endpoints.FleetManagement where

import qualified API.Types.ProviderPlatform.Fleet.Endpoints.Onboarding
import qualified API.Types.ProviderPlatform.Fleet.Endpoints.RegistrationV2
import qualified Dashboard.Common
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import Servant

data FleetInfo = FleetInfo
  { id :: Kernel.Types.Id.Id Dashboard.Common.Person,
    name :: Kernel.Prelude.Text,
    fleetName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    enabled :: Kernel.Prelude.Bool,
    isActive :: Kernel.Prelude.Bool,
    fleetType :: Kernel.Prelude.Maybe API.Types.ProviderPlatform.Fleet.Endpoints.RegistrationV2.FleetType,
    mobileCountryCode :: Kernel.Prelude.Text,
    mobileNumber :: Kernel.Prelude.Text,
    vehicleCount :: Kernel.Prelude.Int,
    verified :: Kernel.Prelude.Bool,
    documents :: API.Types.ProviderPlatform.Fleet.Endpoints.Onboarding.StatusRes,
    registeredAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetInfoRes = FleetInfoRes {listItem :: [FleetInfo], summary :: Dashboard.Common.Summary}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetMemberAssociationCreateReq = FleetMemberAssociationCreateReq
  { fleetMemberId :: Kernel.Prelude.Text,
    fleetOwnerId :: Kernel.Prelude.Text,
    enabled :: Kernel.Prelude.Bool,
    isFleetOwner :: Kernel.Prelude.Bool,
    level :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    parentGroupCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    groupCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    order :: Kernel.Prelude.Maybe Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets FleetMemberAssociationCreateReq where
  hideSecrets = Kernel.Prelude.identity

data FleetOwnerSendOtpReq = FleetOwnerSendOtpReq {mobileNumber :: Kernel.Prelude.Text, mobileCountryCode :: Kernel.Prelude.Text, fleetId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Person)}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetOwnerSendOtpRes = FleetOwnerSendOtpRes
  { fleetOwnerId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Person),
    name :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fleets :: Kernel.Prelude.Maybe [FleetToLink]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets FleetOwnerSendOtpRes where
  hideSecrets = Kernel.Prelude.identity

data FleetOwnerVerifyOtpReq = FleetOwnerVerifyOtpReq {fleetOwnerId :: Kernel.Types.Id.Id Dashboard.Common.Person, otp :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets FleetOwnerVerifyOtpReq where
  hideSecrets = Kernel.Prelude.identity

data FleetToLink = FleetToLink {fleetOwnerId :: Kernel.Types.Id.Id Dashboard.Common.Person, name :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets FleetToLink where
  hideSecrets = Kernel.Prelude.identity

type GetFleetManagementFleets =
  "fleets" :> QueryParam "isActive" Kernel.Prelude.Bool :> QueryParam "verified" Kernel.Prelude.Bool :> QueryParam "enabled" Kernel.Prelude.Bool
    :> QueryParam
         "limit"
         Kernel.Prelude.Int
    :> QueryParam "offset" Kernel.Prelude.Int
    :> QueryParam
         "mbSearchString"
         Kernel.Prelude.Text
    :> Get
         ('[JSON])
         FleetInfoRes

type PostFleetManagementFleetCreate =
  "fleet" :> "create" :> ReqBody ('[JSON]) API.Types.ProviderPlatform.Fleet.Endpoints.RegistrationV2.FleetOwnerLoginReqV2
    :> Post
         ('[JSON])
         Kernel.Types.APISuccess.APISuccess

type PostFleetManagementFleetRegister =
  "fleet" :> "register" :> ReqBody ('[JSON]) API.Types.ProviderPlatform.Fleet.Endpoints.RegistrationV2.FleetOwnerRegisterReqV2
    :> Post
         ('[JSON])
         Kernel.Types.APISuccess.APISuccess

type PostFleetManagementFleetLinkSendOtp = "fleet" :> "link" :> "sendOtp" :> ReqBody ('[JSON]) FleetOwnerSendOtpReq :> Post ('[JSON]) FleetOwnerSendOtpRes

type PostFleetManagementFleetLinkVerifyOtp = "fleet" :> "link" :> "verifyOtp" :> ReqBody ('[JSON]) FleetOwnerVerifyOtpReq :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess

type PostFleetManagementFleetUnlink = "fleet" :> Capture "fleetOwnerId" Kernel.Prelude.Text :> "unlink" :> Post ('[JSON]) Kernel.Types.APISuccess.APISuccess

type PostFleetManagementFleetMemberAssociationCreate =
  "fleet" :> "member" :> "association" :> "create" :> ReqBody ('[JSON]) FleetMemberAssociationCreateReq
    :> Post
         ('[JSON])
         Kernel.Types.APISuccess.APISuccess

data FleetManagementUserActionType
  = GET_FLEET_MANAGEMENT_FLEETS
  | POST_FLEET_MANAGEMENT_FLEET_CREATE
  | POST_FLEET_MANAGEMENT_FLEET_REGISTER
  | POST_FLEET_MANAGEMENT_FLEET_LINK_SEND_OTP
  | POST_FLEET_MANAGEMENT_FLEET_LINK_VERIFY_OTP
  | POST_FLEET_MANAGEMENT_FLEET_UNLINK
  | POST_FLEET_MANAGEMENT_FLEET_MEMBER_ASSOCIATION_CREATE
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [(''FleetManagementUserActionType)])
