{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.Dashboard.AppManagement.Endpoints.PassOrganization where

import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Data.Time
import qualified "this" Domain.Types.PassDetails
import qualified "this" Domain.Types.PassOrganization
import qualified "this" Domain.Types.PassType
import qualified "this" Domain.Types.Person
import qualified Domain.Types.TranslationKey
import EulerHS.Prelude hiding (id, state)
import qualified IssueManagement.Domain.Types.MediaFile
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import Kernel.Types.HideSecrets
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import Servant

data AssignDepotReq = AssignDepotReq {depotId :: Kernel.Prelude.Maybe Kernel.Prelude.Text, depotPersonId :: Kernel.Types.Id.Id Domain.Types.Person.Person, passOrganizations :: [DepotAssign]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data AssignDepotTReq = AssignDepotTReq {depotId :: Kernel.Prelude.Maybe Kernel.Prelude.Text, depotPersonId :: Kernel.Types.Id.Id Domain.Types.Person.Person, passOrganizations :: [DepotAssign]}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets AssignDepotReq where
  type ReqWithoutSecrets AssignDepotReq = AssignDepotTReq
  hideSecrets (AssignDepotReq {..}) = (AssignDepotTReq {passOrganizations = map hideSecrets passOrganizations, ..})

data DepotAssign = DepotAssign {id :: Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization, isAdd :: Kernel.Prelude.Bool}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets DepotAssign where
  hideSecrets = Kernel.Prelude.identity

data GetOrganizationResp = GetOrganizationResp
  { address :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    depotId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    emailDomains :: [Kernel.Prelude.Text],
    id :: Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization,
    name :: Kernel.Prelude.Text,
    officeLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    officeLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassDetailsInfoResp = PassDetailsInfoResp
  { academicYearEnd :: Kernel.Prelude.Maybe Data.Time.Day,
    academicYearStart :: Kernel.Prelude.Maybe Data.Time.Day,
    address :: Kernel.Prelude.Maybe Domain.Types.PassDetails.PassDetailAddress,
    age :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    createdAt :: Data.Time.UTCTime,
    department :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    gender :: Domain.Types.Person.Gender,
    guardianMobileNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    guardianName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    idCardPicture :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id IssueManagement.Domain.Types.MediaFile.MediaFile),
    name :: Kernel.Prelude.Text,
    numberOfStages :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    organizationName :: Kernel.Prelude.Text,
    passDetailsId :: Kernel.Types.Id.Id Domain.Types.PassDetails.PassDetails,
    personId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    pincode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    remark :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    routePairs :: [Domain.Types.PassDetails.RoutePair],
    selfImage :: Kernel.Types.Id.Id IssueManagement.Domain.Types.MediaFile.MediaFile,
    updatedAt :: Data.Time.UTCTime,
    validTill :: Data.Time.UTCTime,
    verificationStatus :: Domain.Types.PassDetails.VerificationStatus,
    year :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassDetailsListResp = PassDetailsListResp {limit :: Kernel.Prelude.Int, offset :: Kernel.Prelude.Int, passDetails :: [PassDetailsInfoResp]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PassDetailsVerification = PassDetailsVerification
  { academicYearEnd :: Kernel.Prelude.Maybe Data.Time.Day,
    academicYearStart :: Kernel.Prelude.Maybe Data.Time.Day,
    numberOfStages :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    passDetailsId :: Kernel.Types.Id.Id Domain.Types.PassDetails.PassDetails,
    remark :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    verificationStatus :: Domain.Types.PassDetails.VerificationStatus
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets PassDetailsVerification where
  hideSecrets = Kernel.Prelude.identity

data PassOrganizationUpdateReq = PassOrganizationUpdateReq
  { address :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    emailDomains :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    name :: Kernel.Prelude.Text,
    officeLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    officeLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    passEnum :: Domain.Types.PassType.PassEnum
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets PassOrganizationUpdateReq where
  hideSecrets = Kernel.Prelude.identity

data VerifyPassDetailsReq = VerifyPassDetailsReq {verifications :: [PassDetailsVerification]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data VerifyPassDetailsTReq = VerifyPassDetailsTReq {verifications :: [PassDetailsVerification]}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets VerifyPassDetailsReq where
  type ReqWithoutSecrets VerifyPassDetailsReq = VerifyPassDetailsTReq
  hideSecrets (VerifyPassDetailsReq {..}) = VerifyPassDetailsTReq {verifications = map hideSecrets verifications}

type GetPassOrganizationGetPassOrganization = "getPassOrganization" :> Capture "personId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> Get '[JSON] GetOrganizationResp

type GetPassOrganizationPassDetailsDepot =
  "passDetails" :> "depot" :> QueryParam "limit" Kernel.Prelude.Int :> QueryParam "offset" Kernel.Prelude.Int
    :> MandatoryQueryParam
         "depotPersonId"
         (Kernel.Types.Id.Id Domain.Types.Person.Person)
    :> MandatoryQueryParam "status" Kernel.Prelude.Text
    :> Get
         '[JSON]
         PassDetailsListResp

type GetPassOrganizationPassDetails =
  "passDetails" :> QueryParam "passOrganizationId" (Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization)
    :> QueryParam
         "status"
         Kernel.Prelude.Text
    :> QueryParam "limit" Kernel.Prelude.Int
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> MandatoryQueryParam
         "passEnum"
         Kernel.Prelude.Text
    :> Get
         '[JSON]
         PassDetailsListResp

type PostPassOrganizationPassDetailsVerify = "passDetails" :> "verify" :> ReqBody '[JSON] VerifyPassDetailsReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostPassOrganizationUpdate =
  "update" :> Capture "personId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> ReqBody '[JSON] PassOrganizationUpdateReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

type GetPassOrganizationGetOrganizations =
  "getOrganizations" :> Capture "passEnum" Kernel.Prelude.Text :> QueryParam "depotPersonId" (Kernel.Types.Id.Id Domain.Types.Person.Person)
    :> Get
         '[JSON]
         [GetOrganizationResp]

type GetPassOrganizationPassDetailsDocument =
  "passDetails" :> "document" :> Capture "documentId" (Kernel.Types.Id.Id IssueManagement.Domain.Types.MediaFile.MediaFile)
    :> Get
         '[JSON]
         Kernel.Prelude.Text

type PostPassOrganizationAssignDepot = "assignDepot" :> ReqBody '[JSON] AssignDepotReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

data PassOrganizationUserActionType
  = GET_PASS_ORGANIZATION_GET_PASS_ORGANIZATION
  | GET_PASS_ORGANIZATION_PASS_DETAILS_DEPOT
  | GET_PASS_ORGANIZATION_PASS_DETAILS
  | POST_PASS_ORGANIZATION_PASS_DETAILS_VERIFY
  | POST_PASS_ORGANIZATION_UPDATE
  | GET_PASS_ORGANIZATION_GET_ORGANIZATIONS
  | GET_PASS_ORGANIZATION_PASS_DETAILS_DOCUMENT
  | POST_PASS_ORGANIZATION_ASSIGN_DEPOT
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''PassOrganizationUserActionType])
