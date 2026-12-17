{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.Dashboard.AppManagement.Endpoints.MerchantOnboarding where

import qualified AWS.S3
import qualified Dashboard.Common
import qualified Data.Aeson
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified "this" Domain.Types.MerchantOnboarding
import qualified "this" Domain.Types.MerchantOnboarding.Handler
import qualified "this" Domain.Types.MerchantOnboardingStep
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.Prelude
import qualified Kernel.ServantMultipart
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import Servant

data ApproveResponse = ApproveResponse {success :: Kernel.Prelude.Bool, handler :: Kernel.Prelude.Maybe Domain.Types.MerchantOnboarding.Handler.DashboardSideHandler}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data UploadFileRequest = UploadFileRequest {file :: Kernel.Prelude.FilePath, reqContentType :: Kernel.Prelude.Text, fileType :: AWS.S3.FileType}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UploadFileRequest where
  hideSecrets = Kernel.Prelude.identity

newtype UploadFileResponse = UploadFileResponse {fileId :: Kernel.Types.Id.Id Dashboard.Common.File}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type MerchantOnboardingInfo = "onboarding" :> Capture "onboardingType" Kernel.Prelude.Text :> "info" :> Get '[JSON] Domain.Types.MerchantOnboarding.MerchantOnboardingAPI

type MerchantOnboardingStart = "onboarding" :> Capture "onboardingType" Kernel.Prelude.Text :> "start" :> Get '[JSON] Domain.Types.MerchantOnboarding.MerchantOnboardingAPI

type MerchantOnboardingList = "onboarding" :> "list" :> Get '[JSON] [Domain.Types.MerchantOnboarding.MerchantOnboarding]

type MerchantOnboardingStepSubmit =
  "onboarding" :> "step" :> Capture "stepId" Kernel.Prelude.Text :> "submit" :> ReqBody '[JSON] Data.Aeson.Value
    :> Post
         '[JSON]
         Domain.Types.MerchantOnboarding.MerchantOnboardingAPI

type MerchantOnboardingStepUpdatePayload =
  "onboarding" :> "step" :> Capture "stepId" Kernel.Prelude.Text :> "updatePayload" :> ReqBody '[JSON] Data.Aeson.Value
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

type MerchantOnboardingStepReject =
  "onboarding" :> "step" :> Capture "stepId" Kernel.Prelude.Text :> "reject" :> ReqBody '[JSON] Data.Aeson.Value
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

type MerchantOnboardingStepApprove = "onboarding" :> "step" :> Capture "stepId" Kernel.Prelude.Text :> "approve" :> ReqBody '[JSON] Data.Aeson.Value :> Post '[JSON] ApproveResponse

type MerchantOnboardingStepUploadFile =
  "onboarding" :> "step" :> Capture "stepId" Kernel.Prelude.Text
    :> Capture
         "payloadKey"
         Kernel.Prelude.Text
    :> "uploadFile"
    :> Kernel.ServantMultipart.MultipartForm Kernel.ServantMultipart.Tmp UploadFileRequest
    :> Post '[JSON] UploadFileResponse

type MerchantOnboardingReject = "onboarding" :> Capture "onboardingId" Kernel.Prelude.Text :> "reject" :> ReqBody '[JSON] Data.Aeson.Value :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type MerchantOnboadingListAll =
  "onboarding" :> "list" :> "all" :> QueryParam "status" Domain.Types.MerchantOnboarding.OnboardingStatus
    :> QueryParam
         "onboardingType"
         Domain.Types.MerchantOnboarding.OnboardingType
    :> QueryParam "limit" Kernel.Prelude.Int
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> Get
         '[JSON]
         [Domain.Types.MerchantOnboarding.MerchantOnboardingAPI]

type MerchantOnboardingStepList = "onboarding" :> Capture "onboardingId" Kernel.Prelude.Text :> "step" :> "list" :> Get '[JSON] [Domain.Types.MerchantOnboardingStep.MerchantOnboardingStep]

type MerchantOnboardingGetFile =
  "onboarding" :> Capture "onboardingId" Kernel.Prelude.Text :> "file" :> Capture "fileId" Kernel.Prelude.Text
    :> Get
         '[JSON]
         Domain.Types.MerchantOnboarding.GetFileResponse

type MerchantOnboardingCancel = "onboarding" :> Capture "onboardingId" Kernel.Prelude.Text :> "cancel" :> Get '[JSON] Kernel.Types.APISuccess.APISuccess

data MerchantOnboardingUserActionType
  = MERCHANT_ONBOARDING_INFO
  | MERCHANT_ONBOARDING_START
  | MERCHANT_ONBOARDING_LIST
  | MERCHANT_ONBOARDING_STEP_SUBMIT
  | MERCHANT_ONBOARDING_STEP_UPDATE_PAYLOAD
  | MERCHANT_ONBOARDING_STEP_REJECT
  | MERCHANT_ONBOARDING_STEP_APPROVE
  | MERCHANT_ONBOARDING_STEP_UPLOAD_FILE
  | MERCHANT_ONBOARDING_REJECT
  | MERCHANT_ONBOADING_LIST_ALL
  | MERCHANT_ONBOARDING_STEP_LIST
  | MERCHANT_ONBOARDING_GET_FILE
  | MERCHANT_ONBOARDING_CANCEL
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''MerchantOnboardingUserActionType])
