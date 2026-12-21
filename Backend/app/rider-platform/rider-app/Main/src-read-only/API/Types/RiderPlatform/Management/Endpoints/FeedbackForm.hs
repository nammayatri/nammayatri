{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.RiderPlatform.Management.Endpoints.FeedbackForm where

import qualified Dashboard.Common
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Domain.Types.Trip
import EulerHS.Prelude hiding (id, state)
import qualified IssueManagement.Common
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import Kernel.Types.HideSecrets
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import Servant

data BadgeDetail = BadgeDetail
  { sendPN :: Kernel.Prelude.Bool,
    key :: Kernel.Prelude.Text,
    priority :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    contentWithTranslations :: Kernel.Prelude.Maybe [IssueManagement.Common.Translation],
    shouldDefault :: Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets BadgeDetail where
  hideSecrets = Kernel.Prelude.identity

data Category
  = RIDE
  | DRIVER
  | VEHICLE
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

instance Kernel.Types.HideSecrets.HideSecrets Category where
  hideSecrets = Kernel.Prelude.identity

data CreateFeedbackFormReq = CreateFeedbackFormReq
  { categoryName :: Category,
    travelMode :: Kernel.Prelude.Maybe Domain.Types.Trip.MultimodalTravelMode,
    rating :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    questionKey :: Kernel.Prelude.Text,
    shouldDefault :: Kernel.Prelude.Bool,
    question :: Kernel.Prelude.Text,
    questionTranslations :: Kernel.Prelude.Maybe [IssueManagement.Common.Translation],
    badges :: Kernel.Prelude.Maybe [BadgeDetail]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CreateFeedbackFormTReq = CreateFeedbackFormTReq
  { categoryName :: Category,
    travelMode :: Kernel.Prelude.Maybe Domain.Types.Trip.MultimodalTravelMode,
    rating :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    questionKey :: Kernel.Prelude.Text,
    shouldDefault :: Kernel.Prelude.Bool,
    question :: Kernel.Prelude.Text,
    questionTranslations :: Kernel.Prelude.Maybe [IssueManagement.Common.Translation],
    badges :: Kernel.Prelude.Maybe [BadgeDetail]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets CreateFeedbackFormReq where
  type ReqWithoutSecrets CreateFeedbackFormReq = CreateFeedbackFormTReq
  hideSecrets (CreateFeedbackFormReq {..}) = (CreateFeedbackFormTReq {categoryName = hideSecrets categoryName, badges = fmap (map hideSecrets) badges, ..})

data CreateFeedbackFormRes = CreateFeedbackFormRes {feedbackFormId :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FeedbackFormRes = FeedbackFormRes
  { id :: Kernel.Prelude.Text,
    categoryName :: Category,
    travelMode :: Kernel.Prelude.Maybe Domain.Types.Trip.MultimodalTravelMode,
    rating :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    questionKey :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    shouldDefault :: Kernel.Prelude.Bool,
    question :: Kernel.Prelude.Text,
    questionTranslations :: Kernel.Prelude.Maybe [IssueManagement.Common.Translation],
    badges :: Kernel.Prelude.Maybe [BadgeDetail],
    merchantOperatingCityId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.MerchantOperatingCity),
    merchantId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Merchant)
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data UpdateFeedbackFormReq = UpdateFeedbackFormReq
  { categoryName :: Kernel.Prelude.Maybe Category,
    travelMode :: Kernel.Prelude.Maybe Domain.Types.Trip.MultimodalTravelMode,
    rating :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    questionKey :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    shouldDefault :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    question :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    questionTranslations :: Kernel.Prelude.Maybe [IssueManagement.Common.Translation],
    badges :: Kernel.Prelude.Maybe [BadgeDetail]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data UpdateFeedbackFormTReq = UpdateFeedbackFormTReq
  { categoryName :: Kernel.Prelude.Maybe Category,
    travelMode :: Kernel.Prelude.Maybe Domain.Types.Trip.MultimodalTravelMode,
    rating :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    questionKey :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    shouldDefault :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    question :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    questionTranslations :: Kernel.Prelude.Maybe [IssueManagement.Common.Translation],
    badges :: Kernel.Prelude.Maybe [BadgeDetail]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets UpdateFeedbackFormReq where
  type ReqWithoutSecrets UpdateFeedbackFormReq = UpdateFeedbackFormTReq
  hideSecrets (UpdateFeedbackFormReq {..}) = (UpdateFeedbackFormTReq {categoryName = hideSecrets <$> categoryName, badges = fmap (map hideSecrets) badges, ..})

type GetFeedbackFormList = "list" :> QueryParam "limit" Kernel.Prelude.Int :> QueryParam "offset" Kernel.Prelude.Int :> Get '[JSON] [FeedbackFormRes]

type PostFeedbackFormCreate = "create" :> ReqBody '[JSON] CreateFeedbackFormReq :> Post '[JSON] CreateFeedbackFormRes

type PutFeedbackFormUpdate = Capture "feedbackFormId" Kernel.Prelude.Text :> "update" :> ReqBody '[JSON] UpdateFeedbackFormReq :> Put '[JSON] Kernel.Types.APISuccess.APISuccess

type DeleteFeedbackFormDelete = Capture "feedbackFormId" Kernel.Prelude.Text :> "delete" :> Delete '[JSON] Kernel.Types.APISuccess.APISuccess

type GetFeedbackForm = Capture "feedbackFormId" Kernel.Prelude.Text :> Get '[JSON] FeedbackFormRes

data FeedbackFormUserActionType
  = GET_FEEDBACK_FORM_LIST
  | POST_FEEDBACK_FORM_CREATE
  | PUT_FEEDBACK_FORM_UPDATE
  | DELETE_FEEDBACK_FORM_DELETE
  | GET_FEEDBACK_FORM
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''FeedbackFormUserActionType])
