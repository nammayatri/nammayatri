{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Management.Endpoints.DriverReferral where

import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.Prelude
import qualified Kernel.ServantMultipart
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import Kernel.Types.HideSecrets
import qualified Kernel.Types.HideSecrets
import Servant

data FailureReasons = FailureReasons {driverId :: Kernel.Prelude.Text, failureReason :: Kernel.Prelude.Text}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data LinkReport = LinkReport {successFullyLinked :: Kernel.Prelude.Int, failures :: [FailureReasons]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

newtype ReferralLinkPasswordUpdateAPIReq = ReferralLinkPasswordUpdateAPIReq {referralLinkPassword :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ReferralLinkPasswordUpdateAPITReq
  = ReferralLinkPasswordUpdateAPITReq
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets ReferralLinkPasswordUpdateAPIReq where
  type ReqWithoutSecrets ReferralLinkPasswordUpdateAPIReq = ReferralLinkPasswordUpdateAPITReq
  hideSecrets _ = ReferralLinkPasswordUpdateAPITReq

newtype ReferralLinkReq = ReferralLinkReq {file :: Kernel.Prelude.FilePath}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ReferralLinkReq where
  hideSecrets = Kernel.Prelude.identity

type PostDriverReferralReferralOpsPassword = "referralOpsPassword" :> ReqBody '[JSON] ReferralLinkPasswordUpdateAPIReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostDriverReferralLinkReferral = "linkReferral" :> Kernel.ServantMultipart.MultipartForm Kernel.ServantMultipart.Tmp ReferralLinkReq :> Post '[JSON] LinkReport

data DriverReferralUserActionType
  = POST_DRIVER_REFERRAL_REFERRAL_OPS_PASSWORD
  | POST_DRIVER_REFERRAL_LINK_REFERRAL
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''DriverReferralUserActionType])
