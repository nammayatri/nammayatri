{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.Dashboard.AppManagement.Endpoints.PassOrganization where

import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified "this" Domain.Types.PassOrganization
import qualified "this" Domain.Types.PassType
import qualified "this" Domain.Types.Person
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import Servant

data GetOrganizationResp = GetOrganizationResp
  { address :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    emailDomains :: [Kernel.Prelude.Text],
    id :: Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization,
    name :: Kernel.Prelude.Text,
    officeLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    officeLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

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

type GetPassOrganizationGetPassOrganization = "getPassOrganization" :> Capture "personId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> Get '[JSON] GetOrganizationResp

type PostPassOrganizationUpdate =
  "update" :> Capture "personId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> ReqBody '[JSON] PassOrganizationUpdateReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

type GetPassOrganizationGetOrganizations = "getOrganizations" :> Capture "passEnum" Kernel.Prelude.Text :> Get '[JSON] [GetOrganizationResp]

data PassOrganizationUserActionType
  = GET_PASS_ORGANIZATION_GET_PASS_ORGANIZATION
  | POST_PASS_ORGANIZATION_UPDATE
  | GET_PASS_ORGANIZATION_GET_ORGANIZATIONS
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''PassOrganizationUserActionType])
