{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Management.Endpoints.EntityInfo where

import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import Kernel.Types.HideSecrets
import qualified Kernel.Types.HideSecrets
import Servant

data EntityExtraInformation = EntityExtraInformation {entityType :: EntityType, entityId :: Kernel.Prelude.Text, entityInfo :: [EntityInfoAPIEntity]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data EntityInfoAPIEntity = EntityInfoAPIEntity {questionId :: Kernel.Prelude.Text, question :: Kernel.Prelude.Text, answer :: Kernel.Prelude.Text, mediaFileId :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets EntityInfoAPIEntity where
  hideSecrets = Kernel.Prelude.identity

data EntityType
  = DRIVER
  | RC
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets EntityType where
  hideSecrets = Kernel.Prelude.identity

data UpdateEntityInfoReq = UpdateEntityInfoReq {entityType :: EntityType, entityId :: Kernel.Prelude.Text, newInfo :: [EntityInfoAPIEntity]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data UpdateEntityInfoTReq = UpdateEntityInfoTReq {entityType :: EntityType, entityId :: Kernel.Prelude.Text, newInfo :: [EntityInfoAPIEntity]}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets UpdateEntityInfoReq where
  type ReqWithoutSecrets UpdateEntityInfoReq = UpdateEntityInfoTReq
  hideSecrets (UpdateEntityInfoReq {..}) = (UpdateEntityInfoTReq {entityType = hideSecrets entityType, newInfo = map hideSecrets newInfo, ..})

type GetEntityInfoList = Capture "entityType" Kernel.Prelude.Text :> Capture "entityId" Kernel.Prelude.Text :> "list" :> Get '[JSON] EntityExtraInformation

type PostEntityInfoUpdate = "update" :> ReqBody '[JSON] UpdateEntityInfoReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

data EntityInfoUserActionType
  = GET_ENTITY_INFO_LIST
  | POST_ENTITY_INFO_UPDATE
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''EntityInfoUserActionType])
