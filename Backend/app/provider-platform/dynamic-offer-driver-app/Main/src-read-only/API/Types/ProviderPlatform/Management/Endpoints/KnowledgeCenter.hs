{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Management.Endpoints.KnowledgeCenter where

import qualified AWS.S3
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import Kernel.Types.Common
import Servant

data GetKnowledgeCenterDocumentResp = GetKnowledgeCenterDocumentResp
  { fileType :: AWS.S3.FileType,
    imageBase64 :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    viewLink :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    documentName :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data KnowledgeCenterDocumentItem = KnowledgeCenterDocumentItem {knowledgeCenterId :: Kernel.Prelude.Text, documentName :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data KnowledgeCenterRenameSopTypeReq = KnowledgeCenterRenameSopTypeReq {oldSopType :: Kernel.Prelude.Text, newSopType :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data KnowledgeCenterSopListResp = KnowledgeCenterSopListResp {sopTypeDocuments :: [SopTypeDocumentsItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data KnowledgeCenterUploadImageReq = KnowledgeCenterUploadImageReq
  { sopType :: Kernel.Prelude.Text,
    imageBase64 :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    documentName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fileExtension :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data KnowledgeCenterUploadImageResp = KnowledgeCenterUploadImageResp {knowledgeCenterId :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SopTypeDocumentsItem = SopTypeDocumentsItem {sopType :: Kernel.Prelude.Text, documents :: [KnowledgeCenterDocumentItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type GetKnowledgeCenterGetDocument = "getDocument" :> Capture "knowledgeCenterId" Kernel.Prelude.Text :> Get '[JSON] GetKnowledgeCenterDocumentResp

type GetKnowledgeCenterSopList = "sop" :> "list" :> QueryParam "sopType" Kernel.Prelude.Text :> Get '[JSON] KnowledgeCenterSopListResp

type PostKnowledgeCenterSopUpload = "sop" :> "upload" :> ReqBody '[JSON] KnowledgeCenterUploadImageReq :> Post '[JSON] KnowledgeCenterUploadImageResp

type PutKnowledgeCenterSopTypeRename = "sopType" :> "rename" :> ReqBody '[JSON] KnowledgeCenterRenameSopTypeReq :> Put '[JSON] Kernel.Types.APISuccess.APISuccess

type DeleteKnowledgeCenterSopDocument = "sop" :> "document" :> Capture "knowledgeCenterId" Kernel.Prelude.Text :> Delete '[JSON] Kernel.Types.APISuccess.APISuccess

type DeleteKnowledgeCenterSopType = "sopType" :> MandatoryQueryParam "sopType" Kernel.Prelude.Text :> Delete '[JSON] Kernel.Types.APISuccess.APISuccess

data KnowledgeCenterUserActionType
  = GET_KNOWLEDGE_CENTER_GET_DOCUMENT
  | GET_KNOWLEDGE_CENTER_SOP_LIST
  | POST_KNOWLEDGE_CENTER_SOP_UPLOAD
  | PUT_KNOWLEDGE_CENTER_SOP_TYPE_RENAME
  | DELETE_KNOWLEDGE_CENTER_SOP_DOCUMENT
  | DELETE_KNOWLEDGE_CENTER_SOP_TYPE
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''KnowledgeCenterUserActionType])
