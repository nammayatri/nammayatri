{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.ShareDocuments where

import Data.OpenApi (ToSchema)
import EulerHS.Prelude hiding (id)
import qualified IssueManagement.Common
import qualified IssueManagement.Common.UI.Issue
import qualified IssueManagement.Domain.Types.Issue.IssueReport
import qualified IssueManagement.Domain.Types.MediaFile
import qualified Kernel.Prelude
import qualified Kernel.Types.Id
import Servant
import Tools.Auth

data ShareDocumentsMessageReq = ShareDocumentsMessageReq {mediaFileIds :: [Kernel.Types.Id.Id IssueManagement.Domain.Types.MediaFile.MediaFile], text :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShareDocumentsMessageRes = ShareDocumentsMessageRes {issueReportId :: Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport, message :: IssueManagement.Common.UI.Issue.ChatMessageItem}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShareDocumentsRes = ShareDocumentsRes
  { enabled :: Kernel.Prelude.Bool,
    issueReportId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport),
    status :: Kernel.Prelude.Maybe IssueManagement.Common.IssueStatus
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
