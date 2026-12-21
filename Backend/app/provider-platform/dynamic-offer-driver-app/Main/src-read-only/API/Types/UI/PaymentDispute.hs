{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.PaymentDispute where

import Data.OpenApi (ToSchema)
import qualified Domain.Types.TranslationKey
import EulerHS.Prelude hiding (id)
import qualified IssueManagement.Domain.Types.Issue.IssueReport
import qualified Kernel.Prelude
import qualified Kernel.Types.Id
import Servant
import Tools.Auth

data PaymentDisputeRes = PaymentDisputeRes
  { issueReportId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id IssueManagement.Domain.Types.Issue.IssueReport.IssueReport),
    reason :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    triesLeft :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    verdict :: PaymentDisputeVerdict
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PaymentDisputeVerdict
  = TICKET_CREATED
  | REJECTED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
