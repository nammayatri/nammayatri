module IssueManagement.Domain.Types.Issue.IssueReport where

import Data.Aeson
import qualified Data.Map.Strict as Map
import EulerHS.Prelude hiding (id)
import IssueManagement.Common
import qualified IssueManagement.Domain.Types.Issue.IssueCategory as D
import qualified IssueManagement.Domain.Types.Issue.IssueOption as D
import qualified IssueManagement.Domain.Types.MediaFile as D
import qualified Kernel.Prelude as BP
import Kernel.Types.Id
import Kernel.Utils.Common

data IssueReport = IssueReport
  { id :: Id IssueReport,
    shortId :: Maybe (ShortId IssueReport),
    personId :: Id Person,
    driverId :: Maybe (Id Person),
    rideId :: Maybe (Id Ride),
    ticketBookingId :: Maybe (Id FRFSTicketBooking),
    scheduledBookingTransactionId :: Maybe Text,
    merchantOperatingCityId :: Maybe (Id MerchantOperatingCity),
    description :: Text,
    assignee :: Maybe Text,
    status :: IssueStatus,
    categoryId :: Maybe (Id D.IssueCategory),
    -- | Category in the customer's own words when a pre-ticket bot asked for it
    -- (e.g. "Safety Incident"); shown instead of the category row when set.
    categoryName :: Maybe Text,
    optionId :: Maybe (Id D.IssueOption),
    deleted :: Bool,
    mediaFiles :: [Id D.MediaFile],
    createdAt :: UTCTime,
    updatedAt :: UTCTime,
    ticketId :: Maybe Text,
    -- | Ticket id issued by the (at most one) secondary third-party provider
    -- (e.g. primary Zendesk + mirrored XyneSpaces). Same shape as 'ticketId'.
    additionalTicketIds :: Maybe Text,
    -- | Xyne's human-facing ticket number (\"NY-…\"), whichever of 'ticketId'
    -- or 'additionalTicketIds' holds the Xyne ticket.
    ticketDisplayId :: Maybe Text,
    -- | Xyne channel picked when the issue was created, when it is not its
    -- category's (a special ride channel). Chat, status and the issues feed
    -- reuse it, so a thread stays in the channel it was opened in.
    xyneChannelId :: Maybe Text,
    chats :: [Chat],
    merchantId :: Maybe (Id Merchant),
    becknIssueId :: Maybe Text,
    reopenedCount :: Int,
    -- | Last response the customer gave to a post-resolution satisfaction prompt.
    -- ACCEPT  : customer marked the resolution satisfactory (issue moved to CLOSED).
    -- ESCALATE: customer was not satisfied (drove the reopen-prompt branch).
    customerResponse :: Maybe CustomerResponse,
    issueFlowType :: Maybe IssueFlowType,
    submitLabel :: Maybe Text,
    ticketFormFields :: Maybe (Map.Map Text Text)
  }
  deriving (Show, Generic, Read, Eq, Ord, ToJSON, FromJSON, BP.ToSchema)
