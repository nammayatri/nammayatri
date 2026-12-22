{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

  is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

  or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

  the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module IssueManagement.Storage.Beam.Issue.IssueReport where

import qualified Data.Aeson as A
import Data.Time as Time
import qualified Database.Beam as B
import Database.Beam.MySQL ()
import qualified IssueManagement.Common as Domain
import IssueManagement.Tools.UtilsTH

data IssueReportT f = IssueReportT
  { id :: B.C f Text,
    shortId :: B.C f (Maybe Text),
    driverId :: B.C f (Maybe Text),
    personId :: B.C f Text,
    rideId :: B.C f (Maybe Text),
    ticketBookingId :: B.C f (Maybe Text),
    scheduledBookingTransactionId :: B.C f (Maybe Text),
    merchantOperatingCityId :: B.C f (Maybe Text),
    description :: B.C f Text,
    assignee :: B.C f (Maybe Text),
    status :: B.C f Domain.IssueStatus,
    categoryId :: B.C f (Maybe Text),
    categoryName :: B.C f (Maybe Text),
    optionId :: B.C f (Maybe Text),
    deleted :: B.C f Bool,
    mediaFiles :: B.C f [Text],
    ticketId :: B.C f (Maybe Text),
    -- | Ticket id from the (at most one) secondary provider; NULL when the
    -- merchant only writes to a single ticket provider.
    additionalTicketIds :: B.C f (Maybe Text),
    ticketDisplayId :: B.C f (Maybe Text),
    xyneChannelId :: B.C f (Maybe Text),
    createdAt :: B.C f Time.LocalTime,
    updatedAt :: B.C f Time.LocalTime,
    chats :: B.C f [Domain.Chat],
    merchantId :: B.C f (Maybe Text),
    becknIssueId :: B.C f (Maybe Text),
    reopenedCount :: B.C f (Maybe Int),
    customerResponse :: B.C f (Maybe Domain.CustomerResponse),
    issueFlowType :: B.C f (Maybe Domain.IssueFlowType),
    submitLabel :: B.C f (Maybe Text),
    ticketFormFields :: B.C f (Maybe A.Value)
  }
  deriving (Generic, B.Beamable)

instance B.Table IssueReportT where
  data PrimaryKey IssueReportT f
    = Id (B.C f Text)
    deriving (Generic, B.Beamable)
  primaryKey = Id . id

type IssueReport = IssueReportT Identity

$(enableKVPG ''IssueReportT ['id] [['personId], ['categoryId], ['ticketId], ['shortId], ['becknIssueId], ['additionalTicketIds], ['merchantOperatingCityId, 'scheduledBookingTransactionId]])

$(mkTableInstancesGenericSchema ''IssueReportT "issue_report")
