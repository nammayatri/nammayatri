{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.SupportRefundRequest where

import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.SupportRefundRequest
import Kernel.External.Encryption
import qualified Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Utils.Common
import Tools.Beam.UtilsTH

data SupportRefundRequestT f = SupportRefundRequestT
  { amount :: (B.C f Kernel.Types.Common.HighPrecMoney),
    band :: (B.C f (Kernel.Prelude.Maybe Domain.Types.SupportRefundRequest.SupportRefundBand)),
    costBearer :: (B.C f (Kernel.Prelude.Maybe Domain.Types.SupportRefundRequest.SupportRefundCostBearer)),
    cumulativeAtSubmit :: (B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney)),
    currency :: (B.C f Kernel.Utils.Common.Currency),
    currentDeadline :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime)),
    currentPool :: (B.C f (Kernel.Prelude.Maybe Domain.Types.SupportRefundRequest.SupportRefundPool)),
    currentStepNo :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int)),
    customerId :: (B.C f Kernel.Prelude.Text),
    customerMessage :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    heldAt :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime)),
    holdApplies :: (B.C f Kernel.Prelude.Bool),
    id :: (B.C f Kernel.Prelude.Text),
    idempotencyKey :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    issueType :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    merchantId :: (B.C f Kernel.Prelude.Text),
    merchantOperatingCityId :: (B.C f Kernel.Prelude.Text),
    mode :: (B.C f Domain.Types.SupportRefundRequest.SupportRefundMode),
    noTicketReason :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    notes :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    paidOn :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime)),
    paidSameReasonNote :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    paidUtr :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    payableEntryId :: (B.C f (Kernel.Prelude.Maybe (Kernel.Prelude.Text))),
    payeeEmailEncrypted :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    payeeEmailHash :: (B.C f (Kernel.Prelude.Maybe Kernel.External.Encryption.DbHash)),
    payeeVpaEncrypted :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    payeeVpaHash :: (B.C f (Kernel.Prelude.Maybe Kernel.External.Encryption.DbHash)),
    policyVersion :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    proofFileIds :: (B.C f [Kernel.Prelude.Text]),
    proofRequired :: (B.C f Kernel.Prelude.Bool),
    raisedById :: (B.C f Kernel.Prelude.Text),
    raisedByName :: (B.C f Kernel.Prelude.Text),
    reason :: (B.C f Domain.Types.SupportRefundRequest.SupportRefundReason),
    reraisedFromId :: (B.C f (Kernel.Prelude.Maybe (Kernel.Prelude.Text))),
    source :: (B.C f (Kernel.Prelude.Maybe Domain.Types.SupportRefundRequest.SupportRefundSource)),
    status :: (B.C f Domain.Types.SupportRefundRequest.SupportRefundStatus),
    subjectId :: (B.C f Kernel.Prelude.Text),
    xyneTicketId :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    createdAt :: (B.C f Kernel.Prelude.UTCTime),
    updatedAt :: (B.C f Kernel.Prelude.UTCTime)
  }
  deriving (Generic, B.Beamable)

instance B.Table SupportRefundRequestT where
  data PrimaryKey SupportRefundRequestT f = SupportRefundRequestId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = SupportRefundRequestId . id

type SupportRefundRequest = SupportRefundRequestT Identity

$(enableKVPG (''SupportRefundRequestT) [('id)] [[('customerId)], [('idempotencyKey)], [('subjectId)]])

$(mkTableInstances (''SupportRefundRequestT) "support_refund_request")
