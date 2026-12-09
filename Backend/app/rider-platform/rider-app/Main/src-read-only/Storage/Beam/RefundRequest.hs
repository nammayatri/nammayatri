{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.RefundRequest where

import qualified Data.Aeson
import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.Extra.RefundRequest
import qualified Domain.Types.RefundRequest
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Utils.Common
import Tools.Beam.UtilsTH

data RefundRequestT f = RefundRequestT
  { approvedRefundedComponents :: B.C f (Kernel.Prelude.Maybe Data.Aeson.Value),
    code :: B.C f Domain.Types.Extra.RefundRequest.RefundRequestCode,
    currency :: B.C f Kernel.Utils.Common.Currency,
    currentDeadline :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime),
    currentPool :: B.C f (Kernel.Prelude.Maybe Domain.Types.RefundRequest.SupportRefundPool),
    deductFromDriver :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    description :: B.C f Kernel.Prelude.Text,
    evidenceS3Path :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    id :: B.C f Kernel.Prelude.Text,
    merchantId :: B.C f Kernel.Prelude.Text,
    merchantOperatingCityId :: B.C f Kernel.Prelude.Text,
    orderId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    personId :: B.C f Kernel.Prelude.Text,
    raisedById :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    refundPurpose :: B.C f Domain.Types.RefundRequest.RefundPurpose,
    refundsAmount :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney),
    refundsId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    refundsTries :: B.C f Kernel.Prelude.Int,
    requestType :: B.C f (Kernel.Prelude.Maybe Domain.Types.RefundRequest.RefundRequestType),
    requestedAmount :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney),
    requestedRefundComponents :: B.C f (Kernel.Prelude.Maybe Data.Aeson.Value),
    responseDescription :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    stage :: B.C f (Kernel.Prelude.Maybe Domain.Types.RefundRequest.RefundRequestStage),
    status :: B.C f Domain.Types.RefundRequest.RefundRequestStatus,
    subjectId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    supportDetails :: B.C f (Kernel.Prelude.Maybe Data.Aeson.Value),
    transactionAmount :: B.C f Kernel.Types.Common.HighPrecMoney,
    transactionId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    createdAt :: B.C f Kernel.Prelude.UTCTime,
    updatedAt :: B.C f Kernel.Prelude.UTCTime
  }
  deriving (Generic, B.Beamable)

instance B.Table RefundRequestT where
  data PrimaryKey RefundRequestT f = RefundRequestId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = RefundRequestId . id

type RefundRequest = RefundRequestT Identity

$(enableKVPG ''RefundRequestT ['id] [['orderId], ['refundsId], ['subjectId]])

$(mkTableInstances ''RefundRequestT "refund_request")
