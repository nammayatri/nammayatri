{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.SupportRefundEvent where

import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.RefundRequest
import qualified Domain.Types.SupportRefundEvent
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import Tools.Beam.UtilsTH

data SupportRefundEventT f = SupportRefundEventT
  { actorId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    actorName :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    band :: B.C f (Kernel.Prelude.Maybe Domain.Types.RefundRequest.SupportRefundBand),
    cumulativeAmount :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney),
    deadline :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime),
    decisionReason :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    eventType :: B.C f Domain.Types.SupportRefundEvent.SupportRefundEventType,
    holdOn :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    id :: B.C f Kernel.Prelude.Text,
    linkedRequestId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    merchantId :: B.C f Kernel.Prelude.Text,
    merchantOperatingCityId :: B.C f Kernel.Prelude.Text,
    pool :: B.C f (Kernel.Prelude.Maybe Domain.Types.RefundRequest.SupportRefundPool),
    requestId :: B.C f Kernel.Prelude.Text,
    stepNo :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int),
    utr :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    createdAt :: B.C f Kernel.Prelude.UTCTime,
    updatedAt :: B.C f Kernel.Prelude.UTCTime
  }
  deriving (Generic, B.Beamable)

instance B.Table SupportRefundEventT where
  data PrimaryKey SupportRefundEventT f = SupportRefundEventId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = SupportRefundEventId . id

type SupportRefundEvent = SupportRefundEventT Identity

$(enableKVPG ''SupportRefundEventT ['id] [['requestId]])

$(mkTableInstances ''SupportRefundEventT "support_refund_event")
