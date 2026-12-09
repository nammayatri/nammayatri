{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.SupportRefundConfig where

import qualified Data.Aeson
import qualified Database.Beam as B
import Domain.Types.Common ()
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import Tools.Beam.UtilsTH

data SupportRefundConfigT f = SupportRefundConfigT
  { bands :: B.C f Data.Aeson.Value,
    createdAt :: B.C f Kernel.Prelude.UTCTime,
    enabled :: B.C f Kernel.Prelude.Bool,
    heldMaxDays :: B.C f Kernel.Prelude.Int,
    holdThreshold :: B.C f Kernel.Types.Common.HighPrecMoney,
    id :: B.C f Kernel.Prelude.Text,
    merchantId :: B.C f Kernel.Prelude.Text,
    merchantOperatingCityId :: B.C f Kernel.Prelude.Text,
    stepTimerHours :: B.C f Kernel.Prelude.Int,
    updatedAt :: B.C f Kernel.Prelude.UTCTime
  }
  deriving (Generic, B.Beamable)

instance B.Table SupportRefundConfigT where
  data PrimaryKey SupportRefundConfigT f = SupportRefundConfigId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = SupportRefundConfigId . id

type SupportRefundConfig = SupportRefundConfigT Identity

$(enableKVPG ''SupportRefundConfigT ['id] [])

$(mkTableInstances ''SupportRefundConfigT "support_refund_config")
