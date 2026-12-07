{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.CancellationReasonTemplate where

import qualified Data.Aeson
import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.ServiceTierType
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Tools.Beam.UtilsTH

data CancellationReasonTemplateT f = CancellationReasonTemplateT
  { id :: B.C f Kernel.Prelude.Text,
    merchantId :: B.C f Kernel.Prelude.Text,
    merchantOperatingCityId :: B.C f Kernel.Prelude.Text,
    reasons :: B.C f Data.Aeson.Value,
    vehicleServiceTier :: B.C f Domain.Types.ServiceTierType.ServiceTierType,
    createdAt :: B.C f Kernel.Prelude.UTCTime,
    updatedAt :: B.C f Kernel.Prelude.UTCTime
  }
  deriving (Generic, B.Beamable)

instance B.Table CancellationReasonTemplateT where
  data PrimaryKey CancellationReasonTemplateT f = CancellationReasonTemplateId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = CancellationReasonTemplateId . id

type CancellationReasonTemplate = CancellationReasonTemplateT Identity

$(enableKVPG ''CancellationReasonTemplateT ['id] [])

$(mkTableInstances ''CancellationReasonTemplateT "cancellation_reason_template")
