{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.RideEditChargeConfig where

import qualified Data.Aeson
import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.Common
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import Tools.Beam.UtilsTH

data RideEditChargeConfigT f = RideEditChargeConfigT
  { acUpgradeCharge :: B.C f (Kernel.Prelude.Maybe Data.Aeson.Value),
    changeTypes :: B.C f (Kernel.Prelude.Maybe Data.Aeson.Value),
    createdAt :: B.C f Kernel.Prelude.UTCTime,
    enabled :: B.C f Kernel.Prelude.Bool,
    id :: B.C f Kernel.Prelude.Text,
    maxCharge :: B.C f (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney),
    merchantId :: B.C f Kernel.Prelude.Text,
    merchantOperatingCityId :: B.C f Kernel.Prelude.Text,
    slabs :: B.C f (Kernel.Prelude.Maybe Data.Aeson.Value),
    updatedAt :: B.C f Kernel.Prelude.UTCTime,
    vehicleServiceTier :: B.C f (Kernel.Prelude.Maybe Domain.Types.Common.ServiceTierType)
  }
  deriving (Generic, B.Beamable)

instance B.Table RideEditChargeConfigT where
  data PrimaryKey RideEditChargeConfigT f = RideEditChargeConfigId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = RideEditChargeConfigId . id

type RideEditChargeConfig = RideEditChargeConfigT Identity

$(enableKVPG ''RideEditChargeConfigT ['id] [])

$(mkTableInstances ''RideEditChargeConfigT "ride_edit_charge_config")
