{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.FRFSFleetBadge where

import qualified Data.Text
import qualified Database.Beam as B
import Domain.Types.Common ()
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Tools.Beam.UtilsTH

data FRFSFleetBadgeT f = FRFSFleetBadgeT
  { badgeCount :: B.C f Kernel.Prelude.Int,
    badgeKey :: B.C f Data.Text.Text,
    createdAt :: B.C f Kernel.Prelude.UTCTime,
    fleetNumber :: B.C f Data.Text.Text,
    gtfsId :: B.C f Data.Text.Text,
    id :: B.C f Data.Text.Text,
    merchantId :: B.C f (Kernel.Prelude.Maybe Data.Text.Text),
    merchantOperatingCityId :: B.C f (Kernel.Prelude.Maybe Data.Text.Text),
    updatedAt :: B.C f Kernel.Prelude.UTCTime
  }
  deriving (Generic, B.Beamable)

instance B.Table FRFSFleetBadgeT where
  data PrimaryKey FRFSFleetBadgeT f = FRFSFleetBadgeId (B.C f Data.Text.Text) deriving (Generic, B.Beamable)
  primaryKey = FRFSFleetBadgeId . id

type FRFSFleetBadge = FRFSFleetBadgeT Identity

$(enableKVPG ''FRFSFleetBadgeT ['id] [['fleetNumber]])

$(mkTableInstances ''FRFSFleetBadgeT "frfs_fleet_badge")
