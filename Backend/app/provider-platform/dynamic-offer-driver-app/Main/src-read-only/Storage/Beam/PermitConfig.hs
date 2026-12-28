{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.PermitConfig where

import qualified Data.Aeson
import qualified Database.Beam as B
import Domain.Types.Common ()
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import qualified SharedLogic.Permit.Types
import Tools.Beam.UtilsTH

data PermitConfigT f = PermitConfigT
  { createdAt :: (B.C f Kernel.Prelude.UTCTime),
    emergencyContacts :: (B.C f Data.Aeson.Value),
    enabled :: (B.C f Kernel.Prelude.Bool),
    maxResubmissions :: (B.C f Kernel.Prelude.Int),
    merchantId :: (B.C f Kernel.Prelude.Text),
    merchantOperatingCityId :: (B.C f Kernel.Prelude.Text),
    permitType :: (B.C f SharedLogic.Permit.Types.PermitType),
    recordEvents :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool)),
    referencePrefix :: (B.C f Kernel.Prelude.Text),
    rejectionReasons :: (B.C f [Kernel.Prelude.Text]),
    updatedAt :: (B.C f Kernel.Prelude.UTCTime)
  }
  deriving (Generic, B.Beamable)

instance B.Table PermitConfigT where
  data PrimaryKey PermitConfigT f = PermitConfigId (B.C f Kernel.Prelude.Text) (B.C f SharedLogic.Permit.Types.PermitType) deriving (Generic, B.Beamable)
  primaryKey = PermitConfigId <$> merchantOperatingCityId <*> permitType

type PermitConfig = PermitConfigT Identity

$(enableKVPG (''PermitConfigT) [('merchantOperatingCityId), ('permitType)] [])

$(mkTableInstances (''PermitConfigT) "permit_config")
