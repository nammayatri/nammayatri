{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.DriverPreferenceLock where

import qualified Data.Aeson
import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.DriverPreferenceLock
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Tools.Beam.UtilsTH

data DriverPreferenceLockT f = DriverPreferenceLockT
  { id :: (B.C f Kernel.Prelude.Text),
    lockerId :: (B.C f Kernel.Prelude.Text),
    lockerType :: (B.C f Domain.Types.DriverPreferenceLock.LockerType),
    merchantId :: (B.C f Kernel.Prelude.Text),
    merchantOperatingCityId :: (B.C f Kernel.Prelude.Text),
    policy :: (B.C f Data.Aeson.Value),
    priority :: (B.C f Kernel.Prelude.Int),
    createdAt :: (B.C f Kernel.Prelude.UTCTime),
    updatedAt :: (B.C f Kernel.Prelude.UTCTime)
  }
  deriving (Generic, B.Beamable)

instance B.Table DriverPreferenceLockT where
  data PrimaryKey DriverPreferenceLockT f = DriverPreferenceLockId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = DriverPreferenceLockId . id

type DriverPreferenceLock = DriverPreferenceLockT Identity

$(enableKVPG (''DriverPreferenceLockT) [('id)] [[('lockerId)]])

$(mkTableInstances (''DriverPreferenceLockT) "driver_preference_lock")
