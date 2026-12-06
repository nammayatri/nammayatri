{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.DriverStopPickupCount where

import qualified Database.Beam as B
import Domain.Types.Common ()
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Tools.Beam.UtilsTH

data DriverStopPickupCountT f = DriverStopPickupCountT
  { createdAt :: (B.C f Kernel.Prelude.UTCTime),
    driverId :: (B.C f Kernel.Prelude.Text),
    merchantOperatingCityId :: (B.C f Kernel.Prelude.Text),
    pickupCount :: (B.C f Kernel.Prelude.Int),
    stopCode :: (B.C f Kernel.Prelude.Text),
    updatedAt :: (B.C f Kernel.Prelude.UTCTime),
    merchantId :: (B.C f (Kernel.Prelude.Maybe (Kernel.Prelude.Text)))
  }
  deriving (Generic, B.Beamable)

instance B.Table DriverStopPickupCountT where
  data PrimaryKey DriverStopPickupCountT f = DriverStopPickupCountId (B.C f Kernel.Prelude.Text) (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = DriverStopPickupCountId <$> driverId <*> stopCode

type DriverStopPickupCount = DriverStopPickupCountT Identity

$(enableKVPG (''DriverStopPickupCountT) [('driverId), ('stopCode)] [])

$(mkTableInstances (''DriverStopPickupCountT) "driver_stop_pickup_count")
