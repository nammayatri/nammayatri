{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.ShuttleSessionEvent where

import qualified Data.Time
import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.ShuttleTrip
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Tools.Beam.UtilsTH

data ShuttleSessionEventT f = ShuttleSessionEventT
  { createdAt :: (B.C f Data.Time.UTCTime),
    details :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    event :: (B.C f Kernel.Prelude.Text),
    id :: (B.C f Kernel.Prelude.Text),
    merchantId :: (B.C f Kernel.Prelude.Text),
    merchantOperatingCityId :: (B.C f Kernel.Prelude.Text),
    plan :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    serviceDate :: (B.C f Data.Time.Day),
    session :: (B.C f Domain.Types.ShuttleTrip.ShuttleSession),
    summary :: (B.C f Kernel.Prelude.Text),
    updatedAt :: (B.C f Data.Time.UTCTime)
  }
  deriving (Generic, B.Beamable)

instance B.Table ShuttleSessionEventT where
  data PrimaryKey ShuttleSessionEventT f = ShuttleSessionEventId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = ShuttleSessionEventId . id

type ShuttleSessionEvent = ShuttleSessionEventT Identity

$(enableKVPG (''ShuttleSessionEventT) [('id)] [])

$(mkTableInstances (''ShuttleSessionEventT) "shuttle_session_event")
