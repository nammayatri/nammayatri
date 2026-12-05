{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.ShuttleTrip where

import qualified Data.Time
import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.ShuttleTrip
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Tools.Beam.UtilsTH

data ShuttleTripT f = ShuttleTripT
  { bppRideId :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    chosenPlan :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    createdAt :: (B.C f Data.Time.UTCTime),
    id :: (B.C f Kernel.Prelude.Text),
    merchantId :: (B.C f Kernel.Prelude.Text),
    merchantOperatingCityId :: (B.C f Kernel.Prelude.Text),
    officeLat :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Double)),
    officeLon :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Double)),
    officeName :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    officeStopCode :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    officeTime :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    personId :: (B.C f Kernel.Prelude.Text),
    routeId :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    serviceDate :: (B.C f Data.Time.Day),
    session :: (B.C f Domain.Types.ShuttleTrip.ShuttleSession),
    status :: (B.C f Domain.Types.ShuttleTrip.ShuttleTripStatus),
    stopCode :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    stopLat :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Double)),
    stopLon :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Double)),
    stopName :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    stopTime :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    timeSlot :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    tripId :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    updatedAt :: (B.C f Data.Time.UTCTime)
  }
  deriving (Generic, B.Beamable)

instance B.Table ShuttleTripT where
  data PrimaryKey ShuttleTripT f = ShuttleTripId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = ShuttleTripId . id

type ShuttleTrip = ShuttleTripT Identity

$(enableKVPG (''ShuttleTripT) [('id)] [[('personId)], [('tripId)]])

$(mkTableInstances (''ShuttleTripT) "shuttle_trip")
