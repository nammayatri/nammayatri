{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.RecurringTripLeg where

import qualified Data.Time
import qualified Data.Time.LocalTime
import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.RecurringTripLeg
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Tools.Beam.UtilsTH

data RecurringTripLegT f = RecurringTripLegT
  { baseRouteCode :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    baseStopCode :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    baseTripId :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    createdAt :: (B.C f Data.Time.UTCTime),
    departAt :: (B.C f Data.Time.LocalTime.TimeOfDay),
    destinationLocationId :: (B.C f Kernel.Prelude.Text),
    direction :: (B.C f (Kernel.Prelude.Maybe Domain.Types.RecurringTripLeg.LegDirection)),
    id :: (B.C f Kernel.Prelude.Text),
    merchantId :: (B.C f Kernel.Prelude.Text),
    merchantOperatingCityId :: (B.C f Kernel.Prelude.Text),
    opsRouteCode :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    opsStopCode :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    originLocationId :: (B.C f Kernel.Prelude.Text),
    placeAccuracyMeters :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Double)),
    placeSource :: (B.C f (Kernel.Prelude.Maybe Domain.Types.RecurringTripLeg.PlaceSource)),
    recurringTripId :: (B.C f Kernel.Prelude.Text),
    stopCode :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    stopLat :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Double)),
    stopLon :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Double)),
    stopName :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    stopSource :: (B.C f (Kernel.Prelude.Maybe Domain.Types.RecurringTripLeg.StopSource)),
    updatedAt :: (B.C f Data.Time.UTCTime)
  }
  deriving (Generic, B.Beamable)

instance B.Table RecurringTripLegT where
  data PrimaryKey RecurringTripLegT f = RecurringTripLegId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = RecurringTripLegId . id

type RecurringTripLeg = RecurringTripLegT Identity

$(enableKVPG (''RecurringTripLegT) [('id)] [[('recurringTripId)]])

$(mkTableInstances (''RecurringTripLegT) "recurring_trip_leg")
