{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.RecurringTrip where

import qualified Data.Time
import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.RecurringTrip
import qualified Domain.Types.ServiceTierType
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Tools.Beam.UtilsTH

data RecurringTripT f = RecurringTripT
  { activeFrom :: B.C f (Kernel.Prelude.Maybe Data.Time.Day),
    activeUntil :: B.C f (Kernel.Prelude.Maybe Data.Time.Day),
    committedAt :: B.C f (Kernel.Prelude.Maybe Data.Time.UTCTime),
    createdAt :: B.C f Data.Time.UTCTime,
    daysOfWeek :: B.C f [Kernel.Prelude.Text],
    discontinueReason :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    id :: B.C f Kernel.Prelude.Text,
    merchantId :: B.C f Kernel.Prelude.Text,
    merchantOperatingCityId :: B.C f Kernel.Prelude.Text,
    pausedFrom :: B.C f (Kernel.Prelude.Maybe Data.Time.Day),
    pausedUntil :: B.C f (Kernel.Prelude.Maybe Data.Time.Day),
    programId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    replaces :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    reviewNote :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    reviewedAt :: B.C f (Kernel.Prelude.Maybe Data.Time.UTCTime),
    riderId :: B.C f Kernel.Prelude.Text,
    status :: B.C f Domain.Types.RecurringTrip.RecurringTripStatus,
    updatedAt :: B.C f Data.Time.UTCTime,
    vehiclePreference :: B.C f (Kernel.Prelude.Maybe Domain.Types.ServiceTierType.ServiceTierType)
  }
  deriving (Generic, B.Beamable)

instance B.Table RecurringTripT where
  data PrimaryKey RecurringTripT f = RecurringTripId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = RecurringTripId . id

type RecurringTrip = RecurringTripT Identity

$(enableKVPG ''RecurringTripT ['id] [['riderId]])

$(mkTableInstances ''RecurringTripT "recurring_trip")
