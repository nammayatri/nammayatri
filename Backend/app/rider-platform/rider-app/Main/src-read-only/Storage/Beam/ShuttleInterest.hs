{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.ShuttleInterest where

import qualified Data.Aeson
import qualified Data.Time
import qualified Data.Time.LocalTime
import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.ServiceTierType
import qualified Domain.Types.ShuttleInterest
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Tools.Beam.UtilsTH

data ShuttleInterestT f = ShuttleInterestT
  { companyDomain :: B.C f Kernel.Prelude.Text,
    createdAt :: B.C f Data.Time.UTCTime,
    daysOfWeek :: B.C f [Kernel.Prelude.Text],
    dropAccuracyMeters :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Double),
    dropAddress :: B.C f Kernel.Prelude.Text,
    dropLat :: B.C f Kernel.Prelude.Double,
    dropLocationSource :: B.C f (Kernel.Prelude.Maybe Domain.Types.ShuttleInterest.ShuttleLocationSource),
    dropLon :: B.C f Kernel.Prelude.Double,
    dropTime :: B.C f (Kernel.Prelude.Maybe Data.Time.LocalTime.TimeOfDay),
    eveningOpsRouteId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    eveningOpsStopCode :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    eveningRouteId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    eveningStopCode :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    eveningTripId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    merchantId :: B.C f Kernel.Prelude.Text,
    merchantOperatingCityId :: B.C f Kernel.Prelude.Text,
    morningOpsRouteId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    morningOpsStopCode :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    morningRouteId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    morningStopCode :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    morningTripId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    passOrganizationId :: B.C f Kernel.Prelude.Text,
    pausedFrom :: B.C f (Kernel.Prelude.Maybe Data.Time.Day),
    pausedUntil :: B.C f (Kernel.Prelude.Maybe Data.Time.Day),
    personId :: B.C f Kernel.Prelude.Text,
    pickupAccuracyMeters :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Double),
    pickupAddress :: B.C f Kernel.Prelude.Text,
    pickupLat :: B.C f Kernel.Prelude.Double,
    pickupLocationSource :: B.C f (Kernel.Prelude.Maybe Domain.Types.ShuttleInterest.ShuttleLocationSource),
    pickupLon :: B.C f Kernel.Prelude.Double,
    pickupTime :: B.C f (Kernel.Prelude.Maybe Data.Time.LocalTime.TimeOfDay),
    previousForm :: B.C f (Kernel.Prelude.Maybe Data.Aeson.Value),
    startDate :: B.C f (Kernel.Prelude.Maybe Data.Time.Day),
    stopCode :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    stopLat :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Double),
    stopLon :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Double),
    stopName :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    stopRequestType :: B.C f (Kernel.Prelude.Maybe Domain.Types.ShuttleInterest.ShuttleStopRequestType),
    stopReviewNote :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    stopReviewedAt :: B.C f (Kernel.Prelude.Maybe Data.Time.UTCTime),
    stopStatus :: B.C f (Kernel.Prelude.Maybe Domain.Types.ShuttleInterest.ShuttleStopStatus),
    tripType :: B.C f Domain.Types.ShuttleInterest.ShuttleTripType,
    updatedAt :: B.C f Data.Time.UTCTime,
    vehiclePreference :: B.C f (Kernel.Prelude.Maybe Domain.Types.ServiceTierType.ServiceTierType)
  }
  deriving (Generic, B.Beamable)

instance B.Table ShuttleInterestT where
  data PrimaryKey ShuttleInterestT f = ShuttleInterestId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = ShuttleInterestId . personId

type ShuttleInterest = ShuttleInterestT Identity

$(enableKVPG ''ShuttleInterestT ['personId] [['passOrganizationId]])

$(mkTableInstances ''ShuttleInterestT "shuttle_interest")
