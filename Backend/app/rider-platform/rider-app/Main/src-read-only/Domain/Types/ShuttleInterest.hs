{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.ShuttleInterest (module Domain.Types.ShuttleInterest, module ReExport) where

import Data.Aeson
import qualified Data.Time
import qualified Data.Time.Calendar
import qualified Data.Time.LocalTime
import Domain.Types.Extra.ShuttleInterest as ReExport
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.PassOrganization
import qualified Domain.Types.Person
import qualified Domain.Types.ServiceTierType
import qualified Kernel.Beam.Lib.UtilsTH
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Kernel.Utils.TH
import qualified Tools.Beam.UtilsTH

data ShuttleInterest = ShuttleInterest
  { companyDomain :: Kernel.Prelude.Text,
    createdAt :: Data.Time.UTCTime,
    daysOfWeek :: [Data.Time.Calendar.DayOfWeek],
    dropAccuracyMeters :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    dropAddress :: Kernel.Prelude.Text,
    dropLat :: Kernel.Prelude.Double,
    dropLocationSource :: Kernel.Prelude.Maybe Domain.Types.ShuttleInterest.ShuttleLocationSource,
    dropLon :: Kernel.Prelude.Double,
    dropTime :: Kernel.Prelude.Maybe Data.Time.LocalTime.TimeOfDay,
    eveningOpsRouteId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    eveningOpsStopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    eveningRouteId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    eveningStopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    eveningTripId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    morningOpsRouteId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    morningOpsStopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    morningRouteId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    morningStopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    morningTripId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    passOrganizationId :: Kernel.Types.Id.Id Domain.Types.PassOrganization.PassOrganization,
    pausedFrom :: Kernel.Prelude.Maybe Data.Time.Day,
    pausedUntil :: Kernel.Prelude.Maybe Data.Time.Day,
    personId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    pickupAccuracyMeters :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    pickupAddress :: Kernel.Prelude.Text,
    pickupLat :: Kernel.Prelude.Double,
    pickupLocationSource :: Kernel.Prelude.Maybe Domain.Types.ShuttleInterest.ShuttleLocationSource,
    pickupLon :: Kernel.Prelude.Double,
    pickupTime :: Kernel.Prelude.Maybe Data.Time.LocalTime.TimeOfDay,
    previousForm :: Kernel.Prelude.Maybe Data.Aeson.Value,
    startDate :: Kernel.Prelude.Maybe Data.Time.Day,
    stopCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    stopLat :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    stopLon :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    stopName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    stopRequestType :: Kernel.Prelude.Maybe Domain.Types.ShuttleInterest.ShuttleStopRequestType,
    stopReviewNote :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    stopReviewedAt :: Kernel.Prelude.Maybe Data.Time.UTCTime,
    stopStatus :: Kernel.Prelude.Maybe Domain.Types.ShuttleInterest.ShuttleStopStatus,
    tripType :: Domain.Types.ShuttleInterest.ShuttleTripType,
    updatedAt :: Data.Time.UTCTime,
    vehiclePreference :: Kernel.Prelude.Maybe Domain.Types.ServiceTierType.ServiceTierType
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data ShuttleLocationSource
  = GPS
  | MANUAL
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

data ShuttleStopRequestType
  = GIMS_STOP
  | CUSTOM_LOCATION
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

data ShuttleStopStatus
  = PENDING_APPROVAL
  | APPROVED
  | REJECTED
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

data ShuttleTripType
  = TO_OFFICE
  | TO_HOME
  | ROUND_TRIP
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnum ''ShuttleTripType)

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnum ''ShuttleLocationSource)

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnum ''ShuttleStopStatus)

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnum ''ShuttleStopRequestType)

$(Kernel.Utils.TH.mkHttpInstancesForEnum ''ShuttleStopStatus)
