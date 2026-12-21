module Domain.Types.Alert.AlertRequestData where

import Data.Aeson
import Data.Text
import Domain.Types.Alert.AlertEntityType (AlertEntityType)
import Domain.Types.Alert.OnboardingAlertAction (OnboardingAlertAction)
import Domain.Types.Alert.VehicleViolation (VehicleViolationType, ViolationSource)
import Kernel.Beam.Lib.UtilsTH (mkBeamInstancesForEnumAndList)
import Kernel.External.Maps.Types
import Kernel.Prelude
import Kernel.Types.Common
import Kernel.Utils.TH (mkFromHttpInstanceForEnum)

data AlertRequestData
  = EndRide EndRideData
  | OverSpeeding OverSpeedingData
  | Stopped StoppedData
  | SkippedWaitingStop SkippedWaitingStopData
  | MissedStop MissedStopData
  | WrongStartStop WrongStartStopData
  | RouteDeviation RouteDeviationData
  | OppositeDirection OppositeDirectionData
  | TripNotStarted TripNotStartedData
  | SafetyCheck SafetyCheckData
  | RideStopReached RideStopReachedData
  | FareConfigUpdated ConfigAlertData
  | OperatingCityCreated ConfigAlertData
  | Onboarding OnboardingAlertData
  | VehicleViolation VehicleViolationData
  | ParkingDuty ParkingDutyData
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema)

data EndRideData = EndRideData
  { driverMobileNumber :: Maybe Text,
    driverName :: Text,
    lat :: Double,
    lon :: Double,
    tripCode :: Maybe Text,
    tripTransactionId :: Text,
    vehicleRegistrationNumber :: Text,
    distance :: Maybe HighPrecMeters
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema, Eq, Ord, Read)

data OverSpeedingData = OverSpeedingData {driverMobileNumber :: Maybe Text, driverName :: Text, location :: LatLong, speed :: Double}
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema)

data StoppedData = StoppedData
  { driverMobileNumber :: Maybe Text,
    driverName :: Text,
    location :: LatLong
  }
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema)

data SkippedWaitingStopData = SkippedWaitingStopData
  { driverMobileNumber :: Maybe Text,
    driverName :: Text,
    location :: LatLong,
    stopName :: Text
  }
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema)

data MissedStopData = MissedStopData
  { driverMobileNumber :: Maybe Text,
    driverName :: Text,
    location :: LatLong,
    stopName :: Text
  }
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema)

data WrongStartStopData = WrongStartStopData
  { driverMobileNumber :: Maybe Text,
    driverName :: Text,
    location :: LatLong,
    stopName :: Text,
    distance :: Maybe HighPrecMeters
  }
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema)

data RouteDeviationData = RouteDeviationData
  { driverMobileNumber :: Maybe Text,
    driverName :: Text,
    location :: LatLong,
    distance :: Double
  }
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema)

data OppositeDirectionData = OppositeDirectionData
  { driverMobileNumber :: Maybe Text,
    driverName :: Text,
    location :: LatLong
  }
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema)

data TripNotStartedData = TripNotStartedData
  { driverMobileNumber :: Maybe Text,
    driverName :: Text,
    location :: LatLong
  }
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema)

data SafetyCheckData = SafetyCheckData
  { driverMobileNumber :: Maybe Text,
    driverName :: Text,
    location :: LatLong
  }
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema)

data RideStopReachedData = RideStopReachedData
  { location :: LatLong,
    stopName :: Text,
    stopCode :: Text,
    stopIndex :: Int,
    reachedAt :: UTCTime
  }
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema)

data ConfigAlertData = ConfigAlertData
  { entityType :: AlertEntityType,
    entityId :: Text,
    title :: Text,
    body :: Text
  }
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema)

data OnboardingAlertData = OnboardingAlertData
  { entityType :: AlertEntityType,
    entityId :: Text,
    action :: OnboardingAlertAction,
    title :: Text,
    body :: Text
  }
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema)

data VehicleViolationData = VehicleViolationData
  { ticketServiceId :: Maybe Text,
    violationType :: VehicleViolationType,
    fineAmount :: HighPrecMoney,
    currency :: Currency,
    location :: Maybe LatLong,
    mediaFileIds :: [Text],
    source :: ViolationSource,
    ticketBookingServiceId :: Maybe Text,
    stayPaid :: Bool,
    vehicleType :: Maybe Text
  }
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema)

-- | A marshal's duty in one zone of a parking place for one shift; the attendance is the check-in and check-out on it.
data ParkingDutyData = ParkingDutyData
  { ticketServiceId :: Text,
    shiftStart :: UTCTime,
    shiftEnd :: UTCTime,
    checkInAt :: Maybe UTCTime,
    checkInLocation :: Maybe LatLong,
    checkInMediaFileId :: Maybe Text,
    checkOutAt :: Maybe UTCTime,
    checkOutLocation :: Maybe LatLong
  }
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema)

$(mkBeamInstancesForEnumAndList ''AlertRequestData)

$(mkFromHttpInstanceForEnum ''AlertRequestData)
