-- | Details of a picnic journey application (Assam SOP "Picnic Journeys by Road"). Last names,
-- ages, genders and the end date are 'Maybe' so that a draft can be saved part-filled: 'checkForm'
-- requires them.
module Lib.Permit.Picnic.Types where

import qualified Data.Aeson as A
import Data.Map.Strict (Map)
import Data.Time (Day)
import Kernel.Prelude

data PicnicVehicleCategory
  = CAR
  | SUV_VAN
  | TRAVELLER
  | BUS
  | GOODS
  | TRUCK
  | TRACTOR
  | TRAILER
  deriving (Show, Read, Eq, Ord, Generic, ToJSON, FromJSON, ToSchema)

instance A.ToJSONKey PicnicVehicleCategory where
  toJSONKey = A.genericToJSONKey A.defaultJSONKeyOptions

instance A.FromJSONKey PicnicVehicleCategory where
  fromJSONKey = A.genericFromJSONKey A.defaultJSONKeyOptions

data PicnicVehicleUsage = PRIVATE_USE | HIRED
  deriving (Show, Read, Eq, Ord, Generic, ToJSON, FromJSON, ToSchema)

data PicnicGender = MALE | FEMALE | OTHER
  deriving (Show, Read, Eq, Ord, Generic, ToJSON, FromJSON, ToSchema)

-- | The handyman.
data PicnicPerson = PicnicPerson
  { firstName :: Text,
    lastName :: Maybe Text,
    age :: Maybe Int,
    gender :: Maybe PicnicGender
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON, ToSchema)

data PicnicVehicle = PicnicVehicle
  { registrationNo :: Text,
    category :: PicnicVehicleCategory,
    usage :: PicnicVehicleUsage,
    seatingCapacity :: Int,
    ownerFirstName :: Text,
    ownerLastName :: Maybe Text,
    ownerMobileNumber :: Text,
    fitnessRequired :: Bool,
    permitRequired :: Bool,
    speedLimiterRequired :: Bool
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON, ToSchema)

data PicnicChallans = PicnicChallans
  { onRecord :: Int,
    unpaid :: Int,
    -- | Optional: rupees owed on the unpaid challans.
    unpaidAmount :: Maybe Int
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON, ToSchema)

-- | Licence validity is not repeated here: it is the valid-until date of the
-- driving licence document.
data PicnicDriver = PicnicDriver
  { firstName :: Text,
    lastName :: Maybe Text,
    mobileNumber :: Text,
    licenceNo :: Text,
    licenceClass :: Text,
    licenceClassCovers :: Bool,
    suspended :: Bool,
    recentConviction :: Bool,
    medicallyFit :: Bool,
    knowsRoute :: Bool
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON, ToSchema)

data PicnicPlace = PicnicPlace
  { lat :: Double,
    lon :: Double
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON, ToSchema)

-- | Someone not travelling, for the police or a hospital to call.
data PicnicEmergencyContact = PicnicEmergencyContact
  { name :: Text,
    mobileNumber :: Text
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON, ToSchema)

-- | 'departureTime' and 'returnTime' are "HH:MM" in Indian Standard Time, and apply on every
-- day from 'travelDate' to the end date. The group leader is one of the adults.
data PicnicDetails = PicnicDetails
  { leaderFirstName :: Text,
    leaderLastName :: Maybe Text,
    leaderAge :: Maybe Int,
    leaderGender :: Maybe PicnicGender,
    travelDate :: Day,
    -- | The last day of the trip: the travel date itself for a one-day trip.
    endDate :: Maybe Day,
    departureTime :: Text,
    returnTime :: Text,
    startPoint :: Text,
    destinationDistrict :: Text,
    spot :: Text,
    routeOut :: Maybe Text,
    routeBack :: Maybe Text,
    driveMinutes :: Int,
    vehicle :: PicnicVehicle,
    challans :: PicnicChallans,
    driver :: PicnicDriver,
    handyman :: Maybe PicnicPerson,
    adults :: Int,
    children :: Int,
    emergencyContact :: Maybe PicnicEmergencyContact,
    startLocation :: Maybe PicnicPlace,
    spotLocation :: Maybe PicnicPlace
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON, ToSchema)

-- | The last day of the trip.
lastDay :: PicnicDetails -> Day
lastDay details = fromMaybe details.travelDate details.endDate

data EmergencyContactInfo = EmergencyContactInfo
  { label :: Text,
    number :: Text
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON, ToSchema)

-- | The limits a form needs to point out a broken rule while it is being filled in.
-- The server still applies every rule itself.
data PicnicLimits = PicnicLimits
  { earliestTravelDate :: Day,
    latestTravelDate :: Day,
    -- | Departure must not be before this instant: the earliest travel date at the earliest departure time.
    earliestDepartureAt :: UTCTime,
    earliestDepartureTime :: Text,
    -- | Latest time to be home on the travel date asked about.
    latestReturnTime :: Maybe Text,
    standardDriveMinutes :: Int,
    maxDriveMinutes :: Int,
    -- | This many challans on record, or more, blocks approval.
    blockingChallanCount :: Int,
    excludedVehicleCategories :: [PicnicVehicleCategory],
    -- | Whether the driver and any handyman count against the seats.
    crewTakesSeats :: Bool,
    leadTimeDays :: Int,
    maxAdvanceMonths :: Int,
    returnByTime :: Text,
    maxPassengers :: Int,
    -- | The most days a trip can last, counting the first and last day, where a rule limits it.
    maxTripDays :: Maybe Int,
    requireZeroUnpaidChallans :: Bool,
    licenceClasses :: [Text],
    licenceClassesByCategory :: Map PicnicVehicleCategory [Text],
    emergencyContacts :: [EmergencyContactInfo]
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON, ToSchema)
