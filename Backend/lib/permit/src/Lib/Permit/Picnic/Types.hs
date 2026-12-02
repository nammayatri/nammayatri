-- | Details of a picnic journey application (Assam SOP "Picnic Journeys by Road").
--
-- Applications saved before names were split hold whole names, and no ages or genders.
-- The 'FromJSON' instances here read both shapes; only the new one is ever written. Last
-- names, ages, genders and the end date are 'Maybe' only for those: 'checkForm' requires them.
-- An application saved before end dates existed is a one-day trip.
module Lib.Permit.Picnic.Types where

import Data.Aeson ((.:), (.:?))
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import Data.Map.Strict (Map)
import qualified Data.Text as T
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

-- | A passenger or the handyman.
data PicnicPerson = PicnicPerson
  { firstName :: Text,
    lastName :: Maybe Text,
    age :: Maybe Int,
    gender :: Maybe PicnicGender
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON, ToSchema)

-- | Splits a whole name at its last space. A single word has no last name.
splitName :: Text -> (Text, Maybe Text)
splitName whole = case T.breakOnEnd " " (T.strip whole) of
  ("", single) -> (single, Nothing)
  (before, final) -> (T.strip before, Just final)

personFromName :: Text -> PicnicPerson
personFromName whole =
  let (firstName, lastName) = splitName whole
   in PicnicPerson {age = Nothing, gender = Nothing, ..}

-- | Whether an object was saved in the old shape: it has the old key and not the new one.
isOldShape :: A.Key -> A.Key -> A.Object -> Bool
isOldShape oldKey newKey o = KM.member oldKey o && not (KM.member newKey o)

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
  deriving (Show, Eq, Generic, ToJSON, ToSchema)

instance FromJSON PicnicVehicle where
  parseJSON = A.withObject "PicnicVehicle" $ \o -> do
    registrationNo <- o .: "registrationNo"
    category <- o .: "category"
    usage <- o .: "usage"
    seatingCapacity <- o .: "seatingCapacity"
    (ownerFirstName, ownerLastName) <-
      if isOldShape "ownerName" "ownerFirstName" o
        then splitName <$> o .: "ownerName"
        else (,) <$> o .: "ownerFirstName" <*> o .:? "ownerLastName"
    ownerMobileNumber <- o .: "ownerMobileNumber"
    fitnessRequired <- o .: "fitnessRequired"
    permitRequired <- o .: "permitRequired"
    speedLimiterRequired <- o .: "speedLimiterRequired"
    pure PicnicVehicle {..}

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
  deriving (Show, Eq, Generic, ToJSON, ToSchema)

instance FromJSON PicnicDriver where
  parseJSON = A.withObject "PicnicDriver" $ \o -> do
    (firstName, lastName) <-
      if isOldShape "name" "firstName" o
        then splitName <$> o .: "name"
        else (,) <$> o .: "firstName" <*> o .:? "lastName"
    mobileNumber <- o .: "mobileNumber"
    licenceNo <- o .: "licenceNo"
    licenceClass <- o .: "licenceClass"
    licenceClassCovers <- o .: "licenceClassCovers"
    suspended <- o .: "suspended"
    recentConviction <- o .: "recentConviction"
    medicallyFit <- o .: "medicallyFit"
    knowsRoute <- o .: "knowsRoute"
    pure PicnicDriver {..}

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
-- day from 'travelDate' to the end date.
data PicnicDetails = PicnicDetails
  { leaderFirstName :: Text,
    leaderLastName :: Maybe Text,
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
    passengers :: [PicnicPerson],
    emergencyContact :: Maybe PicnicEmergencyContact,
    startLocation :: Maybe PicnicPlace,
    spotLocation :: Maybe PicnicPlace
  }
  deriving (Show, Eq, Generic, ToJSON, ToSchema)

instance FromJSON PicnicDetails where
  parseJSON = A.withObject "PicnicDetails" $ \o -> do
    let oldShape = isOldShape "leaderName" "leaderFirstName" o
    (leaderFirstName, leaderLastName) <-
      if oldShape
        then splitName <$> o .: "leaderName"
        else (,) <$> o .: "leaderFirstName" <*> o .:? "leaderLastName"
    travelDate <- o .: "travelDate"
    endDate <- o .:? "endDate"
    departureTime <- o .: "departureTime"
    returnTime <- o .: "returnTime"
    startPoint <- o .: "startPoint"
    destinationDistrict <- o .: "destinationDistrict"
    spot <- o .: "spot"
    routeOut <- o .:? "routeOut"
    routeBack <- o .:? "routeBack"
    driveMinutes <- o .: "driveMinutes"
    vehicle <- o .: "vehicle"
    challans <- o .: "challans"
    driver <- o .: "driver"
    handyman <- if oldShape then fmap personFromName <$> o .:? "handymanName" else o .:? "handyman"
    passengers <- if oldShape then map personFromName <$> o .: "passengerNames" else o .: "passengers"
    emergencyContact <- o .:? "emergencyContact"
    startLocation <- o .:? "startLocation"
    spotLocation <- o .:? "spotLocation"
    pure PicnicDetails {..}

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
