{-
 Copyright 2022-23, Juspay India Pvt Ltd
 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program
 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of
 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE InstanceSigs #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module IssueManagement.Common (module IssueManagement.Common, module Domain.Types.VehicleVariant) where

import qualified AWS.S3 as S3
import Data.Aeson
import qualified Data.ByteString.Lazy as BSL
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as DT
import qualified Data.Vector as V
import qualified Database.Beam as B
import Database.Beam.Backend
import Database.Beam.Postgres
import Database.PostgreSQL.Simple.FromField hiding (name)
import Domain.Types.VehicleVariant
import EulerHS.Prelude hiding (any, elem, id, map, state)
import Kernel.Beam.Lib.UtilsTH (mkBeamInstancesForEnum, mkBeamInstancesForEnumAndList)
import Kernel.External.Encryption
import Kernel.External.Types
import Kernel.Prelude
import Kernel.Types.Beckn.Context as Context
import Kernel.Types.Common hiding (id)
import Kernel.Types.Id (Id, ShortId)
import Kernel.Utils.TH (mkHttpInstancesForEnum)
import Sequelize.SQLObject (SQLObject (..), ToSQLObject (convertToSQLObject))
import Servant hiding (Summary)
import qualified Text.Show

data Identifier = CUSTOMER | DRIVER | IGM
  deriving (Generic, Read, Eq)

instance Show Identifier where
  show CUSTOMER = "Customer"
  show DRIVER = "Driver"
  show IGM = "Igm"

data Ride = Ride
  { id :: Id Ride,
    shortId :: ShortId Ride,
    merchantOperatingCityId :: Id MerchantOperatingCity,
    createdAt :: UTCTime,
    counterPartyRideId :: Maybe Text,
    merchantId :: Id Merchant,
    driverId :: Maybe (Id Person),
    -- | "Airport Pickup", "Airport Drop" or "Airport" when the ride starts or
    -- ends at an airport; sent as the ticket's "Airport Type" field.
    airportType :: Maybe Text,
    isScheduled :: Maybe Bool,
    -- | Intercity, rental, airport or scheduled ride. The city may keep a
    -- separate Xyne channel for tickets about these.
    isSpecialRide :: Bool
  }

-- | What a ticket takes from a booking that has no ride yet (a scheduled
-- booking waiting for a driver).
data BookingTicketInfo = BookingTicketInfo
  { id :: Id Booking,
    merchantOperatingCityId :: Id MerchantOperatingCity,
    airportType :: Maybe Text,
    isScheduled :: Bool,
    isSpecialRide :: Bool
  }

data Booking = Booking
  { id :: Id Booking,
    bapId :: Maybe Text,
    bapUri :: Maybe BaseUrl,
    bppId :: Maybe Text,
    bppUri :: Maybe BaseUrl,
    quoteId :: Maybe (Id Quote),
    providerId :: Id Merchant,
    merchantOperatingCityId :: Id MerchantOperatingCity
  }

data Quote = Quote

data MerchantOperatingCity = MerchantOperatingCity
  { id :: Id MerchantOperatingCity,
    merchantId :: Id Merchant,
    merchantShortId :: ShortId Merchant,
    city :: Context.City
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data VehicleCategory = METRO | BUS | SUBWAY
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema, Eq)

data FRFSTicketBookingStatus = FRFS_NEW | FRFS_CONFIRMED | FRFS_CANCELLED | FRFS_FAILED
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema, Eq)

data FRFSTicketBooking = FRFSTicketBooking
  { id :: Id FRFSTicketBooking,
    merchantOperatingCityId :: Id MerchantOperatingCity,
    merchantId :: Id Merchant,
    riderId :: Id Person,
    fromStationCode :: Text,
    toStationCode :: Text,
    vehicleType :: VehicleCategory,
    price :: Price,
    quantity :: Int,
    status :: FRFSTicketBookingStatus,
    createdAt :: UTCTime,
    updatedAt :: UTCTime,
    stationsJson :: Text
  }

data Station = Station
  { code :: Text,
    name :: Text,
    lat :: Maybe Double,
    lon :: Maybe Double
  }

data PersonE e = Person
  { id :: Id Person,
    language :: Maybe Language,
    firstName :: Maybe Text,
    middleName :: Maybe Text,
    lastName :: Maybe Text,
    mobileNumber :: Maybe (EncryptedHashedField e Text),
    merchantOperatingCityId :: Id MerchantOperatingCity,
    merchantId :: Id Merchant,
    blocked :: Maybe Bool
  }
  deriving (Generic)

type Person = PersonE 'AsEncrypted

type DecryptedPerson = PersonE 'AsUnencrypted

instance EncryptedItem Person where
  type Unencrypted Person = (DecryptedPerson, HashSalt)
  encryptItem (Person {..}, salt) = do
    mobileNumber_ <- encryptItem $ (,salt) <$> mobileNumber
    return Person {mobileNumber = mobileNumber_, ..}
  decryptItem Person {..} = do
    mobileNumber_ <- fmap fst <$> decryptItem mobileNumber
    return (Person {mobileNumber = mobileNumber_, ..}, "")

instance EncryptedItem' Person where
  type UnencryptedItem Person = DecryptedPerson
  toUnencrypted a salt = (a, salt)
  fromUnencrypted = fst

data Merchant = Merchant
  { id :: Id Merchant,
    shortId :: ShortId Merchant,
    subscriberId :: ShortId Subscriber
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data Subscriber = Subscriber {} deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data RideT

data Driver

data User

data LocationAPIEntity = LocationAPIEntity
  { lat :: Double,
    lon :: Double,
    street :: Maybe Text,
    city :: Maybe Text,
    state :: Maybe Text,
    country :: Maybe Text,
    building :: Maybe Text,
    areaCode :: Maybe Text,
    area :: Maybe Text
  }
  deriving (Generic, ToJSON)

data RideStatus = R_NEW | R_INPROGRESS | R_COMPLETED | R_CANCELLED | R_UPCOMING
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

$(mkBeamInstancesForEnumAndList ''RideStatus)

data BookingStatus = UPCOMING | UPCOMING_6HRS | ONGOING | ONGOING_6HRS | COMPLETED | CANCELLED
  deriving stock (Show, Read, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, ToParamSchema)

instance FromHttpApiData BookingStatus where
  parseUrlPiece = parseHeader . DT.encodeUtf8
  parseQueryParam = parseUrlPiece
  parseHeader = left T.pack . eitherDecode . BSL.fromStrict

instance ToHttpApiData BookingStatus where
  toUrlPiece = DT.decodeUtf8 . toHeader
  toQueryParam = toUrlPiece
  toHeader = BSL.toStrict . encode

data RideInfoRes = RideInfoRes
  { customerName :: Maybe Text,
    customerPhoneNo :: Text,
    customerPickupLocation :: LocationAPIEntity,
    customerDropLocation :: Maybe LocationAPIEntity,
    driverName :: Text,
    driverPhoneNo :: Maybe Text,
    vehicleNo :: Text,
    vehicleVariant :: Maybe VehicleVariant,
    vehicleServiceTierName :: Maybe Text,
    actualFare :: Maybe Money,
    bookingStatus :: Maybe BookingStatus,
    rideStatus :: RideStatus,
    -- | Trip type label for tickets (OneWay, Rental, InterCity, ...).
    rideType :: Maybe Text,
    merchantOperatingCityId :: Maybe Text,
    estimatedDistance :: Maybe HighPrecMeters,
    chargeableDistance :: Maybe HighPrecMeters,
    estimatedFare :: HighPrecMoney,
    computedPrice :: Maybe HighPrecMoney,
    fareBreakup :: [FareBreakup],
    fareBreakdown :: Maybe FareBreakdown,
    fareLabels :: Map.Map Text Text,
    estimateFareBreakup :: [EstimateFareBreakup],
    rideCreatedAt :: UTCTime,
    driverArrivalTime :: Maybe UTCTime,
    rideStartTime :: Maybe UTCTime,
    mobileCountryCode :: Maybe Text
  }

data IssueStatus = OPEN | PENDING_INTERNAL | PENDING_EXTERNAL | RESOLVED | CLOSED | REOPENED | NOT_APPLICABLE | IN_PROGRESS
  deriving (Show, Eq, Ord, Read, Generic, ToSchema, FromJSON, ToJSON, ToParamSchema, Bounded, Enum)

-- | The customer's reaction to a post-resolution satisfaction prompt.
-- ACCEPT  : customer confirms the issue is resolved (drives transition to CLOSED).
-- ESCALATE: customer is not satisfied (drives the reopen-prompt branch / REOPENED).
data CustomerResponse
  = ACCEPT
  | ESCALATE
  deriving (Eq, Show, Ord, Read, Generic, ToSchema, FromJSON, ToJSON, ToParamSchema)

instance FromHttpApiData CustomerResponse where
  parseUrlPiece "accept" = pure ACCEPT
  parseUrlPiece "escalate" = pure ESCALATE
  parseUrlPiece _ = Left "Unable to parse customer response"

instance ToHttpApiData CustomerResponse where
  toUrlPiece ACCEPT = "accept"
  toUrlPiece ESCALATE = "escalate"

data FareBreakup = FareBreakup
  { amount :: Price,
    description :: Text,
    entityId :: Text,
    entityType :: FareBreakupEntityType
  }
  deriving (Generic, Show, FromJSON, ToJSON)

data FareBreakdown = FareBreakdown
  { items :: [FareBreakdownItem],
    estimatedTotal :: HighPrecMoney,
    finalTotal :: Maybe HighPrecMoney,
    currency :: Currency,
    estimatedDistance :: Maybe HighPrecMeters,
    finalDistance :: Maybe HighPrecMeters
  }
  deriving (Generic, Show, FromJSON, ToJSON)

data FareBreakdownItem = FareBreakdownItem
  { code :: Text,
    estimated :: Maybe HighPrecMoney,
    final :: Maybe HighPrecMoney
  }
  deriving (Generic, Show, FromJSON, ToJSON)

data EstimateFareBreakup = EstimateFareBreakup
  { title :: Text,
    amount :: HighPrecMoney
  }
  deriving (Generic, Show, FromJSON, ToJSON)

data FareBreakupEntityType = BOOKING_UPDATE_REQUEST | BOOKING | RIDE | INITIAL_BOOKING | ESTIMATE | QUOTE
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON)

$(mkBeamInstancesForEnumAndList ''VehicleVariant)
$(mkBeamInstancesForEnum ''IssueStatus)
$(mkHttpInstancesForEnum ''IssueStatus)
$(mkBeamInstancesForEnum ''CustomerResponse)

data IssueFlowType = ON_US | OFF_US
  deriving (Show, Read, Generic, Eq, Ord, ToJSON, FromJSON, ToSchema)

$(mkBeamInstancesForEnum ''IssueFlowType)

data ChatType = IssueMessage | IssueOption | MediaFile | IssueDescription
  deriving (Generic, FromJSON, ToSchema, ToJSON, Show, Read, Eq, Ord)

data Sender = USER | BOT
  deriving (Show, Generic, Read, Eq, Ord, ToJSON, FromJSON, ToSchema)

data MessageType = Text | Audio | Image
  deriving (Show, Generic, Read, Eq, Ord, ToJSON, FromJSON, ToSchema)

data Chat = Chat
  { chatType :: ChatType,
    chatId :: Text,
    timestamp :: UTCTime
  }
  deriving (Show, Generic, Read, Eq, Ord, ToJSON, FromJSON, ToSchema)

instance HasSqlValueSyntax be Value => HasSqlValueSyntax be Chat where
  sqlValueSyntax = sqlValueSyntax . toJSON

instance FromField Chat where
  fromField = fromFieldEnum

instance FromField [Chat] where
  fromField f mbValue = V.toList <$> fromField f mbValue

instance (HasSqlValueSyntax be (V.Vector Text)) => HasSqlValueSyntax be [Chat] where
  sqlValueSyntax batchList =
    let x = (show <$> batchList :: [Text])
     in sqlValueSyntax (V.fromList x)

instance BeamSqlBackend be => B.HasSqlEqualityCheck be [Chat]

instance FromBackendRow Postgres [Chat]

instance {-# OVERLAPPING #-} ToSQLObject Chat where
  convertToSQLObject = SQLObjectValue . show

data ChatDetail = ChatDetail
  { timestamp :: UTCTime,
    content :: Maybe Text,
    title :: Maybe Text,
    actionText :: Maybe Text,
    id :: Text,
    chatType :: MessageType,
    sender :: Sender,
    label :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data MerchantConfig = MerchantConfig
  { mediaFileSizeUpperLimit :: Int,
    mediaFileUrlPattern :: Text,
    dashboardMediaFileUrlPattern :: Maybe Text,
    kaptureDisposition :: Text,
    kaptureQueue :: Text,
    kaptureQueueForIgm :: Maybe Text,
    kaptureQueueForSos :: Maybe Text,
    counterPartyUrl :: BaseUrl,
    counterPartyApiKey :: Text,
    sensitiveWords :: Maybe [Text],
    sensitiveWordsForExactMatch :: Maybe [Text]
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

allLanguages :: [Language]
allLanguages = [minBound .. maxBound]

data IssueListType = ISSUES_ONGOING | ISSUES_COMPLETED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, ToParamSchema)

instance FromHttpApiData IssueListType where
  parseUrlPiece "ONGOING" = Right ISSUES_ONGOING
  parseUrlPiece "COMPLETED" = Right ISSUES_COMPLETED
  parseUrlPiece _ = Left "Invalid IssueListType. Expected ONGOING or COMPLETED"

instance ToHttpApiData IssueListType where
  toUrlPiece ISSUES_ONGOING = "ONGOING"
  toUrlPiece ISSUES_COMPLETED = "COMPLETED"

data IssueReportType = AC_RELATED_ISSUE | DRIVER_TOLL_RELATED_ISSUE | SYNC_BOOKING | EXTRA_FARE_MITIGATION | DRUNK_AND_DRIVE_VIOLATION | UNHYGIENIC_VEHICLE | VEHICLE_UNSAFE
  deriving stock (Show, Eq, Generic, Enum, Bounded)
  deriving anyclass (ToJSON, FromJSON, ToSchema, ToParamSchema)

data MandatoryUploads = MandatoryUploads
  { fileType :: S3.FileType,
    limit :: Int
  }
  deriving (Show, Generic, Read, Eq, Ord, ToJSON, FromJSON, ToSchema)

instance HasSqlValueSyntax be Value => HasSqlValueSyntax be MandatoryUploads where
  sqlValueSyntax = sqlValueSyntax . toJSON

instance FromField MandatoryUploads where
  fromField = fromFieldEnum

instance FromField [MandatoryUploads] where
  fromField f mbValue = V.toList <$> fromField f mbValue

instance (HasSqlValueSyntax be (V.Vector Text)) => HasSqlValueSyntax be [MandatoryUploads] where
  sqlValueSyntax batchList =
    let x = (show <$> batchList :: [Text])
     in sqlValueSyntax (V.fromList x)

instance BeamSqlBackend be => B.HasSqlEqualityCheck be [MandatoryUploads]

instance FromBackendRow Postgres [MandatoryUploads]

instance {-# OVERLAPPING #-} ToSQLObject MandatoryUploads where
  convertToSQLObject = SQLObjectValue . show

data KaptureConfig = KaptureConfig
  { queue :: Text,
    sosQueue :: Maybe Text,
    l0FeedbackQueue :: Maybe Text,
    disposition :: Text,
    deleteAccountCategory :: Maybe Text
  }
  deriving stock (Eq, Show, Generic, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

fromFieldKaptureConfig ::
  Field ->
  Maybe ByteString ->
  Conversion KaptureConfig
fromFieldKaptureConfig f mbValue = do
  value <- fromField f mbValue
  case fromJSON value of
    Success a -> pure a
    _ -> returnError ConversionFailed f "Conversion failed"

instance FromField KaptureConfig where
  fromField = fromFieldKaptureConfig

instance HasSqlValueSyntax be Value => HasSqlValueSyntax be KaptureConfig where
  sqlValueSyntax = sqlValueSyntax . toJSON

instance BeamSqlBackend be => B.HasSqlEqualityCheck be KaptureConfig

instance FromBackendRow Postgres KaptureConfig

instance {-# OVERLAPPING #-} ToSQLObject KaptureConfig where
  convertToSQLObject = SQLObjectValue . show . encode

data Translation = Translation
  { language :: Language,
    translation :: Text
  }
  deriving stock (Eq, Show, Generic, Read, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CxAgentDetails = CxAgentDetails
  { agentName :: Text,
    agentMobileNumber :: Text
  }
  deriving (Show, Generic, Read, Eq, Ord, ToJSON, FromJSON, ToSchema)

-- | Payload sent to a rider (or driver) when the dashboard operator posts
-- a live-chat message on an issue. Carried out-of-band of the main API as
-- an FCM data-notification by rider-app `Tools.Notifications.notifyOnIssueChatMessage`.
data ChatNotifPayload = ChatNotifPayload
  { issueReportId :: Text,
    messageId :: Text,
    senderType :: Text,
    snippet :: Text,
    -- | Set on a status-update notification; the sender reads that status push's text by it.
    status :: Maybe IssueStatus,
    hasMedia :: Bool,
    timestamp :: UTCTime
  }
  deriving (Show, Generic, Eq, ToJSON, FromJSON, ToSchema)

instance HasSqlValueSyntax be Value => HasSqlValueSyntax be CxAgentDetails where
  sqlValueSyntax = sqlValueSyntax . toJSON

instance FromField CxAgentDetails where
  fromField = fromFieldEnum

instance FromField [CxAgentDetails] where
  fromField f mbValue = V.toList <$> fromField f mbValue

instance (HasSqlValueSyntax be (V.Vector Text)) => HasSqlValueSyntax be [CxAgentDetails] where
  sqlValueSyntax batchList =
    let x = (show <$> batchList :: [Text])
     in sqlValueSyntax (V.fromList x)

instance BeamSqlBackend be => B.HasSqlEqualityCheck be [CxAgentDetails]

instance FromBackendRow Postgres [CxAgentDetails]

instance {-# OVERLAPPING #-} ToSQLObject CxAgentDetails where
  convertToSQLObject = SQLObjectValue . show

$(mkHttpInstancesForEnum ''IssueReportType)

containsSensitiveWords :: Maybe [Text] -> Maybe [Text] -> Maybe Text -> Bool
containsSensitiveWords mbSensitiveWords mbSensitiveWordsForExactMatch mbText =
  let sensitiveWords = fromMaybe [] mbSensitiveWords
      sensitiveWordsForExactMatch = fromMaybe [] mbSensitiveWordsForExactMatch
   in maybe False (checkSensitiveWords sensitiveWords sensitiveWordsForExactMatch) mbText

checkSensitiveWords :: [Text] -> [Text] -> Text -> Bool
checkSensitiveWords sensitiveWords sensitiveWordsForExactMatch inputText =
  let loweredText = T.toLower inputText
      textWords = filter (not . T.null) $ T.words (replacePunctuation loweredText)
   in not (T.null inputText) && (any (\word -> T.toLower word `T.isInfixOf` loweredText) sensitiveWords || any (\word -> T.toLower word `elem` map T.toLower textWords) sensitiveWordsForExactMatch)
  where
    replacePunctuation :: T.Text -> T.Text
    replacePunctuation = T.map replaceChar
      where
        replaceChar c
          | c `elem` ['?', '.', ',', '/'] = ' '
          | otherwise = c
