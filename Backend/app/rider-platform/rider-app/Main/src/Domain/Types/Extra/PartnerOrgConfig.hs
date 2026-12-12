{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE DerivingVia #-}

module Domain.Types.Extra.PartnerOrgConfig where

import Data.Aeson
import qualified Data.Aeson as A
import Data.Char (isDigit)
import qualified Data.HashMap.Strict as HMS
import qualified Data.Text as T
import EulerHS.Prelude ((+||), (||+))
import Kernel.Beam.Lib.UtilsTH (mkBeamInstancesForEnumAndList)
import Kernel.Prelude
import Kernel.Sms.Config (SmsSessionConfig)
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.SlidingWindowLimiter (APIRateLimitOptions)
import Kernel.Utils.Common
import Kernel.Utils.GenericPretty
import Tools.Error

-- Extra code goes here --

data ConfigType
  = REGISTRATION
  | RATE_LIMIT
  | TICKET_SMS
  | BPP_STATUS_CALL
  | WALLET_CLASS_NAME
  | WALLET_QR_TYPE
  | FLEET_SYNC
  | OFFER_ENROLLMENT
  deriving (Generic, Eq, Ord, Read, Show, ToSchema, ToParamSchema, ToJSON, FromJSON)
  deriving (PrettyShow) via Showable ConfigType

$(mkBeamInstancesForEnumAndList ''ConfigType)

data PartnerOrganizationConfig
  = Registration RegistrationConfig
  | RateLimit RateLimitConfig
  | TicketSMS TicketSMSConfig
  | BPPStatusCall BPPStatusCallConfig
  | WalletClassName WalletClassNameConfig
  | WalletQRType WalletQRTypeConfig
  | FleetSync FleetSyncConfig
  | OfferEnrollment OfferEnrollmentConfig
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data RegistrationConfig = RegistrationConfig
  { fakeOtp :: Text,
    sessionConfig :: SmsSessionConfig
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

newtype RateLimitConfig = RateLimitConfig
  { rateLimitOptions :: APIRateLimitOptions
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

newtype WalletClassNameConfig = WalletClassNameConfig
  { className :: HMS.HashMap Text Text
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

newtype WalletQRTypeConfig = WalletQRTypeConfig
  { qrType :: HMS.HashMap Text Text
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data TicketSMSConfig = TicketSMSConfig
  { -- | Template for public url have variable:
    -- | 1. `{#FRFS_BOOKING_ID#}` as a placeholder for the booking id
    publicUrl :: Maybe Text,
    shortUrlExpiryInHours :: Maybe Int
  }
  deriving (Generic, Show, ToSchema)

instance FromJSON TicketSMSConfig where
  parseJSON = genericParseJSON optionsTicketSMSConfig

instance ToJSON TicketSMSConfig where
  toJSON = genericToJSON optionsTicketSMSConfig

optionsTicketSMSConfig :: A.Options
optionsTicketSMSConfig = defaultOptions {omitNothingFields = True}

newtype FleetSyncConfig = FleetSyncConfig
  { merchantOperatingCityId :: Text
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

newtype BPPStatusCallConfig = BPPStatusCallConfig
  { intervalInSec :: Int
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

-- | What a partner can do through the offer enrollment API. Fields that are Nothing take
-- the default in the matching getter below.
data OfferEnrollmentConfig = OfferEnrollmentConfig
  { enabled :: Bool,
    -- | True: every city that the partner's merchant operates. Then allowedCities is ignored.
    allCities :: Maybe Bool,
    allowedCities :: Maybe [Context.City],
    allowedOfferCodes :: [Text],
    allowedCountryCodes :: Maybe [Text],
    tagName :: Maybe Text,
    defaultValidityHours :: Maybe Int,
    maxValidityHours :: Maybe Int,
    maxBatchSize :: Maybe Int,
    allowAutoApply :: Maybe Bool,
    -- | False: only tag riders that exist.
    allowCreate :: Maybe Bool
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

enrollmentAllCities :: OfferEnrollmentConfig -> Bool
enrollmentAllCities cfg = fromMaybe False cfg.allCities

enrollmentAllowedCountryCodes :: OfferEnrollmentConfig -> [Text]
enrollmentAllowedCountryCodes cfg = fromMaybe ["+91"] cfg.allowedCountryCodes

enrollmentTagName :: OfferEnrollmentConfig -> Text
enrollmentTagName cfg = fromMaybe "partnerOffer" cfg.tagName

enrollmentDefaultValidityHours :: OfferEnrollmentConfig -> Int
enrollmentDefaultValidityHours cfg = fromMaybe 720 cfg.defaultValidityHours

enrollmentMaxValidityHours :: OfferEnrollmentConfig -> Int
enrollmentMaxValidityHours cfg = fromMaybe 2160 cfg.maxValidityHours

enrollmentMaxBatchSize :: OfferEnrollmentConfig -> Int
enrollmentMaxBatchSize cfg = fromMaybe 100 cfg.maxBatchSize

enrollmentAllowAutoApply :: OfferEnrollmentConfig -> Bool
enrollmentAllowAutoApply cfg = fromMaybe False cfg.allowAutoApply

enrollmentAllowCreate :: OfferEnrollmentConfig -> Bool
enrollmentAllowCreate cfg = fromMaybe True cfg.allowCreate

-- | The most riders one enrollment request can carry. The API enrolls them one by one under
-- a lock each, so a bigger batch only makes one request slower.
enrollmentBatchSizeLimit :: Int
enrollmentBatchSizeLimit = 500

-- | The most offer codes one partner can have. Saving the configuration checks each code
-- against the offers of every city that the partner can use.
enrollmentOfferCodeLimit :: Int
enrollmentOfferCodeLimit = 50

-- | What is wrong with an enrollment configuration; empty when it is valid.
-- Checks only the row itself; that each offer code has an offer is checked against the database.
offerEnrollmentConfigErrors :: OfferEnrollmentConfig -> [Text]
offerEnrollmentConfigErrors cfg =
  catMaybes
    [ check (null cfg.allowedOfferCodes) "allowedOfferCodes must have at least one offer code.",
      check (any (T.null . T.strip) cfg.allowedOfferCodes) "allowedOfferCodes must not have an empty offer code.",
      check (length cfg.allowedOfferCodes > enrollmentOfferCodeLimit) $ "allowedOfferCodes must have at most " <> show enrollmentOfferCodeLimit <> " offer codes.",
      check (not (enrollmentAllCities cfg) && null (fromMaybe [] cfg.allowedCities)) "Set allCities to true, or give at least one city in allowedCities.",
      check (null countryCodes) "allowedCountryCodes must have at least one country code.",
      check (not (all isCountryCode countryCodes)) "Each country code in allowedCountryCodes must be a plus sign and 1 to 4 digits, for example +91.",
      check (T.null tagName || T.any (`elem` ['#', ' ']) tagName) "tagName must not be empty and must not have a space or a # character.",
      check (defaultHours < 1) "defaultValidityHours must be 1 or more.",
      check (maxHours < 1) "maxValidityHours must be 1 or more.",
      check (defaultHours > maxHours) "defaultValidityHours must not be more than maxValidityHours.",
      check (batchSize < 1 || batchSize > enrollmentBatchSizeLimit) $ "maxBatchSize must be between 1 and " <> show enrollmentBatchSizeLimit <> "."
    ]
  where
    check failed message = if failed then Just message else Nothing
    countryCodes = enrollmentAllowedCountryCodes cfg
    tagName = enrollmentTagName cfg
    defaultHours = enrollmentDefaultValidityHours cfg
    maxHours = enrollmentMaxValidityHours cfg
    batchSize = enrollmentMaxBatchSize cfg
    isCountryCode code = case T.uncons code of
      Just ('+', digits) -> T.length digits >= 1 && T.length digits <= 4 && T.all isDigit digits
      _ -> False

getConfigType :: PartnerOrganizationConfig -> ConfigType
getConfigType (Registration _) = REGISTRATION
getConfigType (RateLimit _) = RATE_LIMIT
getConfigType (TicketSMS _) = TICKET_SMS
getConfigType (BPPStatusCall _) = BPP_STATUS_CALL
getConfigType (WalletClassName _) = WALLET_CLASS_NAME
getConfigType (WalletQRType _) = WALLET_QR_TYPE
getConfigType (FleetSync _) = FLEET_SYNC
getConfigType (OfferEnrollment _) = OFFER_ENROLLMENT

getConfigJSON :: PartnerOrganizationConfig -> A.Value
getConfigJSON (Registration cfg) = A.toJSON cfg
getConfigJSON (RateLimit cfg) = A.toJSON cfg
getConfigJSON (TicketSMS cfg) = A.toJSON cfg
getConfigJSON (BPPStatusCall cfg) = A.toJSON cfg
getConfigJSON (WalletClassName cfg) = A.toJSON cfg
getConfigJSON (WalletQRType cfg) = A.toJSON cfg
getConfigJSON (FleetSync cfg) = A.toJSON cfg
getConfigJSON (OfferEnrollment cfg) = A.toJSON cfg

getRegistrationConfig :: (MonadFlow m) => PartnerOrganizationConfig -> m RegistrationConfig
getRegistrationConfig (Registration cfg) = pure cfg
getRegistrationConfig cfg = throwError . InternalError $ unknownConfigType REGISTRATION cfg

getRateLimitConfig :: (MonadFlow m) => PartnerOrganizationConfig -> m RateLimitConfig
getRateLimitConfig (RateLimit cfg) = pure cfg
getRateLimitConfig cfg = throwError . InternalError $ unknownConfigType RATE_LIMIT cfg

getTicketSMSConfig :: (MonadFlow m) => PartnerOrganizationConfig -> m TicketSMSConfig
getTicketSMSConfig (TicketSMS cfg) = pure cfg
getTicketSMSConfig cfg = throwError . InternalError $ unknownConfigType TICKET_SMS cfg

getBPPStatusCallConfig :: (MonadFlow m) => PartnerOrganizationConfig -> m BPPStatusCallConfig
getBPPStatusCallConfig (BPPStatusCall cfg) = pure cfg
getBPPStatusCallConfig cfg = throwError . InternalError $ unknownConfigType BPP_STATUS_CALL cfg

getWalletClassNameConfig :: (MonadFlow m) => PartnerOrganizationConfig -> m WalletClassNameConfig
getWalletClassNameConfig (WalletClassName cfg) = pure cfg
getWalletClassNameConfig cfg = throwError . InternalError $ unknownConfigType WALLET_CLASS_NAME cfg

getFleetSyncConfig :: (MonadFlow m) => PartnerOrganizationConfig -> m FleetSyncConfig
getFleetSyncConfig (FleetSync cfg) = pure cfg
getFleetSyncConfig cfg = throwError . InternalError $ unknownConfigType FLEET_SYNC cfg

getWalletQRTypeConfig :: (MonadFlow m) => PartnerOrganizationConfig -> m WalletQRTypeConfig
getWalletQRTypeConfig (WalletQRType cfg) = pure cfg
getWalletQRTypeConfig cfg = throwError . InternalError $ unknownConfigType WALLET_QR_TYPE cfg

getOfferEnrollmentConfig :: (MonadFlow m) => PartnerOrganizationConfig -> m OfferEnrollmentConfig
getOfferEnrollmentConfig (OfferEnrollment cfg) = pure cfg
getOfferEnrollmentConfig cfg = throwError . InternalError $ unknownConfigType OFFER_ENROLLMENT cfg

unknownConfigType :: ConfigType -> PartnerOrganizationConfig -> Text
unknownConfigType cfgType cfg = "Unknown Partner Org Config type, expected:" +|| cfgType ||+ " but got:" +|| cfg ||+ ""
