{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE InstanceSigs #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Lib.Yudhishthira.Types.ConfigPilot where

import Data.Aeson
import Data.OpenApi as OpenApi hiding (description, name, tags, version)
import qualified Data.Text as T
import Kernel.Beam.Lib.UtilsTH
import Kernel.Prelude
import Kernel.Types.Version (DeviceType (..))
import Servant (FromHttpApiData (..), ToHttpApiData (..))

data PlatformType = TypeScript | PureScript
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, Enum, Bounded, ToParamSchema)

$(mkBeamInstancesForEnumAndList ''PlatformType)

deriving instance Enum DeviceType

deriving instance Bounded DeviceType

data ConfigType
  = DriverPoolConfig
  | TransporterConfig
  | RiderConfig
  | FRFSConfig
  | PayoutConfig
  | MerchantServiceUsageConfig
  | MerchantServiceUsageConfigDriver
  | MerchantServiceUsageConfigRider
  | HotSpotConfig
  | MerchantConfig
  | RideRelatedNotificationConfig
  | MerchantMessage
  | MerchantPushNotification
  | DriverIntelligentPoolConfig
  | LeaderBoardConfig
  | CoinsConfig
  | DocumentVerificationConfig
  | FleetOwnerDocumentVerificationConfig
  | GoHomeConfig
  | SubscriptionConfig
  | Overlay
  | FarePolicy
  | FareProduct
  | Plan
  | PlanTranslation
  | VehicleServiceTier
  | Toll
  | CancellationFarePolicy
  | SurgePricing
  | BecknConfig
  | MerchantServiceConfig
  | MerchantServiceConfigDriver
  | Exophone
  | InsuranceConfig
  | VehicleConfig
  | ExophoneRider
  | PayoutConfigRider
  | MerchantPushNotificationRider
  | RideRelatedNotificationConfigRider
  | ScheduledPayoutConfig
  | ReminderConfig
  | TagActionNotificationConfig
  | UiDriverConfig
  | Translation
  | TranslationDriver
  | TranslationRider
  | CancellationReason
  | MerchantPaymentMethod
  | PassCategory
  | DisplayTag
  | IntegratedBPPConfig
  | IssueConfig
  | RiderChargePolicy
  | IssueConfigRider
  | IssueConfigDriver
  | MonetaryRewardConfig
  | DocumentVerificationStagesConfig
  | RideFeedbackConfig
  | FleetConfig
  | RideEditChargeConfig
  | FinanceAccountConfig
  | SupportRefundConfig
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, Enum, Bounded, ToParamSchema)

-- | Config types whose rows can hold secret values (external-service API keys,
-- tokens, private keys).
isSensitiveConfigType :: ConfigType -> Bool
isSensitiveConfigType = \case
  MerchantServiceConfig -> True
  MerchantServiceConfigDriver -> True
  IntegratedBPPConfig -> True
  _ -> False

instance ToHttpApiData ConfigType where
  toUrlPiece = T.pack . show

instance FromHttpApiData ConfigType where
  parseUrlPiece t = maybe (Left $ "Invalid ConfigType: " <> t) Right (readMaybe (T.unpack t))

$(mkBeamInstancesForEnum ''ConfigType)

data Config a = Config
  { config :: a,
    extraDimensions :: Maybe Value,
    identifier :: Int
  }
  deriving (Eq, Generic, ToJSON, FromJSON, Show, Ord)

instance (ToSchema a) => ToSchema (Config a) where
  declareNamedSchema _ = genericDeclareNamedSchema defaultSchemaOptions (Proxy @(Config a))

data Person

data UiDevicePlatformReq = UiDevicePlatformReq
  { deviceType :: DeviceType,
    platformType :: PlatformType
  }
  deriving (Eq, Ord, Generic, ToJSON, FromJSON, ToSchema, Read, Show)
