{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE InstanceSigs #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Lib.Yudhishthira.Types
  ( module Reexport,
    YudhishthiraDecideReq (..),
    YudhishthiraDecideResp (..),
    ChakraQueriesAPIEntity (..),
    ChakraQueryUpdateReq (..),
    ChakraQueryDeleteReq (..),
    Source (..),
    SourceData,
    CreateNammaTagRequest (..),
    CreateNammaTagResponse (..),
    CreateNammaApplicationTagResponse (..),
    CreateTagResp (..),
    VerifyNammaTagRequest (..),
    VerifyNammaTagResponse (..),
    LogicDomain (..),
    InvoiceTemplateScope (..),
    AppDynamicLogicReq (..),
    UpdateKaalBasedTagsJobReq (..),
    AppDynamicLogicResp (..),
    RunLogicResp (..),
    RunKaalChakraJobReq (..),
    KaalChakraAction (..),
    KaalChakraJobData (..),
    ChakraBatchState (..),
    mkKaalChakraJobData,
    mkKaalChakraJobDataFromUpdateTagData,
    UpdateKaalBasedTagsData (..),
    mkUpdateTagDataFromKaalChakraJobData,
    RunKaalChakraJobRes (..),
    RunKaalChakraJobResForUser (..),
    TagAPIEntity (..),
    UsersSet (..),
    QueryResult (..),
    QueryResultDefault (..),
    QueryType (..),
    RedisQueryConfig (..),
    BatchMode (..),
    RedisOp (..),
    UpdateNammaTagRequest (..),
    GetLogicsResp (..),
    LogicRolloutObject (..),
    EnableBehaviourReq (..),
    MarkCanonicalReq (..),
    BehaviourPrereqKind (..),
    BehaviourVersionState (..),
    BehaviourPrereqStatus (..),
    BehaviourDomainStatus (..),
    BehaviourStatusRes (..),
    isBehaviourDomain,
    isSensitiveLogicDomain,
    ConfigPilotVerifyReq (..),
    ConfigPilotRolloutObject (..),
    ConfigPilotRolloutReq,
    ConfigPilotActionChangeRequest (..),
    ConfigPilotVersionReq (..),
    RolloutVersion (..),
    UpdateRolloutGroupObject (..),
    UpdateRolloutGroupReq,
    RolloutGroupInfo (..),
    CreateTimeBoundRequest (..),
    LogicRolloutReq,
    MerchantCitiesEntry (..),
    BulkLogicRolloutReq (..),
    BulkRolloutCityFailure (..),
    BulkLogicRolloutResult (..),
    TimeBoundResp,
    ConfigType (..),
    allValues,
    AppDynamicLogicVersionResp,
    AppDynamicLogicVersion (..),
    AppDynamicLogicDomainResp,
    ChakraQueryResp,
    UpdateTagReq (..),
    TagNameValue (..),
    ExperimentStatus (..),
    RulebookWindowMode (..),
    RulebookSettings (..),
    RulebookWindowConfig (..),
    RulebookWindowConfigResp (..),
    TableDataResp (..),
    ConfigDetailsResp (..),
    DomainSchemaResp (..),
    ConfigVersionMap (..),
    Config (..),
    ConfigTypeChoice (..),
    ActionChangeRequest (..),
    ConcludeReq (..),
    AbortReq (..),
    RevertReq (..),
    TagNameValueExpiry (..),
    TagObject (..),
    UiConfigRequest (..),
    UiConfigResponse (..),
    CreateConfigRequest (..),
    PlatformType (..),
    ConfigHistory (..),
    UiConfigGetVersionResponse (..),
    GetPatchedElementReq (..),
    GetPatchedElementResp (..),
    NammaTagEventsOrNammaTagNamesResp (..),
    NammaTagDetailsResp (..),
    AlwaysOnPatchInfo (..),
    AlwaysOnListResp (..),
    ConfigPilotGetConfigRequest (..),
    ConfigPilotCreateRowRequest (..),
  )
where

import Control.Lens.Operators hiding ((.=))
import Data.Aeson
import Data.Map.Strict (Map)
import Data.OpenApi as OpenApi hiding (TagName, description, name, schema, tags, version)
import qualified Data.Text as T
import Domain.Types.Invoice (InvoiceType (..))
import Kernel.Beam.Lib.UtilsTH
import Kernel.External.Types (Language (..))
import Kernel.Prelude
import qualified Kernel.Types.Beckn.Context
import Kernel.Types.HideSecrets
import Kernel.Types.Id
import Kernel.Types.TimeBound
import Kernel.Types.Version (DeviceType (..))
import Kernel.Utils.Common
import Kernel.Utils.TH (mkHttpInstancesForEnum)
import Lib.Scheduler.Types (AnyJob)
import Lib.Yudhishthira.Types.Application as Reexport
import Lib.Yudhishthira.Types.ChakraDashboard as Reexport
import Lib.Yudhishthira.Types.Common as Reexport
import Lib.Yudhishthira.Types.ConfigPilot as Reexport
import Lib.Yudhishthira.Types.KaalChakra as Reexport
import Lib.Yudhishthira.Types.Manual as Reexport
import Lib.Yudhishthira.Types.Tag as Reexport
import Lib.Yudhishthira.TypesTH as Reexport
import qualified Text.Show (show)

class Enumerable a where
  allValues :: [a]

instance Enumerable ApplicationEvent where
  allValues = [minBound .. maxBound]

data NammaTagEventsOrNammaTagNamesResp
  = NammaTagEvents [ApplicationEvent]
  | NammaTagNames [Text]
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data NammaTagDetailsResp = NammaTagDetailsResp
  { actionEngine :: Maybe Value,
    category :: Text,
    description :: Maybe Text,
    tagInfo :: Text,
    name :: Text,
    possibleValues :: TagValues,
    rule :: TagRule,
    validity :: Maybe Hours,
    tagStages :: [ApplicationEvent],
    defaultInputDataPerEvent :: Map Text (Maybe Value),
    createdAt :: UTCTime,
    updatedAt :: UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data Source
  = Application ApplicationEvent
  | KaalChakra Chakra
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

type SourceData = Value -- json to be decoded in the respective tag

data CreateNammaTagRequest
  = ApplicationTag NammaTagApplication
  | KaalChakraTag NammaTagChakra
  | ManualTag NammaTagManual
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

instance HideSecrets CreateNammaTagRequest where
  hideSecrets = identity

data UpdateNammaTagRequest = UpdateNammaTagRequest
  { tagCategory :: Maybe Text,
    tagName :: Text,
    description :: Maybe Text,
    tagPossibleValues :: Maybe TagValues,
    tagChakra :: Maybe Chakra,
    tagValidity :: Maybe Hours,
    resetTagValidity :: Maybe Bool,
    tagStages :: Maybe (NonEmpty ApplicationEvent),
    tagRule :: Maybe TagRule,
    actionEngine :: Maybe Value
  }
  deriving (Show, Generic, ToJSON, FromJSON, ToSchema)

instance HideSecrets UpdateNammaTagRequest where
  hideSecrets = identity

data ChakraQueriesAPIEntity = ChakraQueriesAPIEntity
  { chakra :: Chakra,
    queryName :: Text,
    queryResults :: [QueryResult],
    queryText :: Text,
    queryType :: QueryType
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data QueryResult = QueryResult
  { resultName :: Text,
    resultDefault :: QueryResultDefault
  }
  deriving (Generic, Show, Eq, Ord, Read, ToJSON, FromJSON, ToSchema)

data QueryResultDefault = BOOL Bool | INT Int | DOUBLE Double | TEXT Text
  deriving (Generic, Show, Eq, Ord, Read, ToJSON, FromJSON, ToSchema)

data QueryType
  = CLICKHOUSE
  | REDIS
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToParamSchema, ToSchema)

$(mkHttpInstancesForEnum ''QueryType)
$(mkBeamInstancesForEnum ''QueryType)

-- Redis Query Configuration Types

data RedisQueryConfig = RedisQueryConfig
  { key :: Text, -- Template: "user:{userId}:stats" or base key for SLIDING_WINDOW_COUNT
    batch :: BatchMode, -- "single" | "batch"
    batchSize :: Maybe Int, -- Only when batch == "batch", default: 100
    operation :: RedisOp, -- "mget" | "get" | "hget" | "hgetall" | "smembers" | "zrange" | "sliding_window_count"
    hashField :: Maybe Text, -- Required for HGET operation
    zrangeStart :: Maybe Int, -- Optional: start index for ZRANGE
    zrangeStop :: Maybe Int, -- Optional: stop index for ZRANGE
    -- Required for SLIDING_WINDOW_COUNT: window params (SWC uses base key + date internally)
    windowPeriod :: Maybe Integer,
    windowPeriodType :: Maybe Text -- "Minutes" | "Hours" | "Days" | "Months" | "Years"
  }
  deriving (Generic, Show, ToJSON)

instance FromJSON RedisQueryConfig where
  parseJSON = withObject "RedisQueryConfig" $ \o ->
    RedisQueryConfig
      <$> o .: "key"
      <*> o .: "batch"
      <*> o .:? "batchSize"
      <*> o .: "operation"
      <*> o .:? "hashField"
      <*> o .:? "zrangeStart"
      <*> o .:? "zrangeStop"
      <*> o .:? "windowPeriod"
      <*> o .:? "windowPeriodType"

data BatchMode = Single | Batch
  deriving (Eq, Show, Read, Generic, ToJSON, FromJSON)

data RedisOp = MGET | GET | HGET | HGETALL | SMEMBERS | ZRANGE | SLIDING_WINDOW_COUNT
  deriving (Eq, Show, Read, Generic, ToJSON, FromJSON)

$(mkBeamInstancesForEnumAndList ''QueryResult)

instance HideSecrets ChakraQueriesAPIEntity where
  hideSecrets = identity

data ChakraQueryUpdateReq = ChakraQueryUpdateReq
  { chakra :: Chakra,
    queryName :: Text,
    queryResults :: Maybe [QueryResult],
    queryText :: Maybe Text,
    queryType :: Maybe QueryType
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

instance HideSecrets ChakraQueryUpdateReq where
  hideSecrets = identity

data ChakraQueryDeleteReq = ChakraQueryDeleteReq
  { chakra :: Chakra,
    queryName :: Text
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

instance HideSecrets ChakraQueryDeleteReq where
  hideSecrets = identity

data YudhishthiraDecideReq = YudhishthiraDecideReq
  { merchantOperatingCityId :: Id MerchantOperatingCity,
    source :: Source,
    sourceData :: SourceData
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

newtype YudhishthiraDecideResp = YudhishthiraDecideResp
  { tags :: [NammaTagResponse]
  }
  deriving stock (Show, Read, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data InvoiceTemplateScope
  = InvoiceTypeGeneric
  | InvoiceTypeSpecific InvoiceType
  deriving (Eq, Ord, Generic, ToSchema)

-- Hand-rolled (dashed) so the string is whitespace-free for DB column + Redis key use.
instance Show InvoiceTemplateScope where
  show InvoiceTypeGeneric = "InvoiceTypeGeneric"
  show (InvoiceTypeSpecific it) = "InvoiceTypeSpecific-" ++ show it

instance Read InvoiceTemplateScope where
  readsPrec _ s = case break (== '-') s of
    ("InvoiceTypeGeneric", "") -> [(InvoiceTypeGeneric, "")]
    ("InvoiceTypeSpecific", '-' : itStr) ->
      case readMaybe itStr of
        Just it -> [(InvoiceTypeSpecific it, "")]
        Nothing -> []
    _ -> []

-- Hand-rolled to encode as a flat string via Show/Read. Generic Aeson would
-- otherwise emit a tagged object (since this type has a mixed nullary +
-- parametric structure) which doesn't match how the other LogicDomain parameter types serialize.
instance ToJSON InvoiceTemplateScope where
  toJSON = String . T.pack . show

instance FromJSON InvoiceTemplateScope where
  parseJSON = withText "InvoiceTemplateScope" $ \t ->
    maybe (fail $ "Failed to parse InvoiceTemplateScope: " <> T.unpack t) pure $
      readMaybe (T.unpack t)

data LogicDomain
  = POOLING
  | FARE_POLICY
  | CUMULATIVE_OFFER_POLICY
  | FRFS_OFFER_SEGMENT_POLICY
  | OFFERS_FRAUD_CHECKS
  | DYNAMIC_PRICING_UNIFIED
  | PICKUP_ETA_CALCULATION
  | CANCELLATION_FAULT_VERDICT
  | FRFS_TICKET_CATEGORIES
  | GPS_TOLL_BEHAVIOR
  | CANCELLATION_RATE_BEHAVIOR
  | ISSUE_BREACH_BEHAVIOR
  | DRUNK_DRIVE_BEHAVIOR
  | TOLL_ISSUE_BEHAVIOR
  | AC_RESTRICTION_BEHAVIOR
  | UNHYGIENIC_VEHICLE_BEHAVIOR
  | VEHICLE_UNSAFE_BEHAVIOR
  | PICKUP_STALL_BEHAVIOR
  | QUOTE_RESPONSE_BEHAVIOR
  | AUTO_ACCEPT_CANCELLATION_BEHAVIOR
  | RATING_BEHAVIOR
  | BEHAVIOR_THRESHOLD_CHECK
  | BEHAVIOR_CONSEQUENCE_CALC
  | BEHAVIOR_COMMUNICATION
  | BEHAVIOR_RESOLUTION
  | CANCELLATION_REASONS
  | RIDE_FOOTNOTES_DISPLAY
  | PASS_PURCHASE_ELIGIBILITY
  | LEGAL_POLICY_UPDATE_EMAIL
  | FEEDBACK_FORM
  | RIDE_FEEDBACK
  | CONFIG ConfigType
  | RIDER_CONFIG ConfigType
  | DRIVER_CONFIG ConfigType
  | RIDER_CONFIG_OVERRIDES ConfigType
  | UI_DRIVER DeviceType PlatformType
  | UI_RIDER DeviceType PlatformType
  | INVOICE_TEMPLATE InvoiceTemplateScope
  deriving (Eq, Ord, Generic, ToJSON, FromJSON, ToSchema)

-- | Dashboard-listable domains. USER_CANCELLATION_DUES, USER_CANCELLATION_DUES_WAIVE_OFF
-- and CANCELLATION_COIN_POLICY were absorbed by the CancellationConsequenceMatrix and have
-- now been removed outright — their persisted rows are dropped by
-- dev/feature-migrations/0075-drop-retired-cancellation-logic-domains.sql, which must land
-- with (or before) this change because Flow.Dashboard reads rollouts per city without a
-- domain filter and would fail to parse the retired values.
instance Enumerable LogicDomain where
  allValues =
    [ POOLING,
      FARE_POLICY,
      DYNAMIC_PRICING_UNIFIED,
      PICKUP_ETA_CALCULATION,
      CANCELLATION_FAULT_VERDICT,
      FRFS_TICKET_CATEGORIES,
      CUMULATIVE_OFFER_POLICY,
      FRFS_OFFER_SEGMENT_POLICY,
      OFFERS_FRAUD_CHECKS,
      GPS_TOLL_BEHAVIOR,
      CANCELLATION_RATE_BEHAVIOR,
      ISSUE_BREACH_BEHAVIOR,
      DRUNK_DRIVE_BEHAVIOR,
      TOLL_ISSUE_BEHAVIOR,
      AC_RESTRICTION_BEHAVIOR,
      UNHYGIENIC_VEHICLE_BEHAVIOR,
      VEHICLE_UNSAFE_BEHAVIOR,
      PICKUP_STALL_BEHAVIOR,
      QUOTE_RESPONSE_BEHAVIOR,
      AUTO_ACCEPT_CANCELLATION_BEHAVIOR,
      RATING_BEHAVIOR,
      BEHAVIOR_THRESHOLD_CHECK,
      BEHAVIOR_CONSEQUENCE_CALC,
      BEHAVIOR_COMMUNICATION,
      BEHAVIOR_RESOLUTION,
      CANCELLATION_REASONS,
      RIDE_FOOTNOTES_DISPLAY,
      PASS_PURCHASE_ELIGIBILITY,
      LEGAL_POLICY_UPDATE_EMAIL,
      FEEDBACK_FORM,
      RIDE_FEEDBACK
    ]
      ++ map CONFIG [minBound .. maxBound]
      ++ map RIDER_CONFIG (filter (not . isDriverOnlyConfigType) [minBound .. maxBound])
      ++ map DRIVER_CONFIG (filter (not . isRiderOnlyConfigType) [minBound .. maxBound])
      ++ map RIDER_CONFIG_OVERRIDES [minBound .. maxBound]
      ++ (UI_DRIVER <$> [minBound .. maxBound] <*> [minBound .. maxBound])
      ++ (UI_RIDER <$> [minBound .. maxBound] <*> [minBound .. maxBound])
      ++ [INVOICE_TEMPLATE InvoiceTypeGeneric]
      ++ map (INVOICE_TEMPLATE . InvoiceTypeSpecific) [SubscriptionPurchase, SubscriptionFee, Ride, RideCancellation, Commission, AggregatedCommission]

instance Enumerable ConfigType where
  allValues = [minBound .. maxBound]

-- | Enforcement behaviour domains (behaviour engine). These must stay opt-in per
-- city: version selection never falls back to the reserved "default" city for them,
-- so a canonical marker rollout can never mass-enable an enforcement behaviour.
isBehaviourDomain :: LogicDomain -> Bool
isBehaviourDomain = \case
  GPS_TOLL_BEHAVIOR -> True
  CANCELLATION_RATE_BEHAVIOR -> True
  ISSUE_BREACH_BEHAVIOR -> True
  DRUNK_DRIVE_BEHAVIOR -> True
  TOLL_ISSUE_BEHAVIOR -> True
  AC_RESTRICTION_BEHAVIOR -> True
  UNHYGIENIC_VEHICLE_BEHAVIOR -> True
  VEHICLE_UNSAFE_BEHAVIOR -> True
  PICKUP_STALL_BEHAVIOR -> True
  QUOTE_RESPONSE_BEHAVIOR -> True
  AUTO_ACCEPT_CANCELLATION_BEHAVIOR -> True
  RATING_BEHAVIOR -> True
  _ -> False

-- | isSensitiveConfigType lifted to LogicDomain, for the config read APIs that
-- take a domain instead of a bare ConfigType.
isSensitiveLogicDomain :: LogicDomain -> Bool
isSensitiveLogicDomain = \case
  RIDER_CONFIG configType -> isSensitiveConfigType configType
  DRIVER_CONFIG configType -> isSensitiveConfigType configType
  RIDER_CONFIG_OVERRIDES configType -> isSensitiveConfigType configType
  _ -> False

isRiderOnlyConfigType :: ConfigType -> Bool
isRiderOnlyConfigType = \case
  RiderConfig -> True
  PayoutConfigRider -> True
  RideRelatedNotificationConfigRider -> True
  MerchantConfig -> True
  MerchantServiceUsageConfigRider -> True
  BecknConfig -> True
  MerchantPushNotificationRider -> True
  ExophoneRider -> True
  FRFSConfig -> True
  HotSpotConfig -> True
  MerchantPaymentMethod -> True
  CancellationReason -> True
  IntegratedBPPConfig -> True
  PassCategory -> True
  DisplayTag -> True
  TranslationRider -> True
  IssueConfigRider -> True
  RiderChargePolicy -> True
  SupportRefundConfig -> True
  _ -> False

isDriverOnlyConfigType :: ConfigType -> Bool
isDriverOnlyConfigType = \case
  DriverPoolConfig -> True
  TransporterConfig -> True
  PayoutConfig -> True
  RideRelatedNotificationConfig -> True
  MerchantMessage -> True
  MerchantPushNotification -> True
  MerchantServiceUsageConfigDriver -> True
  DocumentVerificationConfig -> True
  DocumentVerificationStagesConfig -> True
  RideFeedbackConfig -> True
  FleetConfig -> True
  RideEditChargeConfig -> True
  FinanceAccountConfig -> True
  GoHomeConfig -> True
  LeaderBoardConfig -> True
  ReminderConfig -> True
  ScheduledPayoutConfig -> True
  TagActionNotificationConfig -> True
  FleetOwnerDocumentVerificationConfig -> True
  CoinsConfig -> True
  Exophone -> True
  Overlay -> True
  TranslationDriver -> True
  IssueConfigDriver -> True
  _ -> False

generateLogicDomainShowInstances :: [String]
generateLogicDomainShowInstances =
  [show POOLING]
    ++ [show FARE_POLICY]
    ++ [show DYNAMIC_PRICING_UNIFIED]
    ++ [show PICKUP_ETA_CALCULATION]
    ++ [show CANCELLATION_FAULT_VERDICT]
    ++ [show FRFS_TICKET_CATEGORIES]
    ++ [show (CONFIG configType) | configType <- configTypes]
    ++ [show (RIDER_CONFIG configType) | configType <- configTypes, not (isDriverOnlyConfigType configType)]
    ++ [show (DRIVER_CONFIG configType) | configType <- configTypes, not (isRiderOnlyConfigType configType)]
    ++ [show (RIDER_CONFIG_OVERRIDES configType) | configType <- configTypes]
    ++ [show (UI_DRIVER a b) | a <- a', b <- b']
    ++ [show (UI_RIDER a b) | a <- a', b <- b']
    ++ [show CUMULATIVE_OFFER_POLICY]
    ++ [show FRFS_OFFER_SEGMENT_POLICY]
    ++ [show OFFERS_FRAUD_CHECKS]
    ++ [show GPS_TOLL_BEHAVIOR]
    ++ [show CANCELLATION_RATE_BEHAVIOR]
    ++ [show ISSUE_BREACH_BEHAVIOR]
    ++ [show DRUNK_DRIVE_BEHAVIOR]
    ++ [show TOLL_ISSUE_BEHAVIOR]
    ++ [show AC_RESTRICTION_BEHAVIOR]
    ++ [show UNHYGIENIC_VEHICLE_BEHAVIOR]
    ++ [show VEHICLE_UNSAFE_BEHAVIOR]
    ++ [show PICKUP_STALL_BEHAVIOR]
    ++ [show QUOTE_RESPONSE_BEHAVIOR]
    ++ [show AUTO_ACCEPT_CANCELLATION_BEHAVIOR]
    ++ [show RATING_BEHAVIOR]
    ++ [show BEHAVIOR_THRESHOLD_CHECK]
    ++ [show BEHAVIOR_CONSEQUENCE_CALC]
    ++ [show BEHAVIOR_COMMUNICATION]
    ++ [show BEHAVIOR_RESOLUTION]
    ++ [show CANCELLATION_REASONS]
    ++ [show RIDE_FOOTNOTES_DISPLAY]
    ++ [show (INVOICE_TEMPLATE InvoiceTypeGeneric)]
    ++ [show (INVOICE_TEMPLATE (InvoiceTypeSpecific it)) | it <- invoiceTypes]
    ++ [show PASS_PURCHASE_ELIGIBILITY]
    ++ [show LEGAL_POLICY_UPDATE_EMAIL]
    ++ [show FEEDBACK_FORM]
    ++ [show RIDE_FEEDBACK]
  where
    configTypes = [minBound .. maxBound]
    a' = [minBound .. maxBound]
    b' = [minBound .. maxBound]
    invoiceTypes = [SubscriptionPurchase, SubscriptionFee, Ride, RideCancellation, Commission, AggregatedCommission]

instance ToParamSchema LogicDomain where
  toParamSchema _ =
    mempty
      & title ?~ "LogicDomain"
      & type_ ?~ OpenApiString
      & enum_
        ?~ map (String . T.pack) generateLogicDomainShowInstances

instance Show LogicDomain where
  show POOLING = "POOLING"
  show FARE_POLICY = "FARE-POLICY"
  show DYNAMIC_PRICING_UNIFIED = "DYNAMIC-PRICING-UNIFIED"
  show PICKUP_ETA_CALCULATION = "PICKUP-ETA-CALCULATION"
  show CANCELLATION_FAULT_VERDICT = "CANCELLATION-FAULT-VERDICT"
  show FRFS_TICKET_CATEGORIES = "FRFS-TICKET-CATEGORIES"
  show (CONFIG configType) = "CONFIG_" ++ show configType
  show (RIDER_CONFIG configType) = "RIDER-CONFIG_" ++ show configType
  show (DRIVER_CONFIG configType) = "DRIVER-CONFIG_" ++ show configType
  show (RIDER_CONFIG_OVERRIDES configType) = "RIDER-CONFIG-OVERRIDES_" ++ show configType
  show (UI_DRIVER a b) = "UI-DRIVER_" ++ show a ++ "_" ++ show b
  show (UI_RIDER a b) = "UI-RIDER_" ++ show a ++ "_" ++ show b
  show CUMULATIVE_OFFER_POLICY = "CUMULATIVE-OFFER-POLICY"
  show FRFS_OFFER_SEGMENT_POLICY = "FRFS-OFFER-SEGMENT-POLICY"
  show OFFERS_FRAUD_CHECKS = "OFFERS-FRAUD-CHECKS"
  show GPS_TOLL_BEHAVIOR = "GPS-TOLL-BEHAVIOR"
  show CANCELLATION_RATE_BEHAVIOR = "CANCELLATION-RATE-BEHAVIOR"
  show ISSUE_BREACH_BEHAVIOR = "ISSUE-BREACH-BEHAVIOR"
  show DRUNK_DRIVE_BEHAVIOR = "DRUNK-DRIVE-BEHAVIOR"
  show TOLL_ISSUE_BEHAVIOR = "TOLL-ISSUE-BEHAVIOR"
  show AC_RESTRICTION_BEHAVIOR = "AC-RESTRICTION-BEHAVIOR"
  show UNHYGIENIC_VEHICLE_BEHAVIOR = "UNHYGIENIC-VEHICLE-BEHAVIOR"
  show VEHICLE_UNSAFE_BEHAVIOR = "VEHICLE-UNSAFE-BEHAVIOR"
  show PICKUP_STALL_BEHAVIOR = "PICKUP-STALL-BEHAVIOR"
  show QUOTE_RESPONSE_BEHAVIOR = "QUOTE-RESPONSE-BEHAVIOR"
  show AUTO_ACCEPT_CANCELLATION_BEHAVIOR = "AUTO-ACCEPT-CANCELLATION-BEHAVIOR"
  show RATING_BEHAVIOR = "RATING-BEHAVIOR"
  show BEHAVIOR_THRESHOLD_CHECK = "BEHAVIOR-THRESHOLD-CHECK"
  show BEHAVIOR_CONSEQUENCE_CALC = "BEHAVIOR-CONSEQUENCE-CALC"
  show BEHAVIOR_COMMUNICATION = "BEHAVIOR-COMMUNICATION"
  show BEHAVIOR_RESOLUTION = "BEHAVIOR-RESOLUTION"
  show CANCELLATION_REASONS = "CANCELLATION-REASONS"
  show RIDE_FOOTNOTES_DISPLAY = "RIDE-FOOTNOTES-DISPLAY"
  show (INVOICE_TEMPLATE scope) = "INVOICE-TEMPLATE_" ++ show scope
  show PASS_PURCHASE_ELIGIBILITY = "PASS-PURCHASE-ELIGIBILITY"
  show LEGAL_POLICY_UPDATE_EMAIL = "LEGAL-POLICY-UPDATE-EMAIL"
  show FEEDBACK_FORM = "FEEDBACK-FORM"
  show RIDE_FEEDBACK = "RIDE-FEEDBACK"

instance Read LogicDomain where
  readsPrec :: Int -> ReadS LogicDomain
  readsPrec _ s =
    let (prefx, rest) = break (== '_') s
     in case prefx of
          "POOLING" ->
            [(POOLING, drop 1 rest)]
          "FARE-POLICY" ->
            [(FARE_POLICY, drop 1 rest)]
          "DYNAMIC-PRICING-UNIFIED" ->
            [(DYNAMIC_PRICING_UNIFIED, drop 1 rest)]
          "PICKUP-ETA-CALCULATION" ->
            [(PICKUP_ETA_CALCULATION, drop 1 rest)]
          "CANCELLATION-FAULT-VERDICT" ->
            [(CANCELLATION_FAULT_VERDICT, drop 1 rest)]
          "FRFS-TICKET-CATEGORIES" ->
            [(FRFS_TICKET_CATEGORIES, drop 1 rest)]
          "CUMULATIVE-OFFER-POLICY" ->
            [(CUMULATIVE_OFFER_POLICY, drop 1 rest)]
          "FRFS-OFFER-SEGMENT-POLICY" ->
            [(FRFS_OFFER_SEGMENT_POLICY, drop 1 rest)]
          "OFFERS-FRAUD-CHECKS" ->
            [(OFFERS_FRAUD_CHECKS, drop 1 rest)]
          "GPS-TOLL-BEHAVIOR" ->
            [(GPS_TOLL_BEHAVIOR, drop 1 rest)]
          "CANCELLATION-RATE-BEHAVIOR" ->
            [(CANCELLATION_RATE_BEHAVIOR, drop 1 rest)]
          "ISSUE-BREACH-BEHAVIOR" ->
            [(ISSUE_BREACH_BEHAVIOR, drop 1 rest)]
          "DRUNK-DRIVE-BEHAVIOR" ->
            [(DRUNK_DRIVE_BEHAVIOR, drop 1 rest)]
          "TOLL-ISSUE-BEHAVIOR" ->
            [(TOLL_ISSUE_BEHAVIOR, drop 1 rest)]
          "AC-RESTRICTION-BEHAVIOR" ->
            [(AC_RESTRICTION_BEHAVIOR, drop 1 rest)]
          "UNHYGIENIC-VEHICLE-BEHAVIOR" ->
            [(UNHYGIENIC_VEHICLE_BEHAVIOR, drop 1 rest)]
          "VEHICLE-UNSAFE-BEHAVIOR" ->
            [(VEHICLE_UNSAFE_BEHAVIOR, drop 1 rest)]
          "PICKUP-STALL-BEHAVIOR" ->
            [(PICKUP_STALL_BEHAVIOR, drop 1 rest)]
          "QUOTE-RESPONSE-BEHAVIOR" ->
            [(QUOTE_RESPONSE_BEHAVIOR, drop 1 rest)]
          "AUTO-ACCEPT-CANCELLATION-BEHAVIOR" ->
            [(AUTO_ACCEPT_CANCELLATION_BEHAVIOR, drop 1 rest)]
          "RATING-BEHAVIOR" ->
            [(RATING_BEHAVIOR, drop 1 rest)]
          "BEHAVIOR-THRESHOLD-CHECK" ->
            [(BEHAVIOR_THRESHOLD_CHECK, drop 1 rest)]
          "BEHAVIOR-CONSEQUENCE-CALC" ->
            [(BEHAVIOR_CONSEQUENCE_CALC, drop 1 rest)]
          "BEHAVIOR-COMMUNICATION" ->
            [(BEHAVIOR_COMMUNICATION, drop 1 rest)]
          "BEHAVIOR-RESOLUTION" ->
            [(BEHAVIOR_RESOLUTION, drop 1 rest)]
          "CANCELLATION-REASONS" ->
            [(CANCELLATION_REASONS, drop 1 rest)]
          "RIDE-FOOTNOTES-DISPLAY" ->
            [(RIDE_FOOTNOTES_DISPLAY, drop 1 rest)]
          "PASS-PURCHASE-ELIGIBILITY" ->
            [(PASS_PURCHASE_ELIGIBILITY, drop 1 rest)]
          "LEGAL-POLICY-UPDATE-EMAIL" ->
            [(LEGAL_POLICY_UPDATE_EMAIL, drop 1 rest)]
          "FEEDBACK-FORM" ->
            [(FEEDBACK_FORM, drop 1 rest)]
          "RIDE-FEEDBACK" ->
            [(RIDE_FEEDBACK, drop 1 rest)]
          "CONFIG" ->
            let (configType', rest1) = break (== '_') (drop 1 rest)
             in case readMaybe configType' of
                  Just configType -> [(CONFIG configType, rest1)]
                  Nothing -> []
          "RIDER-CONFIG" ->
            let (configType', rest1) = break (== '_') (drop 1 rest)
             in case readMaybe configType' of
                  Just configType -> [(RIDER_CONFIG configType, rest1)]
                  Nothing -> []
          "DRIVER-CONFIG" ->
            let (configType', rest1) = break (== '_') (drop 1 rest)
             in case readMaybe configType' of
                  Just configType -> [(DRIVER_CONFIG configType, rest1)]
                  Nothing -> []
          "RIDER-CONFIG-OVERRIDES" ->
            let (configType', rest1) = break (== '_') (drop 1 rest)
             in case readMaybe configType' of
                  Just configType -> [(RIDER_CONFIG_OVERRIDES configType, rest1)]
                  Nothing -> []
          "UI-DRIVER" ->
            let (configType', rest1) = break (== '_') (drop 1 rest)
             in case readMaybe configType' of
                  Just configType'' ->
                    let (configType''', rest2) = break (== '_') (drop 1 rest1)
                     in case readMaybe configType''' of
                          Just configType -> [(UI_DRIVER configType'' configType, rest2)]
                          Nothing -> []
                  Nothing -> []
          "UI-RIDER" ->
            let (configType', rest1) = break (== '_') (drop 1 rest)
             in case readMaybe configType' of
                  Just configType'' ->
                    let (configType''', rest2) = break (== '_') (drop 1 rest1)
                     in case readMaybe configType''' of
                          Just configType -> [(UI_RIDER configType'' configType, rest2)]
                          Nothing -> []
                  Nothing -> []
          "INVOICE-TEMPLATE" ->
            let (scope', rest1) = break (== '_') (drop 1 rest)
             in case readMaybe scope' of
                  Just scope -> [(INVOICE_TEMPLATE scope, rest1)]
                  Nothing -> []
          _ -> []

$(mkBeamInstancesForEnumAndList ''LogicDomain)
$(mkHttpInstancesForEnum ''LogicDomain)

data ExperimentStatus
  = DISCARDED
  | CONCLUDED
  | RUNNING
  | REVERTED
  deriving (Eq, Ord, Generic, ToJSON, FromJSON, ToSchema, Enum, Read, Show)

$(mkBeamInstancesForEnumAndList ''ExperimentStatus)
$(mkHttpInstancesForEnum ''ExperimentStatus)

-- | How a behaviour rulebook version counts offences, chosen when the version is saved.
-- TIME: daily/weekly counters. EVENTS: offences in the driver's last X events.
data RulebookWindowMode
  = TIME
  | EVENTS
  deriving (Eq, Ord, Generic, ToJSON, FromJSON, ToSchema, Enum, Bounded, Read, Show)

$(mkBeamInstancesForEnumAndList ''RulebookWindowMode)
$(mkHttpInstancesForEnum ''RulebookWindowMode)

-- | Version-level settings of a behaviour rulebook, stored in app_dynamic_logic_element.settings
-- (the same on every row of the version). No settings = TIME. EVENTS carries X, the number of
-- recent events its rules judge: {"ruleType": "EVENTS", "windowSize": 10}.
data RulebookSettings = RulebookSettings
  { ruleType :: RulebookWindowMode,
    windowSize :: Maybe Int
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON, ToSchema)

data ActionChangeRequest
  = Conclude ConcludeReq
  | Abort AbortReq
  | Revert RevertReq
  deriving (Eq, Ord, Generic, ToJSON, FromJSON, ToSchema, Read, Show)

instance HideSecrets ActionChangeRequest where
  hideSecrets = identity

data ConcludeReq = ConcludeReq
  { version :: Int,
    domain :: LogicDomain
  }
  deriving (Eq, Ord, Generic, ToJSON, FromJSON, ToSchema, Read, Show)

data AbortReq = AbortReq
  { version :: Int,
    domain :: LogicDomain
  }
  deriving (Eq, Ord, Generic, ToJSON, FromJSON, ToSchema, Read, Show)

data RevertReq = RevertReq
  { domain :: LogicDomain
  }
  deriving (Eq, Ord, Generic, ToJSON, FromJSON, ToSchema, Read, Show)

data TableDataResp = TableDataResp
  { configs :: [Value]
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data ConfigPilotGetConfigRequest = ConfigPilotGetConfigRequest
  { configType :: ConfigType,
    dimensions :: Value
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

instance HideSecrets ConfigPilotGetConfigRequest where
  hideSecrets = identity

data ConfigPilotCreateRowRequest = ConfigPilotCreateRowRequest
  { configType :: ConfigType,
    configData :: Value
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

instance HideSecrets ConfigPilotCreateRowRequest where
  hideSecrets = identity

data DomainSchemaResp = DomainSchemaResp
  { defaultValue :: Value,
    schema :: Value
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data ConfigDetailsResp = ConfigDetailsResp
  { modifiedBy :: Maybe (Id Person),
    percentageRollout :: Int,
    version :: Int,
    configPatch :: [Value],
    isBasePatch :: Bool,
    canRevert :: Bool
  }
  deriving (Show, Read, Generic, ToSchema, ToJSON, FromJSON)

data ConfigTypeChoice = DriverCfg | RiderCfg deriving (Eq, Ord, Generic, ToJSON, FromJSON, ToSchema, Enum, Read, Show)

data GetPatchedElementReq = GetPatchedElementReq
  { domain :: LogicDomain,
    version :: Int
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

instance HideSecrets GetPatchedElementReq where
  hideSecrets = identity

data GetPatchedElementResp = GetPatchedElementResp
  { patchedElement :: Maybe Value
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data AlwaysOnPatchInfo = AlwaysOnPatchInfo
  { version :: Int,
    order :: Int,
    configPatch :: [Value],
    versionDescription :: Maybe Text
  }
  deriving (Eq, Ord, Generic, ToJSON, FromJSON, ToSchema, Read, Show)

data AlwaysOnListResp = AlwaysOnListResp
  { baseVersion :: Maybe Int,
    baseDescription :: Maybe Text,
    alwaysOnPatches :: [AlwaysOnPatchInfo]
  }
  deriving (Eq, Ord, Generic, ToJSON, FromJSON, ToSchema, Read, Show)

data AppDynamicLogicReq = AppDynamicLogicReq
  { rules :: [Value],
    inputData :: [Value],
    description :: Maybe Text,
    shouldUpdateRule :: Maybe Bool,
    verifyOutput :: Maybe Bool,
    domain :: LogicDomain,
    -- Saved on every row of the new version (app_dynamic_logic_element.settings). Behaviour
    -- rulebooks send a RulebookSettings; other domains send nothing.
    settings :: Maybe Value
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data AppDynamicLogicResp = AppDynamicLogicResp
  { result :: Value,
    isRuleUpdated :: Bool,
    domain :: LogicDomain,
    version :: Maybe Int,
    errors :: [String]
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data GetLogicsResp = GetLogicsResp
  { domain :: LogicDomain,
    version :: Int,
    description :: Maybe Text,
    logics :: [Value],
    experimentStatus :: Maybe ExperimentStatus
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

type TimeBoundResp = [CreateTimeBoundRequest]

instance HideSecrets TimeBoundResp where
  hideSecrets = identity

data CreateTimeBoundRequest = CreateTimeBoundRequest
  { timeBoundDomain :: LogicDomain,
    name :: Text,
    timeBounds :: TimeBound
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

instance HideSecrets CreateTimeBoundRequest where
  hideSecrets = identity

data RunLogicResp = RunLogicResp
  { result :: Value,
    errors :: [String]
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data CreateTagResp = ApplicationTagRes CreateNammaApplicationTagResponse | Success deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

type LogicRolloutReq = [LogicRolloutObject]

instance HideSecrets CreateTagResp where
  hideSecrets = identity

newtype CreateNammaTagResponse = CreateNammaTagResponse
  { results :: NonEmpty CreateTagResp
  }
  deriving stock (Show, Read, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance HideSecrets CreateNammaTagResponse where
  hideSecrets = identity

data CreateNammaApplicationTagResponse = CreateNammaApplicationTagResponse
  { executionResultOnDefaultData :: RunLogicResp,
    defaultDataUsed :: Value
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

instance HideSecrets CreateNammaApplicationTagResponse where
  hideSecrets = identity

data VerifyNammaTagRequest = VerifyNammaTagRequest
  { logic :: Value,
    logicData :: Maybe Value,
    source :: Source,
    useDefaultData :: Bool
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

instance HideSecrets VerifyNammaTagRequest where
  hideSecrets = identity

data VerifyNammaTagResponse = VerifyNammaTagResponse
  { executionResult :: RunLogicResp,
    dataUsed :: Value
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

instance HideSecrets VerifyNammaTagResponse where
  hideSecrets = identity

instance HideSecrets LogicRolloutReq where
  hideSecrets = identity

data LogicRolloutObject = LogicRolloutObject
  { domain :: LogicDomain,
    timeBounds :: Text,
    rollout :: [RolloutVersion],
    modifiedBy :: Maybe (Id Person)
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

instance HideSecrets LogicRolloutObject where
  hideSecrets = identity

-- Behaviour enablement (behaviour engine switchboard) ---------------------

data EnableBehaviourReq = EnableBehaviourReq
  { percentageRollout :: Maybe Int, -- defaults to 100
    overrideVersion :: Maybe Int -- city-specific rulebook instead of the canonical one
  }
  deriving (Show, Generic, ToJSON, FromJSON, ToSchema)

instance HideSecrets EnableBehaviourReq where
  hideSecrets = identity

newtype MarkCanonicalReq = MarkCanonicalReq
  { version :: Int
  }
  deriving stock (Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance HideSecrets MarkCanonicalReq where
  hideSecrets = identity

data BehaviourPrereqKind = OVERLAY_KEY | CONFIG_TOGGLE | BLOCK_REASON
  deriving (Show, Eq, Generic, ToJSON, FromJSON, ToSchema)

data BehaviourVersionState = BehaviourCanonical | BehaviourCustom | BehaviourStaleCanonical | BehaviourNotEnabled
  deriving (Show, Eq, Generic, ToJSON, FromJSON, ToSchema)

data BehaviourPrereqStatus = BehaviourPrereqStatus
  { name :: Text,
    kind :: BehaviourPrereqKind,
    satisfied :: Bool,
    detail :: Maybe Text
  }
  deriving (Show, Generic, ToJSON, FromJSON, ToSchema)

data BehaviourDomainStatus = BehaviourDomainStatus
  { domain :: LogicDomain,
    enabled :: Bool,
    percentageRollout :: Maybe Int,
    activeVersion :: Maybe Int,
    canonicalVersion :: Maybe Int,
    versionState :: BehaviourVersionState,
    prerequisites :: [BehaviourPrereqStatus]
  }
  deriving (Show, Generic, ToJSON, FromJSON, ToSchema)

newtype BehaviourStatusRes = BehaviourStatusRes
  { behaviours :: [BehaviourDomainStatus]
  }
  deriving stock (Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

-----------------------------------------------------------------------------

data MerchantCitiesEntry = MerchantCitiesEntry
  { merchantShortId :: Text,
    cities :: [Kernel.Types.Beckn.Context.City]
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data BulkLogicRolloutReq = BulkLogicRolloutReq
  { merchantsAndCities :: [MerchantCitiesEntry],
    rollout :: LogicRolloutReq
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

instance HideSecrets BulkLogicRolloutReq where
  hideSecrets = identity

data BulkRolloutCityFailure = BulkRolloutCityFailure
  { merchantShortId :: Text,
    cityId :: Kernel.Types.Beckn.Context.City,
    reason :: Text
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data BulkLogicRolloutResult = BulkLogicRolloutResult
  { succeeded :: [Text],
    failures :: [BulkRolloutCityFailure]
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

instance HideSecrets BulkLogicRolloutResult where
  hideSecrets = identity

-- ConfigPilot-specific request bodies.
--
-- /configPilot/{configType}/verify and /configPilot/{configType}/upsertLogicRollout
-- are the config-scoped twins of the generic /appDynamicLogic/* routes.

data ConfigPilotVerifyReq = ConfigPilotVerifyReq
  { rules :: [Value],
    inputData :: [Value],
    description :: Maybe Text,
    shouldUpdateRule :: Maybe Bool,
    verifyOutput :: Maybe Bool
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

instance HideSecrets ConfigPilotVerifyReq where
  hideSecrets = identity

data ConfigPilotRolloutObject = ConfigPilotRolloutObject
  { timeBounds :: Text,
    rollout :: [RolloutVersion],
    modifiedBy :: Maybe (Id Person)
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

instance HideSecrets ConfigPilotRolloutObject where
  hideSecrets = identity

type ConfigPilotRolloutReq = [ConfigPilotRolloutObject]

instance HideSecrets ConfigPilotRolloutReq where
  hideSecrets = identity

data ConfigPilotActionChangeRequest
  = ConfigPilotConclude ConfigPilotVersionReq
  | ConfigPilotAbort ConfigPilotVersionReq
  | ConfigPilotRevert
  deriving (Eq, Ord, Generic, ToJSON, FromJSON, ToSchema, Read, Show)

instance HideSecrets ConfigPilotActionChangeRequest where
  hideSecrets = identity

data ConfigPilotVersionReq = ConfigPilotVersionReq
  { version :: Int
  }
  deriving (Eq, Ord, Generic, ToJSON, FromJSON, ToSchema, Read, Show)

data RolloutVersion = RolloutVersion
  { version :: Int,
    rolloutPercentage :: Int,
    versionDescription :: Maybe Text,
    experimentGroup :: Maybe Text
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

instance HideSecrets RolloutVersion where
  hideSecrets = identity

type UpdateRolloutGroupReq = [UpdateRolloutGroupObject]

data UpdateRolloutGroupObject = UpdateRolloutGroupObject
  { domain :: LogicDomain,
    version :: Int,
    timeBounds :: Maybe Text,
    experimentGroup :: Maybe Text
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

instance HideSecrets UpdateRolloutGroupReq where
  hideSecrets = identity

-- | Flat, read-only view of a domain's active rollouts and their experiment
-- group tags (for a given city). Base and RUNNING rows are included; CONCLUDED /
-- DISCARDED / REVERTED rows are excluded.
data RolloutGroupInfo = RolloutGroupInfo
  { domain :: LogicDomain,
    timeBounds :: Text,
    version :: Int,
    rolloutPercentage :: Int,
    experimentGroup :: Maybe Text,
    experimentStatus :: Maybe ExperimentStatus,
    isBaseVersion :: Maybe Bool
  }
  deriving (Show, Generic, ToJSON, FromJSON, ToSchema)

-- | A behaviour rulebook version's window settings (from app_dynamic_logic_element.settings). Versions not listed are TIME.
data RulebookWindowConfig = RulebookWindowConfig
  { version :: Int,
    windowMode :: RulebookWindowMode,
    windowSize :: Int
  }
  deriving (Show, Generic, ToJSON, FromJSON, ToSchema)

-- | The EVENTS versions of a behaviour, and how many events each driver's window keeps in this
-- city (Z). A version whose X is above Z can count at most Z events here.
data RulebookWindowConfigResp = RulebookWindowConfigResp
  { cityWindowSize :: Int,
    versions :: [RulebookWindowConfig]
  }
  deriving (Show, Generic, ToJSON, FromJSON, ToSchema)

type AppDynamicLogicVersionResp = [AppDynamicLogicVersion]

data AppDynamicLogicVersion = AppDynamicLogicVersion
  { version :: Int,
    description :: Maybe Text,
    experimentStatus :: Maybe ExperimentStatus,
    canRevert :: Bool
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

type AppDynamicLogicDomainResp = [LogicDomain]

type ChakraQueryResp = [ChakraQueriesAPIEntity]

instance HideSecrets AppDynamicLogicReq where
  hideSecrets = identity

data UpdateKaalBasedTagsJobReq = UpdateKaalBasedTagsJobReq
  { eventId :: Id Event,
    updateUserTags :: Bool,
    usersInBatch :: Int,
    maxBatches :: Int,
    batchDelayInSec :: Int,
    usersSet :: UsersSet,
    chakra :: Chakra,
    startTime :: Maybe UTCTime,
    failedQueries :: Maybe [Text] -- queries that did not work in this run; tags whose rule uses one of them are not updated
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data UpdateKaalBasedTagsData = UpdateKaalBasedTagsData
  { eventId :: Id Event,
    updateUserTags :: Bool,
    usersInBatch :: Int,
    maxBatches :: Int,
    batchDelayInSec :: Int,
    startTime :: Maybe UTCTime,
    failedQueries :: Maybe [Text] -- queries that did not work in this run; tags whose rule uses one of them are not updated
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

mkKaalChakraJobDataFromUpdateTagData :: UpdateKaalBasedTagsJobReq -> Bool -> KaalChakraJobData
mkKaalChakraJobDataFromUpdateTagData UpdateKaalBasedTagsJobReq {..} parseQueryResults = KaalChakraJobData {..}

data RunKaalChakraJobReq = RunKaalChakraJobReq
  { chakra :: Chakra,
    action :: KaalChakraAction,
    updateUserTags :: Bool,
    parseQueryResults :: Bool,
    usersSet :: UsersSet,
    usersInBatch :: Int,
    maxBatches :: Int, -- we need to avoid endless loops in case of any query is wrong
    batchDelayInSec :: Int,
    completeOldJob :: Maybe (Id AnyJob)
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data UpdateTagReq = UpdateTagReq
  { tag :: TagNameValue,
    isAddingTag :: Bool
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

instance HideSecrets UpdateTagReq where
  hideSecrets = identity

data KaalChakraJobData = KaalChakraJobData
  { updateUserTags :: Bool,
    parseQueryResults :: Bool,
    usersInBatch :: Int,
    maxBatches :: Int,
    batchDelayInSec :: Int,
    startTime :: Maybe UTCTime
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

mkKaalChakraJobData :: RunKaalChakraJobReq -> Maybe UTCTime -> KaalChakraJobData
mkKaalChakraJobData RunKaalChakraJobReq {..} startTime = KaalChakraJobData {..}

mkUpdateTagDataFromKaalChakraJobData :: RunKaalChakraJobReq -> Id Event -> Maybe UTCTime -> Maybe [Text] -> UpdateKaalBasedTagsData
mkUpdateTagDataFromKaalChakraJobData RunKaalChakraJobReq {..} eventId startTime failedQueries = UpdateKaalBasedTagsData {..}

data KaalChakraAction = RUN | SCHEDULE UTCTime
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data UsersSet = SINGLE_USER (Id User) | LIST_USERS [Id User] | ALL_USERS
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data ChakraBatchState = Continue Int | Completed | Failed
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data RunKaalChakraJobRes = RunKaalChakraJobRes
  { eventId :: Maybe (Id Event),
    tags :: Maybe [TagAPIEntity],
    users :: Maybe [RunKaalChakraJobResForUser],
    chakraBatchState :: ChakraBatchState,
    failedQueryName :: Maybe Text,
    failureReason :: Maybe Text,
    batchUsersCount :: Maybe Int,
    skippedUsersCount :: Maybe Int, -- users whose tags could not be updated, although the batch went through
    failedQueries :: Maybe [Text] -- queries given up on so far in this run, although the batch went through
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data TagAPIEntity = TagAPIEntity
  { name :: Text,
    possibleValues :: TagValues,
    rule :: TagRule,
    createdAt :: UTCTime,
    updatedAt :: UTCTime
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data RunKaalChakraJobResForUser = RunKaalChakraJobResForUser
  { userId :: Id User,
    userDataValue :: Value, -- final result with default values
    userOldTags :: Maybe [TagNameValueExpiry],
    userUpdatedTags :: Maybe [TagNameValueExpiry]
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

newtype TagNameValue = TagNameValue {getTagNameValue :: Text} -- tagName#tagValue format (only tagName is mandatory)
  deriving newtype (Show, Read, ToJSON, FromJSON, ToSchema)

instance Eq TagNameValue where
  TagNameValue tag1 == TagNameValue tag2 = removeEmptyValue tag1 == removeEmptyValue tag2
    where
      removeEmptyValue :: Text -> Text
      removeEmptyValue tagTxt = case T.splitOn "#" tagTxt of
        [name, ""] -> name
        _ -> tagTxt

-- We don't need Eq here because we want to compare only tagName and tagValue, not expiredAt. Use compareTagNameValue function instead
newtype TagNameValueExpiry = TagNameValueExpiry {getTagNameValueExpiry :: Text} -- tagName#tagValue#expiredAt format (only tagName is mandatory)
  deriving newtype (Show, Eq, Read, ToJSON, FromJSON, ToSchema)

data TagObject = TagObject
  { tagName :: TagName,
    tagValue :: Maybe TagValue,
    tagExpiry :: Maybe UTCTime
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

instance HideSecrets RunKaalChakraJobReq where
  hideSecrets = identity

instance HideSecrets RunKaalChakraJobRes where
  hideSecrets = identity

data UiConfigRequest = UiConfigRequest
  { os :: DeviceType,
    language :: Maybe Language,
    bundle :: Maybe Text,
    platform :: PlatformType,
    merchantId :: Text,
    city :: Kernel.Types.Beckn.Context.City,
    toss :: Maybe Int
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data UiConfigResponse = UiConfigResponse
  { config :: Value,
    version :: Text,
    baseVersion :: Text,
    isExperimentRunning :: Bool
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data UiConfigGetVersionResponse = UiConfigGetVersionResponse
  { version :: Text,
    baseVersion :: Text
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

instance HideSecrets UiConfigRequest where
  hideSecrets = identity

data CreateConfigRequest = CreateConfigRequest
  { config :: Value,
    os :: DeviceType,
    bundle :: Maybe Text,
    platform :: PlatformType,
    merchantId :: Text,
    city :: Kernel.Types.Beckn.Context.City
  }
  deriving (Show, Read, Generic, ToJSON, FromJSON, ToSchema)

instance HideSecrets CreateConfigRequest where
  hideSecrets = identity

data ConfigVersionMap = ConfigVersionMap
  { config :: LogicDomain,
    version :: Int
  }
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data ConfigHistory = ConfigHistory
  { id :: Id ConfigHistory,
    domain :: LogicDomain,
    version :: Int,
    status :: Maybe ExperimentStatus,
    merchantOperatingCityId :: Id MerchantOperatingCity,
    configJson :: [Value],
    baseVersionUsed :: Int,
    createdAt :: UTCTime
  }
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)
