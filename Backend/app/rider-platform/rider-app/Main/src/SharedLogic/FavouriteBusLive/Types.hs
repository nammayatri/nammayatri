module SharedLogic.FavouriteBusLive.Types
  ( LiveRider (..),
    CardGroup,
    cardGroup,
    withServiceTiers,
    RunState (..),
    emptyRunState,
    UpdatePriority (..),
    apnsPriority,
    LiveSettings (..),
    defaultLiveSettings,
    defaultTickIntervalSecs,
    liveSettings,
    LiveRoute (..),
    BucketField (..),
    bucketKey,
    routeTickerKey,
    routeLockKey,
    liveRoutesKey,
    riderLockKey,
    startLockKey,
    shardCountKey,
    riderField,
    runField,
    parseField,
    pushBatch,
    riderLockSecs,
    bucketGraceSecs,
    maxShards,
    defaultRouteBatchSize,
  )
where

import BecknV2.FRFS.Enums (ServiceTierType)
import qualified Data.Text as T
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.SavedReqLocation as DSRL
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Types.Version (DeviceType)
import SharedLogic.FavouriteBusCard (CardMode)

data LiveRider = LiveRider
  { reminderId :: Id DSRL.SavedReqLocation,
    riderId :: Id DP.Person,
    merchantId :: Id DM.Merchant,
    cityId :: Id DMOC.MerchantOperatingCity,
    stopCode :: Text,
    -- | Optional: riders stored in Redis before this field must still load.
    serviceTiers :: Maybe [ServiceTierType],
    platform :: DeviceType,
    deviceToken :: Maybe Text,
    notificationToken :: Maybe Text,
    activityToken :: Maybe Text,
    hasPushToStart :: Bool,
    startedAt :: UTCTime,
    windowEnd :: UTCTime,
    startMode :: Maybe CardMode
  }
  deriving (Generic, Show, Eq, ToJSON, FromJSON)

-- | Riders of one group see the same card: the same stop and the same tier choice.
type CardGroup = (Text, [ServiceTierType])

cardGroup :: LiveRider -> CardGroup
cardGroup rider = (rider.stopCode, fromMaybe [] rider.serviceTiers)

withServiceTiers :: [ServiceTierType] -> LiveRider -> LiveRider
withServiceTiers tiers LiveRider {serviceTiers = _, ..} = LiveRider {serviceTiers = Just tiers, ..}

data RunState = RunState
  { lastSentKey :: Maybe Text,
    lastSentWindowEnd :: Maybe UTCTime,
    arrivingVehicles :: [Text],
    lastArrivingAlertAt :: Maybe UTCTime,
    secondPushSent :: Bool,
    startedAt :: UTCTime,
    lastHighPriorityAt :: Maybe UTCTime,
    lastSentMode :: Maybe CardMode
  }
  deriving (Generic, Show, Eq, ToJSON, FromJSON)

emptyRunState :: UTCTime -> Maybe CardMode -> RunState
emptyRunState startedAt lastSentMode =
  RunState {lastSentKey = Nothing, lastSentWindowEnd = Nothing, arrivingVehicles = [], lastArrivingAlertAt = Nothing, secondPushSent = False, startedAt, lastHighPriorityAt = Nothing, lastSentMode}

data UpdatePriority = HighPriority | LowPriority
  deriving (Show, Eq)

apnsPriority :: UpdatePriority -> Text
apnsPriority = \case
  HighPriority -> "10"
  LowPriority -> "5"

data LiveSettings = LiveSettings
  { urgentEtaSecs :: Int,
    highPriorityEverySecs :: Int,
    staleAfterSecs :: Int,
    tickerLockSecs :: Int,
    routeLockSecs :: Int,
    stallAlertSecs :: Int,
    slowTickSecs :: Int
  }
  deriving (Show, Eq)

defaultLiveSettings :: LiveSettings
defaultLiveSettings =
  LiveSettings
    { urgentEtaSecs = 120,
      highPriorityEverySecs = 90,
      staleAfterSecs = 240,
      tickerLockSecs = 90,
      routeLockSecs = 120,
      stallAlertSecs = 300,
      slowTickSecs = 20
    }

liveSettings :: Maybe DRC.FavouriteBusConfig -> LiveSettings
liveSettings mbConfig =
  LiveSettings
    { urgentEtaSecs = pick (>= 0) (mbConfig >>= (.urgentEtaSecs)) defaults.urgentEtaSecs,
      highPriorityEverySecs = pick (> 0) (mbConfig >>= (.highPriorityEverySecs)) defaults.highPriorityEverySecs,
      staleAfterSecs = pick (> 0) (mbConfig >>= (.liveActivityStaleAfterSecs)) defaults.staleAfterSecs,
      tickerLockSecs = max (2 * tickSecs + 30) (pick (> 0) (mbConfig >>= (.tickerLockSecs)) defaults.tickerLockSecs),
      routeLockSecs = max (2 * tickSecs + 30) (pick (> 0) (mbConfig >>= (.routeLockSecs)) defaults.routeLockSecs),
      stallAlertSecs = pick (> 0) (mbConfig >>= (.stallAlertSecs)) defaults.stallAlertSecs,
      slowTickSecs = pick (> 0) (mbConfig >>= (.slowTickSecs)) defaults.slowTickSecs
    }
  where
    defaults = defaultLiveSettings
    pick valid value fallback = fromMaybe fallback (find valid value)
    tickSecs = pick (> 0) (mbConfig >>= (.tickIntervalSecs)) defaultTickIntervalSecs

defaultTickIntervalSecs :: Int
defaultTickIntervalSecs = 30

data LiveRoute = LiveRoute
  { merchantId :: Maybe (Id DM.Merchant),
    cityId :: Id DMOC.MerchantOperatingCity,
    integratedBppConfigId :: Id DIBC.IntegratedBPPConfig,
    routeCode :: Text,
    shard :: Int
  }
  deriving (Generic, Show, Eq, ToJSON, FromJSON)

data BucketField
  = RiderField (Id DSRL.SavedReqLocation)
  | RunField (Id DSRL.SavedReqLocation)
  deriving (Show, Eq)

routeTag :: Id DIBC.IntegratedBPPConfig -> Text -> Text
routeTag integratedBppConfigId routeCode = "{" <> integratedBppConfigId.getId <> ":" <> routeCode <> "}"

shardTag :: Id DIBC.IntegratedBPPConfig -> Text -> Int -> Text
shardTag integratedBppConfigId routeCode shard = routeTag integratedBppConfigId routeCode <> ":" <> show shard

bucketKey :: Id DIBC.IntegratedBPPConfig -> Text -> Int -> Text
bucketKey integratedBppConfigId routeCode shard = "favBus:bucket:" <> shardTag integratedBppConfigId routeCode shard

routeTickerKey :: Id DIBC.IntegratedBPPConfig -> Text -> Int -> Text
routeTickerKey integratedBppConfigId routeCode shard = "favBus:routeTicker:" <> shardTag integratedBppConfigId routeCode shard

liveRoutesKey :: Text
liveRoutesKey = "favBus:liveRoutes"

routeLockKey :: Id DIBC.IntegratedBPPConfig -> Text -> Int -> Text
routeLockKey integratedBppConfigId routeCode shard = "favBus:routeLock:" <> shardTag integratedBppConfigId routeCode shard

shardCountKey :: Id DIBC.IntegratedBPPConfig -> Text -> Int -> Text
shardCountKey integratedBppConfigId routeCode shard = "favBus:shardCount:" <> shardTag integratedBppConfigId routeCode shard

riderLockKey :: Id DIBC.IntegratedBPPConfig -> Text -> Text -> Text
riderLockKey integratedBppConfigId routeCode reminderId = "favBus:riderLock:" <> routeTag integratedBppConfigId routeCode <> ":" <> reminderId

startLockKey :: Text -> Text
startLockKey reminderId = "favBus:startLock:" <> reminderId

runSuffix :: Text
runSuffix = ":run"

riderField :: Id DSRL.SavedReqLocation -> Text
riderField = (.getId)

runField :: Id DSRL.SavedReqLocation -> Text
runField reminderId = reminderId.getId <> runSuffix

parseField :: Text -> Maybe BucketField
parseField field = case T.stripSuffix runSuffix field of
  Just reminderId | valid reminderId -> Just (RunField (Id reminderId))
  Nothing | valid field -> Just (RiderField (Id field))
  _ -> Nothing
  where
    valid t = not (T.null t) && not (T.any (== ':') t)

pushBatch :: Int
pushBatch = 15

riderLockSecs :: Int
riderLockSecs = 5

bucketGraceSecs :: Int
bucketGraceSecs = 600

maxShards :: Int
maxShards = 50

defaultRouteBatchSize :: Int
defaultRouteBatchSize = 250
