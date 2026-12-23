module SharedLogic.FavouriteBusLive.Types
  ( LiveRider (..),
    RunState (..),
    emptyRunState,
    BucketField (..),
    bucketKey,
    routeTickerKey,
    routeLockKey,
    riderLockKey,
    startLockKey,
    shardCountKey,
    riderField,
    runField,
    parseField,
    pushBatch,
    tickerLockSecs,
    routeLockSecs,
    riderLockSecs,
    bucketGraceSecs,
    maxShards,
    defaultRouteBatchSize,
  )
where

import qualified Data.Text as T
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.SavedReqLocation as DSRL
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Types.Version (DeviceType)

data LiveRider = LiveRider
  { reminderId :: Id DSRL.SavedReqLocation,
    riderId :: Id DP.Person,
    merchantId :: Id DM.Merchant,
    cityId :: Id DMOC.MerchantOperatingCity,
    stopCode :: Text,
    platform :: DeviceType,
    deviceToken :: Maybe Text,
    notificationToken :: Maybe Text,
    activityToken :: Maybe Text,
    hasPushToStart :: Bool,
    startedAt :: UTCTime,
    windowEnd :: UTCTime
  }
  deriving (Generic, Show, Eq, ToJSON, FromJSON)

data RunState = RunState
  { lastSentKey :: Maybe Text,
    lastSentWindowEnd :: Maybe UTCTime,
    arrivingVehicles :: [Text],
    lastArrivingAlertAt :: Maybe UTCTime,
    secondPushSent :: Bool,
    startedAt :: UTCTime
  }
  deriving (Generic, Show, Eq, ToJSON, FromJSON)

emptyRunState :: UTCTime -> RunState
emptyRunState startedAt =
  RunState {lastSentKey = Nothing, lastSentWindowEnd = Nothing, arrivingVehicles = [], lastArrivingAlertAt = Nothing, secondPushSent = False, startedAt}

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

tickerLockSecs :: Int
tickerLockSecs = 90

routeLockSecs :: Int
routeLockSecs = 120

riderLockSecs :: Int
riderLockSecs = 5

bucketGraceSecs :: Int
bucketGraceSecs = 600

maxShards :: Int
maxShards = 50

defaultRouteBatchSize :: Int
defaultRouteBatchSize = 250
