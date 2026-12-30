module SharedLogic.FavouriteBusLive.Plan
  ( mkLiveRider,
    TickDecision (..),
    tickDecision,
    RiderSnap (..),
    parseBucket,
    PlanConfig (..),
    RiderAction (..),
    RoutePlan (..),
    planRoute,
    nextRunState,
    stillEnding,
    sameRun,
    openShards,
  )
where

import qualified Data.Aeson as Aeson
import Data.List (partition)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Time (addUTCTime, diffUTCTime)
import qualified Domain.Types.Person as DP
import qualified Domain.Types.SavedReqLocation as DSRL
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Types.Version (Device (..), DeviceType (..))
import SharedLogic.FavouriteBusCard (CardBus (..), CardMode (..), CardState (..), arrivingBuses, cardKey, isUrgent, tiersFromStored)
import SharedLogic.FavouriteBusLive.Types

mkLiveRider :: DP.Person -> DSRL.SavedReqLocation -> UTCTime -> Int -> CardMode -> Maybe LiveRider
mkLiveRider person row startedAt windowSecs startMode = do
  stopCode <- row.fromStopCode
  platform <- (.deviceType) <$> person.clientDevice
  pure
    LiveRider
      { reminderId = row.id,
        riderId = person.id,
        merchantId = person.merchantId,
        cityId = person.merchantOperatingCityId,
        stopCode,
        serviceTiers = Just (tiersFromStored row.reminderServiceTiers),
        platform,
        deviceToken = person.deviceToken,
        notificationToken = person.notificationToken,
        activityToken = row.activityPushToken,
        hasPushToStart = isJust person.busEtaPushToStartToken,
        startedAt,
        windowEnd = addUTCTime (fromIntegral windowSecs) startedAt,
        startMode = Just startMode
      }

data TickDecision = StopDuplicate | GoIdle | Proceed
  deriving (Show, Eq)

tickDecision :: Text -> Maybe Text -> Int -> TickDecision
tickDecision chainId ticker riderCount
  | maybe False (/= chainId) ticker = StopDuplicate
  | riderCount == 0 = GoIdle
  | otherwise = Proceed

data RiderSnap = RiderSnap
  { rider :: LiveRider,
    runState :: RunState
  }
  deriving (Show, Eq)

parseBucket :: [(Text, Aeson.Value)] -> ([RiderSnap], [Text])
parseBucket fields = (snaps, orphans)
  where
    parsed = mapMaybe (\(name, value) -> (,value) <$> parseField name) fields
    riders = [rider | (RiderField _, value) <- parsed, Aeson.Success rider <- [Aeson.fromJSON value]]
    runs = Map.fromList [(reminderId.getId, value) | (RunField reminderId, value) <- parsed]
    riderIds = Set.fromList [rider.reminderId.getId | rider <- riders]
    snaps = [RiderSnap rider (currentRun rider (Map.lookup rider.reminderId.getId runs)) | rider <- riders]
    orphans = [runField (Id reminderId) | reminderId <- Map.keys runs, not (Set.member reminderId riderIds)]

currentRun :: LiveRider -> Maybe Aeson.Value -> RunState
currentRun rider value = case Aeson.fromJSON <$> value of
  Just (Aeson.Success run) | run.startedAt == rider.startedAt -> run
  _ -> emptyRunState rider.startedAt rider.startMode

data PlanConfig = PlanConfig
  { arrivalAlertSecs :: Integer,
    arrivalAlertMinSecs :: Integer,
    maxArrivalAlerts :: Int,
    arrivalAlertGapSecs :: Int,
    secondPushDelaySecs :: Int,
    urgentEtaSecs :: Integer,
    highPriorityEverySecs :: Int
  }
  deriving (Show, Eq)

data RiderAction = RiderAction
  { rider :: LiveRider,
    runState :: RunState,
    card :: CardState,
    update :: Bool,
    priority :: UpdatePriority,
    arriving :: Maybe CardBus,
    secondPush :: Bool,
    modeAlert :: Bool
  }
  deriving (Show, Eq)

data RoutePlan = RoutePlan
  { actions :: [RiderAction],
    ends :: [RiderSnap]
  }
  deriving (Show, Eq)

-- | What was last sent. It includes the tier choice, so a changed choice is sent even when the buses are the same.
sentKey :: LiveRider -> CardState -> Text
sentKey rider card = cardKey card <> maybe "" (\tiers -> if null tiers then "" else show tiers) rider.serviceTiers

planRoute :: PlanConfig -> UTCTime -> Map.Map CardGroup CardState -> [RiderSnap] -> RoutePlan
planRoute cfg now cards snaps = RoutePlan {actions = mapMaybe act live, ends = ended}
  where
    (ended, live) = partition (\snap -> now >= snap.rider.windowEnd) snaps
    act RiderSnap {rider, runState} = do
      card <- Map.lookup (cardGroup rider) cards
      let update = canUpdate rider && (runState.lastSentKey /= Just (sentKey rider card) || runState.lastSentWindowEnd /= Just rider.windowEnd)
          arriving =
            if length runState.arrivingVehicles < cfg.maxArrivalAlerts && maybe True (\sentAt -> diffUTCTime now sentAt >= fromIntegral cfg.arrivalAlertGapSecs) runState.lastArrivingAlertAt
              then find (\bus -> bus.vehicleNumber `notElem` runState.arrivingVehicles) (arrivingBuses cfg.arrivalAlertSecs cfg.arrivalAlertMinSecs card)
              else Nothing
          secondPush =
            rider.platform == IOS
              && not rider.hasPushToStart
              && isNothing rider.activityToken
              && not runState.secondPushSent
              && diffUTCTime now rider.startedAt >= fromIntegral cfg.secondPushDelaySecs
          highDue = maybe True (\sentAt -> diffUTCTime now sentAt >= fromIntegral cfg.highPriorityEverySecs) runState.lastHighPriorityAt
          modeAlert = update && runState.lastSentMode == Just SCHEDULED && card.mode == LIVE && isNothing arriving
          priority = if modeAlert || isUrgent cfg.urgentEtaSecs card || highDue then HighPriority else LowPriority
      guard (update || isJust arriving || secondPush)
      pure RiderAction {rider, runState, card, update, priority, arriving, secondPush, modeAlert}
    canUpdate rider = case rider.platform of
      IOS -> isJust rider.activityToken
      ANDROID -> isJust rider.deviceToken

nextRunState :: UTCTime -> RiderAction -> Bool -> Bool -> Bool -> RunState
nextRunState now action updateSent arrivingSent secondSent =
  RunState
    { lastSentKey = if updateSent then Just (sentKey action.rider action.card) else action.runState.lastSentKey,
      lastSentWindowEnd = if updateSent then Just action.rider.windowEnd else action.runState.lastSentWindowEnd,
      arrivingVehicles = action.runState.arrivingVehicles <> [bus.vehicleNumber | arrivingSent, Just bus <- [action.arriving]],
      lastArrivingAlertAt = if arrivingSent then Just now else action.runState.lastArrivingAlertAt,
      secondPushSent = secondSent || action.runState.secondPushSent,
      startedAt = action.rider.startedAt,
      lastHighPriorityAt = if updateSent && action.priority == HighPriority then Just now else action.runState.lastHighPriorityAt,
      lastSentMode = if updateSent then Just action.card.mode else action.runState.lastSentMode
    }

stillEnding :: UTCTime -> LiveRider -> Maybe LiveRider -> Bool
stillEnding now ended = maybe False (\current -> current.startedAt == ended.startedAt && current.windowEnd <= now)

sameRun :: LiveRider -> Maybe LiveRider -> Bool
sameRun rider = maybe False (\current -> current.startedAt == rider.startedAt)

openShards :: Int -> [Int] -> Map.Map Int Int -> [Int]
openShards batchSize shards counts = filter (\shard -> Map.findWithDefault 0 shard counts < batchSize) shards
