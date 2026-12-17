{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Sends the card: iOS through Live Activity pushes, Android through an FCM data message. Nothing here lets a failed
-- push throw.
module SharedLogic.FavouriteBusCardSender
  ( FavouriteBusCardFlow,
    startCard,
    updateCard,
    remindIfNoCard,
    alertIfBusArriving,
    endCard,
    mkRequest,
    AndroidCardEntity (..),
    androidEntity,
    androidEndEntity,
    expiryMs,
    cardWindowSeconds,
    defaultWindowMins,
    cardAttributesType,
    defaultSecondPushDelaySecs,
  )
where

import Data.Aeson (Options (..), defaultOptions)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import qualified Domain.Types.Extra.RiderPreferences as RP
import qualified Domain.Types.MerchantPushNotification as DMPN
import qualified Domain.Types.Person as DP
import Domain.Types.RiderConfig (RiderConfig (..))
import qualified Domain.Types.SavedReqLocation as DSRL
import Domain.Types.TranslationKeys (RiderPushKey (..))
import qualified Kernel.External.Notification as Notification
import qualified Kernel.External.Notification.FCM.Types as FCMType
import Kernel.External.Types (SchedulerFlow, ServiceFlow)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Types.Id
import Kernel.Types.Version (Device (..), DeviceType (..))
import Kernel.Utils.Common
import SharedLogic.FavouriteBusCard
import qualified Storage.CachedQueries.Merchant.MerchantPushNotification as CPN
import qualified Storage.Queries.SavedReqLocation as QSavedReqLocation
import Tools.Notifications (createKeyedNotificationReq)
import qualified Tools.Notifications as Notifications

-- | The APIs and the scheduler jobs both run this code.
type FavouriteBusCardFlow m r =
  ( ServiceFlow m r,
    SchedulerFlow r,
    Hedis.HedisLTSFlowEnv r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    HasField "shortDurationRetryCfg" r RetryCfg,
    HasField "blackListedJobs" r [Text]
  )

defaultWindowMins :: Int
defaultWindowMins = 60

cardWindowSeconds :: DSRL.SavedReqLocation -> Int
cardWindowSeconds row = 60 * fromMaybe defaultWindowMins row.reminderWindowMins

-- | The Swift ActivityAttributes type the widget decodes. Must match the app exactly, or iOS drops the start push.
cardAttributesType :: Text
cardAttributesType = "BusReminderAttributes"

lastSentKey :: Id DSRL.SavedReqLocation -> Text
lastSentKey locId = "FavouriteBusCard:lastSent:" <> locId.getId

runKeyTtlSeconds :: DSRL.SavedReqLocation -> Int
runKeyTtlSeconds row = 2 * cardWindowSeconds row

-- | Returns the run time of the card this call started, Nothing when it started none.
startCard :: FavouriteBusCardFlow m r => RiderConfig -> DP.Person -> DSRL.SavedReqLocation -> CardAttributes -> CardState -> m (Maybe UTCTime)
startCard riderConfig person row attributes state = case platformOf person of
  Just IOS -> startIos riderConfig person row attributes state
  Just ANDROID -> startAndroid person row attributes state
  Nothing -> logInfo ("FAV_BUS_CARD_START_SKIPPED unknown platform riderId=" <> person.id.getId) >> pure Nothing

updateCard :: FavouriteBusCardFlow m r => DP.Person -> DSRL.SavedReqLocation -> CardAttributes -> CardState -> m ()
updateCard person row attributes state = case platformOf person of
  Just IOS -> updateIos person row state
  Just ANDROID -> updateAndroid person row attributes state
  Nothing -> logInfo $ "FAV_BUS_CARD_UPDATE_SKIPPED unknown platform riderId=" <> person.id.getId

endCard :: FavouriteBusCardFlow m r => DP.Person -> DSRL.SavedReqLocation -> m ()
endCard person row = do
  case platformOf person of
    Just IOS -> Notifications.endFavouriteBusCard person row
    Just ANDROID -> when (isJust row.activityStartedAt) $ void $ sendAndroid person (androidEndEntity row)
    Nothing -> pure ()
  now <- getCurrentTime
  -- Clear only this run: a late end must not wipe a newer one.
  whenJust row.activityStartedAt $ \runStartedAt -> do
    QSavedReqLocation.clearActivityStateIfRun row.id runStartedAt now
    Hedis.del (secondPushKey row.id runStartedAt)
    Hedis.del (arrivingAlertKey row.id runStartedAt)
  Hedis.del (lastSentKey row.id)

platformOf :: DP.Person -> Maybe DeviceType
platformOf person = (.deviceType) <$> person.clientDevice

startIos :: FavouriteBusCardFlow m r => RiderConfig -> DP.Person -> DSRL.SavedReqLocation -> CardAttributes -> CardState -> m (Maybe UTCTime)
startIos riderConfig person row attributes state = case (row.activityStartedAt, person.busEtaPushToStartToken) of
  (Just _, _) -> logInfo ("FAV_BUS_CARD_START_SKIPPED already running riderId=" <> person.id.getId) >> pure Nothing
  (Nothing, Nothing) -> startIosByReminder riderConfig person row attributes state
  (Nothing, Just startToken) -> do
    now <- getCurrentTime
    let windowEnd = unixSeconds now + cardWindowSeconds row
    (alertTitle, alertBody) <- startAlert riderConfig person attributes state
    let req =
          (mkRequest startToken "start" (Just attributes) state "10" windowEnd)
            { FCMType.liveActivityAlertTitle = Just alertTitle,
              FCMType.liveActivityAlertBody = Just alertBody
            }
    -- Mark running BEFORE the push: the phone can report the card token right away, and it is only accepted for a running card.
    QSavedReqLocation.updateActivityState row.id Nothing (Just now) now
    send person req >>= \case
      FCMType.LiveActivitySent -> rememberSent row state >> pure (Just now)
      FCMType.LiveActivityTokenUnregistered -> do
        logError $ "FAV_BUS_CARD_TOKEN_UNREGISTERED at start riderId=" <> person.id.getId
        QSavedReqLocation.updateActivityState row.id Nothing Nothing now
        pure Nothing
      FCMType.LiveActivityFailed err -> do
        logError $ "FAV_BUS_CARD_START_FAILED riderId=" <> person.id.getId <> " err=" <> err
        QSavedReqLocation.updateActivityState row.id Nothing Nothing now
        pure Nothing

-- | iOS requires an alert on a start push.
startAlert :: FavouriteBusCardFlow m r => RiderConfig -> DP.Person -> CardAttributes -> CardState -> m (Text, Text)
startAlert riderConfig person attributes state = do
  let (kind, params) = pushContent riderConfig.timeDiffFromUtc attributes state
  Notifications.buildMerchantPNContentWithFallback
    person.merchantOperatingCityId
    person.language
    (reminderKey kind)
    params
    ("Bus " <> attributes.routeShortName, "Bus updates for " <> attributes.stopName)

reminderKey :: PushKind -> RiderPushKey
reminderKey = \case
  PushLive -> RiderPush_FavBus_Live
  PushScheduled -> RiderPush_FavBus_Scheduled
  PushNoBus -> RiderPush_FavBus_NoBus

-- | Below iOS 17.2 the app starts the card when the rider taps this push. Marked running first, so its token is accepted.
startIosByReminder :: FavouriteBusCardFlow m r => RiderConfig -> DP.Person -> DSRL.SavedReqLocation -> CardAttributes -> CardState -> m (Maybe UTCTime)
startIosByReminder riderConfig person row attributes state = case person.deviceToken of
  Nothing -> logInfo ("FAV_BUS_CARD_START_SKIPPED no device token riderId=" <> person.id.getId) >> pure Nothing
  Just _ -> do
    now <- getCurrentTime
    QSavedReqLocation.updateActivityState row.id Nothing (Just now) now
    sendReminderPush riderConfig person attributes state >>= \case
      True -> logInfo ("FAV_BUS_REMINDER_PUSH_SENT riderId=" <> person.id.getId) >> pure (Just now)
      False -> QSavedReqLocation.updateActivityState row.id Nothing Nothing now >> pure Nothing

defaultSecondPushDelaySecs :: Int
defaultSecondPushDelaySecs = 600

-- | One more reminder, once per run, for an iOS rider who still has no card.
remindIfNoCard :: FavouriteBusCardFlow m r => RiderConfig -> DP.Person -> DSRL.SavedReqLocation -> CardAttributes -> CardState -> m ()
remindIfNoCard riderConfig person row attributes state = case (platformOf person, row.activityStartedAt) of
  (Just IOS, Just startedAt)
    | isNothing person.busEtaPushToStartToken && isNothing row.activityPushToken -> do
      now <- getCurrentTime
      let delay = fromMaybe defaultSecondPushDelaySecs riderConfig.busCardSecondPushDelaySecs
      when (diffUTCTime now startedAt >= fromIntegral delay) $ do
        firstRun <- Hedis.setNxExpire (secondPushKey row.id startedAt) (runKeyTtlSeconds row) ("1" :: Text)
        when firstRun $ void $ sendReminderPush riderConfig person attributes state
  _ -> pure ()

secondPushKey :: Id DSRL.SavedReqLocation -> UTCTime -> Text
secondPushKey locId startedAt = "FavouriteBusCard:secondPush:" <> locId.getId <> ":" <> show (unixSeconds startedAt)

-- | With no vehicleNumber the app opens bus search instead of tracking.
data ReminderEntity = ReminderEntity
  { routeCode :: Text,
    stopCode :: Text,
    mode :: CardMode,
    vehicleNumber :: Maybe Text
  }
  deriving (Show, Eq, Generic)

instance ToJSON ReminderEntity where
  toJSON = genericToJSON defaultOptions {omitNothingFields = True}

sendReminderPush :: FavouriteBusCardFlow m r => RiderConfig -> DP.Person -> CardAttributes -> CardState -> m Bool
sendReminderPush riderConfig person attributes state = do
  let (kind, params) = pushContent riderConfig.timeDiffFromUtc attributes state
      pushMode = case kind of
        PushLive -> LIVE
        PushScheduled -> SCHEDULED
        PushNoBus -> NONE
      entity = ReminderEntity attributes.routeCode attributes.stopCode pushMode (listToMaybe (map (.vehicleNumber) state.buses))
  sendKeyedPush person (reminderKey kind) identity entity params

sendKeyedPush :: FavouriteBusCardFlow m r => DP.Person -> RiderPushKey -> (Notifications.NotificationRequest -> Notifications.NotificationRequest) -> ReminderEntity -> [(Text, Text)] -> m Bool
sendKeyedPush person key modifier reminderEntity params = do
  let entity = Notification.Entity Notification.Person person.id.getId reminderEntity
  -- A missing or switched-off row does not throw, so check it first, or the favourite is marked running with nothing sent.
  mbRow <- CPN.findMatchingMerchantPNByKey person.merchantOperatingCityId key Nothing Nothing person.language Nothing
  if maybe False (\(row :: DMPN.MerchantPushNotification) -> row.shouldTrigger) mbRow
    then
      withTryCatch "FavouriteBusCardSender:sendKeyedPush" (Notifications.dynamicNotifyPerson person (createKeyedNotificationReq key (modifier . (\r -> r {Notifications.priority = Just Notification.HIGH}))) () entity Nothing params Nothing Nothing) >>= \case
        Right () -> pure True
        Left err -> do
          logError $ "FAV_BUS_PUSH_FAILED key=" <> show key <> " riderId=" <> person.id.getId <> " err=" <> show err
          pure False
    else do
      logError $ "FAV_BUS_PUSH_NO_ROW key=" <> show key <> " city=" <> person.merchantOperatingCityId.getId
      pure False

defaultArrivalAlertSecs :: Int
defaultArrivalAlertSecs = 600

alertIfBusArriving :: FavouriteBusCardFlow m r => RiderConfig -> DP.Person -> DSRL.SavedReqLocation -> UTCTime -> CardAttributes -> CardState -> m ()
alertIfBusArriving riderConfig person row startedAt attributes state =
  whenJust (arrivingBus alertSecs minSecs state) $ \bus -> do
    let key = arrivingAlertKey row.id startedAt
    firstAlert <- Hedis.setNxExpire key (runKeyTtlSeconds row) ("1" :: Text)
    when firstAlert $ do
      sent <- case platformOf person of
        Just IOS -> sendKeyedPush person RiderPush_FavBus_Arriving (\r -> r {Notifications.notificationTypeForSound = Just Notification.BUS_APPROACHING}) (ReminderEntity attributes.routeCode attributes.stopCode LIVE (Just bus.vehicleNumber)) (arrivingPushParams attributes bus)
        Just ANDROID -> sendAndroid person (androidEntity "ARRIVING" (expiryMs row startedAt) attributes state)
        Nothing -> pure False
      if sent
        then logInfo $ "FAV_BUS_ARRIVING_ALERT_SENT riderId=" <> person.id.getId
        else Hedis.del key
  where
    alertSecs = toInteger $ fromMaybe defaultArrivalAlertSecs riderConfig.favouriteBusArrivalAlertSecs
    minSecs = toInteger $ fromMaybe 0 riderConfig.favouriteBusArrivalAlertMinSecs

arrivingAlertKey :: Id DSRL.SavedReqLocation -> UTCTime -> Text
arrivingAlertKey locId startedAt = "FavouriteBusCard:arrivingAlert:" <> locId.getId <> ":" <> show (unixSeconds startedAt)

updateIos :: FavouriteBusCardFlow m r => DP.Person -> DSRL.SavedReqLocation -> CardState -> m ()
updateIos person row state = case (row.activityStartedAt, row.activityPushToken) of
  (Just startedAt, Just cardToken) -> do
    lastSent <- Hedis.get (lastSentKey row.id)
    when (shouldPush lastSent state) $ do
      now <- getCurrentTime
      let windowEnd = unixSeconds startedAt + cardWindowSeconds row
          priority = if isUrgent state then "10" else "5"
          req = mkRequest cardToken "update" Nothing state priority windowEnd
      send person req >>= \case
        FCMType.LiveActivitySent -> rememberSent row state
        FCMType.LiveActivityTokenUnregistered -> cardTokenUnregistered person row startedAt now
        FCMType.LiveActivityFailed err -> logError $ "FAV_BUS_CARD_UPDATE_FAILED riderId=" <> person.id.getId <> " err=" <> err
  _ -> logDebug $ "FAV_BUS_CARD_UPDATE_SKIPPED not running or no card token riderId=" <> person.id.getId

startAndroid :: FavouriteBusCardFlow m r => DP.Person -> DSRL.SavedReqLocation -> CardAttributes -> CardState -> m (Maybe UTCTime)
startAndroid person row attributes state = case (row.activityStartedAt, person.deviceToken) of
  (Just _, _) -> logInfo ("FAV_BUS_CARD_START_SKIPPED already running riderId=" <> person.id.getId) >> pure Nothing
  (Nothing, Nothing) -> logInfo ("FAV_BUS_CARD_START_SKIPPED no device token riderId=" <> person.id.getId) >> pure Nothing
  (Nothing, Just _) -> do
    now <- getCurrentTime
    sent <- sendAndroid person (androidEntity "START" (expiryMs row now) attributes state)
    if sent
      then do
        QSavedReqLocation.updateActivityState row.id Nothing (Just now) now
        rememberSent row state
        pure (Just now)
      else pure Nothing

updateAndroid :: FavouriteBusCardFlow m r => DP.Person -> DSRL.SavedReqLocation -> CardAttributes -> CardState -> m ()
updateAndroid person row attributes state = case row.activityStartedAt of
  Just startedAt -> do
    lastSent <- Hedis.get (lastSentKey row.id)
    when (shouldPush lastSent state) $ do
      sent <- sendAndroid person (androidEntity "UPDATE" (expiryMs row startedAt) attributes state)
      when sent $ rememberSent row state
  Nothing -> logDebug $ "FAV_BUS_CARD_UPDATE_SKIPPED not running riderId=" <> person.id.getId

-- | The details the Android app reads from `entity_data`. Keys must match its parser.
data AndroidCardEntity = AndroidCardEntity
  { event :: Text,
    routeCode :: Text,
    routeShortName :: Text,
    stopCode :: Text,
    stopName :: Text,
    mode :: CardMode,
    buses :: [CardBus],
    -- | When the hour is over, in epoch milliseconds. The app times the ongoing notification out then, so it cannot be
    -- stuck on the phone if the end message never arrives, and drops a late update.
    expiresAtMs :: Maybe Integer
  }
  deriving (Show, Eq, Generic)

instance ToJSON AndroidCardEntity where
  toJSON = genericToJSON defaultOptions {omitNothingFields = True}

expiryMs :: DSRL.SavedReqLocation -> UTCTime -> Integer
expiryMs row startedAt = toInteger (unixSeconds startedAt + cardWindowSeconds row) * 1000

androidEntity :: Text -> Integer -> CardAttributes -> CardState -> AndroidCardEntity
androidEntity event expiresAtMs attributes state =
  AndroidCardEntity
    { event,
      expiresAtMs = Just expiresAtMs,
      routeCode = attributes.routeCode,
      routeShortName = attributes.routeShortName,
      stopCode = attributes.stopCode,
      stopName = attributes.stopName,
      mode = state.mode,
      buses = state.buses
    }

androidEndEntity :: DSRL.SavedReqLocation -> AndroidCardEntity
androidEndEntity row =
  AndroidCardEntity
    { event = "END",
      routeCode = fromMaybe "" row.routeCode,
      routeShortName = "",
      stopCode = fromMaybe "" row.fromStopCode,
      stopName = "",
      mode = NONE,
      buses = [],
      expiresAtMs = Nothing
    }

sendAndroid :: FavouriteBusCardFlow m r => DP.Person -> AndroidCardEntity -> m Bool
sendAndroid person entity = do
  let req =
        Notification.NotificationReq
          { auth = Notification.Auth person.id.getId person.deviceToken person.notificationToken,
            category = Notification.BUS_REMINDER,
            subCategory = Nothing,
            showNotification = Notification.DO_NOT_SHOW,
            messagePriority = Just Notification.HIGH,
            entity = Notification.Entity Notification.Person person.id.getId entity,
            dynamicParams = (),
            body = "",
            title = "",
            ttl = Nothing,
            sound = Nothing,
            overlayNotificationData = Nothing
          }
  withTryCatch "FavouriteBusCardSender:sendAndroid" (Notifications.notifyPerson person.merchantId person.merchantOperatingCityId person.id (Just RP.RIDE_RELATED) req Nothing) >>= \case
    Right () -> pure True
    Left err -> do
      logError $ "FAV_BUS_CARD_ANDROID_FAILED riderId=" <> person.id.getId <> " err=" <> show err
      pure False

-- | No alert, so updates are silent. The stale and dismissal dates are a safety net if the end push never arrives.
mkRequest :: Text -> Text -> Maybe CardAttributes -> CardState -> Text -> Int -> FCMType.LiveActivityReq
mkRequest token reqType mbAttributes state priority windowEnd =
  FCMType.LiveActivityReq
    { liveActivityToken = token,
      liveActivityReqType = reqType,
      liveActivityNotificationType = "BUS_REMINDER",
      liveActivityContentState = Just (toJSON state),
      liveActivityAttributesType = cardAttributesType <$ mbAttributes,
      liveActivityAttributes = toJSON <$> mbAttributes,
      liveActivityStaleDate = Just windowEnd,
      liveActivityDismissalDate = Just windowEnd,
      liveActivityAlertTitle = Nothing,
      liveActivityAlertBody = Nothing,
      liveActivityApnsPriority = priority
    }

send :: FavouriteBusCardFlow m r => DP.Person -> FCMType.LiveActivityReq -> m FCMType.LiveActivityResult
send person req =
  withTryCatch "FavouriteBusCardSender:send" (Notifications.sendLiveActivityToPerson person.merchantId person.merchantOperatingCityId person.id person.deviceToken req)
    <&> either (FCMType.LiveActivityFailed . show) identity

rememberSent :: FavouriteBusCardFlow m r => DSRL.SavedReqLocation -> CardState -> m ()
rememberSent row state =
  withTryCatch "FavouriteBusCardSender:rememberSent" (Hedis.setExp (lastSentKey row.id) state (runKeyTtlSeconds row))
    >>= either (\err -> logError $ "FAV_BUS_CARD_REMEMBER_FAILED favourite=" <> row.id.getId <> " err=" <> show err) pure

-- | The device token is kept: FCM does not say whether it or the card token is dead.
cardTokenUnregistered :: FavouriteBusCardFlow m r => DP.Person -> DSRL.SavedReqLocation -> UTCTime -> UTCTime -> m ()
cardTokenUnregistered person row runStartedAt now = do
  logError $ "FAV_BUS_CARD_TOKEN_UNREGISTERED riderId=" <> person.id.getId
  QSavedReqLocation.clearActivityStateIfRun row.id runStartedAt now

unixSeconds :: UTCTime -> Int
unixSeconds = floor . utcTimeToPOSIXSeconds
