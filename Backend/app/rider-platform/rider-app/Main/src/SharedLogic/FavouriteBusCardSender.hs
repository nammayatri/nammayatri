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
    defaultArrivalAlertSecs,
    defaultMaxArrivalAlerts,
    SendResult (..),
    updateLive,
    CardAlert (..),
    modeChangeAlert,
    endLive,
    alertLive,
    secondPushLive,
  )
where

import Data.Aeson (Options (..), Value (Object), defaultOptions)
import qualified Data.Aeson.KeyMap as KM
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import qualified Domain.Types.Extra.RiderPreferences as RP
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantPushNotification as DMPN
import qualified Domain.Types.NotificationSoundsConfig as DNSC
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
import SharedLogic.FavouriteBusLive.Types (LiveRider (..), LiveSettings (..), UpdatePriority, apnsPriority, liveSettings)
import qualified Storage.CachedQueries.Merchant.MerchantPushNotification as CPN
import qualified Storage.Queries.NotificationSoundsConfig as SQNSC
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.SavedReqLocation as QSavedReqLocation
import Tools.Metrics.BAPMetrics (HasBAPMetrics, incrementFavBusPushSentCounter)
import Tools.Notifications (createKeyedNotificationReq)
import qualified Tools.Notifications as Notifications

-- | The APIs and the scheduler jobs both run this code.
type FavouriteBusCardFlow m r =
  ( ServiceFlow m r,
    SchedulerFlow r,
    Hedis.HedisLTSFlowEnv r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    HasField "shortDurationRetryCfg" r RetryCfg,
    HasField "blackListedJobs" r [Text],
    HasBAPMetrics m r
  )

defaultWindowMins :: Int
defaultWindowMins = 60

cardWindowSeconds :: DSRL.SavedReqLocation -> Int
cardWindowSeconds row = 60 * fromMaybe defaultWindowMins row.reminderWindowMins

-- | The Swift ActivityAttributes type the widget decodes. Must match the app exactly, or iOS drops the start push.
cardAttributesType :: Text
cardAttributesType = "BusReminderAttributes"

-- | Returns the run time of the card this call started, Nothing when it started none.
startCard :: FavouriteBusCardFlow m r => RiderConfig -> DP.Person -> DSRL.SavedReqLocation -> CardAttributes -> [Text] -> CardState -> m (Maybe UTCTime)
startCard riderConfig person row attributes tierNames state = case platformOf person of
  Just IOS -> startIos riderConfig person row attributes tierNames state >>= countedStart IOS
  Just ANDROID -> startAndroid person row attributes tierNames state >>= countedStart ANDROID
  Nothing -> logInfo ("FAV_BUS_CARD_START_SKIPPED unknown platform riderId=" <> person.id.getId) >> pure Nothing
  where
    countedStart platform started = do
      when (isJust started) $ countPush person.merchantOperatingCityId platform "start"
      pure started

cardSound :: FavouriteBusCardFlow m r => Id DMOC.MerchantOperatingCity -> Notification.Category -> m (Maybe Text)
cardSound cityId category = (>>= DNSC.defaultSound) <$> SQNSC.findByNotificationType category cityId

countPush :: HasBAPMetrics m r => Id DMOC.MerchantOperatingCity -> DeviceType -> Text -> m ()
countPush cityId platform = incrementFavBusPushSentCounter cityId.getId (show platform)

endCard :: FavouriteBusCardFlow m r => DP.Person -> DSRL.SavedReqLocation -> m ()
endCard person row = do
  case platformOf person of
    Just IOS -> Notifications.endFavouriteBusCard person row >>= \sent -> when sent $ countPush person.merchantOperatingCityId IOS "end"
    Just ANDROID -> when (isJust row.activityStartedAt) $ sendAndroid person (androidEndEntity row) >>= \sent -> when sent $ countPush person.merchantOperatingCityId ANDROID "end"
    Nothing -> pure ()
  now <- getCurrentTime
  -- Clear only this run: a late end must not wipe a newer one.
  whenJust row.activityStartedAt $ \runStartedAt -> QSavedReqLocation.clearActivityStateIfRun row.id runStartedAt now

platformOf :: DP.Person -> Maybe DeviceType
platformOf person = (.deviceType) <$> person.clientDevice

startIos :: FavouriteBusCardFlow m r => RiderConfig -> DP.Person -> DSRL.SavedReqLocation -> CardAttributes -> [Text] -> CardState -> m (Maybe UTCTime)
startIos riderConfig person row attributes tierNames state = case (row.activityStartedAt, person.busEtaPushToStartToken) of
  (Just _, _) -> logInfo ("FAV_BUS_CARD_START_SKIPPED already running riderId=" <> person.id.getId) >> pure Nothing
  (Nothing, Nothing) -> startIosByReminder riderConfig person row attributes tierNames state
  (Nothing, Just startToken) -> do
    now <- getCurrentTime
    let windowEnd = unixSeconds now + cardWindowSeconds row
    (alertTitle, alertBody) <- startAlert riderConfig person attributes tierNames state
    sound <- cardSound person.merchantOperatingCityId Notification.FAV_BUS_CARD_START
    let req =
          (mkRequest startToken "start" (Just attributes) state "10" (liveSettings riderConfig.favouriteBusConfig).staleAfterSecs windowEnd (unixSeconds now))
            { FCMType.liveActivityAlertTitle = Just alertTitle,
              FCMType.liveActivityAlertBody = Just alertBody,
              FCMType.liveActivityAlertSound = sound
            }
    -- Mark running BEFORE the push: the phone can report the card token right away, and it is only accepted for a running card.
    QSavedReqLocation.updateActivityState row.id Nothing (Just now) now
    send person req >>= \case
      FCMType.LiveActivitySent -> pure (Just now)
      FCMType.LiveActivityTokenUnregistered -> do
        logError $ "FAV_BUS_CARD_TOKEN_UNREGISTERED at start riderId=" <> person.id.getId
        QSavedReqLocation.updateActivityState row.id Nothing Nothing now
        pure Nothing
      FCMType.LiveActivityFailed err -> do
        logError $ "FAV_BUS_CARD_START_FAILED riderId=" <> person.id.getId <> " err=" <> err
        QSavedReqLocation.updateActivityState row.id Nothing Nothing now
        pure Nothing

-- | iOS requires an alert on a start push.
startAlert :: FavouriteBusCardFlow m r => RiderConfig -> DP.Person -> CardAttributes -> [Text] -> CardState -> m (Text, Text)
startAlert riderConfig person attributes tierNames state = do
  let (kind, params) = pushContent riderConfig.timeDiffFromUtc attributes tierNames state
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
startIosByReminder :: FavouriteBusCardFlow m r => RiderConfig -> DP.Person -> DSRL.SavedReqLocation -> CardAttributes -> [Text] -> CardState -> m (Maybe UTCTime)
startIosByReminder riderConfig person row attributes tierNames state = case person.deviceToken of
  Nothing -> logInfo ("FAV_BUS_CARD_START_SKIPPED no device token riderId=" <> person.id.getId) >> pure Nothing
  Just _ -> do
    now <- getCurrentTime
    QSavedReqLocation.updateActivityState row.id Nothing (Just now) now
    sendReminderPush riderConfig person attributes tierNames state >>= \case
      True -> logInfo ("FAV_BUS_REMINDER_PUSH_SENT riderId=" <> person.id.getId) >> pure (Just now)
      False -> QSavedReqLocation.updateActivityState row.id Nothing Nothing now >> pure Nothing

defaultSecondPushDelaySecs :: Int
defaultSecondPushDelaySecs = 600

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

sendReminderPush :: FavouriteBusCardFlow m r => RiderConfig -> DP.Person -> CardAttributes -> [Text] -> CardState -> m Bool
sendReminderPush riderConfig person attributes tierNames state = do
  let (kind, params) = pushContent riderConfig.timeDiffFromUtc attributes tierNames state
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

defaultMaxArrivalAlerts :: Int
defaultMaxArrivalAlerts = 2

sendArrivingPush :: FavouriteBusCardFlow m r => DP.Person -> CardAttributes -> CardBus -> m Bool
sendArrivingPush person attributes bus =
  sendKeyedPush person RiderPush_FavBus_Arriving (\r -> r {Notifications.notificationTypeForSound = Just Notification.FAV_BUS_ARRIVING}) (ReminderEntity attributes.routeCode attributes.stopCode LIVE (Just bus.vehicleNumber)) (arrivingPushParams attributes bus)

startAndroid :: FavouriteBusCardFlow m r => DP.Person -> DSRL.SavedReqLocation -> CardAttributes -> [Text] -> CardState -> m (Maybe UTCTime)
startAndroid person row attributes tierNames state = case (row.activityStartedAt, person.deviceToken) of
  (Just _, _) -> logInfo ("FAV_BUS_CARD_START_SKIPPED already running riderId=" <> person.id.getId) >> pure Nothing
  (Nothing, Nothing) -> logInfo ("FAV_BUS_CARD_START_SKIPPED no device token riderId=" <> person.id.getId) >> pure Nothing
  (Nothing, Just _) -> do
    now <- getCurrentTime
    sound <- cardSound person.merchantOperatingCityId Notification.FAV_BUS_CARD_START
    sent <- sendAndroid person ((androidEntity "START" (expiryMs row now) attributes tierNames state) {alertSound = sound})
    if sent
      then do
        QSavedReqLocation.updateActivityState row.id Nothing (Just now) now
        pure (Just now)
      else pure Nothing

-- | The details the Android app reads from `entity_data`. Keys must match its parser.
data AndroidCardEntity = AndroidCardEntity
  { event :: Text,
    routeCode :: Text,
    routeShortName :: Text,
    stopCode :: Text,
    stopName :: Text,
    mode :: CardMode,
    buses :: [CardBus],
    -- | The rider's chosen bus types, for the "no bus" line. Absent when none were chosen or a type has no name.
    serviceTierNames :: Maybe [Text],
    -- | When the hour is over, in epoch milliseconds. The app times the ongoing notification out then, so it cannot be
    -- stuck on the phone if the end message never arrives, and drops a late update.
    expiresAtMs :: Maybe Integer,
    alertSound :: Maybe Text
  }
  deriving (Show, Eq, Generic)

instance ToJSON AndroidCardEntity where
  toJSON = genericToJSON defaultOptions {omitNothingFields = True}

expiryMs :: DSRL.SavedReqLocation -> UTCTime -> Integer
expiryMs row startedAt = toInteger (unixSeconds startedAt + cardWindowSeconds row) * 1000

androidEntity :: Text -> Integer -> CardAttributes -> [Text] -> CardState -> AndroidCardEntity
androidEntity event expiresAtMs attributes tierNames state =
  AndroidCardEntity
    { event,
      expiresAtMs = Just expiresAtMs,
      routeCode = attributes.routeCode,
      routeShortName = attributes.routeShortName,
      stopCode = attributes.stopCode,
      stopName = attributes.stopName,
      mode = state.mode,
      buses = state.buses,
      serviceTierNames = if null tierNames then Nothing else Just tierNames,
      alertSound = Nothing
    }

androidEndEntity :: DSRL.SavedReqLocation -> AndroidCardEntity
androidEndEntity row = androidEndEntityFor (fromMaybe "" row.routeCode) (fromMaybe "" row.fromStopCode)

androidEndEntityFor :: Text -> Text -> AndroidCardEntity
androidEndEntityFor routeCode stopCode =
  AndroidCardEntity
    { event = "END",
      routeCode,
      routeShortName = "",
      stopCode,
      stopName = "",
      mode = NONE,
      buses = [],
      serviceTierNames = Nothing,
      expiresAtMs = Nothing,
      alertSound = Nothing
    }

sendAndroid :: FavouriteBusCardFlow m r => DP.Person -> AndroidCardEntity -> m Bool
sendAndroid person = sendAndroidTo person.merchantId person.merchantOperatingCityId person.id person.deviceToken person.notificationToken

sendAndroidTo :: FavouriteBusCardFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Id DP.Person -> Maybe Text -> Maybe Text -> AndroidCardEntity -> m Bool
sendAndroidTo merchantId cityId personId deviceToken notificationToken entity = do
  let req =
        Notification.NotificationReq
          { auth = Notification.Auth personId.getId deviceToken notificationToken,
            category = Notification.BUS_REMINDER,
            subCategory = Nothing,
            showNotification = Notification.DO_NOT_SHOW,
            messagePriority = Just Notification.HIGH,
            entity = Notification.Entity Notification.Person personId.getId entity,
            dynamicParams = (),
            body = "",
            title = "",
            ttl = Nothing,
            sound = Nothing,
            overlayNotificationData = Nothing
          }
  withTryCatch "FavouriteBusCardSender:sendAndroid" (Notifications.notifyPerson merchantId cityId personId (Just RP.RIDE_RELATED) req Nothing) >>= \case
    Right () -> pure True
    Left err -> do
      logError $ "FAV_BUS_CARD_ANDROID_FAILED riderId=" <> personId.getId <> " err=" <> show err
      pure False

withUpdatedAt :: Int -> Value -> Value
withUpdatedAt nowSecs = \case
  Object content -> Object (KM.insert "updatedAtMs" (toJSON (toInteger nowSecs * 1000)) content)
  other -> other

-- | No alert, so updates are silent. The stale and dismissal dates are a safety net if the end push never arrives.
mkRequest :: Text -> Text -> Maybe CardAttributes -> CardState -> Text -> Int -> Int -> Int -> FCMType.LiveActivityReq
mkRequest token reqType mbAttributes state priority staleAfterSecs windowEnd nowSecs =
  FCMType.LiveActivityReq
    { liveActivityToken = token,
      liveActivityReqType = reqType,
      liveActivityNotificationType = "BUS_REMINDER",
      liveActivityContentState = Just (withUpdatedAt nowSecs (toJSON state)),
      liveActivityAttributesType = cardAttributesType <$ mbAttributes,
      liveActivityAttributes = toJSON <$> mbAttributes,
      liveActivityStaleDate = Just (min (nowSecs + staleAfterSecs) windowEnd),
      liveActivityDismissalDate = Just windowEnd,
      liveActivityAlertTitle = Nothing,
      liveActivityAlertBody = Nothing,
      liveActivityAlertSound = Nothing,
      liveActivityApnsPriority = priority
    }

send :: FavouriteBusCardFlow m r => DP.Person -> FCMType.LiveActivityReq -> m FCMType.LiveActivityResult
send person = sendTo person.merchantId person.merchantOperatingCityId person.id person.deviceToken

sendTo :: FavouriteBusCardFlow m r => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Id DP.Person -> Maybe Text -> FCMType.LiveActivityReq -> m FCMType.LiveActivityResult
sendTo merchantId cityId personId deviceToken req =
  withTryCatch "FavouriteBusCardSender:send" (Notifications.sendLiveActivityToPerson merchantId cityId personId deviceToken req)
    <&> either (FCMType.LiveActivityFailed . show) identity

unixSeconds :: UTCTime -> Int
unixSeconds = floor . utcTimeToPOSIXSeconds

data SendResult = PushSent | PushTokenDead | PushFailed
  deriving (Show, Eq)

data CardAlert = CardAlert
  { alertTitle :: Text,
    alertBody :: Text,
    alertSoundName :: Maybe Text
  }
  deriving (Show, Eq)

modeChangeAlert :: FavouriteBusCardFlow m r => RiderConfig -> CardAttributes -> [Text] -> LiveRider -> CardState -> m (Maybe CardAlert)
modeChangeAlert riderConfig attributes tierNames rider state = withPerson rider Nothing $ \person -> do
  (alertTitle, alertBody) <- startAlert riderConfig person attributes tierNames state
  alertSoundName <- cardSound rider.cityId Notification.FAV_BUS_ARRIVING
  pure (Just CardAlert {alertTitle, alertBody, alertSoundName})

updateLive :: FavouriteBusCardFlow m r => Int -> UpdatePriority -> Maybe CardAlert -> CardAttributes -> [Text] -> LiveRider -> CardState -> m SendResult
updateLive staleAfterSecs priority mbAlert attributes tierNames rider state = case rider.platform of
  IOS -> case rider.activityToken of
    Nothing -> pure PushFailed
    Just cardToken -> do
      nowUnix <- unixSeconds <$> getCurrentTime
      let plain = mkRequest cardToken "update" Nothing state (apnsPriority priority) staleAfterSecs (unixSeconds rider.windowEnd) nowUnix
          req = maybe plain (\alert -> plain {FCMType.liveActivityAlertTitle = Just alert.alertTitle, FCMType.liveActivityAlertBody = Just alert.alertBody, FCMType.liveActivityAlertSound = alert.alertSoundName}) mbAlert
      sendTo rider.merchantId rider.cityId rider.riderId rider.deviceToken req >>= \case
        FCMType.LiveActivitySent -> countPush rider.cityId IOS (maybe ("update_" <> apnsPriority priority) (const "mode_alert") mbAlert) >> pure PushSent
        FCMType.LiveActivityTokenUnregistered -> do
          logError $ "FAV_BUS_CARD_TOKEN_UNREGISTERED riderId=" <> rider.riderId.getId
          clearLiveRun rider
          pure PushTokenDead
        FCMType.LiveActivityFailed err -> do
          logError $ "FAV_BUS_CARD_UPDATE_FAILED riderId=" <> rider.riderId.getId <> " err=" <> err
          pure PushFailed
  ANDROID -> do
    sent <- sendAndroidTo rider.merchantId rider.cityId rider.riderId rider.deviceToken rider.notificationToken ((androidEntity "UPDATE" (windowEndMs rider) attributes tierNames state) {alertSound = mbAlert >>= (.alertSoundName)})
    when sent $ countPush rider.cityId ANDROID (maybe "update" (const "mode_alert") mbAlert)
    pure $ if sent then PushSent else PushFailed

endLive :: FavouriteBusCardFlow m r => Text -> LiveRider -> m ()
endLive routeCode rider = do
  case rider.platform of
    IOS -> whenJust rider.activityToken $ \cardToken -> do
      nowUnix <- unixSeconds <$> getCurrentTime
      sendTo rider.merchantId rider.cityId rider.riderId rider.deviceToken (endRequest cardToken nowUnix) >>= \case
        FCMType.LiveActivitySent -> countPush rider.cityId IOS "end" >> logInfo ("FAV_BUS_CARD_ENDED riderId=" <> rider.riderId.getId)
        other -> logError $ "FAV_BUS_CARD_END_FAILED riderId=" <> rider.riderId.getId <> " result=" <> show other
    ANDROID -> sendAndroidTo rider.merchantId rider.cityId rider.riderId rider.deviceToken rider.notificationToken (androidEndEntityFor routeCode rider.stopCode) >>= \sent -> when sent $ countPush rider.cityId ANDROID "end"
  clearLiveRun rider

clearLiveRun :: FavouriteBusCardFlow m r => LiveRider -> m ()
clearLiveRun rider = getCurrentTime >>= QSavedReqLocation.clearActivityStateIfRun rider.reminderId rider.startedAt

endRequest :: Text -> Int -> FCMType.LiveActivityReq
endRequest cardToken nowUnix = (mkRequest cardToken "end" Nothing (CardState NONE []) "10" 0 nowUnix nowUnix) {FCMType.liveActivityStaleDate = Nothing}

alertLive :: FavouriteBusCardFlow m r => CardAttributes -> LiveRider -> CardBus -> m Bool
alertLive attributes rider bus = do
  sent <- withPerson rider False $ \person -> sendArrivingPush person attributes bus
  when sent $ do
    countPush rider.cityId rider.platform "arrival"
    logInfo $ "FAV_BUS_ARRIVING_ALERT_SENT riderId=" <> rider.riderId.getId
  pure sent

secondPushLive :: FavouriteBusCardFlow m r => RiderConfig -> CardAttributes -> [Text] -> LiveRider -> CardState -> m Bool
secondPushLive riderConfig attributes tierNames rider state = do
  sent <- withPerson rider False $ \person -> sendReminderPush riderConfig person attributes tierNames state
  when sent $ countPush rider.cityId rider.platform "second_push"
  pure sent

withPerson :: FavouriteBusCardFlow m r => LiveRider -> a -> (DP.Person -> m a) -> m a
withPerson rider missing action =
  QPerson.findById rider.riderId >>= \case
    Just person -> action person
    Nothing -> logError ("FAV_BUS_CARD_PERSON_MISSING riderId=" <> rider.riderId.getId) >> pure missing

windowEndMs :: LiveRider -> Integer
windowEndMs rider = toInteger (unixSeconds rider.windowEnd) * 1000
