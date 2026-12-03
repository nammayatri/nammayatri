{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Sends the favourite-bus card to a rider: iOS 17.2+ through Live Activity pushes (start with the rider's push-to-start
-- token, update with the card's own token, end), Android through an FCM data message the app turns into an ongoing
-- notification. The scheduler jobs call 'startCard', 'updateCard' and 'endCard'; the platform comes from the rider's
-- device. Each is best effort and never throws, so one rider's failure does not stop the rest of a tick.
module SharedLogic.FavouriteBusCardSender
  ( FavouriteBusCardFlow,
    startCard,
    updateCard,
    remindIfNoCard,
    endCard,
    mkRequest,
    AndroidCardEntity (..),
    androidEntity,
    androidEndEntity,
    expiryMs,
    cardWindowSeconds,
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

-- | What the card code needs from its environment. The APIs run it in the app's environment and the card jobs run it in
-- the scheduler's, so it cannot be tied to either.
type FavouriteBusCardFlow m r =
  ( ServiceFlow m r,
    SchedulerFlow r,
    Hedis.HedisLTSFlowEnv r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    HasField "shortDurationRetryCfg" r RetryCfg,
    HasField "blackListedJobs" r [Text]
  )

-- | How long a card runs after it starts.
cardWindowSeconds :: Int
cardWindowSeconds = 3600

-- | The Swift ActivityAttributes type the widget decodes. Must match the app exactly, or iOS drops the start push.
cardAttributesType :: Text
cardAttributesType = "BusReminderAttributes"

-- | The state of the last push that went out for a favourite, so the next tick can skip an unchanged card.
lastSentKey :: Id DSRL.SavedReqLocation -> Text
lastSentKey locId = "FavouriteBusCard:lastSent:" <> locId.getId

lastSentTtlSeconds :: Int
lastSentTtlSeconds = 2 * cardWindowSeconds

-- | Starts the card on the rider's phone. Does nothing when it is already running, so a repeated start job never makes a
-- second card, or when the rider's platform is unknown. An iOS rider without a push-to-start token (below iOS 17.2) gets
-- a reminder push instead, and the app starts the card when the rider opens it.
startCard :: FavouriteBusCardFlow m r => RiderConfig -> DP.Person -> DSRL.SavedReqLocation -> CardAttributes -> CardState -> m ()
startCard riderConfig person row attributes state = case platformOf person of
  Just IOS -> startIos riderConfig person row attributes state
  Just ANDROID -> startAndroid person row attributes state
  Nothing -> logInfo $ "FAV_BUS_CARD_START_SKIPPED unknown platform riderId=" <> person.id.getId

-- | Updates a running card. Does nothing when it is not running or nothing the rider can see changed since the last push.
updateCard :: FavouriteBusCardFlow m r => DP.Person -> DSRL.SavedReqLocation -> CardAttributes -> CardState -> m ()
updateCard person row attributes state = case platformOf person of
  Just IOS -> updateIos person row state
  Just ANDROID -> updateAndroid person row attributes state
  Nothing -> logInfo $ "FAV_BUS_CARD_UPDATE_SKIPPED unknown platform riderId=" <> person.id.getId

-- | Ends the card and clears its run state. Safe to call when nothing is running.
endCard :: FavouriteBusCardFlow m r => DP.Person -> DSRL.SavedReqLocation -> m ()
endCard person row = do
  case platformOf person of
    Just IOS -> Notifications.endFavouriteBusCard person row
    Just ANDROID -> when (isJust row.activityStartedAt) $ void $ sendAndroid person (androidEndEntity row)
    Nothing -> pure ()
  now <- getCurrentTime
  -- only this row's run: a late end must not clear a newer run started since (nothing to clear when none was running)
  whenJust row.activityStartedAt $ \runStartedAt -> QSavedReqLocation.clearActivityStateIfRun row.id runStartedAt now
  Hedis.del (lastSentKey row.id)

platformOf :: DP.Person -> Maybe DeviceType
platformOf person = (.deviceType) <$> person.clientDevice

-- | iOS: starts with the push-to-start token. A rider with none (iOS below 17.2, or the app never reported one) goes to
-- 'startIosByReminder'.
startIos :: FavouriteBusCardFlow m r => RiderConfig -> DP.Person -> DSRL.SavedReqLocation -> CardAttributes -> CardState -> m ()
startIos riderConfig person row attributes state = case (row.activityStartedAt, person.busEtaPushToStartToken) of
  (Just _, _) -> logInfo $ "FAV_BUS_CARD_START_SKIPPED already running riderId=" <> person.id.getId
  (Nothing, Nothing) -> startIosByReminder riderConfig person row attributes state
  (Nothing, Just startToken) -> do
    now <- getCurrentTime
    let windowEnd = unixSeconds now + cardWindowSeconds
        req = mkRequest startToken "start" (Just attributes) state "10" windowEnd
    -- Marked running BEFORE the push. The phone can report the new card's token a moment after FCM accepts the push, and a
    -- token is only accepted for a running card, so marking afterwards could drop it and leave the card never updated.
    QSavedReqLocation.updateActivityState row.id Nothing (Just now) now
    send person req >>= \case
      FCMType.LiveActivitySent -> rememberSent row.id state
      -- clears the run state set above (just now, in this same call, so no newer run can exist yet)
      FCMType.LiveActivityTokenUnregistered -> do
        logError $ "FAV_BUS_CARD_TOKEN_UNREGISTERED at start riderId=" <> person.id.getId
        QSavedReqLocation.updateActivityState row.id Nothing Nothing now
      FCMType.LiveActivityFailed err -> do
        logError $ "FAV_BUS_CARD_START_FAILED riderId=" <> person.id.getId <> " err=" <> err
        -- no card was shown, so the favourite must not look as if one runs (it would block today's retry and start a tick)
        QSavedReqLocation.updateActivityState row.id Nothing Nothing now

-- | iOS without a push-to-start token: sends the first reminder push (what is showing now, tap to open tracking). The
-- favourite is marked running BEFORE the push, so the card token the app reports after the rider taps is accepted and the
-- tick chain starts; the app starts the card itself on iOS 16.2 to 17.1.
startIosByReminder :: FavouriteBusCardFlow m r => RiderConfig -> DP.Person -> DSRL.SavedReqLocation -> CardAttributes -> CardState -> m ()
startIosByReminder riderConfig person row attributes state = case person.deviceToken of
  -- nothing can be pushed, and the run would only queue an hour of empty ticks
  Nothing -> logInfo $ "FAV_BUS_CARD_START_SKIPPED no device token riderId=" <> person.id.getId
  Just _ -> do
    now <- getCurrentTime
    QSavedReqLocation.updateActivityState row.id Nothing (Just now) now
    sendReminderPush riderConfig person attributes state >>= \case
      True -> logInfo $ "FAV_BUS_REMINDER_PUSH_SENT riderId=" <> person.id.getId
      -- no push went out, so the favourite must not look as if a card runs
      False -> QSavedReqLocation.updateActivityState row.id Nothing Nothing now

-- | How long after the first reminder push a rider with no card still gets a second one (RiderConfig overrides it).
defaultSecondPushDelaySecs :: Int
defaultSecondPushDelaySecs = 600

-- | Called by every tick. An iOS rider who has no card (no push-to-start token and the app never reported a card token)
-- gets one more reminder push, once, when the delay since the start is over.
remindIfNoCard :: FavouriteBusCardFlow m r => RiderConfig -> DP.Person -> DSRL.SavedReqLocation -> CardAttributes -> CardState -> m ()
remindIfNoCard riderConfig person row attributes state = case (platformOf person, row.activityStartedAt) of
  (Just IOS, Just startedAt)
    | isNothing person.busEtaPushToStartToken && isNothing row.activityPushToken -> do
      now <- getCurrentTime
      let delay = fromMaybe defaultSecondPushDelaySecs riderConfig.busCardSecondPushDelaySecs
      when (diffUTCTime now startedAt >= fromIntegral delay) $ do
        -- one per run: the key carries the start time, so tomorrow's run sends its own
        firstRun <- Hedis.setNxExpire (secondPushKey row.id startedAt) lastSentTtlSeconds ("1" :: Text)
        when firstRun $ void $ sendReminderPush riderConfig person attributes state
  _ -> pure ()

secondPushKey :: Id DSRL.SavedReqLocation -> UTCTime -> Text
secondPushKey locId startedAt = "FavouriteBusCard:secondPush:" <> locId.getId <> ":" <> show (unixSeconds startedAt)

-- | What the reminder push carries for the tap: the route, the boarding stop, and the first bus the card shows. With no
-- bus (no buses found) the app opens bus search instead of tracking.
data ReminderEntity = ReminderEntity
  { routeCode :: Text,
    stopCode :: Text,
    -- | what the push says: LIVE, SCHEDULED or NONE (no buses found)
    mode :: CardMode,
    vehicleNumber :: Maybe Text
  }
  deriving (Show, Eq, Generic)

instance ToJSON ReminderEntity where
  toJSON = genericToJSON defaultOptions {omitNothingFields = True}

-- | Sends the reminder push: a static sentence for the card mode, filled with the live minutes or the scheduled times.
-- Returns whether it went out. The text comes from the rider's merchant push notification rows.
sendReminderPush :: FavouriteBusCardFlow m r => RiderConfig -> DP.Person -> CardAttributes -> CardState -> m Bool
sendReminderPush riderConfig person attributes state = do
  let (kind, params) = pushContent riderConfig.timeDiffFromUtc attributes state
      key = case kind of
        PushLive -> RiderPush_FavBus_Live
        PushScheduled -> RiderPush_FavBus_Scheduled
        PushNoBus -> RiderPush_FavBus_NoBus
      -- the mode of the sentence actually sent, so it always matches the text
      pushMode = case kind of
        PushLive -> LIVE
        PushScheduled -> SCHEDULED
        PushNoBus -> NONE
      entity = Notification.Entity Notification.Person person.id.getId (ReminderEntity attributes.routeCode attributes.stopCode pushMode (listToMaybe (map (.vehicleNumber) state.buses)))
  -- The sender only logs a missing or switched-off push row and returns normally, so check the row first: without it
  -- nothing goes out, and the caller must not mark the favourite running (that would queue an hour of empty ticks).
  mbRow <- CPN.findMatchingMerchantPNByKey person.merchantOperatingCityId key Nothing Nothing person.language Nothing
  if maybe False (\(row :: DMPN.MerchantPushNotification) -> row.shouldTrigger) mbRow
    then
      withTryCatch "FavouriteBusCardSender:sendReminderPush" (Notifications.dynamicNotifyPerson person (createKeyedNotificationReq key (\r -> r {Notifications.priority = Just Notification.HIGH})) () entity Nothing params Nothing Nothing) >>= \case
        Right () -> pure True
        Left err -> do
          logError $ "FAV_BUS_REMINDER_PUSH_FAILED riderId=" <> person.id.getId <> " err=" <> show err
          pure False
    else do
      logError $ "FAV_BUS_REMINDER_PUSH_NO_ROW key=" <> show key <> " city=" <> person.merchantOperatingCityId.getId
      pure False

-- | iOS: updates with the card's own token. Does nothing when the app has not reported that token yet.
updateIos :: FavouriteBusCardFlow m r => DP.Person -> DSRL.SavedReqLocation -> CardState -> m ()
updateIos person row state = case (row.activityStartedAt, row.activityPushToken) of
  (Just startedAt, Just cardToken) -> do
    lastSent <- Hedis.get (lastSentKey row.id)
    when (shouldPush lastSent state) $ do
      now <- getCurrentTime
      let windowEnd = unixSeconds startedAt + cardWindowSeconds
          priority = if isUrgent state then "10" else "5"
          req = mkRequest cardToken "update" Nothing state priority windowEnd
      send person req >>= \case
        FCMType.LiveActivitySent -> rememberSent row.id state
        FCMType.LiveActivityTokenUnregistered -> cardTokenUnregistered person row startedAt now
        FCMType.LiveActivityFailed err -> logError $ "FAV_BUS_CARD_UPDATE_FAILED riderId=" <> person.id.getId <> " err=" <> err
  _ -> logDebug $ "FAV_BUS_CARD_UPDATE_SKIPPED not running or no card token riderId=" <> person.id.getId

-- | Android: the same data message for start, update and end. The app builds the ongoing notification from it, with one
-- notification per reminder, so each message replaces the last. High priority so it wakes a sleeping phone.
startAndroid :: FavouriteBusCardFlow m r => DP.Person -> DSRL.SavedReqLocation -> CardAttributes -> CardState -> m ()
startAndroid person row attributes state = case (row.activityStartedAt, person.deviceToken) of
  (Just _, _) -> logInfo $ "FAV_BUS_CARD_START_SKIPPED already running riderId=" <> person.id.getId
  -- without a device token nothing can be sent, and the run would only queue an hour of empty ticks
  (Nothing, Nothing) -> logInfo $ "FAV_BUS_CARD_START_SKIPPED no device token riderId=" <> person.id.getId
  (Nothing, Just _) -> do
    now <- getCurrentTime
    sent <- sendAndroid person (androidEntity "START" (expiryMs now) attributes state)
    when sent $ do
      QSavedReqLocation.updateActivityState row.id Nothing (Just now) now
      rememberSent row.id state

updateAndroid :: FavouriteBusCardFlow m r => DP.Person -> DSRL.SavedReqLocation -> CardAttributes -> CardState -> m ()
updateAndroid person row attributes state = case row.activityStartedAt of
  Just startedAt -> do
    lastSent <- Hedis.get (lastSentKey row.id)
    when (shouldPush lastSent state) $ do
      sent <- sendAndroid person (androidEntity "UPDATE" (expiryMs startedAt) attributes state)
      when sent $ rememberSent row.id state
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

-- | The end of the run that started at `startedAt`, in epoch milliseconds.
expiryMs :: UTCTime -> Integer
expiryMs startedAt = toInteger (unixSeconds startedAt + cardWindowSeconds) * 1000

-- | event is START or UPDATE; `expiresAtMs` is the end of the run (see 'expiryMs').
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

-- | The end message only has to name the reminder, which the app identifies by route and stop.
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

-- | Sends the data message through the normal notification path, so the rider's notification preference applies. It is
-- data only (the app draws the notification). Returns whether it was handed to FCM.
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

-- | No alert, so the card appears and updates silently. The stale and dismissal dates are the end of the run, as a safety
-- net if the end push never arrives. The attributes are sent only on start.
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

-- | Sends one push. A thrown error (missing config, network) becomes a failed result, so callers handle one shape.
send :: FavouriteBusCardFlow m r => DP.Person -> FCMType.LiveActivityReq -> m FCMType.LiveActivityResult
send person req =
  withTryCatch "FavouriteBusCardSender:send" (Notifications.sendLiveActivityToPerson person.merchantId person.merchantOperatingCityId person.id person.deviceToken req)
    <&> either (FCMType.LiveActivityFailed . show) identity

-- | A failed write is only logged: a start must still go on to queue its tick, and a missing entry costs at most one
-- repeated update on the next tick.
rememberSent :: FavouriteBusCardFlow m r => Id DSRL.SavedReqLocation -> CardState -> m ()
rememberSent locId state =
  withTryCatch "FavouriteBusCardSender:rememberSent" (Hedis.setExp (lastSentKey locId) state lastSentTtlSeconds)
    >>= either (\err -> logError $ "FAV_BUS_CARD_REMEMBER_FAILED favourite=" <> locId.getId <> " err=" <> show err) pure

-- | FCM answered UNREGISTERED for a Live Activity push: stop this card's run. The device token is kept, because the push
-- carries two tokens (the phone's FCM token and the card token) and the answer does not say which is dead. A dead device
-- token is still cleared by the normal push path, whose request carries only that token.
-- Only the run this update was for is cleared, so a stop edit that started a newer run meanwhile keeps it.
cardTokenUnregistered :: FavouriteBusCardFlow m r => DP.Person -> DSRL.SavedReqLocation -> UTCTime -> UTCTime -> m ()
cardTokenUnregistered person row runStartedAt now = do
  logError $ "FAV_BUS_CARD_TOKEN_UNREGISTERED riderId=" <> person.id.getId
  QSavedReqLocation.clearActivityStateIfRun row.id runStartedAt now

unixSeconds :: UTCTime -> Int
unixSeconds = floor . utcTimeToPOSIXSeconds
