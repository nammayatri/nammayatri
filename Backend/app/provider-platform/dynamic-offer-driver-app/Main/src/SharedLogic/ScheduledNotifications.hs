{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The driver's reminders of a ride (RideRelatedNotificationConfig rows): sent at the event they are on, queued for a
-- time after it (ScheduledRideNotificationsToDriver). The sending itself ('sendCommunicationToDriver') lives here so
-- the job and the ride's events use one path.
module SharedLogic.ScheduledNotifications where

import qualified Data.Aeson as A
import qualified Data.HashMap.Strict as HM
import qualified Data.Text as T
import qualified Domain.Types as DTC
import qualified Domain.Types.Booking as DB
import qualified Domain.Types.CallStatus as SCS
import qualified Domain.Types.Common as DInfo
import qualified Domain.Types.DriverInformation as Fields
import Domain.Types.Merchant
import qualified Domain.Types.MerchantMessage as Fields
import Domain.Types.MerchantOperatingCity
import qualified Domain.Types.MerchantPushNotification as Fields
import qualified Domain.Types.Overlay as DOverlay
import Domain.Types.Person
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DR
import Domain.Types.RideRelatedNotificationConfig
import qualified Domain.Types.RideRelatedNotificationConfig as DRN
import Domain.Types.TranslationKeys (DriverPushKey (..))
import Domain.Types.TransporterConfig hiding (PickupNudgeChannel (..))
import Kernel.External.Call.Interface.Types
import Kernel.External.Encryption (decrypt)
import Kernel.External.Types (Language (..), SchedulerFlow)
import Kernel.Prelude
import Kernel.Sms.Config (SmsConfig (..))
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import SharedLogic.Allocator
import Storage.Beam.SchedulerJob ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantMessage as CMM
import qualified Storage.CachedQueries.Merchant.MerchantPushNotification as CPN
import qualified Storage.CachedQueries.Merchant.Overlay as CMO
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.CallStatus as QCallStatus
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.Person as QPerson
import Tools.Call
import Tools.Error
import qualified Tools.Fields as Fields
import Tools.Notifications
import qualified Tools.SMS as Sms

-- | A row's time for this ride: around its event (ride assigned, pickup, start, end), as the row says. Nothing when the
-- row is not for this booking, or is a PreEvent whose time has passed.
reminderDueIn :: DB.Booking -> DR.Ride -> UTCTime -> DRN.RideRelatedNotificationConfig -> Maybe NominalDiffTime
reminderDueIn booking ride now DRN.RideRelatedNotificationConfig {..} = do
  let eventAt = case timeDiffEvent of
        DRN.RIDE_ASSIGNED -> ride.createdAt -- gives the time of TRIP_ASSIGNED
        DRN.PICKUP_TIME -> booking.startTime -- scheduled time
        DRN.START_TIME -> fromMaybe now ride.tripStartTime
        DRN.END_TIME -> fromMaybe now ride.tripEndTime
      currentTimeDiffFromEventTime = diffUTCTime eventAt now
      toSchedule = if onScheduledBooking then booking.isScheduled else True
  guard (toSchedule && (eventTime /= DRN.PreEvent || currentTimeDiffFromEventTime >= timeDiff))
  pure $ if eventTime == DRN.PostEvent then currentTimeDiffFromEventTime + timeDiff else currentTimeDiffFromEventTime - timeDiff

-- | A row's reminder for this ride. At the event (its time is now or past): sent here, as the ride's own push is, no
-- job. After it: one job for that time ('queueReminderUpdate'). One row is one reminder: several reminders before the
-- pickup are several rows (30, 20 and 10 minutes before), never a repeat of one. A send that fails here is logged and
-- dropped: a reminder must never fail the assignment or start it is sent from.
pushReminderUpdatesInScheduler :: (ScheduleNotificationFlow m r, HasKafkaProducer r, HasField "blackListedJobs" r [Text]) => DB.Booking -> DR.Ride -> UTCTime -> Id DP.Person -> DRN.RideRelatedNotificationConfig -> m ()
pushReminderUpdatesInScheduler booking ride now driverId row =
  whenJust (reminderDueIn booking ride now row) $ \dueIn ->
    if dueIn <= 0
      then
        withTryCatch "sendDriverReminderNow" (sendDriverReminderNow booking driverId row) >>= \case
          Left err -> logError $ "driver reminder " <> row.notificationKey <> " not sent for booking " <> booking.id.getId <> ": " <> show err
          Right () -> pure ()
      else queueReminderUpdate booking ride now driverId row

-- | A row's reminder for this ride as a job at its time, at the event too: for a caller that cannot send itself (the
-- ride events consumer).
queueReminderUpdate :: (MonadFlow m, SchedulerFlow r, EsqDBFlow m r, CacheFlow m r, HasField "blackListedJobs" r [Text]) => DB.Booking -> DR.Ride -> UTCTime -> Id DP.Person -> DRN.RideRelatedNotificationConfig -> m ()
queueReminderUpdate booking ride now driverId row@DRN.RideRelatedNotificationConfig {..} =
  whenJust (reminderDueIn booking ride now row) $ \dueIn ->
    createJobIn @_ @'ScheduledRideNotificationsToDriver (Just booking.providerId) (Just booking.merchantOperatingCityId) (max 2 dueIn) $
      ScheduledRideNotificationsToDriverJobData
        { merchantId = booking.providerId,
          merchantOperatingCityId = booking.merchantOperatingCityId,
          timeDiffEvent = timeDiffEvent,
          bookingStatus = onBookingStatus,
          notificationType = notificationType,
          notificationKey = notificationKey,
          onlyIfOffline = onlyIfOffline,
          bookingId = booking.id,
          driverId = driverId
        }

-- | A row's reminder to the ride's driver, now: by the row's channel and key, unless the row is for an offline driver
-- and the driver is online.
sendDriverReminderNow :: (ScheduleNotificationFlow m r, HasKafkaProducer r) => DB.Booking -> Id DP.Person -> DRN.RideRelatedNotificationConfig -> m ()
sendDriverReminderNow booking driverId row = do
  driverInfo <- QDI.findById driverId >>= fromMaybeM DriverInfoNotFound
  let isNotificationRequired = not row.onlyIfOffline || (driverInfo.mode /= Just DInfo.ONLINE)
  when isNotificationRequired $ do
    merchant <- CQM.findById booking.providerId >>= fromMaybeM (MerchantDoesNotExist booking.providerId.getId)
    transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound booking.merchantOperatingCityId.getId)
    let maybeAppId = (HM.lookup RentalAppletID . exotelMap) =<< transporterConfig.exotelAppIdMapping
    sendCommunicationToDriver $
      SendCommunicationToDriverReq
        { notificationType = row.notificationType,
          notificationKey = row.notificationKey,
          maybeAppId,
          entityId = Just booking.id.getId,
          messageTransformer = formatMessageTransformer booking merchant.shortId,
          merchant,
          merchantOpCityId = booking.merchantOperatingCityId,
          driverId
        }

type ScheduleNotificationFlow m r =
  ( EncFlow m r,
    CacheFlow m r,
    MonadFlow m,
    EsqDBFlow m r,
    HasFlowEnv m r '["smsCfg" ::: SmsConfig],
    SchedulerFlow r,
    Hedis.HedisLTSFlowEnv r
  )

formatMessageTransformer :: DB.Booking -> ShortId Merchant -> (Text, Text) -> (Text, Text)
formatMessageTransformer booking merchantShortId (title, body) = do
  let isRentalOrIntercity = case booking.tripCategory of
        DTC.Rental _ -> "Rental"
        DTC.IntercityRental _ _ -> "Rental"
        DTC.InterCity _ _ -> "InterCity"
        _ -> ""
      driverPartnerName = case merchantShortId.getShortId of
        "BRIDGE_CABS_PARTNER" -> "Bridge Cabs"
        "JATRI_SAATHI_PARTNER" -> "Jatri Saathi"
        "YATRI_PARTNER" -> "Yatri"
        _ -> "Namma Yatri"
  let formattedTitle = T.replace "{#isRentalOrIntercity#}" isRentalOrIntercity title
      fullAddress = fromMaybe "" booking.fromLocation.address.fullAddress
      formattedBody = T.replace "{#pickupAddress#}" fullAddress $ T.replace "{#isRentalOrIntercity#}" isRentalOrIntercity $ T.replace "{#driverPartnerName#}" driverPartnerName body
  (formattedTitle, formattedBody)

data SendCommunicationToDriverReq = SendCommunicationToDriverReq
  { notificationType :: NotificationType,
    notificationKey :: Text,
    maybeAppId :: Maybe Text,
    entityId :: Maybe Text,
    messageTransformer :: (Text, Text) -> (Text, Text),
    merchant :: Merchant,
    merchantOpCityId :: Id MerchantOperatingCity,
    driverId :: Id Person
  }

sendCommunicationToDriver ::
  (ScheduleNotificationFlow m r, HasKafkaProducer r, Hedis.HedisLTSFlowEnv r) =>
  SendCommunicationToDriverReq ->
  m ()
sendCommunicationToDriver SendCommunicationToDriverReq {..} = do
  driver <- QPerson.findById driverId >>= fromMaybeM (PersonDoesNotExist driverId.getId)
  mobileNumber <- mapM decrypt driver.mobileNumber >>= fromMaybeM (PersonFieldNotPresent "mobileNumber")
  countryCode <- driver.mobileCountryCode & fromMaybeM (PersonFieldNotPresent "mobileCountryCode")
  let phoneNumber = countryCode <> mobileNumber
  case notificationType of
    CALL -> do
      callStatusId <- generateGUID
      let callReq =
            InitiateCallReq
              { fromPhoneNum = phoneNumber,
                toPhoneNum = Nothing,
                attachments = Attachments $ CallAttachments {callStatusId, entityId = fromMaybe driverId.getId entityId},
                appletId = maybeAppId
              }
      exotelResponse <- initiateCall merchant.id merchantOpCityId callReq
      callStatus <- buildCallStatus callStatusId exotelResponse
      void $ QCallStatus.create callStatus
    PN -> do
      merchantPN <- CPN.findMatchingMerchantPNByKey merchantOpCityId (DriverPush_Untyped notificationKey) Nothing Nothing driver.language Nothing >>= fromMaybeM (MerchantPNNotFound merchantOpCityId.getId notificationKey)
      let entityData = generateReq merchantPN.title merchantPN.body
      notifyDriverOnEvents merchantOpCityId driverId driver.deviceToken entityData merchantPN.fcmNotificationType
    OVERLAY -> do
      overlayKey <- A.decode (A.encode notificationKey) & fromMaybeM (InvalidRequest "Invalid overlay key for Notification")
      merchantOverlay <- CMO.findByMerchantOpCityIdPNKeyLangaugeUdfVehicleCategory merchantOpCityId overlayKey ENGLISH Nothing Nothing Nothing >>= fromMaybeM (OverlayKeyNotFound notificationKey)
      let (title, description) = messageTransformer ((fromMaybe "" merchantOverlay.title), (fromMaybe "" merchantOverlay.description))
      let overlay :: DOverlay.Overlay = merchantOverlay {DOverlay.title = Just title, DOverlay.description = Just description}
      sendOverlay merchantOpCityId driver $ mkOverlayReq overlay
    SMS -> do
      smsCfg <- asks (.smsCfg)
      messageKey <- A.decode (A.encode notificationKey) & fromMaybeM (InvalidRequest "Invalid message key for SMS")
      merchantMessage <- CMM.findByMerchantOpCityIdAndMessageKeyLanguageVehicleCategory merchantOpCityId messageKey driver.language Nothing Nothing >>= fromMaybeM (MerchantMessageNotFound merchantOpCityId.getId notificationKey)
      let sender = fromMaybe smsCfg.sender merchantMessage.senderHeader
          (_, messageBody) = messageTransformer ("", merchantMessage.message)
      Sms.sendSMS merchant.id merchantOpCityId (Sms.SendSMSReq (Sms.prebuiltSmsBody messageBody) phoneNumber sender merchantMessage.templateId merchantMessage.messageType) >>= Sms.checkSmsResult
    _ -> pure () -- WHATSAPP or Other Notifications can be implemented here
  where
    generateReq notifTitle notifBody = do
      let (title, message) = messageTransformer (notifTitle, notifBody)
      mkNotifReq (fromMaybe driverId.getId entityId) (prebuiltPushContent title message)

    buildCallStatus callStatusId exotelResponse = do
      now <- getCurrentTime
      return $
        SCS.CallStatus
          { id = callStatusId,
            callId = exotelResponse.callId,
            entityId,
            dtmfNumberUsed = Nothing,
            status = exotelResponse.callStatus,
            conversationDuration = 0,
            recordingUrl = Nothing,
            merchantId = Just merchant.id.getId,
            merchantOperatingCityId = Just merchantOpCityId,
            callService = Just Exotel,
            callAttempt = Just SCS.Resolved,
            callError = Nothing,
            createdAt = now,
            aiCallAnalyzed = Nothing
          }
