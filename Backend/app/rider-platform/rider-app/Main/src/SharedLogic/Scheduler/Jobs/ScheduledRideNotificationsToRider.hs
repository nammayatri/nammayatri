{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# OPTIONS_GHC -Wno-deprecations #-}

module SharedLogic.Scheduler.Jobs.ScheduledRideNotificationsToRider where

import qualified Data.Aeson as A
import qualified Data.HashMap.Strict as HM
import qualified Data.Text as T
import qualified Domain.Action.UI.Call as DCall
import qualified Domain.Types.Booking as DB
import qualified Domain.Types.BookingStatus as DB
import Domain.Types.CallStatus
import Domain.Types.Merchant
import qualified Domain.Types.MerchantMessage as Fields
import Domain.Types.MerchantOperatingCity
import qualified Domain.Types.MerchantPushNotification as Fields
import Domain.Types.Person as DPerson
import Domain.Types.Ride as DRide
import Domain.Types.RideRelatedNotificationConfig
import Domain.Types.RiderConfig
import Domain.Types.TranslationKey (storedText)
import Domain.Types.TranslationKeys (RiderPushKey (..), RiderTranslationKey (..))
import qualified Kernel.External.Call.Interface.Types as Call
import Kernel.External.Encryption (decrypt)
import Kernel.External.Types (SchedulerFlow)
import Kernel.Prelude
import Kernel.Sms.Config (SmsConfig (..))
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import Lib.Scheduler
import qualified Lib.Yudhishthira.Types as LYT
import SharedLogic.JobScheduler
import qualified Storage.CachedQueries.Merchant.MerchantMessage as CMM
import qualified Storage.CachedQueries.Merchant.MerchantPushNotification as CPN
import qualified Storage.CachedQueries.Translations as CQTranslations
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Booking as QB
import qualified Storage.Queries.CallStatus as QCallStatus
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QR
import qualified Tools.Call as Call
import Tools.Error
import Tools.Notifications
import qualified Tools.SMS as Sms

type ScheduleNotificationFlow m r =
  ( EncFlow m r,
    CacheFlow m r,
    MonadFlow m,
    EsqDBFlow m r,
    HasFlowEnv m r '["smsCfg" ::: SmsConfig],
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    SchedulerFlow r,
    HasKafkaProducer r
  )

sendScheduledRideNotificationsToRider ::
  ScheduleNotificationFlow m r =>
  Job 'ScheduledRideNotificationsToRider ->
  m ExecutionResult
sendScheduledRideNotificationsToRider Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) do
  let jobData = jobInfo.jobData
      merchantOperatingCityId = jobData.merchantOperatingCityId
      bookingId = jobData.bookingId
      personId = jobData.personId
      notificationType = jobData.notificationType
      notificationKey = jobData.notificationKey
  booking <- QB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
  ride <- QR.findOneByBookingId bookingId >>= fromMaybeM (RideDoesNotExist bookingId.getId)
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist booking.merchantOperatingCityId.getId)
  let maybeAppId = (HM.lookup RentalAppletID . exotelMap) =<< riderConfig.exotelAppIdMapping
  unless (booking.status `elem` (DB.CANCELLED : DB.replacedBookingStatuses)) $
    sendCommunicationToCustomer $
      SendCommunicationToCustomerReq
        { rideId = Just ride.id,
          messageTransformer = formatMessageTransformer riderConfig booking ride,
          configInExperimentVersions = booking.configInExperimentVersions,
          merchantId = booking.merchantId,
          ..
        }
  return Complete

-- | A reminder's title and body for the rider: the trip kind named in the rider's language where its key has a row, and
-- the ride's OTPs and start time in place of their placeholders.
formatMessageTransformer :: ScheduleNotificationFlow m r => RiderConfig -> DB.Booking -> DRide.Ride -> DPerson.Person -> (Text, Text) -> m (Text, Text)
formatMessageTransformer riderConfig booking ride person (title, body) = do
  isRentalOrIntercity <- case booking.bookingDetails of
    DB.RentalDetails _ -> fromMaybe "Rental" . storedText <$> CQTranslations.findTextByKey booking.merchantOperatingCityId person.language TripCategory_Name_Rental
    DB.InterCityDetails _ -> fromMaybe "InterCity" . storedText <$> CQTranslations.findTextByKey booking.merchantOperatingCityId person.language TripCategory_Name_InterCity
    _ -> pure ""
  let formattedTitle = T.replace "{#isRentalOrIntercity#}" isRentalOrIntercity title
      rideStartOtp = if fromMaybe False ride.enableOtpLessRide then "" else ride.otp
      rideEndOtp = fromMaybe "" ride.endOtp
      rideStartTime = showLocalTime riderConfig.timeDiffFromUtc booking.startTime
      formattedBody = T.replace "{#rideStartOtp#}" rideStartOtp $ T.replace "{#rideEndOtp#}" rideEndOtp $ T.replace "{#isRentalOrIntercity#}" isRentalOrIntercity $ T.replace "{#rideStartTime#}" rideStartTime body
  pure (formattedTitle, formattedBody)

sendTagActionNotification ::
  ScheduleNotificationFlow m r =>
  Job 'ScheduleTagActionNotification ->
  m ExecutionResult
sendTagActionNotification Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) do
  let jobData = jobInfo.jobData
      merchantOperatingCityId = jobData.merchantOperatingCityId
      personId = jobData.personId
      notificationType = jobData.notificationType
      notificationKey = jobData.notificationKey
      merchantId = jobData.merchantId
  sendCommunicationToCustomer $ SendCommunicationToCustomerReq {maybeAppId = Nothing, rideId = Nothing, messageTransformer = const pure, configInExperimentVersions = [], ..}
  return Complete

data SendCommunicationToCustomerReq m = SendCommunicationToCustomerReq
  { notificationType :: NotificationType,
    notificationKey :: Text,
    maybeAppId :: Maybe Text,
    rideId :: Maybe (Id DRide.Ride),
    -- | Fills the text's placeholders for the rider it goes to.
    messageTransformer :: DPerson.Person -> (Text, Text) -> m (Text, Text),
    merchantId :: Id Merchant,
    merchantOperatingCityId :: Id MerchantOperatingCity,
    configInExperimentVersions :: [LYT.ConfigVersionMap],
    personId :: Id DPerson.Person
  }

sendCommunicationToCustomer ::
  (ScheduleNotificationFlow m r, HasKafkaProducer r) =>
  SendCommunicationToCustomerReq m ->
  m ()
sendCommunicationToCustomer SendCommunicationToCustomerReq {..} = do
  person <- QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  mobileNumber <- mapM decrypt person.mobileNumber >>= fromMaybeM (PersonFieldNotPresent "mobileNumber")
  countryCode <- person.mobileCountryCode & fromMaybeM (PersonFieldNotPresent "mobileCountryCode")
  let phoneNumber = countryCode <> mobileNumber
  case notificationType of
    CALL -> do
      callStatusId <- generateGUID
      let callReq =
            Call.InitiateCallReq
              { fromPhoneNum = phoneNumber,
                toPhoneNum = Nothing,
                attachments = Call.Attachments $ DCall.CallAttachments {callStatusId = callStatusId, rideId = rideId},
                appletId = maybeAppId
              }
      exotelResponse <- Call.initiateCall merchantId merchantOperatingCityId callReq
      whenJust rideId $ \id -> logTagInfo ("RideId: " <> id.getId) "IVR Call initiated to rider."
      callStatus <- buildCallStatus callStatusId exotelResponse
      QCallStatus.create callStatus
    PN -> do
      merchantPN <- CPN.findMatchingMerchantPNByKey merchantOperatingCityId (RiderPush_Untyped notificationKey) Nothing Nothing person.language (Just configInExperimentVersions) >>= fromMaybeM (MerchantPNNotFound merchantOperatingCityId.getId notificationKey)
      (title, message) <- messageTransformer person (merchantPN.title, merchantPN.body)
      notifyPersonOnEvents person NotifReq {title, message} merchantPN.fcmNotificationType (Just merchantPN.notificationCategory)
    SMS -> do
      smsCfg <- asks (.smsCfg)
      messageKey <- A.decode (A.encode notificationKey) & fromMaybeM (InvalidRequest "Invalid message key for SMS")
      merchantMessage <- CMM.findByMerchantOperatingCityIdAndMessageKeyLanguage merchantOperatingCityId messageKey person.language (Just configInExperimentVersions) >>= fromMaybeM (MerchantMessageNotFound merchantOperatingCityId.getId notificationKey)
      let sender = fromMaybe smsCfg.sender merchantMessage.senderHeader
      (_, smsReqBody) <- messageTransformer person ("", merchantMessage.message)
      Sms.sendSMS person.merchantId merchantOperatingCityId (Sms.SendSMSReq (Sms.prebuiltSmsBody smsReqBody) phoneNumber sender merchantMessage.templateId merchantMessage.messageType) -- TODO: append SMS heading
        >>= Sms.checkSmsResult
    _ -> pure ()
  where
    buildCallStatus callStatusId exotelResponse = do
      now <- getCurrentTime
      return $
        CallStatus
          { id = callStatusId,
            callId = exotelResponse.callId,
            rideId = rideId,
            dtmfNumberUsed = Nothing,
            status = exotelResponse.callStatus,
            callAttempt = Nothing,
            conversationDuration = 0,
            recordingUrl = Nothing,
            merchantId = Just merchantId.getId,
            merchantOperatingCityId = Just merchantOperatingCityId,
            callService = Just Call.Exotel,
            callError = Nothing,
            createdAt = now,
            updatedAt = now,
            customerIvrResponse = Nothing
          }
