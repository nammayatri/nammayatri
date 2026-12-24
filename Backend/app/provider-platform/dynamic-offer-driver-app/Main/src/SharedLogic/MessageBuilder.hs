{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.MessageBuilder
  ( SmsBody,
    smsBodyText,
    prebuiltSmsBody,
    SendSMSReq (..),
    buildSendSmsReq,
    BuildSendOTPMessageReq (..),
    buildSendOTPMessage,
    WelcomeToPlatformMessageReq (..),
    buildWelcomeToPlatformMessage,
    buildSendAlternateNumberOTPMessage,
    BuildEndRideMessageReq (..),
    buildEndRideMessage,
    BuildOnboardingMessageReq (..),
    buildOnboardingMessage,
    BuildBookingMessageReq (..),
    buildBookingMessage,
    BuildCollectCashMessageReq (..),
    buildCollectCashMessage,
    BuildSendPaymentLinkReq (..),
    buildSendPaymentLink,
    BuildGenericMessageReq (..),
    buildGenericMessage,
    addBroadcastMessageToKafka,
    BuildFleetJoiningMessageReq (..),
    buildFleetJoiningMessage,
    BuildOperatorJoinAndDownloadAppMessageReq (..),
    buildOperatorJoinAndDownloadAppMessage,
    BuildOperatorJoiningMessageReq (..),
    buildOperatorJoiningMessage,
    BuildDownloadAppMessageReq (..),
    buildFleetJoinAndDownloadAppMessage,
    BuildDriverOnboardingLinkMessageReq (..),
    buildDriverOnboardingLinkMessage,
    shortenOnboardingLink,
    templateText,
    BuildSendReceiptMessageReq (..),
    buildSendReceiptMessage,
    BuildOperatorDeepLinkAuthMessage (..),
    buildOperatorDeepLinkAuthMessage,
    BuildFleetLinkUnlinkSuccessMessageReq (..),
    buildFleetLinkSuccessMessage,
    buildFleetUnlinkSuccessMessage,
    BuildDriverPayoutMessageReq (..),
    buildDriverPayoutMessage,
    BuildDocumentExpiryReminderMessageReq (..),
    buildDocumentExpiryReminderMessage,
    BuildSOSAlertMessageReq (..),
    buildSOSAlertMessage,
    BuildAddedAsEmergencyContactMessageReq (..),
    buildAddedAsEmergencyContactMessage,
  )
where

import qualified Data.Map as M
import qualified Data.Text as T
import Data.Time (defaultTimeLocale, formatTime)
import qualified Domain.Types.MerchantMessage as DMM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Message as Message
import qualified Domain.Types.MessageTranslation as Fields
import qualified Domain.Types.Person as P
import qualified Domain.Types.VehicleCategory as DVC
import Kernel.Beam.Functions as B
import Kernel.External.Types (Language)
import Kernel.Prelude
import Kernel.Sms.Config (SmsConfig (..))
import Kernel.Streaming.Kafka.Commons
import Kernel.Streaming.Kafka.Producer
import Kernel.Streaming.Kafka.Producer.Types
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Storage.CachedQueries.Merchant.MerchantMessage as QMM
import qualified Storage.Queries.MessageTranslation as MTQuery
import Tools.Error
import qualified UrlShortner.Common as UrlShortner

templateText :: Text -> Text
templateText txt = "{#" <> txt <> "#}"

-- | The text an SMS carries: a @merchant_message@ row's text with its placeholders filled (the @build*Message@
-- functions here), or 'prebuiltSmsBody' for text that is final before it gets here. Only this module builds one.
newtype SmsBody = SmsBody Text

smsBodyText :: SmsBody -> Text
smsBodyText (SmsBody text) = text

-- | For text that is already final: typed by ops (dashboard broadcasts, document decision templates), handed over by
-- another service (internal SMS API, notification webhooks) or transformed by hand after the row lookup. Never a
-- string literal: a message a user reads belongs in a @merchant_message@ row.
prebuiltSmsBody :: Text -> SmsBody
prebuiltSmsBody = SmsBody

-- | 'Kernel.External.SMS.SendSMSReq' with the body typed; 'Tools.SMS.sendSMS' converts it back.
data SendSMSReq = SendSMSReq
  { smsBody :: SmsBody,
    phoneNumber :: Text,
    sender :: Text,
    templateId :: Text,
    messageType :: Maybe Text
  }

type BuildMessageFlow m r =
  ( HasFlowEnv m r '["smsCfg" ::: SmsConfig],
    EsqDBFlow m r,
    CacheFlow m r
  )

type SmsReqBuilder = Text -> SendSMSReq

buildSendSmsReq :: BuildMessageFlow m r => DMM.MerchantMessage -> [(Text, Text)] -> m SmsReqBuilder
buildSendSmsReq merchantMessage vars = do
  smsCfg <- asks (.smsCfg)
  let smsBody = foldl' (\msg (findKey, replaceVal) -> T.replace (templateText findKey) replaceVal msg) merchantMessage.message vars
      sender = fromMaybe smsCfg.sender merchantMessage.senderHeader
      templateId = merchantMessage.templateId
  return $ \phoneNumber -> SendSMSReq (SmsBody smsBody) phoneNumber sender templateId merchantMessage.messageType

data BuildSendPaymentLinkReq = BuildSendPaymentLinkReq
  { paymentLink :: Text,
    amount :: Text
  }
  deriving (Generic)

buildSendPaymentLink :: (EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Maybe Language -> BuildSendPaymentLinkReq -> m (Maybe Text, SmsBody, Text, Maybe Text)
buildSendPaymentLink merchantOpCityId mbLanguage req = do
  merchantMessage <-
    QMM.findByMerchantOpCityIdAndMessageKeyLanguageVehicleCategory merchantOpCityId DMM.SEND_PAYMENT_LINK mbLanguage Nothing Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOpCityId.getId (show DMM.SEND_PAYMENT_LINK))
  let msg =
        merchantMessage.message
          & T.replace (templateText "paymentLink") req.paymentLink
          & T.replace (templateText "amount") req.amount

  pure (merchantMessage.senderHeader, SmsBody msg, merchantMessage.templateId, merchantMessage.messageType)

data BuildSendOTPMessageReq = BuildSendOTPMessageReq
  { otp :: Text,
    hash :: Text
  }
  deriving (Generic)

buildSendOTPMessage :: (EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Maybe Language -> BuildSendOTPMessageReq -> m (Maybe Text, SmsBody, Text, Maybe Text)
buildSendOTPMessage merchantOpCityId mbLanguage req = do
  merchantMessage <-
    QMM.findByMerchantOpCityIdAndMessageKeyLanguageVehicleCategory merchantOpCityId DMM.SEND_OTP mbLanguage Nothing Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOpCityId.getId (show DMM.SEND_OTP))
  let msg =
        merchantMessage.message
          & T.replace (templateText "otp") req.otp
          & T.replace (templateText "hash") req.hash

  pure (merchantMessage.senderHeader, SmsBody msg, merchantMessage.templateId, merchantMessage.messageType)

newtype WelcomeToPlatformMessageReq = WelcomeToPlatformMessageReq
  { orgName :: Text
  }
  deriving (Generic)

buildWelcomeToPlatformMessage :: (EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> WelcomeToPlatformMessageReq -> m (Maybe Text, SmsBody, Text, Maybe Text)
buildWelcomeToPlatformMessage merchantOpCityId req = do
  merchantMessage <-
    QMM.findByMerchantOpCityIdAndMessageKeyLanguageVehicleCategory merchantOpCityId DMM.WELCOME_TO_PLATFORM Nothing Nothing Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOpCityId.getId (show DMM.WELCOME_TO_PLATFORM))
  let msg =
        merchantMessage.message
          & T.replace (templateText "orgName") req.orgName
  pure (merchantMessage.senderHeader, SmsBody msg, merchantMessage.templateId, merchantMessage.messageType)

buildSendAlternateNumberOTPMessage :: (EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Maybe Language -> BuildSendOTPMessageReq -> m (Maybe Text, SmsBody, Text, Maybe Text)
buildSendAlternateNumberOTPMessage merchantOpCityId mbLanguage req = do
  merchantMessage <-
    QMM.findByMerchantOpCityIdAndMessageKeyLanguageVehicleCategory merchantOpCityId DMM.ALTERNATE_NUMBER_OTP mbLanguage Nothing Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOpCityId.getId (show DMM.ALTERNATE_NUMBER_OTP))
  let msg =
        merchantMessage.message
          & T.replace (templateText "otp") req.otp
          & T.replace (templateText "hash") req.hash

  pure (merchantMessage.senderHeader, SmsBody msg, merchantMessage.templateId, merchantMessage.messageType)

data BuildEndRideMessageReq = BuildEndRideMessageReq
  { rideAmount :: Text,
    rideShortId :: Text
  }
  deriving (Generic)

buildEndRideMessage :: (EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Maybe Language -> BuildEndRideMessageReq -> m (Maybe Text, SmsBody, Text, Maybe Text)
buildEndRideMessage merchantOpCityId mbLanguage req = do
  merchantMessage <-
    QMM.findByMerchantOpCityIdAndMessageKeyLanguageVehicleCategory merchantOpCityId DMM.END_RIDE_MESSAGE mbLanguage Nothing Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOpCityId.getId (show DMM.END_RIDE_MESSAGE))
  let msg =
        merchantMessage.message
          & T.replace (templateText "rideAmount") req.rideAmount
          & T.replace (templateText "rideId") req.rideShortId

  pure (merchantMessage.senderHeader, SmsBody msg, merchantMessage.templateId, merchantMessage.messageType)

data BuildOnboardingMessageReq = BuildOnboardingMessageReq {}
  deriving (Generic)

buildOnboardingMessage :: (EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Maybe Language -> BuildOnboardingMessageReq -> m (Maybe Text, SmsBody, Text, Maybe Text)
buildOnboardingMessage merchantOpCityId mbLanguage _ = do
  merchantMessage <-
    QMM.findByMerchantOpCityIdAndMessageKeyLanguageVehicleCategory merchantOpCityId DMM.ONBOARDING_YATRI_MESSAGE mbLanguage Nothing Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOpCityId.getId (show DMM.ONBOARDING_YATRI_MESSAGE))

  pure (merchantMessage.senderHeader, SmsBody merchantMessage.message, merchantMessage.templateId, merchantMessage.messageType)

data BuildBookingMessageReq = BuildBookingMessageReq
  { otp :: Text,
    amount :: Text
  }
  deriving (Generic)

buildBookingMessage :: (EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Maybe Language -> BuildBookingMessageReq -> m (Maybe Text, SmsBody, Text, Maybe Text)
buildBookingMessage merchantOpCityId mbLanguage req = do
  merchantMessage <-
    QMM.findByMerchantOpCityIdAndMessageKeyLanguageVehicleCategory merchantOpCityId DMM.BOOKING_MESSAGE mbLanguage Nothing Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOpCityId.getId (show DMM.BOOKING_MESSAGE))
  let msg =
        merchantMessage.message
          & T.replace (templateText "otp") req.otp
          & T.replace (templateText "amount") req.amount

  pure (merchantMessage.senderHeader, SmsBody msg, merchantMessage.templateId, merchantMessage.messageType)

newtype BuildCollectCashMessageReq = BuildCollectCashMessageReq
  { amount :: Text
  }
  deriving (Generic)

buildCollectCashMessage :: (EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Maybe Language -> BuildCollectCashMessageReq -> m (Maybe Text, SmsBody, Text, Maybe Text)
buildCollectCashMessage merchantOpCityId mbLanguage req = do
  merchantMessage <-
    QMM.findByMerchantOpCityIdAndMessageKeyLanguageVehicleCategory merchantOpCityId DMM.CASH_COLLECTED_MESSAGE mbLanguage Nothing Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOpCityId.getId (show DMM.CASH_COLLECTED_MESSAGE))
  let msg =
        merchantMessage.message
          & T.replace (templateText "amount") req.amount

  pure (merchantMessage.senderHeader, SmsBody msg, merchantMessage.templateId, merchantMessage.messageType)

data BuildDriverPayoutMessageReq = BuildDriverPayoutMessageReq
  { payoutAmount :: Text,
    bookingId :: Maybe Text
  }
  deriving (Generic)

buildDriverPayoutMessage ::
  (EsqDBFlow m r, CacheFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  Maybe Language ->
  BuildDriverPayoutMessageReq ->
  m (Maybe Text, SmsBody, Text, Maybe Text)
buildDriverPayoutMessage merchantOpCityId mbLanguage req = do
  merchantMessage <-
    QMM.findByMerchantOpCityIdAndMessageKeyLanguageVehicleCategory merchantOpCityId DMM.DRIVER_PAYOUT mbLanguage Nothing Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOpCityId.getId (show DMM.DRIVER_PAYOUT))
  let baseUrl = fromMaybe "" merchantMessage.jsonData.var1
      payoutUrl = baseUrl <> "id=" <> fromMaybe "" req.bookingId
  let msg =
        merchantMessage.message
          & T.replace (templateText "numeric") req.payoutAmount
          & T.replace (templateText "url") payoutUrl
  pure (merchantMessage.senderHeader, SmsBody msg, merchantMessage.templateId, merchantMessage.messageType)

data BuildSOSAlertMessageReq = BuildSOSAlertMessageReq
  { userName :: Text,
    rideLink :: Text,
    rideEndTime :: Maybe Text,
    isRideEnded :: Bool
  }
  deriving (Generic)

buildSOSAlertMessage ::
  (BuildMessageFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  BuildSOSAlertMessageReq ->
  m SmsReqBuilder
buildSOSAlertMessage merchantOperatingCityId req = do
  let messageKey = if req.isRideEnded then DMM.POST_RIDE_SOS else DMM.SEND_SOS_ALERT
      -- Post-ride SMS: use a meaningful placeholder when rideEndTime is missing to avoid confusing empty text
      rideEndTimeParam = fromMaybe "time unknown" req.rideEndTime
      smsParams = if req.isRideEnded then [("userName", req.userName), ("rideEndTime", rideEndTimeParam)] else [("userName", req.userName), ("rideLink", req.rideLink)]
  merchantMessage <-
    QMM.findByMerchantOpCityIdAndMessageKeyLanguageVehicleCategory merchantOperatingCityId messageKey Nothing Nothing Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOperatingCityId.getId (show messageKey))
  buildSendSmsReq merchantMessage smsParams

newtype BuildAddedAsEmergencyContactMessageReq = BuildAddedAsEmergencyContactMessageReq
  { userName :: Text
  }
  deriving (Generic)

-- | The SMS sent to a contact a driver adds as an emergency contact. Nothing when the city has no
-- ADDED_AS_EMERGENCY_CONTACT row, so the row is the per-city switch. The row's json_data.var1 holds the app link.
buildAddedAsEmergencyContactMessage ::
  (BuildMessageFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  BuildAddedAsEmergencyContactMessageReq ->
  m (Maybe SmsReqBuilder)
buildAddedAsEmergencyContactMessage merchantOperatingCityId req = do
  mbMerchantMessage <-
    QMM.findByMerchantOpCityIdAndMessageKeyLanguageVehicleCategory merchantOperatingCityId DMM.ADDED_AS_EMERGENCY_CONTACT Nothing Nothing Nothing
  forM mbMerchantMessage $ \merchantMessage ->
    buildSendSmsReq merchantMessage [("userName", req.userName), ("appUrl", fromMaybe "" merchantMessage.jsonData.var1)]

data BuildGenericMessageReq = BuildGenericMessageReq {}
  deriving (Generic)

buildGenericMessage :: (EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Maybe Language -> DMM.MessageKey -> Maybe DVC.VehicleCategory -> BuildGenericMessageReq -> m (Maybe Text, SmsBody, Text, Maybe Text)
buildGenericMessage merchantOpCityId mbLanguage messageKey vehicleCategory _ = do
  merchantMessage <-
    QMM.findByMerchantOpCityIdAndMessageKeyLanguageVehicleCategory merchantOpCityId messageKey mbLanguage vehicleCategory Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOpCityId.getId (show messageKey))
  let jsonData = merchantMessage.jsonData
  let msg =
        merchantMessage.message
          & T.replace (templateText "var1") (fromMaybe "" jsonData.var1)
          & T.replace (templateText "var2") (fromMaybe "" jsonData.var2)
          & T.replace (templateText "var3") (fromMaybe "" jsonData.var3)

  pure (merchantMessage.senderHeader, SmsBody msg, merchantMessage.templateId, merchantMessage.messageType)

addBroadcastMessageToKafka :: (HasField "broadcastMessageTopic" r KafkaTopic, HasKafkaProducer r, MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Bool -> Message.RawMessage -> Id P.Person -> m ()
addBroadcastMessageToKafka check msg driverId = do
  topicName <- asks (.broadcastMessageTopic)
  msgDict <- createMessageLanguageDict msg
  produceMessage
    (if check then "broadcast-message-check" else topicName, Just (encodeUtf8 $ getId driverId))
    msgDict
  where
    createMessageLanguageDict :: (HasKafkaProducer r, MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Message.RawMessage -> m Message.MessageDict
    createMessageLanguageDict msg' = do
      translations <- B.runInReplica $ MTQuery.findByMessageId msg'.id
      pure $ Message.MessageDict msg' (M.fromList $ map (addTranslation msg') translations)

    addTranslation Message.RawMessage {..} trans =
      (show trans.language, Message.RawMessage {title = trans.title, description = trans.description, shortDescription = trans.shortDescription, label = trans.label, ..})

data BuildSendReceiptMessageReq = BuildSendReceiptMessageReq
  { totalFare :: Text,
    totalDistance :: Text,
    referralCode :: Text,
    rideShortId :: Text
  }

buildSendReceiptMessage :: (EsqDBFlow m r, CacheFlow m r, HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig, "meterRideReferralLink" ::: Text]) => Id DMOC.MerchantOperatingCity -> BuildSendReceiptMessageReq -> m (Maybe Text, SmsBody, Text, Maybe Text)
buildSendReceiptMessage merchantOperatingCityId req = do
  meterRideReferralLink <- asks (.meterRideReferralLink)
  let referralLink = T.replace "{referralCode}" req.referralCode meterRideReferralLink
  shortReferralLink <- UrlShortner.generateShortUrl (UrlShortner.GenerateShortUrlReq referralLink Nothing Nothing Nothing (Just UrlShortner.METER_RIDE_REFERRAL_LINK) Nothing)
  merchantMessage <-
    QMM.findByMerchantOpCityIdAndMessageKeyLanguageVehicleCategory merchantOperatingCityId DMM.SEND_FARE_RECEIPT_MESSAGE Nothing Nothing Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOperatingCityId.getId (show DMM.SEND_FARE_RECEIPT_MESSAGE))
  let msg =
        merchantMessage.message
          & T.replace (templateText "rideIdAndFare") (req.rideShortId <> " " <> req.totalFare)
          & T.replace (templateText "referralLink") shortReferralLink.shortUrl

  pure (merchantMessage.senderHeader, SmsBody msg, merchantMessage.templateId, merchantMessage.messageType)

data BuildFleetJoiningMessageReq = BuildFleetJoiningMessageReq
  { fleetOwnerName :: Text,
    otp :: Text
  }

buildFleetJoiningMessage :: (EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Maybe Language -> BuildFleetJoiningMessageReq -> m (Maybe Text, SmsBody, Text, Maybe Text)
buildFleetJoiningMessage merchantOperatingCityId mbLanguage req = do
  merchantMessage <-
    QMM.findByMerchantOpCityIdAndMessageKeyLanguageVehicleCategory merchantOperatingCityId DMM.FLEET_JOINING_MESSAGE mbLanguage Nothing Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOperatingCityId.getId (show DMM.FLEET_JOINING_MESSAGE))
  let msg =
        merchantMessage.message
          & T.replace (templateText "fleetOwnerName") req.fleetOwnerName
          & T.replace (templateText "otp") req.otp

  pure (merchantMessage.senderHeader, SmsBody msg, merchantMessage.templateId, merchantMessage.messageType)

data BuildOperatorJoiningMessageReq = BuildOperatorJoiningMessageReq
  { operatorName :: Text,
    otp :: Text
  }

buildOperatorJoiningMessage :: (EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Maybe Language -> BuildOperatorJoiningMessageReq -> m (Maybe Text, SmsBody, Text, Maybe Text)
buildOperatorJoiningMessage merchantOperatingCityId mbLanguage req = do
  merchantMessage <-
    QMM.findByMerchantOpCityIdAndMessageKeyLanguageVehicleCategory merchantOperatingCityId DMM.OPERATOR_JOINING_MESSAGE mbLanguage Nothing Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOperatingCityId.getId (show DMM.OPERATOR_JOINING_MESSAGE))
  let msg =
        merchantMessage.message
          & T.replace (templateText "operatorName") req.operatorName
          & T.replace (templateText "otp") req.otp

  pure (merchantMessage.senderHeader, SmsBody msg, merchantMessage.templateId, merchantMessage.messageType)

newtype BuildDownloadAppMessageReq = BuildDownloadAppMessageReq
  { fleetOwnerName :: Text
  }

buildFleetJoinAndDownloadAppMessage :: (EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Maybe Language -> BuildDownloadAppMessageReq -> m (Maybe Text, SmsBody, Text, Maybe Text)
buildFleetJoinAndDownloadAppMessage merchantOperatingCityId mbLanguage req = do
  merchantMessage <-
    QMM.findByMerchantOpCityIdAndMessageKeyLanguageVehicleCategory merchantOperatingCityId DMM.FLEET_JOIN_AND_DOWNLOAD_APP_MESSAGE mbLanguage Nothing Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOperatingCityId.getId (show DMM.FLEET_JOIN_AND_DOWNLOAD_APP_MESSAGE))
  let msg =
        merchantMessage.message
          & T.replace (templateText "fleetOwnerName") req.fleetOwnerName

  pure (merchantMessage.senderHeader, SmsBody msg, merchantMessage.templateId, merchantMessage.messageType)

newtype BuildOperatorJoinAndDownloadAppMessageReq = BuildOperatorJoinAndDownloadAppMessageReq
  { operatorName :: Text
  }

buildOperatorJoinAndDownloadAppMessage :: (EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Maybe Language -> BuildOperatorJoinAndDownloadAppMessageReq -> m (Maybe Text, SmsBody, Text, Maybe Text)
buildOperatorJoinAndDownloadAppMessage merchantOperatingCityId mbLanguage req = do
  merchantMessage <-
    QMM.findByMerchantOpCityIdAndMessageKeyLanguageVehicleCategory merchantOperatingCityId DMM.OPERATOR_JOIN_AND_DOWNLOAD_APP_MESSAGE mbLanguage Nothing Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOperatingCityId.getId (show DMM.OPERATOR_JOIN_AND_DOWNLOAD_APP_MESSAGE))
  let msg =
        merchantMessage.message
          & T.replace (templateText "operatorName") req.operatorName

  pure (merchantMessage.senderHeader, SmsBody msg, merchantMessage.templateId, merchantMessage.messageType)

data BuildDriverOnboardingLinkMessageReq = BuildDriverOnboardingLinkMessageReq
  { code :: Text,
    expiryHours :: Int,
    fleetOwnerName :: Maybe Text,
    fleetName :: Maybe Text
  }

-- | Onboarding-link SMS. The row's @var1@ is the city's link template with @{#code#}@; the filled
-- link is shortened (long link if the shortener fails) and substituted as @{#url#}@.
buildDriverOnboardingLinkMessage :: (EsqDBFlow m r, CacheFlow m r, HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig]) => Id DMOC.MerchantOperatingCity -> Maybe Language -> DMM.MessageKey -> BuildDriverOnboardingLinkMessageReq -> m (Maybe Text, SmsBody, Text, Maybe Text)
buildDriverOnboardingLinkMessage merchantOperatingCityId mbLanguage messageKey req = do
  merchantMessage <-
    QMM.findByMerchantOpCityIdAndMessageKeyLanguageVehicleCategory merchantOperatingCityId messageKey mbLanguage Nothing Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOperatingCityId.getId (show messageKey))
  linkTemplate <- merchantMessage.jsonData.var1 & fromMaybeM (InvalidRequest $ "Missing json_data.var1 link template for " <> show messageKey)
  url <- shortenOnboardingLink UrlShortner.DRIVER_ONBOARDING_LINK (req.expiryHours + 24) (T.replace (templateText "code") req.code linkTemplate)
  now <- getCurrentTime
  let expiryDate = T.pack $ formatTime defaultTimeLocale "%Y-%m-%d" (addUTCTime (fromIntegral req.expiryHours * 3600) now)
      msg =
        merchantMessage.message
          & T.replace (templateText "url") url
          & T.replace (templateText "fleetOwnerName") (fromMaybe "" req.fleetOwnerName)
          & T.replace (templateText "fleetName") (fromMaybe "" req.fleetName)
          & T.replace (templateText "expiryDate") expiryDate
  pure (merchantMessage.senderHeader, SmsBody msg, merchantMessage.templateId, merchantMessage.messageType)

-- | The shortener stores hours in a u8, hence the 255 cap.
shortenOnboardingLink :: (EsqDBFlow m r, CacheFlow m r, HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig]) => UrlShortner.UrlCategory -> Int -> Text -> m Text
shortenOnboardingLink category expiryHours longUrl = do
  let shortUrlReq =
        UrlShortner.GenerateShortUrlReq
          { baseUrl = longUrl,
            customShortCode = Nothing,
            shortCodeLength = Nothing,
            expiryInHours = Just $ min 255 expiryHours,
            urlCategory = Just category,
            shortUrlHostFromBaseUrl = Just True
          }
  result <- try @_ @SomeException $ UrlShortner.generateShortUrl shortUrlReq
  case result of
    Right res -> pure res.shortUrl
    Left err -> do
      logWarning $ "Url shortener failed, using the long onboarding link: " <> show err
      pure longUrl

newtype BuildOperatorDeepLinkAuthMessage = BuildOperatorDeepLinkAuthMessage
  { operatorName :: Text
  }

buildOperatorDeepLinkAuthMessage :: (EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Maybe Language -> BuildOperatorDeepLinkAuthMessage -> m (Maybe Text, SmsBody, Text, Maybe Text)
buildOperatorDeepLinkAuthMessage merchantOperatingCityId mbLanguage req = do
  (senderHeader, staticMsg, templateId, messageType) <- buildGenericMessage merchantOperatingCityId mbLanguage DMM.OPERATOR_CONSENT_DEEPLINK_MESSAGE Nothing (BuildGenericMessageReq {})
  let dynamicMsg =
        smsBodyText staticMsg
          & T.replace (templateText "operatorName") req.operatorName
  pure (senderHeader, SmsBody dynamicMsg, templateId, messageType)

newtype BuildFleetLinkUnlinkSuccessMessageReq = BuildFleetLinkUnlinkSuccessMessageReq
  { operatorName :: Text
  }

buildFleetLinkOrUnlinkSuccessMessage ::
  (EsqDBFlow m r, CacheFlow m r) =>
  DMM.MessageKey ->
  Id DMOC.MerchantOperatingCity ->
  Maybe Language ->
  BuildFleetLinkUnlinkSuccessMessageReq ->
  m (Maybe Text, SmsBody, Text, Maybe Text)
buildFleetLinkOrUnlinkSuccessMessage messageKey merchantOpCityId mbLanguage req = do
  unless (messageKey `elem` [DMM.FLEET_LINK_SUCCESS_MESSAGE, DMM.FLEET_UNLINK_SUCCESS_MESSAGE])
    . throwError
    . InvalidRequest
    $ "Invalid MessageKey " <> show messageKey
  merchantMessage <-
    QMM.findByMerchantOpCityIdAndMessageKeyLanguageVehicleCategory merchantOpCityId messageKey mbLanguage Nothing Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOpCityId.getId (show messageKey))
  let msg = merchantMessage.message & T.replace (templateText "operatorName") req.operatorName
  pure (merchantMessage.senderHeader, SmsBody msg, merchantMessage.templateId, merchantMessage.messageType)

buildFleetLinkSuccessMessage :: (EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Maybe Language -> BuildFleetLinkUnlinkSuccessMessageReq -> m (Maybe Text, SmsBody, Text, Maybe Text)
buildFleetLinkSuccessMessage = buildFleetLinkOrUnlinkSuccessMessage DMM.FLEET_LINK_SUCCESS_MESSAGE

buildFleetUnlinkSuccessMessage :: (EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Maybe Language -> BuildFleetLinkUnlinkSuccessMessageReq -> m (Maybe Text, SmsBody, Text, Maybe Text)
buildFleetUnlinkSuccessMessage = buildFleetLinkOrUnlinkSuccessMessage DMM.FLEET_UNLINK_SUCCESS_MESSAGE

newtype BuildDocumentExpiryReminderMessageReq = BuildDocumentExpiryReminderMessageReq
  { documentType :: Text
  }

buildDocumentExpiryReminderMessage :: (EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Maybe Language -> BuildDocumentExpiryReminderMessageReq -> m (Maybe Text, SmsBody, Text, Maybe Text)
buildDocumentExpiryReminderMessage merchantOperatingCityId mbLanguage req = do
  merchantMessage <-
    QMM.findByMerchantOpCityIdAndMessageKeyLanguageVehicleCategory merchantOperatingCityId DMM.DOCUMENT_EXPIRY_REMINDER_SMS mbLanguage Nothing Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOperatingCityId.getId (show DMM.DOCUMENT_EXPIRY_REMINDER_SMS))
  let msg =
        merchantMessage.message
          & T.replace (templateText "documentType") req.documentType

  pure (merchantMessage.senderHeader, SmsBody msg, merchantMessage.templateId, merchantMessage.messageType)
