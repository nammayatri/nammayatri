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
    BuildSOSAlertMessageReq (..),
    buildSendOTPMessage,
    BuildSendBookingOTPMessageReq (..),
    buildSendBookingOTPMessage,
    BuildSendBookingOTPRentalMessageReq (..),
    buildSendBookingOTPRentalMessage,
    BuildSendBookingOTPIntercityMessageReq (..),
    buildSendBookingOTPIntercityMessage,
    buildBookingOtpSmsForCategory,
    buildBookingOtpWhatsappForCategory,
    BuildGenericMessageReq (..),
    buildGenericMessage,
    buildSOSAlertMessage,
    BuildMarkRideAsSafeMessageReq (..),
    buildMarkRideAsSafeMessage,
    BuildFollowRideMessageReq (..),
    buildFollowRideStartedMessage,
    BuildAddedAsEmergencyContactMessageReq (..),
    buildAddedAsEmergencyContactMessage,
    BuildTicketBookingCancelledMessageReq (..),
    buildTicketBookingCancelled,
    BuildFRFSTicketBookedMessageReq (..),
    buildFRFSTicketBookedMessage,
    BuildSendRideEndOTPMessageReq (..),
    buildSendRideEndOTPMessage,
    shortenTrackingUrl,
    BuildDeliveryMessageReq (..),
    DeliveryMessageRequestType (..),
    buildDeliveryDetailsMessage,
    buildFRFSTicketCancelMessage,
    BuildFRFSTicketCancelMessageReq (..),
    buildFRFSTicketCancelOTPMessage,
    BuildFRFSTicketCancelOTPMessageReq (..),
    templateText,
    substituteVariables,
    buildMessageWithKey,
    BuildPassSuccessMessage (..),
    buildPassSuccessMessage,
  )
where

import qualified Data.Text as T
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.Common as DTC
import qualified Domain.Types.FRFSTicketBooking as DFTB
import qualified Domain.Types.Location as Fields
import qualified Domain.Types.LocationAddress as Fields
import qualified Domain.Types.MerchantMessage as DMM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.PartnerOrgConfig as DPOC
import qualified Domain.Types.PartnerOrganization as DPO
import qualified Domain.Types.RiderConfig as Fields
import Domain.Types.TranslationKeys (RiderTranslationKey (..))
import qualified Kernel.External.Types as Lang
import Kernel.Prelude
import Kernel.Sms.Config (SmsConfig (..))
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Storage.CachedQueries.Merchant.MerchantMessage as QMM
import qualified Storage.CachedQueries.PartnerOrgConfig as CQPOC
import qualified Storage.CachedQueries.Translations as CQTranslations
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import Tools.Error
import qualified UrlShortner.Common as UrlShortner

templateText :: Text -> Text
templateText txt = "{#" <> txt <> "#}"

-- | The text an SMS carries: a @merchant_message@ row's text with its placeholders filled (the @build*Message@
-- functions here), or 'prebuiltSmsBody' for text that is final before it gets here. Only this module builds one.
newtype SmsBody = SmsBody Text

smsBodyText :: SmsBody -> Text
smsBodyText (SmsBody text) = text

-- | For text that is already final: handed over by another service (internal SMS API, notification webhooks) or
-- transformed by hand after the row lookup (scheduled ride notifications). Never a string literal: a message a user
-- reads belongs in a @merchant_message@ row.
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

-- | Substitute {#key#} placeholders in a template with the given key/value pairs.
substituteVariables :: Text -> [(Text, Text)] -> Text
substituteVariables template vars =
  foldl' (\msg (findKey, replaceVal) -> T.replace (templateText findKey) replaceVal msg) template vars

-- | Resolve a MerchantMessage template by key (for the operating city) and
--   substitute its {#var#} placeholders. Returns Nothing when no template exists.
buildMessageWithKey ::
  (CacheFlow m r, EsqDBFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  DMM.MessageKey ->
  [(Text, Text)] ->
  m (Maybe Text)
buildMessageWithKey merchantOpCityId messageKey vars = do
  mbMerchantMessage <- QMM.findByMerchantOperatingCityIdAndMessageKey merchantOpCityId messageKey Nothing
  pure $ (\merchantMessage -> substituteVariables merchantMessage.message vars) <$> mbMerchantMessage

type BuildMessageFlow m r =
  ( HasFlowEnv m r '["smsCfg" ::: SmsConfig],
    EsqDBFlow m r,
    CacheFlow m r
  )

type SmsReqBuilder = Text -> SendSMSReq

buildSendSmsReq :: BuildMessageFlow m r => DMM.MerchantMessage -> [(Text, Text)] -> m SmsReqBuilder
buildSendSmsReq merchantMessage vars = do
  smsCfg <- asks (.smsCfg)
  let smsBody = SmsBody (substituteVariables merchantMessage.message vars)
      sender = fromMaybe smsCfg.sender merchantMessage.senderHeader
      templateId = merchantMessage.templateId
      messageType = merchantMessage.messageType
  return $ \phoneNumber -> SendSMSReq {..}

data BuildSendOTPMessageReq = BuildSendOTPMessageReq
  { otp :: Text,
    hash :: Text
  }
  deriving (Generic)

buildSendOTPMessage :: BuildMessageFlow m r => Id DMOC.MerchantOperatingCity -> Maybe Lang.Language -> BuildSendOTPMessageReq -> m SmsReqBuilder
buildSendOTPMessage merchantOperatingCityId mbLanguage req = do
  merchantMessage <-
    QMM.findByMerchantOperatingCityIdAndMessageKeyLanguage merchantOperatingCityId DMM.SEND_OTP mbLanguage Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOperatingCityId.getId (show DMM.SEND_OTP))
  buildSendSmsReq merchantMessage [("otp", req.otp), ("hash", req.hash)]

newtype BuildFRFSTicketCancelOTPMessageReq = BuildFRFSTicketCancelOTPMessageReq
  { otp :: Text
  }
  deriving (Generic)

buildFRFSTicketCancelOTPMessage :: BuildMessageFlow m r => Id DMOC.MerchantOperatingCity -> BuildFRFSTicketCancelOTPMessageReq -> m SmsReqBuilder
buildFRFSTicketCancelOTPMessage merchantOperatingCityId req = do
  merchantMessage <-
    QMM.findByMerchantOperatingCityIdAndMessageKey merchantOperatingCityId DMM.PARTNER_ORG_FRFS_TICKET_CANCEL_OTP Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOperatingCityId.getId (show DMM.PARTNER_ORG_FRFS_TICKET_CANCEL_OTP))
  buildSendSmsReq merchantMessage [("otp", req.otp)]

data BuildSendBookingOTPMessageReq = BuildSendBookingOTPMessageReq
  { otp :: Text,
    amount :: Text,
    serviceTier :: Text
  }
  deriving (Generic)

buildSendBookingOTPMessage :: BuildMessageFlow m r => Id DMOC.MerchantOperatingCity -> Maybe Lang.Language -> BuildSendBookingOTPMessageReq -> m SmsReqBuilder
buildSendBookingOTPMessage merchantOperatingCityId mbLanguage req = do
  merchantMessage <-
    QMM.findByMerchantOperatingCityIdAndMessageKeyLanguage merchantOperatingCityId DMM.SEND_BOOKING_OTP mbLanguage Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOperatingCityId.getId (show DMM.SEND_BOOKING_OTP))
  buildSendSmsReq merchantMessage [("otp", req.otp), ("amount", req.amount), ("serviceTier", req.serviceTier)]

data BuildSendBookingOTPRentalMessageReq = BuildSendBookingOTPRentalMessageReq
  { otp :: Text,
    amount :: Text,
    durationHours :: Text,
    distanceKms :: Text,
    appUrl :: Text,
    serviceTier :: Text
  }
  deriving (Generic)

buildSendBookingOTPRentalMessage :: BuildMessageFlow m r => Id DMOC.MerchantOperatingCity -> Maybe Lang.Language -> BuildSendBookingOTPRentalMessageReq -> m SmsReqBuilder
buildSendBookingOTPRentalMessage merchantOperatingCityId mbLanguage req = do
  mbRentalMsg <- QMM.findByMerchantOperatingCityIdAndMessageKeyLanguage merchantOperatingCityId DMM.SEND_BOOKING_OTP_RENTAL mbLanguage Nothing
  case mbRentalMsg of
    Just merchantMessage ->
      buildSendSmsReq
        merchantMessage
        [ ("var1", req.otp),
          ("var2", req.amount),
          ("var3", req.durationHours),
          ("var4", req.distanceKms),
          ("var5", req.appUrl)
        ]
    Nothing ->
      buildSendBookingOTPMessage merchantOperatingCityId mbLanguage $
        BuildSendBookingOTPMessageReq {otp = req.otp, amount = req.amount, serviceTier = req.serviceTier}

data BuildSendBookingOTPIntercityMessageReq = BuildSendBookingOTPIntercityMessageReq
  { otp :: Text,
    amount :: Text,
    destination :: Text,
    distanceKms :: Text,
    appUrl :: Text,
    serviceTier :: Text
  }
  deriving (Generic)

buildSendBookingOTPIntercityMessage :: BuildMessageFlow m r => Id DMOC.MerchantOperatingCity -> Maybe Lang.Language -> BuildSendBookingOTPIntercityMessageReq -> m SmsReqBuilder
buildSendBookingOTPIntercityMessage merchantOperatingCityId mbLanguage req = do
  mbIntercityMsg <- QMM.findByMerchantOperatingCityIdAndMessageKeyLanguage merchantOperatingCityId DMM.SEND_BOOKING_OTP_INTERCITY mbLanguage Nothing
  case mbIntercityMsg of
    Just merchantMessage ->
      buildSendSmsReq
        merchantMessage
        [ ("var1", req.destination),
          ("var2", req.otp),
          ("var3", req.amount),
          ("var4", req.distanceKms),
          ("var5", req.appUrl)
        ]
    Nothing ->
      buildSendBookingOTPMessage merchantOperatingCityId mbLanguage $
        BuildSendBookingOTPMessageReq {otp = req.otp, amount = req.amount, serviceTier = req.serviceTier}

buildBookingOtpSmsForCategory ::
  BuildMessageFlow m r =>
  Id DMOC.MerchantOperatingCity ->
  Maybe Lang.Language ->
  DRB.Booking ->
  Text ->
  m SmsReqBuilder
buildBookingOtpSmsForCategory merchantOperatingCityId mbLanguage booking otp = do
  let otpTxt = otp
      amountTxt = show booking.estimatedTotalFare.amountInt
  serviceTier <- CQTranslations.findTextByKeyWithFallback merchantOperatingCityId mbLanguage (ServiceTier_Name booking.vehicleServiceTierType) (fromMaybe (show booking.vehicleServiceTierType) booking.serviceTierName)
  case booking.tripCategory of
    Just (DTC.Rental _) -> rentalOtpSms serviceTier
    Just (DTC.IntercityRental _ _) -> rentalOtpSms serviceTier
    Just (DTC.InterCity _ mbCity) -> do
      appUrl <- getAppUrl merchantOperatingCityId
      let (destination, distanceKms) = intercityDestinationAndKms mbCity booking
      buildSendBookingOTPIntercityMessage merchantOperatingCityId mbLanguage $
        BuildSendBookingOTPIntercityMessageReq
          { otp = otpTxt,
            amount = amountTxt,
            destination = destination,
            distanceKms = distanceKms,
            appUrl = appUrl,
            serviceTier
          }
    _ ->
      buildSendBookingOTPMessage merchantOperatingCityId mbLanguage $
        BuildSendBookingOTPMessageReq
          { otp = otpTxt,
            amount = amountTxt,
            serviceTier
          }
  where
    rentalOtpSms serviceTier = do
      appUrl <- getAppUrl merchantOperatingCityId
      let (durationHours, distanceKms) = rentalHoursAndKms booking
      buildSendBookingOTPRentalMessage merchantOperatingCityId mbLanguage $
        BuildSendBookingOTPRentalMessageReq
          { otp = otp,
            amount = show booking.estimatedTotalFare.amountInt,
            durationHours = durationHours,
            distanceKms = distanceKms,
            appUrl = appUrl,
            serviceTier
          }

buildBookingOtpWhatsappForCategory :: BuildMessageFlow m r => DRB.Booking -> Text -> m (Maybe (DMM.MessageKey, [Maybe Text]))
buildBookingOtpWhatsappForCategory booking otp =
  forM mbTemplate $ \(messageKey, values) -> do
    appUrl <- getAppUrl booking.merchantOperatingCityId
    pure (messageKey, Just <$> values <> [appUrl])
  where
    amount = show booking.estimatedTotalFare.amountInt
    rentalTemplate =
      let (durationHours, distanceKms) = rentalHoursAndKms booking
       in (DMM.WHATSAPP_BOOKING_OTP_RENTAL, [otp, amount, durationHours, distanceKms])
    mbTemplate = case booking.tripCategory of
      Just (DTC.Rental _) -> Just rentalTemplate
      Just (DTC.IntercityRental _ _) -> Just rentalTemplate
      Just (DTC.InterCity _ mbCity) ->
        let (destination, distanceKms) = intercityDestinationAndKms mbCity booking
         in Just (DMM.WHATSAPP_BOOKING_OTP_INTERCITY, [destination, otp, amount, distanceKms])
      _ -> Nothing

getAppUrl :: BuildMessageFlow m r => Id DMOC.MerchantOperatingCity -> m Text
getAppUrl mocId = do
  riderCfg <- getConfig (RiderConfigDimensions {merchantOperatingCityId = mocId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist mocId.getId)
  pure riderCfg.appUrl

rentalHoursAndKms :: DRB.Booking -> (Text, Text)
rentalHoursAndKms booking =
  ( show (fromMaybe 0 ((.getSeconds) <$> booking.estimatedDuration) `div` 3600),
    show (fromMaybe 0 ((.getMeters) . distanceToMeters <$> booking.estimatedDistance) `div` 1000)
  )

intercityDestinationAndKms :: Maybe Text -> DRB.Booking -> (Text, Text)
intercityDestinationAndKms mbCity booking = case booking.bookingDetails of
  DRB.InterCityDetails det ->
    ( shortDestination det.toLocation.address `orWhenEmpty` fromMaybe "" mbCity,
      show ((.getMeters) (distanceToMeters det.distance) `div` 1000)
    )
  _ ->
    ( fromMaybe "" mbCity,
      show (fromMaybe 0 ((.getMeters) . distanceToMeters <$> booking.estimatedDistance) `div` 1000)
    )
  where
    -- "Area, City" or whichever of the two is present. Empty if neither is set.
    shortDestination addr =
      T.intercalate ", " $
        filter (not . T.null) $
          catMaybes [addr.area, addr.city]
    orWhenEmpty a b = if T.null a then b else a

newtype BuildSendRideEndOTPMessageReq = BuildSendRideEndOTPMessageReq
  { otp :: Text
  }
  deriving (Generic)

buildSendRideEndOTPMessage :: BuildMessageFlow m r => Id DMOC.MerchantOperatingCity -> Maybe Lang.Language -> BuildSendRideEndOTPMessageReq -> m SmsReqBuilder
buildSendRideEndOTPMessage merchantOperatingCityId mbLanguage req = do
  merchantMessage <-
    QMM.findByMerchantOperatingCityIdAndMessageKeyLanguage merchantOperatingCityId DMM.SEND_RIDE_END_OTP mbLanguage Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOperatingCityId.getId (show DMM.SEND_RIDE_END_OTP))
  buildSendSmsReq merchantMessage [("otp", req.otp)]

data BuildGenericMessageReq = BuildGenericMessageReq {}
  deriving (Generic)

buildGenericMessage :: BuildMessageFlow m r => Id DMOC.MerchantOperatingCity -> DMM.MessageKey -> BuildGenericMessageReq -> m SmsReqBuilder
buildGenericMessage merchantOpCityId messageKey _ = do
  merchantMessage <-
    QMM.findByMerchantOperatingCityIdAndMessageKey merchantOpCityId messageKey Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOpCityId.getId (show messageKey))
  let jsonData = merchantMessage.jsonData
  buildSendSmsReq merchantMessage [("var1", fromMaybe "" jsonData.var1), ("var2", fromMaybe "" jsonData.var2), ("var3", fromMaybe "" jsonData.var3)]

data BuildSOSAlertMessageReq = BuildSOSAlertMessageReq
  { userName :: Text,
    rideLink :: Text,
    rideEndTime :: Maybe Text,
    isRideEnded :: Bool
  }
  deriving (Generic)

buildSOSAlertMessage :: (BuildMessageFlow m r, HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig]) => Id DMOC.MerchantOperatingCity -> BuildSOSAlertMessageReq -> m SmsReqBuilder
buildSOSAlertMessage merchantOperatingCityId req = do
  shortenedTrackingUrl <-
    withTryCatch "shortenTrackingUrl" (shortenTrackingUrl (Just UrlShortner.RIDE_TRACKING) req.rideLink) >>= \case
      Right url -> return url
      Left err -> do
        logError $ "Failed to shorten tracking URL, using original URL. Error: " <> show err
        return req.rideLink
  let messageKey = if req.isRideEnded then DMM.POST_RIDE_SOS else DMM.SEND_SOS_ALERT
      smsParams = if req.isRideEnded then [("userName", req.userName), ("rideEndTime", fromMaybe "" req.rideEndTime)] else [("userName", req.userName), ("rideLink", shortenedTrackingUrl)]
  merchantMessage <-
    QMM.findByMerchantOperatingCityIdAndMessageKey merchantOperatingCityId messageKey Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOperatingCityId.getId $ show messageKey)
  buildSendSmsReq merchantMessage smsParams

newtype BuildMarkRideAsSafeMessageReq = BuildMarkRideAsSafeMessageReq
  { userName :: Text
  }
  deriving (Generic)

buildMarkRideAsSafeMessage :: BuildMessageFlow m r => Id DMOC.MerchantOperatingCity -> BuildMarkRideAsSafeMessageReq -> m SmsReqBuilder
buildMarkRideAsSafeMessage merchantOperatingCityId req = do
  merchantMessage <-
    QMM.findByMerchantOperatingCityIdAndMessageKey merchantOperatingCityId DMM.MARK_RIDE_AS_SAFE Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOperatingCityId.getId (show DMM.MARK_RIDE_AS_SAFE))
  buildSendSmsReq merchantMessage [("userName", req.userName)]

data BuildFollowRideMessageReq = BuildFollowRideMessageReq
  { userName :: Text,
    rideLink :: Text
  }
  deriving (Generic)

buildFollowRideStartedMessage :: BuildMessageFlow m r => Id DMOC.MerchantOperatingCity -> BuildFollowRideMessageReq -> m SmsReqBuilder
buildFollowRideStartedMessage merchantOperatingCityId req = do
  merchantMessage <-
    QMM.findByMerchantOperatingCityIdAndMessageKey merchantOperatingCityId DMM.FOLLOW_RIDE Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOperatingCityId.getId (show DMM.FOLLOW_RIDE))
  buildSendSmsReq merchantMessage [("userName", req.userName), ("rideLink", req.rideLink)]

data BuildAddedAsEmergencyContactMessageReq = BuildAddedAsEmergencyContactMessageReq
  { userName :: Text,
    appUrl :: Text
  }
  deriving (Generic)

buildAddedAsEmergencyContactMessage :: BuildMessageFlow m r => Id DMOC.MerchantOperatingCity -> BuildAddedAsEmergencyContactMessageReq -> m SmsReqBuilder
buildAddedAsEmergencyContactMessage merchantOperatingCityId req = do
  merchantMessage <-
    QMM.findByMerchantOperatingCityIdAndMessageKey merchantOperatingCityId DMM.ADDED_AS_EMERGENCY_CONTACT Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOperatingCityId.getId (show DMM.ADDED_AS_EMERGENCY_CONTACT))
  buildSendSmsReq merchantMessage [("userName", req.userName), ("appUrl", req.appUrl)]

data BuildTicketBookingCancelledMessageReq = BuildTicketBookingCancelledMessageReq
  { personName :: Text,
    categoryName :: Text
  }
  deriving (Generic)

buildTicketBookingCancelled :: BuildMessageFlow m r => Id DMOC.MerchantOperatingCity -> Maybe Lang.Language -> BuildTicketBookingCancelledMessageReq -> m SmsReqBuilder
buildTicketBookingCancelled merchantOperatingCityId mbLanguage req = do
  merchantMessage <-
    QMM.findByMerchantOperatingCityIdAndMessageKeyLanguage merchantOperatingCityId DMM.TICKET_BOOKING_CANCELLED mbLanguage Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOperatingCityId.getId (show DMM.TICKET_BOOKING_CANCELLED))
  buildSendSmsReq merchantMessage [("personName", req.personName), ("categoryName", req.categoryName)]

data BuildFRFSTicketBookedMessageReq = BuildFRFSTicketBookedMessageReq
  { countOfTickets :: Int,
    bookingId :: Id DFTB.FRFSTicketBooking
  }
  deriving (Generic, Show)

buildFRFSTicketBookedMessage :: (BuildMessageFlow m r, HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig]) => Id DMOC.MerchantOperatingCity -> Id DPO.PartnerOrganization -> Maybe Lang.Language -> BuildFRFSTicketBookedMessageReq -> m (Maybe SmsReqBuilder)
buildFRFSTicketBookedMessage merchantOperatingCityId pOrgId mbLanguage req = do
  smsPOCfg <- do
    pOrgCfg <- CQPOC.findByIdAndCfgType pOrgId DPOC.TICKET_SMS >>= fromMaybeM (PartnerOrgConfigNotFound pOrgId.getId $ show DPOC.TICKET_SMS)
    DPOC.getTicketSMSConfig pOrgCfg.config

  {-
    Template for the SMS have variables:
      1. `{#URL#}` as a placeholder for the URL
      2. `{#TICKET_PLURAL#}` as a placeholder for the word "tickets are" or "ticket is"
  -}
  merchantMessage <-
    QMM.findByMerchantOperatingCityIdAndMessageKeyLanguage merchantOperatingCityId DMM.METRO_TICKET_BOOKED mbLanguage Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOperatingCityId.getId (show DMM.METRO_TICKET_BOOKED))

  forM smsPOCfg.publicUrl $
    \baseUrlTemplate -> do
      let ticketPlural = bool "tickets are" "ticket is" $ req.countOfTickets == 1
          baseUrl = baseUrlTemplate & T.replace (templateText "FRFS_BOOKING_ID") req.bookingId.getId
          shortUrlReq =
            UrlShortner.GenerateShortUrlReq
              { baseUrl,
                customShortCode = Nothing,
                shortCodeLength = Nothing,
                expiryInHours = smsPOCfg.shortUrlExpiryInHours,
                urlCategory = Just UrlShortner.METRO_TICKET_BOOKING,
                shortUrlHostFromBaseUrl = Nothing
              }
      res <- UrlShortner.generateShortUrl shortUrlReq
      let url = res.shortUrl
      logDebug $ "Generated short url: " <> url
      buildSendSmsReq merchantMessage [("TICKET_PLURAL", ticketPlural), ("URL", url)]

data BuildFRFSTicketCancelMessageReq = BuildFRFSTicketCancelMessageReq
  { countOfTickets :: Int,
    bookingId :: Id DFTB.FRFSTicketBooking
  }
  deriving (Generic, Show)

buildFRFSTicketCancelMessage :: (BuildMessageFlow m r, EsqDBFlow m r, CacheFlow m r, HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig]) => Id DMOC.MerchantOperatingCity -> Id DPO.PartnerOrganization -> Maybe Lang.Language -> BuildFRFSTicketCancelMessageReq -> m (Maybe SmsReqBuilder)
buildFRFSTicketCancelMessage merchantOperatingCityId pOrgId mbLanguage req = do
  merchantMessage <-
    QMM.findByMerchantOperatingCityIdAndMessageKeyLanguage merchantOperatingCityId DMM.METRO_TICKET_BOOKING_CANCELLED mbLanguage Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOperatingCityId.getId (show DMM.METRO_TICKET_BOOKING_CANCELLED))
  smsPOCfg <- do
    pOrgCfg <- CQPOC.findByIdAndCfgType pOrgId DPOC.TICKET_SMS >>= fromMaybeM (PartnerOrgConfigNotFound pOrgId.getId $ show DPOC.TICKET_SMS)
    DPOC.getTicketSMSConfig pOrgCfg.config
  forM smsPOCfg.publicUrl $
    \baseUrlTemplate -> do
      let ticketPlural = bool "tickets" "ticket" $ req.countOfTickets == 1
          baseUrl = baseUrlTemplate & T.replace (templateText "FRFS_BOOKING_ID") req.bookingId.getId
          shortUrlReq =
            UrlShortner.GenerateShortUrlReq
              { baseUrl,
                customShortCode = Nothing,
                shortCodeLength = Nothing,
                expiryInHours = smsPOCfg.shortUrlExpiryInHours,
                urlCategory = Just UrlShortner.METRO_TICKET_BOOKING,
                shortUrlHostFromBaseUrl = Nothing
              }
      res <- UrlShortner.generateShortUrl shortUrlReq
      let url = res.shortUrl
      logDebug $ "Generated short url: " <> url
      buildSendSmsReq merchantMessage [("URL", url), ("TICKET_PLURAL", ticketPlural)]

shortenTrackingUrl :: (EsqDBFlow m r, CacheFlow m r, HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig]) => Maybe UrlShortner.UrlCategory -> Text -> m Text
shortenTrackingUrl urlCategory url = do
  let shortUrlReq =
        UrlShortner.GenerateShortUrlReq
          { baseUrl = url,
            customShortCode = Nothing,
            shortCodeLength = Nothing,
            expiryInHours = Just 24,
            urlCategory = urlCategory,
            shortUrlHostFromBaseUrl = Nothing
          }
  res <- UrlShortner.generateShortUrl shortUrlReq
  return res.shortUrl

data DeliveryMessageRequestType = SenderReq | ReceiverReq

data BuildDeliveryMessageReq = BuildDeliveryMessageReq
  { driverName :: Text,
    driverNumber :: Text,
    trackingUrl :: Maybe Text,
    senderName :: Text,
    receiverName :: Text,
    appUrl :: Text,
    otp :: Text,
    hasEnded :: Bool,
    pickedUp :: Bool,
    deliveryMessageType :: DeliveryMessageRequestType
  }

buildDeliveryDetailsMessage :: (BuildMessageFlow m r, HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig]) => Id DMOC.MerchantOperatingCity -> Maybe Lang.Language -> BuildDeliveryMessageReq -> m SmsReqBuilder
buildDeliveryDetailsMessage merchantOperatingCityId mbLanguage req = do
  let merchantMessageKey = case req.deliveryMessageType of
        SenderReq -> bool DMM.SMS_DELIVERY_DETAILS_SENDER DMM.POST_DELIVERY_SENDER req.hasEnded
        ReceiverReq -> bool DMM.PRE_PICKUP_DELIVERY_RECEIVER DMM.SMS_DELIVERY_DETAILS_RECEIVER req.pickedUp
  merchantMessage <-
    QMM.findByMerchantOperatingCityIdAndMessageKeyLanguage merchantOperatingCityId merchantMessageKey mbLanguage Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOperatingCityId.getId (show merchantMessageKey))
  shortTrackingUrl <- maybe (pure mempty) (shortenTrackingUrl (Just UrlShortner.RIDE_TRACKING)) req.trackingUrl
  buildSendSmsReq
    merchantMessage
    [ ("driverName", req.driverName),
      ("driverNumber", req.driverNumber),
      ("trackingUrl", shortTrackingUrl),
      ("senderName", req.senderName),
      ("receiverName", req.receiverName),
      ("appUrl", req.appUrl),
      ("otp", req.otp)
    ]

newtype BuildPassSuccessMessage = BuildPassSuccessMessage
  { passName :: Text
  }

buildPassSuccessMessage :: BuildMessageFlow m r => Id DMOC.MerchantOperatingCity -> Maybe Lang.Language -> BuildPassSuccessMessage -> m SmsReqBuilder
buildPassSuccessMessage merchantOperatingCityId mbLanguage req = do
  merchantMessage <-
    QMM.findByMerchantOperatingCityIdAndMessageKeyLanguage merchantOperatingCityId DMM.PASS_PURCHASED_MESSAGE mbLanguage Nothing
      >>= fromMaybeM (MerchantMessageNotFound merchantOperatingCityId.getId (show DMM.PASS_PURCHASED_MESSAGE))
  buildSendSmsReq merchantMessage [("passName", req.passName)]
