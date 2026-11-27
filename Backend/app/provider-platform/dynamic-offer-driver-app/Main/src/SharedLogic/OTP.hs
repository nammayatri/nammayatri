{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.OTP
  ( OTPChannel (..),
    sendOTP,
    sendOTPByIdentifierType,
    defaultOTPChannel,
  )
where

import qualified Domain.Types.Merchant as Merchant
import qualified Domain.Types.MerchantMessage as DMM
import qualified Domain.Types.MerchantOperatingCity as MOC
import qualified Domain.Types.Person as Person
import Domain.Types.TransporterConfig (TransporterConfig (..))
import qualified Email.Flow as Email
import Email.Types (EmailServiceConfig)
import qualified EulerHS.Language as L
import Kernel.External.Types (Language)
import Kernel.Prelude
import Kernel.Sms.Config
import Kernel.Streaming.Kafka.Producer.Types (KafkaProducerTools)
import Kernel.Types.Id
import Kernel.Utils.Common
import SMS.OtpCountryRestriction (validateSmsOtpCountryCode)
import qualified SharedLogic.MessageBuilder as MessageBuilder
import qualified Storage.CachedQueries.Merchant.MerchantMessage as QMM
import Tools.Error
import qualified Tools.SMS as Sms
import qualified Tools.Whatsapp as Whatsapp

data OTPChannel = SMS | WHATSAPP | EMAIL
  deriving (Generic, Show, Enum, Eq, FromJSON, ToJSON, ToSchema)

defaultOTPChannel :: OTPChannel
defaultOTPChannel = SMS

sendOTP ::
  ( HasFlowEnv m r '["smsCfg" ::: SmsConfig, "kafkaProducerTools" ::: KafkaProducerTools],
    HasField "emailServiceConfig" r EmailServiceConfig,
    CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r
  ) =>
  OTPChannel ->
  Text ->
  Id Person.Person ->
  Id Merchant.Merchant ->
  Id MOC.MerchantOperatingCity ->
  TransporterConfig ->
  Maybe Language ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  m ()
sendOTP otpChannel otpCode personId merchantId merchantOpCityId transporterConfig mbLanguage mbCountryCode mbMobileNumber mbEmail mbSenderHash = do
  smsCfg <- asks (.smsCfg)
  let otpHash = fromMaybe smsCfg.credConfig.otpHash mbSenderHash

  case otpChannel of
    SMS -> do
      countryCode <- mbCountryCode & fromMaybeM (InvalidRequest "MobileCountryCode is required for SMS OTP channel")
      mobileNumber <- mbMobileNumber & fromMaybeM (InvalidRequest "MobileNumber is required for SMS OTP channel")
      validateSmsOtpCountryCode transporterConfig.smsOtpAllowedCountryCodes countryCode
      let phoneNumber = countryCode <> mobileNumber
      withLogTag ("personId_" <> getId personId) $ do
        (mbSender, message, templateId, messageType) <-
          MessageBuilder.buildSendOTPMessage merchantOpCityId mbLanguage $
            MessageBuilder.BuildSendOTPMessageReq
              { otp = otpCode,
                hash = otpHash
              }
        let sender = fromMaybe smsCfg.sender mbSender
        Sms.sendSMS merchantId merchantOpCityId (Sms.SendSMSReq message phoneNumber sender templateId messageType)
          >>= Sms.checkSmsResult
    WHATSAPP -> do
      countryCode <- mbCountryCode & fromMaybeM (InvalidRequest "MobileCountryCode is required for WHATSAPP OTP channel")
      mobileNumber <- mbMobileNumber & fromMaybeM (InvalidRequest "MobileNumber is required for WHATSAPP OTP channel")
      let phoneNumber = countryCode <> mobileNumber
      withLogTag ("personId_" <> getId personId) $ do
        mbWhatsappOtpMessage <- QMM.findByMerchantOpCityIdAndMessageKeyLanguageVehicleCategory merchantOpCityId DMM.SEND_WHATSAPP_OTP mbLanguage Nothing Nothing
        void $ Whatsapp.whatsAppOptAPI merchantId merchantOpCityId (Whatsapp.OptApiReq {phoneNumber = phoneNumber, method = Whatsapp.OPT_IN})
        result <- Whatsapp.whatsAppOtpApi merchantOpCityId (Whatsapp.SendOtpApiReq {sendTo = phoneNumber, var1 = otpCode, templateId = (.templateId) <$> mbWhatsappOtpMessage})
        logDebug $ "Whatsapp OTP result: " <> show result
        when (result._response.status /= "success") $ throwError (InternalError "Unable to send Whatsapp OTP message")
    EMAIL -> do
      receiverEmail <- mbEmail & fromMaybeM (InvalidRequest "Email is required for EMAIL OTP channel")
      emailOTPConfig <- transporterConfig.emailOtpConfig & fromMaybeM (TransporterConfigNotFound $ "Email OTP config not found for merchantOperatingCityId:- " <> merchantOpCityId.getId)
      emailServiceConfig <- asks (.emailServiceConfig)
      withLogTag ("personId_" <> getId personId) $ do
        L.runIO $ Email.sendEmail emailServiceConfig emailOTPConfig [receiverEmail] otpCode

-- Helper function for backward compatibility - converts IdentifierType to OTPChannel
sendOTPByIdentifierType ::
  ( HasFlowEnv m r '["smsCfg" ::: SmsConfig, "kafkaProducerTools" ::: KafkaProducerTools],
    HasField "emailServiceConfig" r EmailServiceConfig,
    CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r
  ) =>
  Person.IdentifierType ->
  Text ->
  Id Person.Person ->
  Id Merchant.Merchant ->
  Id MOC.MerchantOperatingCity ->
  TransporterConfig ->
  Maybe Language ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  m ()
sendOTPByIdentifierType identifierType otpCode personId merchantId merchantOpCityId transporterConfig mbLanguage mbCountryCode mbMobileNumber mbEmail mbSenderHash = do
  otpChannel <- case identifierType of
    Person.MOBILENUMBER -> pure SMS
    Person.EMAIL -> pure EMAIL
    Person.AADHAAR -> pure SMS -- Default to SMS, though this will fail anyway
    Person.GIMS_EMAIL_PASSWORD -> throwError $ InvalidRequest "OTP not applicable for GIMS_EMAIL_PASSWORD authentication"
    Person.GIMS_EMPLOYEE_ID_PASSWORD -> throwError $ InvalidRequest "OTP not applicable for GIMS_EMPLOYEE_ID_PASSWORD authentication"
    Person.NO_LOGIN -> throwError $ InvalidRequest "OTP not applicable for NO_LOGIN authentication"
  sendOTP otpChannel otpCode personId merchantId merchantOpCityId transporterConfig mbLanguage mbCountryCode mbMobileNumber mbEmail mbSenderHash
