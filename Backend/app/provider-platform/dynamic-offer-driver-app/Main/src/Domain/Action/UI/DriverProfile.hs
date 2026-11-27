{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.UI.DriverProfile
  ( postDriverProfileUpdateAuthDataTriggerOTP,
    postDriverProfileUpdateAuthDataVerifyOTP,
    AuthData (..),
  )
where

import qualified API.Types.UI.DriverProfile as DriverProfileTypes
import Control.Applicative ((<|>))
import Data.Aeson as DA
import qualified Data.Text as T
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as SP
import Domain.Types.TransporterConfig (TransporterConfig (..))
import qualified Email.Types
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Sms.Config (SmsConfig (..), useFakeSms)
import qualified Kernel.Sms.Config as Fields
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (KafkaProducerTools)
import Kernel.Tools.Metrics.CoreMetrics
import qualified Kernel.Types.APISuccess as APISuccess
import Kernel.Types.Id
import Kernel.Types.SlidingWindowLimiter (APIRateLimitOptions)
import Kernel.Utils.Common
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimit)
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import SMS.OtpCountryRestriction (validateSmsOtpCountryCode)
import qualified SharedLogic.OTP as SOTP
import qualified SharedLogic.SocialLogin as SSL
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.PersonExtra as QPersonExtra
import Tools.Error

data AuthData = AuthData
  { mobileNumber :: Maybe Text,
    mobileNumberCountryCode :: Maybe Text,
    email :: Maybe Text,
    otp :: DbHash
  }
  deriving (Generic, Show, FromJSON, ToJSON)

postDriverProfileUpdateAuthDataTriggerOTP ::
  ( HasFlowEnv m r '["smsCfg" ::: SmsConfig, "kafkaProducerTools" ::: KafkaProducerTools, "apiRateLimitOptions" ::: APIRateLimitOptions],
    HasField "emailServiceConfig" r Email.Types.EmailServiceConfig,
    CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    EsqDBReplicaFlow m r
  ) =>
  (Maybe (Id SP.Person), Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  DriverProfileTypes.TriggerUpdateAuthOTPReq ->
  m APISuccess.APISuccess
postDriverProfileUpdateAuthDataTriggerOTP (mbPersonId, _merchantId, merchantOpCityId) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "Person ID not found")
  person <- runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  smsCfg <- asks (.smsCfg)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)

  let identifierType = req.identifier
  let useFakeOtpM = (show <$> useFakeSms smsCfg) <|> person.useFakeOtp

  otpCode <- maybe generateOTPCode return useFakeOtpM

  case identifierType of
    SP.MOBILENUMBER -> do
      countryCode <- req.mobileCountryCode & fromMaybeM (InvalidRequest "MobileCountryCode is required for MOBILENUMBER identifier")
      let mobileNumber = req.value

      mobileNumberDbHash <- getDbHash mobileNumber
      mobileNumberExists <- QPersonExtra.findByMobileNumberAndMerchantAndRole countryCode mobileNumberDbHash person.merchantId person.role
      whenJust mobileNumberExists $ \existing ->
        when (existing.id /= personId) $ throwError (InvalidRequest "Phone number already registered")

      storeAndSendOTP otpCode identifierType personId person smsCfg useFakeOtpM merchantOpCityId transporterConfig (Just mobileNumber) (Just countryCode) Nothing
    SP.EMAIL -> do
      let receiverEmail = req.value
      when (T.null receiverEmail) $ throwError $ InvalidRequest "Email is required for EMAIL identifier"
      existingPerson <- QPersonExtra.findByEmailAndMerchantIdAndRole (Just receiverEmail) person.merchantId person.role
      whenJust existingPerson $ \existing ->
        when (existing.id /= personId) $ throwError $ InvalidRequest "Email already registered"
      checkSlidingWindowLimit ("BPP:DriverProfile:updateAuthEmailOtp:" <> personId.getId <> ":hitsCount")
      when (isNothing person.useFakeOtp) $
        SSL.enforceEmailOtpLimit receiverEmail transporterConfig
      storeAndSendOTP otpCode identifierType personId person smsCfg useFakeOtpM merchantOpCityId transporterConfig Nothing Nothing (Just receiverEmail)
    SP.AADHAAR -> throwError $ InvalidRequest "Aadhaar identifier is not supported"
    SP.GIMS_EMAIL_PASSWORD -> throwError $ InvalidRequest "GIMS_EMAIL_PASSWORD identifier is not supported for profile update"
    SP.GIMS_EMPLOYEE_ID_PASSWORD -> throwError $ InvalidRequest "GIMS_EMPLOYEE_ID_PASSWORD identifier is not supported for profile update"
    SP.NO_LOGIN -> throwError $ InvalidRequest "NO_LOGIN identifier is not supported for profile update"

  pure APISuccess.Success
  where
    storeAndSendOTP ::
      ( HasFlowEnv m r '["smsCfg" ::: SmsConfig, "kafkaProducerTools" ::: KafkaProducerTools],
        HasField "emailServiceConfig" r Email.Types.EmailServiceConfig,
        CacheFlow m r,
        EsqDBFlow m r,
        EncFlow m r
      ) =>
      Text ->
      SP.IdentifierType ->
      Id SP.Person ->
      SP.Person ->
      SmsConfig ->
      Maybe Text ->
      Id DMOC.MerchantOperatingCity ->
      TransporterConfig ->
      Maybe Text ->
      Maybe Text ->
      Maybe Text ->
      m ()
    storeAndSendOTP otpCode' identifierType' personId' person' smsCfg' useFakeOtpM' merchantOpCityId' transporterConfig' mobileNum countryCode emailVal = do
      otpHash <- getDbHash otpCode'
      let authData =
            AuthData
              { mobileNumber = mobileNum,
                mobileNumberCountryCode = countryCode,
                email = emailVal,
                otp = otpHash
              }
      -- Checked before the pending record is replaced, so a rejected request leaves an OTP already sent usable.
      when (identifierType' == SP.MOBILENUMBER && isNothing person'.useFakeOtp) $
        whenJust countryCode $ validateSmsOtpCountryCode transporterConfig'.smsOtpAllowedCountryCodes
      let redisKey = makeUpdateAuthRedisKey identifierType' (getId personId')
          expirySeconds = smsCfg'.sessionConfig.authExpiry * 60
      Redis.setExp redisKey authData expirySeconds
      when (isNothing useFakeOtpM') $
        SOTP.sendOTPByIdentifierType
          identifierType'
          otpCode'
          personId'
          person'.merchantId
          merchantOpCityId'
          transporterConfig'
          person'.language
          countryCode
          mobileNum
          emailVal
          Nothing

postDriverProfileUpdateAuthDataVerifyOTP ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    EsqDBReplicaFlow m r,
    HasFlowEnv m r '["version" ::: DeploymentVersion],
    SSL.SocialLoginFlowM m r
  ) =>
  (Maybe (Id SP.Person), Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  DriverProfileTypes.VerifyUpdateAuthOTPReq ->
  m APISuccess.APISuccess
postDriverProfileUpdateAuthDataVerifyOTP (mbPersonId, merchantId, _) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "Person ID not found")
  person <- runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  identifierType <- req.identifier & fromMaybeM (InvalidRequest "Identifier type is required")

  let redisKey = makeUpdateAuthRedisKey identifierType (getId personId)
  mbStoredAuthData <- Redis.get redisKey
  storedAuthData :: AuthData <- case mbStoredAuthData of
    Just v -> pure v
    Nothing -> throwError $ InvalidRequest "OTP has expired. Please request a new one."
  reqOtpHash <- getDbHash req.otp
  when ((storedAuthData.otp) /= reqOtpHash) $ throwError $ InvalidRequest "The OTP entered is incorrect. Please try again."

  void $ case identifierType of
    SP.MOBILENUMBER -> do
      storedMobileNumber <- case storedAuthData.mobileNumber of
        Just num -> pure num
        _ -> throwError $ InvalidRequest "Mobile number not found. Please try again."

      storedCountryCode <- case storedAuthData.mobileNumberCountryCode of
        Just code -> pure code
        _ -> throwError $ InvalidRequest "Country code not found. Please try again."
      mobileNumberHash <- getDbHash storedMobileNumber
      mobileNumberExists <- QPersonExtra.findByMobileNumberAndMerchantAndRole storedCountryCode mobileNumberHash merchantId person.role
      whenJust mobileNumberExists $ \existing ->
        when (existing.id /= personId) $ throwError (InvalidRequest "Phone number already registered")
      encMobileNumber <- encrypt storedMobileNumber
      QPersonExtra.updateMobileNumberByPersonId personId encMobileNumber mobileNumberHash storedCountryCode
    SP.EMAIL -> do
      storedEmail <- case storedAuthData of
        AuthData {email = Just em} -> pure em
        _ -> throwError $ InvalidRequest "Email not found. Please try again."
      existingPerson <- QPersonExtra.findByEmailAndMerchantIdAndRole (Just storedEmail) merchantId person.role
      whenJust existingPerson $ \existing ->
        when (existing.id /= personId) $ throwError $ InvalidRequest "Email already registered"
      QPersonExtra.updateVerifiedEmail personId storedEmail SP.OTP
      SSL.unlinkIdentitiesWithOtherEmail personId (Just storedEmail)
    SP.AADHAAR -> throwError $ InvalidRequest "Aadhaar identifier is not supported"
    SP.GIMS_EMAIL_PASSWORD -> throwError $ InvalidRequest "GIMS_EMAIL_PASSWORD identifier is not supported for profile update"
    SP.GIMS_EMPLOYEE_ID_PASSWORD -> throwError $ InvalidRequest "GIMS_EMPLOYEE_ID_PASSWORD identifier is not supported for profile update"
    SP.NO_LOGIN -> throwError $ InvalidRequest "NO_LOGIN identifier is not supported for profile update"

  void $ Redis.del redisKey

  pure APISuccess.Success

makeUpdateAuthRedisKey :: SP.IdentifierType -> Text -> Text
makeUpdateAuthRedisKey identifierType identifier =
  "updateAuth:" <> show identifierType <> ":" <> identifier
