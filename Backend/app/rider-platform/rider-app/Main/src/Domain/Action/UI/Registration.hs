{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.UI.Registration
  ( AuthReq (..),
    AuthRes (..),
    ResendAuthRes,
    AuthVerifyReq (..),
    AuthVerifyRes (..),
    SOTP.OTPChannel (..),
    PasswordAuthReq (..),
    GetTokenReq (..),
    TempCodeRes (..),
    CustomerSignatureRes (..),
    ExtendContext (..),
    SendBusinessEmailVerificationReq (..),
    SendBusinessEmailVerificationRes (..),
    VerifyBusinessEmailReq (..),
    VerifyBusinessEmailRes (..),
    auth,
    signatureAuth,
    createPerson,
    verify,
    resend,
    logout,
    generateCustomerReferralCode,
    createPersonWithPhoneNumber,
    mobileNumberAuthReq,
    buildPerson,
    getRegistrationTokenE,
    passwordBasedAuth,
    getToken,
    generateTempAppCode,
    makeSignature,
    sendBusinessEmailVerification,
    verifyBusinessEmail,
    resendBusinessEmailVerification,
    cleanCachedTokens,
    extractClientIP,
    registerAppAttestKey,
    resolveAuthMerchantAndCity,
    authCityOf,
    resolvePasswordAuthMerchantAndCity,
    resolveSignatureAuthMerchantAndCity,
    resolveAttestKeyMerchantAndCity,
    findAuthMerchant,
    findAuthPerson,
    restorePassesInBackground,
    blockIfDeviceBlocked,
    authHitsCountKey,
    verifyHitsCountKey,
  )
where

-- import qualified Lib.Yudhishthira.Event as Yudhishthira

import qualified AppAttestation.KeyRegistry as Attestation
import qualified BecknV2.OnDemand.Enums as BecknSpec
import qualified Data.Aeson as A
import Data.Aeson.Types ((.:), (.:?))
import Data.Either.Extra (eitherToMaybe)
import Data.List (nub)
import Data.Maybe (listToMaybe)
import Data.OpenApi hiding (email, info, tags)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Domain.Action.UI.FavouriteBus (endLiveCard, refreshLiveTokens)
import qualified Domain.Action.UI.OpenMeter as DOpenMeter
import qualified Domain.Action.UI.Person as Person
import qualified Domain.Types.CustomerBlockTransactions as DCBT
import qualified Domain.Types.DeletedPerson as Fields
import qualified Domain.Types.Depot as DDepot
import qualified Domain.Types.DepotManager as Fields
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import Domain.Types.Merchant (Merchant)
import qualified Domain.Types.Merchant as DMerchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.PartnerOrganization as DPO
import Domain.Types.Person (PersonE (updatedAt))
import qualified Domain.Types.Person as SP
import qualified Domain.Types.PersonDisability as Fields
import qualified Domain.Types.PersonStats as DPS
import Domain.Types.RegistrationToken (RegistrationToken)
import qualified Domain.Types.RegistrationToken as SR
import qualified Domain.Types.SavedReqLocation as DSRL
import qualified Domain.Types.Yudhishthira as Y
import qualified Email.Flow as Email
import Email.Types (EmailServiceConfig)
import Environment (Flow)
import qualified EulerHS.Language as L
import EulerHS.Prelude hiding (id)
import Kernel.Beam.Functions as B
import Kernel.External.Encryption (decrypt, encrypt, getDbHash)
import qualified Kernel.External.Encryption as Fields
import qualified Kernel.External.Maps as Maps
import qualified Kernel.External.Types as Language
import Kernel.External.Whatsapp.Interface.Types as Whatsapp
import Kernel.Sms.Config
import Kernel.Storage.Clickhouse.Config
import qualified Kernel.Storage.Esqueleto as DB
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Storage.Hedis.Queries as Hedis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer, KafkaProducerTools)
import Kernel.Tools.Metrics.CoreMetrics
import Kernel.Types.APISuccess as AP
import qualified Kernel.Types.Beckn.Context as Context
import qualified Kernel.Types.Common as BC
import Kernel.Types.Id
import Kernel.Types.Predicate
import Kernel.Types.SlidingWindowLimiter (APIRateLimitOptions)
import Kernel.Types.Version
import Kernel.Utils.App (lookupCloudType)
import Kernel.Utils.Common
import qualified Kernel.Utils.Predicates as P
import Kernel.Utils.SlidingWindowLimiter
import Kernel.Utils.Validation
import Kernel.Utils.Version
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Lib.Yudhishthira.Tools.DebugLog as LYDL
import qualified Lib.Yudhishthira.Types as Yudhishthira
import SMS.OtpCountryRestriction (validateSmsOtpCountryCode)
import qualified Safety.Storage.Queries.PersonDefaultEmergencyNumber as QPDEN
import qualified Safety.Storage.Queries.SafetySettingsExtra as Lib
import qualified SharedLogic.AppAttestation as SAttestation
import qualified SharedLogic.External.Nandi.Flow as NandiFlow
import SharedLogic.External.Nandi.Types (GimsVerifyReq (..))
import qualified SharedLogic.External.Nandi.Types as Fields
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import qualified SharedLogic.MerchantConfig as SMC
import qualified SharedLogic.OTP as SOTP
import qualified SharedLogic.PassRestore as PassRestore
import qualified SharedLogic.Person as SLP
import qualified SharedLogic.SocialLogin as SSL
import qualified SharedLogic.Utils as SLUtils
import Storage.Beam.Sos ()
import qualified Storage.CachedQueries.Merchant as QMerchant
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Person as CQP
import Storage.ConfigPilot.Config.MerchantConfig (MerchantConfigDimensions (..))
import Storage.ConfigPilot.Config.MerchantServiceUsageConfig (MerchantServiceUsageConfigDimensions (..))
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.DeletedPerson as QDeletedPerson
import qualified Storage.Queries.DepotManager as QDepotManager
import qualified Storage.Queries.Person as Person
import qualified Storage.Queries.PersonDisability as PDisability
import qualified Storage.Queries.PersonExtra as PersonExtra
import qualified Storage.Queries.PersonPTStats as QPersonPTStats
import qualified Storage.Queries.PersonStats as QPS
import qualified Storage.Queries.RegistrationToken as RegistrationToken
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.SavedReqLocation as QSavedReqLocation
import qualified System.Environment as SE
import qualified TempAppCode.Flow as TempAppCode
import TempAppCode.Types
import Tools.Auth (authTokenCacheKey, decryptAES128)
import Tools.Error
import qualified Tools.EventTracking as ET
import qualified Tools.Fields as Fields
import qualified Tools.MultiModal as MM
import qualified Tools.Notifications as Notify
import Tools.SignatureResponseBody (SignatureResponseConfig (..), SignedResponse, wrapWithSignature)
import Tools.Whatsapp

data AuthReq = AuthReq
  { mobileNumber :: Maybe Text,
    mobileCountryCode :: Maybe Text,
    identifierType :: Maybe SP.IdentifierType,
    merchantId :: ShortId Merchant,
    deviceToken :: Maybe Text,
    notificationToken :: Maybe Text,
    whatsappNotificationEnroll :: Maybe Whatsapp.OptApiMethods,
    firstName :: Maybe Text,
    middleName :: Maybe Text,
    lastName :: Maybe Text,
    email :: Maybe Text,
    businessEmail :: Maybe Text,
    language :: Maybe Maps.Language,
    gender :: Maybe SP.Gender,
    otpChannel :: Maybe SOTP.OTPChannel,
    registrationLat :: Maybe Double,
    registrationLon :: Maybe Double,
    enableOtpLessRide :: Maybe Bool,
    allowBlockedUserLogin :: Maybe Bool,
    isOperatorReq :: Maybe Bool,
    reuseToken :: Maybe Bool,
    -- | Conductor tablet authentication fields
    operatorBadgeToken :: Maybe Text,
    deviceSerialNumber :: Maybe Text,
    -- | The vehicle type (e.g. "BUS") used to resolve the IBC config
    vehicleType :: Maybe BecknSpec.VehicleCategory
  }
  deriving (Generic, ToJSON, Show, ToSchema)

instance A.FromJSON AuthReq where
  parseJSON v = case v of
    A.Object obj ->
      AuthReq <$> obj .:? "mobileNumber"
        <*> obj .:? "mobileCountryCode"
        <*> obj .:? "identifierType"
        <*> obj .: "merchantId"
        <*> obj .:? "deviceToken"
        <*> obj .:? "userId" -- TODO :: This needs to be changed to notificationToken
        <*> obj .:? "whatsappNotificationEnroll"
        <*> obj .:? "firstName"
        <*> obj .:? "middleName"
        <*> obj .:? "lastName"
        <*> obj .:? "email"
        <*> obj .:? "businessEmail"
        <*> obj .:? "language"
        <*> obj .:? "gender"
        <*> obj .:? "otpChannel"
        <*> obj .:? "registrationLat"
        <*> obj .:? "registrationLon"
        <*> obj .:? "enableOtpLessRide"
        <*> obj .:? "allowBlockedUserLogin"
        <*> obj .:? "isOperatorReq"
        <*> obj .:? "reuseToken"
        <*> obj .:? "operatorBadgeToken"
        <*> obj .:? "deviceSerialNumber"
        <*> obj .:? "vehicleType"
    A.String s ->
      case A.eitherDecodeStrict (TE.encodeUtf8 s) of
        Left err -> fail err
        Right req -> return req
    _ -> fail "Invalid JSON format for AuthReq"

validateAuthReq :: Validate AuthReq
validateAuthReq AuthReq {..} =
  sequenceA_
    [ whenJust mobileNumber $ \justMobileNumber -> validateField "mobileNumber" justMobileNumber P.mobileNumber,
      whenJust mobileCountryCode $ \countryCode -> validateField "mobileCountryCode" countryCode P.mobileCountryCode
    ]

validateSignatureAuthReq :: Validate AuthReq
validateSignatureAuthReq AuthReq {..} =
  sequenceA_
    [ whenJust mobileCountryCode $ \countryCode -> validateField "mobileCountryCode" countryCode P.mobileCountryCode
    ]

data GetTokenReq = GetTokenReq
  { appSecretCode :: Text,
    userMobileNo :: Maybe Text
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

data TempCodeRes = TempCodeRes
  {tempCode :: Text}
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

-- | Signed for the vendor's extension page: the rider's own booking at the vendor.
newtype ExtendContext = ExtendContext
  { bookingId :: Text
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

-- | @extend@ is only there for an extension; without it the signed data is exactly what it was before it existed.
data CustomerSignatureRes = CustomerSignatureRes
  { customerId :: Id SP.Person,
    customerPhoneNumber :: Maybe Text,
    customerName :: Maybe Text,
    extend :: Maybe ExtendContext
  }
  deriving (Generic, FromJSON, Show, ToSchema)

-- Written by hand so that a missing @extend@ is left out. The bytes that get signed (@toEncoding@) have their keys in this fixed
-- order: customerId, customerName, customerPhoneNumber, then extend when there is one. Without @extend@ they are exactly what they
-- were before it existed, and the vendor checks the signature against the @data@ it receives (@toJSON@, keys in the same order), so
-- do not reorder.
instance ToJSON CustomerSignatureRes where
  toJSON res =
    A.object $
      [ "customerId" A..= res.customerId,
        "customerName" A..= res.customerName,
        "customerPhoneNumber" A..= res.customerPhoneNumber
      ]
        <> ["extend" A..= context | Just context <- [res.extend]]
  toEncoding res =
    A.pairs $
      "customerId" A..= res.customerId
        <> "customerName" A..= res.customerName
        <> "customerPhoneNumber" A..= res.customerPhoneNumber
        <> maybe mempty ("extend" A..=) res.extend

data PasswordAuthReq = PasswordAuthReq
  { userEmail :: Maybe Text,
    userMobileNumber :: Maybe Text,
    userCountryCode :: Maybe Text,
    userMerchantId :: Id Merchant,
    userPassword :: Text,
    isOperatorReq :: Maybe Bool
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

data AuthRes = AuthRes
  { authId :: Id RegistrationToken,
    attempts :: Int,
    authType :: SR.LoginType,
    token :: Maybe Text,
    person :: Maybe Person.PersonAPIEntity,
    isPersonBlocked :: Bool,
    depotCode :: Maybe (Id DDepot.Depot),
    isDepotAdmin :: Maybe Bool
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

type ResendAuthRes = AuthRes

---------- Verify Login --------
data AuthVerifyReq = AuthVerifyReq
  { otp :: Text,
    deviceToken :: Text,
    whatsappNotificationEnroll :: Maybe Whatsapp.OptApiMethods,
    userPasswordString :: Maybe Text,
    commsConsent :: Maybe Bool,
    socialLinkToken :: Maybe Text
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

validateAuthVerifyReq :: Validate AuthVerifyReq
validateAuthVerifyReq AuthVerifyReq {..} =
  sequenceA_
    [ validateField "otp" otp $ ExactLength 4 `And` star P.digit
    ]

data AuthVerifyRes = AuthVerifyRes
  { token :: Text,
    person :: Person.PersonAPIEntity
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

authHitsCountKey :: SP.Person -> Text
authHitsCountKey person = "BAP:Registration:auth" <> getId person.id <> ":hitsCount"

lookupClientIPPositionFromRight :: IO Int
lookupClientIPPositionFromRight = fromMaybe 3 . (>>= readMaybe) <$> SE.lookupEnv "XFF_CLIENT_IP_POSITION_FROM_RIGHT"

extractClientIP :: MonadIO m => Maybe Text -> m (Maybe Text)
extractClientIP mbXForwardedFor = do
  clientIPPosition <- liftIO lookupClientIPPositionFromRight
  pure $
    mbXForwardedFor
      >>= \headerValue ->
        let ips = filter (not . T.null) $ map T.strip $ T.splitOn "," headerValue
            idx = length ips - clientIPPosition
         in (if idx >= 0 then listToMaybe (drop idx ips) else Nothing) >>= \clientIP ->
              let ipWithoutPort = T.takeWhile (/= ':') clientIP
               in if T.null ipWithoutPort then Nothing else Just ipWithoutPort

findReusableToken :: (CacheFlow m r, EsqDBFlow m r, MonadTime m) => Id SP.Person -> m (Maybe SR.RegistrationToken)
findReusableToken personId = do
  regTokens <- RegistrationToken.findAllByPersonId personId
  let verifiedTokens = filter (\token -> token.verified) regTokens
  validTokens <-
    filterM
      ( \token -> do
          isExpiredBool <- isExpired (realToFrac (token.tokenExpiry * 24 * 60 * 60)) token.updatedAt
          return (not isExpiredBool)
      )
      verifiedTokens
  return $ listToMaybe $ sortOn (Down . (.updatedAt)) validTokens

auth ::
  ( HasFlowEnv m r ["apiRateLimitOptions" ::: APIRateLimitOptions, "smsCfg" ::: SmsConfig, "version" ::: DeploymentVersion, "kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    HasField "emailServiceConfig" r EmailServiceConfig,
    CacheFlow m r,
    DB.EsqDBReplicaFlow m r,
    ClickhouseFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasKafkaProducer r,
    SAttestation.AttestationGateFlow m r
  ) =>
  AuthReq ->
  Maybe Version ->
  Maybe Version ->
  Maybe Version ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Bool ->
  Maybe SAttestation.AttestationHeaders ->
  m AuthRes
auth req' mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion mbDevice mbXForwardedFor mbSenderHash mbIsDashboardRequest mbAttestationHeaders = do
  let reqWithNormalizedEmail = (req' :: AuthReq) {email = SSL.normalizeEmail <$> req'.email}
      req = if req'.merchantId.getShortId == "YATRI" then reqWithNormalizedEmail {merchantId = ShortId "NAMMA_YATRI"} else reqWithNormalizedEmail
  mbClientIP <- extractClientIP mbXForwardedFor
  whenJust mbClientIP $ \clientIP -> do
    logInfo $ "Auth request from IP: " <> clientIP <> " for identifier: " <> show req'.mobileNumber
    ipBlocked <- SMC.isIPBlocked clientIP
    when ipBlocked $ throwError IpHitsLimitExceeded
  runRequestValidation validateAuthReq req
  let identifierType = fromMaybe SP.MOBILENUMBER req'.identifierType
  now <- getCurrentTime
  merchant <- findAuthMerchant req.merchantId
  cloudType <- Just <$> liftIO lookupCloudType
  (mbExistingPerson, createNewPerson, otpChannel, attestedRequest, identifierHash) <-
    case identifierType of
      SP.MOBILENUMBER -> do
        countryCode <- req.mobileCountryCode & fromMaybeM (InvalidRequest "MobileCountryCode is required for mobileNumber auth")
        mobileNumber <- req.mobileNumber & fromMaybeM (InvalidRequest "MobileCountryCode is required for mobileNumber auth")
        let notificationToken = req.notificationToken
            otpChannel = fromMaybe SOTP.defaultOTPChannel req.otpChannel
        mobileNumberHash <- getDbHash mobileNumber
        mbPerson <- findAuthPerson merchant req
        return
          ( mbPerson,
            createPerson req SP.MOBILENUMBER notificationToken mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion (getDeviceFromText mbDevice) cloudType merchant Nothing Nothing,
            otpChannel,
            SAttestation.MobileAuthRequest req'.merchantId.getShortId countryCode mobileNumber,
            mobileNumberHash
          )
      SP.EMAIL -> do
        email <- req.email & fromMaybeM (InvalidRequest "Email is required for email auth")
        emailHash <- getDbHash email
        let reqWithoutUnverifiedPhone = (req :: AuthReq) {mobileNumber = Nothing, mobileCountryCode = Nothing}
        mbPerson <- findAuthPerson merchant req
        return
          ( mbPerson,
            createPerson reqWithoutUnverifiedPhone SP.EMAIL Nothing mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion (getDeviceFromText mbDevice) cloudType merchant Nothing Nothing,
            SOTP.EMAIL,
            SAttestation.EmailAuthRequest req'.merchantId.getShortId (fromMaybe email req'.email),
            emailHash
          )
      SP.AADHAAR -> throwError $ InvalidRequest "Aadhaar auth is not supported"
      _ -> throwError $ InvalidRequest "Conductor token auth is not supported"

  let usesStaticOtp = case mbExistingPerson of
        Just existingPerson -> isJust existingPerson.useFakeOtp
        Nothing ->
          (identifierType == SP.MOBILENUMBER && maybe False (`elem` merchant.fakeOtpMobileNumbers) req.mobileNumber)
            || maybe False (`elem` merchant.fakeOtpEmails) req.email
  attestationVerdict <- case mbAttestationHeaders of
    Just attestationHeaders | not usesStaticOtp -> do
      merchantOperatingCityId <- authCityOf merchant mbExistingPerson
      (,Just merchantOperatingCityId)
        <$> SAttestation.runGate
          merchantOperatingCityId
          SAttestation.GateRequest
            { service = SAttestation.riderAppService,
              endpoint = SAttestation.AuthEndpoint,
              canonicalRequest = attestedRequest,
              headers = attestationHeaders,
              userKind = maybe SAttestation.NewUser SAttestation.userKindOf mbExistingPerson,
              usesWhatsappOtp = otpChannel == SOTP.WHATSAPP,
              clientIp = mbClientIP,
              identifierHash = Just identifierHash,
              clientVersion = mbClientVersion,
              deviceType = (.deviceType) <$> getDeviceFromText mbDevice,
              device = mbDevice
            }
    _ -> pure (SAttestation.Proceed, Nothing)
  case attestationVerdict of
    (SAttestation.SilentlyDrop, Just attestationCityId) -> silentlyDroppedAuthRes attestationCityId
    _ -> do
      person <- maybe createNewPerson return mbExistingPerson
      when (fromMaybe False person.authBlocked && maybe False (now <) person.blockedUntil) $ throwError IpHitsLimitExceeded
      let merchantOperatingCityId = person.merchantOperatingCityId
      riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist $ "merchantOperatingCityId:- " <> merchantOperatingCityId.getId)
      merchantConfigs <- getConfig (MerchantConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing
      fork "Fraud Auth Check Processing" $ do
        when (fromMaybe False person.authBlocked || maybe False (now >) person.blockedUntil) $ Person.updatingAuthEnabledAndBlockedState person.id Nothing (Just False) Nothing
        whenJust mbClientIP $ \clientIP -> do
          SMC.updateCustomerAuthCountersByIP clientIP merchantConfigs
          (isFraudDetected, mbMerchantConfigId) <- SMC.checkAuthFraudByIP merchantConfigs clientIP
          when isFraudDetected $ do
            whenJust mbMerchantConfigId $ \mcId ->
              SMC.blockCustomerByIP clientIP (Just mcId) riderConfig.blockedUntilInMins

      -- Below the IP counters, so requests rejected here still count towards the IP limit.
      when (identifierType == SP.MOBILENUMBER && otpChannel == SOTP.SMS && isNothing person.useFakeOtp) $
        whenJust req.mobileCountryCode $ validateSmsOtpCountryCode riderConfig.smsOtpAllowedCountryCodes
      -- Cached only once the request is accepted, so a rejected attempt cannot change the channel a resend uses.
      void $ cachePersonOTPChannel person.id otpChannel

      -- Phone-number-based auth rate limit (hashed phone, two configurable sliding windows).
      -- Skipped for static-OTP test accounts (useFakeOtp): no SMS is sent for them, and shared
      -- store-review numbers would otherwise exhaust the windows. The per-person limit still applies.
      unless (isJust person.useFakeOtp) $
        whenJust ((.hash) <$> person.mobileNumber) $ \mobileNumberHash ->
          -- DbHash's ToJSON instance hex-encodes it, so this yields a stable non-PII Text
          -- key without a direct Text.Hex dependency (same idiom as the OTP counters below).
          case A.toJSON mobileNumberHash of
            A.String phoneNumberHashText -> do
              mbResetSeconds <- SMC.checkAuthLimitExceededByPhone merchantConfigs phoneNumberHashText
              whenJust mbResetSeconds $ \resetSeconds -> throwError (HitsLimitError resetSeconds)
              SMC.updateCustomerAuthCountersByPhone phoneNumberHashText merchantConfigs
            _ -> pure ()
      when (identifierType == SP.EMAIL && isNothing person.useFakeOtp && mbIsDashboardRequest /= Just True) $
        whenJust req.email $ SSL.enforceEmailOtpLimit merchantConfigs
      checkSlidingWindowLimit (authHitsCountKey person)
      smsCfg <- asks (.smsCfg)
      let entityId = getId $ person.id
          useFakeOtpM = (show <$> useFakeSms smsCfg) <|> person.useFakeOtp
          scfg = sessionConfig smsCfg
      let mkId = getId $ merchant.id

      (mbDepotCode, mbIsDepotAdmin) <-
        if req.isOperatorReq == Just True
          then do
            mbDepotManager <- QDepotManager.findByPersonId person.id
            return (mbDepotManager <&> (.depotCode), mbDepotManager <&> (.isAdmin))
          else return (Nothing, Nothing)

      -- Check if we should reuse an existing token
      mbReusableToken <-
        if (fromMaybe False req.reuseToken) && (fromMaybe False req.isOperatorReq) && (mbDepotCode /= Nothing)
          then findReusableToken person.id
          else return Nothing

      -- Create new registration token entry with same token value if reusing, otherwise new token
      regToken <- case mbReusableToken of
        Just existingToken -> do
          -- Create new entry with same token value but new id, new OTP, reset attempts
          otp <- maybe generateOTPCode return useFakeOtpM
          rtid <- L.generateGUID
          currentTime <- getCurrentTime
          return $
            SR.RegistrationToken
              { id = Id rtid,
                token = existingToken.token, -- Reuse same token value
                attempts = scfg.attempts,
                authMedium = castChannelToMedium otpChannel,
                authType = SR.OTP,
                authValueHash = otp,
                verified = False,
                authExpiry = scfg.authExpiry,
                tokenExpiry = scfg.tokenExpiry,
                entityId = entityId,
                merchantId = mkId,
                merchantOperatingCityId = person.merchantOperatingCityId.getId,
                entityType = SR.USER,
                createdAt = currentTime,
                updatedAt = currentTime,
                info = Nothing,
                createdViaPartnerOrgId = Nothing
              }
        Nothing -> makeSession (castChannelToMedium otpChannel) scfg entityId mkId person.merchantOperatingCityId.getId useFakeOtpM False

      let isDashboardRequest = mbIsDashboardRequest == Just True
          isDashboardEmailDirectAuth = isDashboardRequest && identifierType == SP.EMAIL
      mbPersonEntity <- if isDashboardRequest then Just <$> buildPersonAPIEntity person else return Nothing
      if (fromMaybe False req.allowBlockedUserLogin) || not person.blocked
        then do
          deploymentVersion <- asks (.version)
          void $ Person.updatePersonVersions person mbBundleVersion mbClientVersion mbClientConfigVersion (getDeviceFromText mbDevice) deploymentVersion.getDeploymentVersion mbRnVersion cloudType
          RegistrationToken.create regToken
          if isDashboardEmailDirectAuth
            then do
              _ <- RegistrationToken.setDirectAuth regToken.id SR.EMAIL
              personAPIEntity <- verifyFlow person regToken req.whatsappNotificationEnroll req.deviceToken
              return $ AuthRes regToken.id regToken.attempts SR.DIRECT (Just regToken.token) (Just personAPIEntity) person.blocked mbDepotCode mbIsDepotAdmin
            else do
              when (isNothing useFakeOtpM) $ do
                let otpCode = SR.authValueHash regToken
                SOTP.sendOTP
                  otpChannel
                  otpCode
                  person.id
                  person.merchantId
                  merchantOperatingCityId
                  person.language
                  req.mobileCountryCode
                  req.mobileNumber
                  req.email
                  riderConfig.emailOtpConfig
                  riderConfig.smsOtpAllowedCountryCodes
                  mbSenderHash
              return $ AuthRes regToken.id regToken.attempts regToken.authType Nothing mbPersonEntity person.blocked mbDepotCode mbIsDepotAdmin
        else do
          logInfo $ "Person " <> getId person.id <> " is not enabled. Skipping send OTP"
          return $ AuthRes regToken.id regToken.attempts regToken.authType Nothing mbPersonEntity person.blocked mbDepotCode mbIsDepotAdmin
  where
    castChannelToMedium :: SOTP.OTPChannel -> SR.Medium
    castChannelToMedium SOTP.SMS = SR.SMS
    castChannelToMedium SOTP.WHATSAPP = SR.WHATSAPP
    castChannelToMedium SOTP.EMAIL = SR.EMAIL

    silentlyDroppedAuthRes attestationCityId = do
      scfg <- asks (sessionConfig . (.smsCfg))
      authId <- L.generateGUID
      SAttestation.markSilentlyDropped authId (cast attestationCityId) scfg.attempts
      return $ AuthRes (Id authId) scfg.attempts SR.OTP Nothing Nothing False Nothing Nothing

-- | For the cross-cloud proxy: an @auth@ login's merchant and city, using the same
-- lookups as 'auth'.
resolveAuthMerchantAndCity ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EncFlow m r) =>
  AuthReq ->
  m (Id DMerchant.Merchant, Id DMOC.MerchantOperatingCity)
resolveAuthMerchantAndCity req = do
  merchant <- findAuthMerchant req.merchantId
  mbPerson <- findAuthPerson merchant req
  (merchant.id,) <$> authCityOf merchant mbPerson

-- | The existing rider for a login: by phone, or by normalised email.
findAuthPerson ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EncFlow m r) =>
  DMerchant.Merchant ->
  AuthReq ->
  m (Maybe SP.Person)
findAuthPerson merchant req = case fromMaybe SP.MOBILENUMBER req.identifierType of
  SP.MOBILENUMBER -> case (req.mobileCountryCode, req.mobileNumber) of
    (Just countryCode, Just mobileNumber) -> do
      mobileNumberHash <- getDbHash mobileNumber
      Person.findByRoleAndMobileNumberAndMerchantId SP.USER countryCode mobileNumberHash merchant.id
    _ -> pure Nothing
  SP.EMAIL -> maybe (pure Nothing) (SSL.findPersonByEmail merchant.id . SSL.normalizeEmail) req.email
  SP.AADHAAR -> pure Nothing
  SP.CONDUCTORTOKEN -> pure Nothing

-- | Login city: the rider's city, else the merchant's default city (where new riders go).
authCityOf :: (CacheFlow m r, EsqDBFlow m r) => DMerchant.Merchant -> Maybe SP.Person -> m (Id DMOC.MerchantOperatingCity)
authCityOf merchant = maybe (defaultMerchantOperatingCityId merchant) (pure . (.merchantOperatingCityId))

-- | For the cross-cloud proxy: a signature login's merchant and city, using the same
-- lookups as 'signatureAuth' (badge token or decrypted phone). Never calls GIMS.
resolveSignatureAuthMerchantAndCity ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EncFlow m r) =>
  AuthReq ->
  m (Id DMerchant.Merchant, Id DMOC.MerchantOperatingCity)
resolveSignatureAuthMerchantAndCity req = do
  let merchantShortId = if req.merchantId.getShortId == "YATRI" then ShortId "NAMMA_YATRI" else req.merchantId
  merchant <- QMerchant.findByShortId merchantShortId >>= fromMaybeM (MerchantNotFound $ getShortId merchantShortId)
  mbPerson <- case fromMaybe SP.MOBILENUMBER req.identifierType of
    SP.CONDUCTORTOKEN -> maybe (pure Nothing) (\badgeToken -> Person.findByOperatorBadgeTokenAndMerchantId (Just badgeToken) merchant.id) req.operatorBadgeToken
    _ -> case (req.mobileCountryCode, req.mobileNumber) of
      (Just countryCode, Just encryptedMobileNumber) -> do
        mobileNumberHash <- decryptAES128 merchant.cipherText encryptedMobileNumber >>= getDbHash
        Person.findByRoleAndMobileNumberAndMerchantId SP.USER countryCode mobileNumberHash merchant.id
      _ -> pure Nothing
  (merchant.id,) <$> authCityOf merchant mbPerson

findAuthMerchant :: (CacheFlow m r, EsqDBFlow m r) => ShortId DMerchant.Merchant -> m DMerchant.Merchant
findAuthMerchant merchantShortId = do
  let shortId = if merchantShortId.getShortId == "YATRI" then ShortId "NAMMA_YATRI" else merchantShortId
  merchantTemp <-
    QMerchant.findByShortId shortId
      >>= fromMaybeM (MerchantNotFound $ getShortId shortId)
  if merchantTemp.shortId == merchantTemp.fallbackShortId
    then return merchantTemp
    else
      QMerchant.findByShortId merchantTemp.fallbackShortId
        >>= fromMaybeM (MerchantNotFound $ getShortId merchantTemp.fallbackShortId)

registerAppAttestKey ::
  (CacheFlow m r, EsqDBFlow m r, SAttestation.AttestationGateFlow m r) =>
  Maybe Text ->
  Attestation.RegisterKeyReq ->
  m Attestation.RegisterKeyRes
registerAppAttestKey mbXForwardedFor attestReq = do
  (merchantId, merchantOperatingCityId) <- resolveAttestKeyMerchantAndCity attestReq
  mbClientIP <- extractClientIP mbXForwardedFor
  mbAttestationConfig <- SAttestation.findAttestationConfig merchantOperatingCityId
  Attestation.registerKey (cast merchantId) (cast merchantOperatingCityId) mbAttestationConfig mbClientIP attestReq

-- | Merchant and city for an App Attest key: the body's city, else the default city.
-- Shared with the proxy.
resolveAttestKeyMerchantAndCity :: (CacheFlow m r, EsqDBFlow m r) => Attestation.RegisterKeyReq -> m (Id DMerchant.Merchant, Id DMOC.MerchantOperatingCity)
resolveAttestKeyMerchantAndCity attestReq = do
  merchant <- findAuthMerchant (ShortId attestReq.merchantId)
  merchantOperatingCityId <-
    case attestReq.city of
      Nothing -> defaultMerchantOperatingCityId merchant
      Just city -> CQMOC.findByMerchantIdAndCity merchant.id city >>= maybe (defaultMerchantOperatingCityId merchant) (pure . (.id))
  pure (merchant.id, merchantOperatingCityId)

defaultMerchantOperatingCityId :: (CacheFlow m r, EsqDBFlow m r) => DMerchant.Merchant -> m (Id DMOC.MerchantOperatingCity)
defaultMerchantOperatingCityId merchant =
  CQMOC.findByMerchantIdAndCity merchant.id merchant.defaultCity
    >>= fmap (.id)
      . fromMaybeM
        ( MerchantOperatingCityNotFound $
            "merchantId: " <> merchant.id.getId <> " ,city: " <> show merchant.defaultCity
        )

signatureAuth ::
  ( HasFlowEnv m r '["smsCfg" ::: SmsConfig, "version" ::: DeploymentVersion, "cloudType" ::: Maybe CloudType],
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    CacheFlow m r,
    DB.EsqDBReplicaFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasKafkaProducer r,
    ClickhouseFlow m r,
    HasShortDurationRetryCfg r c
  ) =>
  AuthReq ->
  Maybe Version ->
  Maybe Version ->
  Maybe Version ->
  Maybe Text ->
  Maybe Text ->
  m AuthRes
signatureAuth req' mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion mbDevice = do
  let req = if req'.merchantId.getShortId == "YATRI" then req' {merchantId = ShortId "NAMMA_YATRI"} else req'
  let identifierType = fromMaybe SP.MOBILENUMBER req.identifierType
  case identifierType of
    SP.CONDUCTORTOKEN -> conductorTokenAuth req mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion mbDevice
    _ -> mobileSignatureAuth req mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion mbDevice

-- | Handle conductor tablet authentication via GIMS badge-token verification.
conductorTokenAuth ::
  ( HasFlowEnv m r '["smsCfg" ::: SmsConfig, "version" ::: DeploymentVersion, "cloudType" ::: Maybe CloudType],
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    CacheFlow m r,
    DB.EsqDBReplicaFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasKafkaProducer r,
    ClickhouseFlow m r,
    HasShortDurationRetryCfg r c
  ) =>
  AuthReq ->
  Maybe Version ->
  Maybe Version ->
  Maybe Version ->
  Maybe Text ->
  Maybe Text ->
  m AuthRes
conductorTokenAuth req mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion mbDevice = do
  badgeToken <- req.operatorBadgeToken & fromMaybeM (InvalidRequest "operatorBadgeToken is required for ConductorToken auth")
  serialNo <- req.deviceSerialNumber & fromMaybeM (InvalidRequest "deviceSerialNumber is required for ConductorToken auth")
  mbCloudType <- asks (.cloudType)
  smsCfg <- asks (.smsCfg)
  merchant <-
    QMerchant.findByShortId req.merchantId
      >>= fromMaybeM (MerchantNotFound $ getShortId req.merchantId)
  let city = merchant.defaultCity
  merchantOpCity <-
    CQMOC.findByMerchantShortIdAndCity req.merchantId city
      >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> req.merchantId.getShortId <> " ,city: " <> show city)
  bppConfig <- SIBC.findBusIntegratedBPPConfig merchantOpCity.id (fromMaybe BecknSpec.BUS req.vehicleType) DIBC.MULTIMODAL
  baseUrl <- MM.getOTPRestServiceReq bppConfig.merchantId merchantOpCity.id
  let gtfsId = bppConfig.feedKey
  -- Call GIMS verify endpoint
  verifyResp <-
    NandiFlow.gimsVerifyConductor
      baseUrl
      gtfsId
      GimsVerifyReq
        { operator_badge_token = badgeToken,
          device_serial_number = serialNo
        }
  unless verifyResp.verified $
    throwError $ InvalidRequest "GIMS verification failed"
  person <-
    Person.findByOperatorBadgeTokenAndMerchantId (Just badgeToken) merchant.id
      >>= maybe
        (do createPerson req SP.CONDUCTORTOKEN Nothing mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion (getDeviceFromText mbDevice) mbCloudType merchant Nothing (Just badgeToken))
        pure
  let entityId = getId $ person.id
      useFakeOtpM = (show <$> useFakeSms smsCfg) <|> person.useFakeOtp
      scfg = sessionConfig smsCfg
      mkId = getId $ merchant.id
  regToken <- makeSession SR.SIGNATURE scfg entityId mkId person.merchantOperatingCityId.getId useFakeOtpM False
  if not person.blocked
    then do
      deploymentVersion <- asks (.version)
      void $ Person.updatePersonVersions person mbBundleVersion mbClientVersion mbClientConfigVersion (getDeviceFromText mbDevice) deploymentVersion.getDeploymentVersion mbRnVersion mbCloudType
      _ <- RegistrationToken.create regToken
      _ <- RegistrationToken.setDirectAuth regToken.id SR.SIGNATURE
      personAPIEntity <- verifyFlow person regToken req.whatsappNotificationEnroll req.deviceToken
      return $ AuthRes regToken.id regToken.attempts SR.DIRECT (Just regToken.token) (Just personAPIEntity) person.blocked Nothing Nothing
    else return $ AuthRes regToken.id regToken.attempts regToken.authType Nothing Nothing person.blocked Nothing Nothing

-- | Original mobile-number based signature auth flow.
mobileSignatureAuth ::
  ( HasFlowEnv m r '["smsCfg" ::: SmsConfig, "version" ::: DeploymentVersion, "cloudType" ::: Maybe CloudType],
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    CacheFlow m r,
    DB.EsqDBReplicaFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasKafkaProducer r,
    ClickhouseFlow m r
  ) =>
  AuthReq ->
  Maybe Version ->
  Maybe Version ->
  Maybe Version ->
  Maybe Text ->
  Maybe Text ->
  m AuthRes
mobileSignatureAuth req mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion mbDevice = do
  runRequestValidation validateSignatureAuthReq req
  smsCfg <- asks (.smsCfg)
  mbCloudType <- asks (.cloudType)
  countryCode <- req.mobileCountryCode & fromMaybeM (InvalidRequest "MobileCountryCode is required for signature auth")
  mobileNumber <- req.mobileNumber & fromMaybeM (InvalidRequest "MobileCountryCode is required for signature auth")
  let deviceToken = req.deviceToken
  merchant <-
    QMerchant.findByShortId req.merchantId
      >>= fromMaybeM (MerchantNotFound $ getShortId req.merchantId)
  mobileNumberDecrypted <- decryptAES128 merchant.cipherText mobileNumber
  let reqWithMobileNumebr = req {mobileNumber = Just mobileNumberDecrypted}
  notificationToken <- mapM (decryptAES128 merchant.cipherText) req.notificationToken
  mobileNumberHash <- getDbHash mobileNumberDecrypted
  person <-
    Person.findByRoleAndMobileNumberAndMerchantId SP.USER countryCode mobileNumberHash merchant.id
      >>= maybe (createPerson reqWithMobileNumebr SP.MOBILENUMBER notificationToken mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion (getDeviceFromText mbDevice) mbCloudType merchant Nothing Nothing) return
  let entityId = getId $ person.id
      useFakeOtpM = (show <$> useFakeSms smsCfg) <|> person.useFakeOtp
      scfg = sessionConfig smsCfg
  let mkId = getId $ merchant.id
  regToken <- makeSession SR.SIGNATURE scfg entityId mkId person.merchantOperatingCityId.getId useFakeOtpM False
  if not person.blocked
    then do
      deploymentVersion <- asks (.version)
      void $ Person.updatePersonVersions person mbBundleVersion mbClientVersion mbClientConfigVersion (getDeviceFromText mbDevice) deploymentVersion.getDeploymentVersion mbRnVersion mbCloudType
      _ <- RegistrationToken.create regToken
      mbEncEmail <- encrypt `mapM` reqWithMobileNumebr.email
      mbEncBusinessEmail <- encrypt `mapM` reqWithMobileNumebr.businessEmail
      _ <- RegistrationToken.setDirectAuth regToken.id SR.SIGNATURE
      _ <- Person.updatePersonalInfo person.id (reqWithMobileNumebr.firstName <|> person.firstName <|> Just "User") reqWithMobileNumebr.middleName reqWithMobileNumebr.lastName mbEncEmail mbEncBusinessEmail deviceToken notificationToken (reqWithMobileNumebr.language <|> person.language <|> Just Language.ENGLISH) (reqWithMobileNumebr.gender <|> Just person.gender) mbRnVersion (mbClientVersion <|> Nothing) (mbBundleVersion <|> Nothing) mbClientConfigVersion (getDeviceFromText mbDevice) deploymentVersion.getDeploymentVersion person.enableOtpLessRide Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing person Nothing Nothing Nothing mbCloudType
      personAPIEntity <- verifyFlow person regToken reqWithMobileNumebr.whatsappNotificationEnroll deviceToken
      return $ AuthRes regToken.id regToken.attempts SR.DIRECT (Just regToken.token) (Just personAPIEntity) person.blocked Nothing Nothing
    else return $ AuthRes regToken.id regToken.attempts regToken.authType Nothing Nothing person.blocked Nothing Nothing

riderTempAppCodeCfg :: TempAppCodeCfg
riderTempAppCodeCfg =
  TempAppCodeCfg
    { keyPrefix = "rider-platform:getUserIdKey:",
      limitKeyPrefix = "getUserLimitKey:",
      counterKey = "rider-platform:temp-app-secret-key:",
      codeStrategy = RandomCode 8,
      ttlSeconds = 120,
      consumeOnRead = True,
      maxAttempts = 3,
      attemptWindowSeconds = 3600,
      globalFailureLimit = 100,
      globalFailureWindowSeconds = 60
    }

-- | The settings before the code was made unguessable and single use, kept while enforceSecurityChecks is off.
legacyRiderTempAppCodeCfg :: TempAppCodeCfg
legacyRiderTempAppCodeCfg =
  riderTempAppCodeCfg
    { codeStrategy = NumericCounter 10000,
      consumeOnRead = False,
      globalFailureLimit = maxBound
    }

getRiderTempAppCodeCfg :: HasFlowEnv m r '["enforceSecurityChecks" ::: Bool] => m TempAppCodeCfg
getRiderTempAppCodeCfg = do
  enforce <- asks (.enforceSecurityChecks)
  pure $ if enforce then riderTempAppCodeCfg else legacyRiderTempAppCodeCfg

generateTempAppCode ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["enforceSecurityChecks" ::: Bool]
  ) =>
  Id SP.Person ->
  m TempCodeRes
generateTempAppCode personId = do
  person <- Person.findById personId >>= fromMaybeM (PersonNotFound $ personId.getId)
  cfg <- getRiderTempAppCodeCfg
  res <- TempAppCode.generateTempAppCode cfg (getId person.id)
  return $ TempCodeRes res.code

makeSignature ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r
  ) =>
  Id SP.Person ->
  Id DMerchant.Merchant ->
  Maybe ExtendContext ->
  m (SignedResponse CustomerSignatureRes)
makeSignature personId merchantId mbExtend = do
  person <- Person.findById personId >>= fromMaybeM (PersonNotFound $ personId.getId)
  merchant <- QMerchant.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)

  phoneNumber <- mapM decrypt person.mobileNumber
  let fullName = case (person.firstName, person.lastName) of
        (Just fn, Just ln) -> Just $ fn <> " " <> ln
        (Just fn, Nothing) -> Just fn
        _ -> Nothing
  let customerData =
        CustomerSignatureRes
          { customerId = person.id,
            customerPhoneNumber = phoneNumber,
            customerName = fullName,
            extend = mbExtend
          }

  signingPrivateKey <- merchant.signingPrivateKey & fromMaybeM (InvalidRequest "Signing private key not found")
  let signatureConfig =
        SignatureResponseConfig
          { merchantShortId = merchant.shortId,
            signingPrivateKey = signingPrivateKey
          }

  wrapWithSignature signatureConfig customerData

getToken ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    EsqDBFlow m r,
    HasFlowEnv m r '["apiRateLimitOptions" ::: APIRateLimitOptions, "enforceSecurityChecks" ::: Bool]
  ) =>
  GetTokenReq ->
  m AuthRes
getToken req = do
  cfg <- getRiderTempAppCodeCfg
  mbPersonId <- TempAppCode.redeemTempAppCode cfg req.appSecretCode
  case Id <$> mbPersonId of
    Just personId -> do
      person <- Person.findById personId >>= fromMaybeM (PersonNotFound $ personId.getId)
      registrationToken <- (listToMaybe <$> RegistrationToken.findAllByPersonId personId) >>= fromMaybeM (InternalError $ "Registration token not found for person id: " <> getId personId)
      return $ AuthRes registrationToken.id 1 SR.PASSWORD (Just registrationToken.token) Nothing person.blocked Nothing Nothing
    Nothing -> throwError $ GetUserIdError req.appSecretCode

-- | A password login's rate-limit key, medium and person lookup.
-- 'Nothing' if neither phone nor email is given.
passwordAuthLookup ::
  (CacheFlow m r, EsqDBFlow m r, EncFlow m r) =>
  PasswordAuthReq ->
  Maybe (Text, SR.Medium, m (Maybe SP.Person))
passwordAuthLookup req = case (req.userMobileNumber, req.userCountryCode, req.userEmail) of
  (Just mobileNumber, Just countryCode, Nothing) ->
    Just (mobileNumber, SR.MOBILE_NUMBER, getDbHash mobileNumber >>= \mobileNumberHash -> Person.findByRoleAndMobileNumberAndMerchantId SP.USER countryCode mobileNumberHash req.userMerchantId)
  (Nothing, _, Just email) -> Just (email, SR.EMAIL, Person.findByEmailAndMerchantId req.userMerchantId email)
  _ -> Nothing

-- | For the cross-cloud proxy: a password login's merchant and city (the person's city).
-- 'Nothing' if there's no such person; password logins never create one.
resolvePasswordAuthMerchantAndCity ::
  (CacheFlow m r, EsqDBFlow m r, EncFlow m r) =>
  PasswordAuthReq ->
  m (Maybe (Id DMerchant.Merchant, Id DMOC.MerchantOperatingCity))
resolvePasswordAuthMerchantAndCity req = case passwordAuthLookup req of
  Nothing -> pure Nothing
  Just (_, _, findPerson) -> fmap (\person -> (req.userMerchantId, person.merchantOperatingCityId)) <$> findPerson

passwordBasedAuth ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    EsqDBFlow m r,
    HasFlowEnv m r '["apiRateLimitOptions" ::: APIRateLimitOptions]
  ) =>
  PasswordAuthReq ->
  m AuthRes
passwordBasedAuth req = do
  (limitedIdentifier, method, findPerson) <- passwordAuthLookup req & fromMaybeM (InvalidRequest "Invalid request")
  checkSlidingWindowLimit (verifyHitsCountKey . Id $ limitedIdentifier <> "_PASSWORD_AUTH")
  mbPerson <- findPerson
  person <- fromMaybeM (PersonNotFound $ getId req.userMerchantId) mbPerson
  passwordHash <- getDbHash req.userPassword
  unless (person.passwordHash == Just passwordHash) $ throwError $ InvalidRequest "Invalid password"

  (mbDepotCode, mbIsDepotAdmin) <-
    if req.isOperatorReq == Just True
      then do
        mbDepotManager <- QDepotManager.findByPersonId person.id
        return (mbDepotManager <&> (.depotCode), mbDepotManager <&> (.isAdmin))
      else return (Nothing, Nothing)
  let scfg =
        SmsSessionConfig
          { attempts = 3,
            authExpiry = 30,
            tokenExpiry = 30
          }
  registrationToken <- makeSession method scfg person.id.getId req.userMerchantId.getId person.merchantOperatingCityId.getId Nothing True
  _ <- RegistrationToken.create registrationToken
  _ <- RegistrationToken.deleteByPersonIdExceptNew person.id registrationToken.id
  return $ AuthRes registrationToken.id 1 SR.PASSWORD (Just registrationToken.token) Nothing person.blocked mbDepotCode mbIsDepotAdmin

buildPerson ::
  ( HasFlowEnv m r '["version" ::: DeploymentVersion],
    EncFlow m r,
    DB.EsqDBReplicaFlow m r,
    EsqDBFlow m r,
    Redis.HedisFlow m r,
    CacheFlow m r
  ) =>
  AuthReq ->
  SP.IdentifierType ->
  Maybe Text ->
  Maybe Version ->
  Maybe Version ->
  Maybe Version ->
  Maybe Text ->
  Maybe Device ->
  Maybe CloudType ->
  DMerchant.Merchant ->
  Context.City ->
  Id DMOC.MerchantOperatingCity ->
  Maybe (Id DPO.PartnerOrganization) ->
  Maybe Text ->
  m SP.Person
buildPerson req identifierType notificationToken clientBundleVersion clientSdkVersion clientConfigVersion mbRnVersion clientDevice mbCloudType merchant currentCity merchantOperatingCityId mbPartnerOrgId mbOperatorBadgeToken = do
  pid <- BC.generateGUID
  now <- getCurrentTime
  let useFakeOtp =
        (req.mobileNumber >>= (\n -> if n `elem` merchant.fakeOtpMobileNumbers then Just "7891" else Nothing))
          <|> (req.email >>= (\n -> if n `elem` merchant.fakeOtpEmails then Just "7891" else Nothing))
  personWithSameDeviceToken <- listToMaybe <$> runInReplica (Person.findBlockedByDeviceToken req.deviceToken)
  let isBlockedBySameDeviceToken = maybe False (.blocked) personWithSameDeviceToken
  useFraudDetection <- do
    if isBlockedBySameDeviceToken
      then do
        merchantConfig <- getConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (MerchantServiceUsageConfigNotFound $ "merchantOperatingCityId:- " <> merchantOperatingCityId.getId)
        return merchantConfig.useFraudDetection
      else return False
  encMobNum <- mapM encrypt req.mobileNumber
  encEmail <- mapM encrypt req.email
  encBusinessEmail <- mapM encrypt req.businessEmail
  deploymentVersion <- asks (.version)
  return $
    SP.Person
      { id = pid,
        firstName = req.firstName,
        middleName = req.middleName,
        lastName = req.lastName,
        role = SP.USER,
        gender = fromMaybe SP.UNKNOWN req.gender,
        identifierType,
        email = encEmail,
        emailVerified = Nothing,
        emailSource = Nothing,
        passwordHash = Nothing,
        mobileNumber = encMobNum,
        mobileCountryCode = req.mobileCountryCode,
        identifier = Nothing,
        rating = Nothing,
        totalRatings = 0,
        totalRatingScore = 0,
        isValidRating = False,
        language = req.language,
        isNew = True,
        enabled = not (useFraudDetection && isBlockedBySameDeviceToken),
        blocked = useFraudDetection && isBlockedBySameDeviceToken,
        deviceToken = req.deviceToken,
        notificationToken = notificationToken,
        description = Nothing,
        merchantId = merchant.id,
        currentCity = currentCity,
        merchantOperatingCityId = merchantOperatingCityId,
        referralCode = Nothing,
        referredAt = Nothing,
        hasTakenValidRide = False,
        hasPassTill = Nothing,
        hasDisability = Nothing,
        createdAt = now,
        updatedAt = now,
        blockedAt = if useFraudDetection then personWithSameDeviceToken >>= (.blockedAt) else Nothing,
        blockedByRuleId = if useFraudDetection then personWithSameDeviceToken >>= (.blockedByRuleId) else Nothing,
        blockedReason = Nothing,
        aadhaarVerified = False,
        clientSdkVersion = clientSdkVersion,
        clientBundleVersion = clientBundleVersion,
        clientConfigVersion = clientConfigVersion,
        clientReactNativeVersion = mbRnVersion,
        clientDevice = clientDevice,
        backendAppVersion = Just deploymentVersion.getDeploymentVersion,
        whatsappNotificationEnrollStatus = Nothing,
        shareEmergencyContacts = False,
        shareTripWithEmergencyContactOption = Nothing,
        hasCompletedMockSafetyDrill = Nothing,
        nightSafetyChecks = True,
        hasCompletedSafetySetup = False,
        registrationLat = req.registrationLat,
        registrationLon = req.registrationLon,
        latestLat = Nothing,
        latestLon = Nothing,
        useFakeOtp,
        followsRide = False,
        falseSafetyAlarmCount = 0,
        safetyCenterDisabledOnDate = Nothing,
        referredByCustomer = Nothing,
        referralFlaggedAsDriver = Nothing,
        customerReferralCode = Nothing,
        blockedCount = Just 0,
        deviceId = Nothing,
        androidId = Nothing,
        firebaseAppInstanceId = Nothing,
        registeredViaPartnerOrgId = mbPartnerOrgId,
        juspayCustomerPaymentID = Nothing,
        enableOtpLessRide = req.enableOtpLessRide,
        totalRidesCount = Just 0,
        totalValidRidesCount = Just 0,
        customerNammaTags = Nothing,
        informPoliceSos = False,
        payoutVpa = Nothing,
        frequentLocGeohashes = Just [],
        liveActivityToken = Nothing,
        busEtaPushToStartToken = Nothing,
        dateOfBirth = Nothing,
        profilePicture = Nothing,
        verificationChannel = Nothing,
        blockedUntil = Nothing,
        authBlocked = Nothing,
        lastUsedVehicleServiceTiers = [],
        lastUsedVehicleCategories = [],
        imeiNumber = Nothing, -- TODO: take it from the request
        comments = Nothing,
        businessProfileVerified = Nothing,
        businessEmail = encBusinessEmail,
        paymentMode = Nothing,
        cloudType = mbCloudType,
        operatorBadgeToken = mbOperatorBadgeToken,
        clientId = Nothing,
        acceptedPolicies = Nothing,
        commsConsent = Nothing
      }

-- FIXME Why do we need to store always the same authExpiry and tokenExpiry from config? info field is always Nothing
makeSession ::
  MonadFlow m =>
  SR.Medium ->
  SmsSessionConfig ->
  Text ->
  Text ->
  Text ->
  Maybe Text ->
  Bool ->
  m SR.RegistrationToken
makeSession authMedium SmsSessionConfig {..} entityId merchantId merchantOperatingCityId fakeOtp verified = do
  otp <- maybe generateOTPCode return fakeOtp
  rtid <- L.generateGUID
  token <- L.generateGUID
  now <- getCurrentTime
  return $
    SR.RegistrationToken
      { id = Id rtid,
        token = token,
        attempts = attempts,
        authMedium,
        authType = SR.OTP,
        authValueHash = otp,
        verified = verified,
        authExpiry = authExpiry,
        tokenExpiry = tokenExpiry,
        entityId = entityId,
        merchantId = merchantId,
        merchantOperatingCityId = merchantOperatingCityId,
        entityType = SR.USER,
        createdAt = now,
        updatedAt = now,
        info = Nothing,
        createdViaPartnerOrgId = Nothing
      }

verifyHitsCountKey :: Id SP.Person -> Text
verifyHitsCountKey id = "BAP:Registration:verify:" <> getId id <> ":hitsCount"

businessEmailSendHitsCountKey :: Id SP.Person -> Text
businessEmailSendHitsCountKey personId = "BAP:Registration:businessEmail:send:" <> getId personId <> ":hitsCount"

businessEmailVerifyHitsCountKey :: Id SP.Person -> Text
businessEmailVerifyHitsCountKey personId = "BAP:Registration:businessEmail:verify:" <> getId personId <> ":hitsCount"

buildPersonAPIEntity :: (EsqDBFlow m r, EncFlow m r, CacheFlow m r, MonadFlow m) => SP.Person -> m Person.PersonAPIEntity
buildPersonAPIEntity person = do
  decPerson <- decrypt person
  customerDisability <- B.runInReplica $ PDisability.findByPersonId person.id
  let tag = customerDisability <&> (.tag)
  safetySettings <- Lib.findSafetySettingsWithFallback (cast person.id) (Lib.getDefaultSafetySettings (cast person.id) (Just $ SLP.riderPersonToSafetySettingsPersonDefaults person))
  isSafetyCenterDisabled <- SLP.checkSafetyCenterDisabled person safetySettings
  return $ Person.makePersonAPIEntity decPerson tag isSafetyCenterDisabled safetySettings

verifyFlow :: (EsqDBFlow m r, EncFlow m r, CacheFlow m r, MonadFlow m, HasKafkaProducer r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) => SP.Person -> SR.RegistrationToken -> Maybe Whatsapp.OptApiMethods -> Maybe Text -> m Person.PersonAPIEntity
verifyFlow person regToken whatsappNotificationEnroll deviceToken = do
  let isNewPerson = person.isNew
  RegistrationToken.deleteByPersonIdExceptNew person.id regToken.id
  when isNewPerson $ Person.setIsNewFalse False person.id
  when isNewPerson $
    Notify.notifyOnRegistration regToken person deviceToken
  updPerson <- Person.findById (Id regToken.entityId) >>= fromMaybeM (PersonDoesNotExist regToken.entityId)
  personAPIEntity <- buildPersonAPIEntity updPerson
  decPerson <- decrypt updPerson
  unless (decPerson.whatsappNotificationEnrollStatus == whatsappNotificationEnroll && isJust whatsappNotificationEnroll) $ do
    fork "whatsapp_opt_api_call" $ do
      case decPerson.mobileNumber of
        Nothing -> throwError $ AuthBlocked "Mobile Number is null"
        Just mobileNo -> callWhatsappOptApi mobileNo person.id person.merchantId whatsappNotificationEnroll
  return personAPIEntity

verify ::
  ( CacheFlow m r,
    HasFlowEnv m r '["apiRateLimitOptions" ::: APIRateLimitOptions],
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    EsqDBFlow m r,
    DB.EsqDBReplicaFlow m r,
    Redis.HedisFlow m r,
    EncFlow m r,
    HasKafkaProducer r,
    SSL.SocialLoginFlowM m r
  ) =>
  Id SR.RegistrationToken ->
  AuthVerifyReq ->
  Maybe Text ->
  Maybe Text ->
  m AuthVerifyRes
verify tokenId req mbClientId mbXForwardedFor = do
  runRequestValidation validateAuthVerifyReq req
  regToken@SR.RegistrationToken {..} <-
    RegistrationToken.findById tokenId >>= \case
      Just foundToken -> pure foundToken
      Nothing -> do
        unlessM (SAttestation.isSilentlyDropped tokenId.getId) . throwError . TokenNotFound $ getId tokenId
        checkSlidingWindowLimit (verifyHitsCountKey $ cast tokenId)
        throwError InvalidAuthData
  checkSlidingWindowLimit (verifyHitsCountKey $ Id entityId)
  when verified $ throwError $ AuthBlocked "Already verified."
  checkForExpiry authExpiry updatedAt
  unless (authValueHash == req.otp) $ throwError InvalidAuthData
  person <- case req.socialLinkToken of
    Nothing -> checkPersonExists entityId
    Just linkToken -> do
      unlinkedPerson <- checkPersonExists entityId
      SSL.linkPendingIdentity unlinkedPerson linkToken
      checkPersonExists entityId
  whenJust req.commsConsent $ \commsConsent -> PersonExtra.updateCommsConsent person.id commsConsent
  when (isJust mbClientId && person.clientId /= mbClientId) $ Person.updateClientId mbClientId person.id
  let deviceToken = Just req.deviceToken
  cleanCachedTokens person.id
  blockIfDeviceBlocked person deviceToken
  void $ RegistrationToken.setVerified True tokenId
  fork "Decrement Auth IP Counter" $ do
    mbClientIP <- extractClientIP mbXForwardedFor
    whenJust mbClientIP $ \clientIP -> do
      merchantConfigs <- getConfig (MerchantConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) (Nothing)
      SMC.decrementCustomerAuthCountersByIP clientIP merchantConfigs
  void $ Person.updateDeviceToken deviceToken person.id
  refreshLiveTokens person deviceToken Nothing
  personAPIEntity <- verifyFlow person regToken req.whatsappNotificationEnroll deviceToken
  -- verifyFlow ended the rider's other sessions, so nothing can end their open meter rides any more.
  DOpenMeter.autoEndRunningRides person.id
  whenJust req.userPasswordString $ \userPasswordString -> do
    passwordHash <- getDbHash userPasswordString
    void $ Person.updatePersonPassword (Just passwordHash) person.id
  when (isNothing person.customerReferralCode) $ do
    newCustomerReferralCode <- generateCustomerReferralCode
    checkIfReferralCodeExists <- Person.findPersonByCustomerReferralCode (Just newCustomerReferralCode)
    when (isNothing checkIfReferralCodeExists) $
      void $ Person.updateCustomerReferralCode person.id newCustomerReferralCode
  restorePassesInBackground person
  return $ AuthVerifyRes token personAPIEntity
  where
    checkForExpiry authExpiry updatedAt =
      whenM (isExpired (realToFrac (authExpiry * 60)) updatedAt) $
        throwError TokenExpired

-- | Blocks the rider if a blocked rider has the same device. This also ends the rider's sessions.
blockIfDeviceBlocked :: (CacheFlow m r, EsqDBFlow m r, DB.EsqDBReplicaFlow m r, EncFlow m r) => SP.Person -> Maybe Text -> m ()
blockIfDeviceBlocked person deviceToken = do
  personWithSameDeviceToken <- listToMaybe <$> runInReplica (Person.findBlockedByDeviceToken deviceToken)
  let isBlockedBySameDeviceToken = maybe False (.blocked) personWithSameDeviceToken
  when isBlockedBySameDeviceToken $ do
    merchantConfig <- getConfig (MerchantServiceUsageConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (MerchantServiceUsageConfigNotFound $ "merchantOperatingCityId:- " <> person.merchantOperatingCityId.getId)
    when merchantConfig.useFraudDetection $ SMC.blockCustomer person.id ((.blockedByRuleId) =<< personWithSameDeviceToken) (Just "Blocked due to fraud detection (blocked device token)") DCBT.Application Nothing

-- | Restore purchased passes if this person previously deleted their account and re-registered
-- with the same mobile number. Runs in a fork so login is never blocked even if the migration
-- encounters an error. Call it only once the number is verified.
restorePassesInBackground :: (CacheFlow m r, EsqDBFlow m r, DB.EsqDBReplicaFlow m r, EncFlow m r) => SP.Person -> m ()
restorePassesInBackground person =
  fork "restore_purchased_passes" $ do
    mbPhone <- mapM decrypt person.mobileNumber
    whenJust mbPhone $ \phone ->
      withTryCatch "restorePurchasedPassesIfNeeded" (PassRestore.restorePurchasedPassesIfNeeded person phone)
        >>= \case
          Left err -> logError $ "PassRestore: migration failed for personId=" <> person.id.getId <> " error=" <> show err
          Right _ -> pure ()

callWhatsappOptApi ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    HasKafkaProducer r
  ) =>
  Text ->
  Id SP.Person ->
  Id DMerchant.Merchant ->
  Maybe Whatsapp.OptApiMethods ->
  m ()
callWhatsappOptApi mobileNo personId merchantId hasOptedIn = do
  let status = fromMaybe Whatsapp.OPT_IN hasOptedIn
  merchantOperatingCityId <- CQP.findCityInfoById personId >>= fmap (.merchantOperatingCityId) . fromMaybeM (PersonCityInformationDoesNotExist $ "personId:- " <> personId.getId)
  void $ whatsAppOptAPI merchantId merchantOperatingCityId $ Whatsapp.OptApiReq {phoneNumber = mobileNo, method = status}
  void $ Person.updateWhatsappNotificationEnrollStatus (Just status) personId

getRegistrationTokenE :: (CacheFlow m r, EsqDBFlow m r) => Id SR.RegistrationToken -> m SR.RegistrationToken
getRegistrationTokenE tokenId =
  RegistrationToken.findById tokenId >>= fromMaybeM (TokenNotFound $ getId tokenId)

createPerson ::
  ( HasFlowEnv m r '["version" ::: DeploymentVersion],
    EncFlow m r,
    EsqDBFlow m r,
    DB.EsqDBReplicaFlow m r,
    Redis.HedisFlow m r,
    CacheFlow m r,
    ClickhouseFlow m r
  ) =>
  AuthReq ->
  SP.IdentifierType ->
  Maybe Text ->
  Maybe Version ->
  Maybe Version ->
  Maybe Version ->
  Maybe Text ->
  Maybe Device ->
  Maybe CloudType ->
  DMerchant.Merchant ->
  Maybe (Id DPO.PartnerOrganization) ->
  Maybe Text ->
  m SP.Person
createPerson req identifierType notificationToken mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion mbDevice mbCloudType merchant mbPartnerOrgId mbOperatorBadgeToken = do
  let currentCity = merchant.defaultCity
  merchantOperatingCityId <- defaultMerchantOperatingCityId merchant
  person <- buildPerson req identifierType notificationToken mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion mbDevice mbCloudType merchant currentCity merchantOperatingCityId mbPartnerOrgId mbOperatorBadgeToken
  createPersonStats <- makePersonStats person
  Person.create person
  QPS.create createPersonStats
  hasPreviousBookings <- case req.mobileNumber of
    Just mobileNumber -> do
      let staticPersonId = SLUtils.getPureStaticCustomerId person mobileNumber
      hasPTBookings <-
        withTryCatch "createPerson:findPTStats" (QPersonPTStats.findAllByStaticPersonId staticPersonId)
          >>= \case
            Left err -> do
              logError $ "createPerson: person_pt_stats lookup failed for personId=" <> person.id.getId <> " error=" <> show err
              pure False
            Right rows -> pure (not $ null rows)
      if hasPTBookings
        then pure True
        else -- Taxi rides don't write person_pt_stats; a re-registered rider's rides sit on the deleted account's personId.

          withTryCatch "createPerson:findPrevTaxiRides" (hasCompletedRidesOnDeletedAccounts staticPersonId)
            >>= \case
              Left err -> do
                logError $ "createPerson: previous taxi rides lookup failed for personId=" <> person.id.getId <> " error=" <> show err
                pure False
              Right hasRides -> pure hasRides
    Nothing -> pure False
  addNammaTags hasPreviousBookings person (Y.LoginTagData {id = person.id, gender = req.gender, clientSdkVersion = mbClientVersion, clientBundleVersion = mbBundleVersion, clientReactNativeVersion = mbRnVersion, clientConfigVersion = mbClientConfigVersion, clientDevice = mbDevice})
  fork "event_tracking: user_onboarded" $
    ET.trackEvent merchant.id merchantOperatingCityId (ET.UserOnboarded person.id.getId (show identifierType) (show currentCity))
  fork "event_tracking: mark_onboarded_city_pending" $
    ET.markOnboardedCityPending person.id (show identifierType)
  fork "update emergency contact id" $
    whenJust req.mobileNumber $ \mobileNumber -> updatePersonIdForEmergencyContacts person.id mobileNumber merchant.id
  pure person
  where
    addNammaTags ::
      ( EsqDBFlow m r,
        CacheFlow m r,
        ClickhouseFlow m r
      ) =>
      Bool ->
      SP.Person ->
      Y.LoginTagData ->
      m ()
    addNammaTags hasPreviousBookings person tagData = do
      newPersonTags <- withTryCatch "computeNammaTagsWithExpiry:Login" (LYDL.computeNammaTagsWithExpiryAndDebugLog LYDL.Rider (cast person.merchantOperatingCityId) Yudhishthira.Login Nothing tagData)
      let tags = nub (fromMaybe [] person.customerNammaTags <> fromMaybe [] (eitherToMaybe newPersonTags) <> [if hasPreviousBookings then CQP.notNewUserTag else CQP.newUserTag])
      CQP.updateCustomerTags (Just tags) tagData.id

    hasCompletedRidesOnDeletedAccounts :: (EsqDBFlow m r, CacheFlow m r) => Text -> m Bool
    hasCompletedRidesOnDeletedAccounts staticPersonId = do
      deletedPersons <- QDeletedPerson.findAllByStaticPersonId Nothing Nothing (Just staticPersonId)
      anyM (\dp -> (> 0) <$> QRide.countRidesByRiderId dp.personId) deletedPersons

    makePersonStats :: MonadTime m => SP.Person -> m DPS.PersonStats
    makePersonStats person = do
      now <- getCurrentTime
      return
        DPS.PersonStats
          { personId = person.id,
            userCancelledRides = 0,
            driverCancelledRides = 0,
            completedRides = 0,
            weekendRides = 0,
            weekdayRides = 0,
            offPeakRides = 0,
            eveningPeakRides = 0,
            morningPeakRides = 0,
            weekendPeakRides = 0,
            referralCount = 0,
            createdAt = now,
            updatedAt = now,
            ticketsBookedInEvent = Just 0,
            referralAmountPaid = 0,
            referralEarnings = 0,
            referredByEarnings = 0,
            validActivations = 0,
            referredByEarningsPayoutStatus = Nothing,
            backlogPayoutStatus = Nothing,
            backlogPayoutAmount = 0,
            isBackfilled = Just False
          }

checkPersonExists :: (CacheFlow m r, EsqDBFlow m r) => Text -> m SP.Person
checkPersonExists entityId =
  Person.findById (Id entityId) >>= fromMaybeM (PersonDoesNotExist entityId)

resend ::
  ( HasFlowEnv m r ["apiRateLimitOptions" ::: APIRateLimitOptions, "smsCfg" ::: SmsConfig, "kafkaProducerTools" ::: KafkaProducerTools],
    HasField "emailServiceConfig" r EmailServiceConfig,
    EsqDBFlow m r,
    EncFlow m r,
    CacheFlow m r,
    HasKafkaProducer r,
    SAttestation.AttestationGateFlow m r
  ) =>
  Id SR.RegistrationToken ->
  Maybe Text ->
  Maybe Text ->
  Maybe SAttestation.AttestationHeaders ->
  m ResendAuthRes
resend tokenId mbSenderHash mbXForwardedFor mbAttestationHeaders =
  RegistrationToken.findById tokenId >>= \case
    Just regToken -> resendOtp regToken
    Nothing ->
      SAttestation.findSilentDrop tokenId.getId >>= \case
        Nothing -> throwError . TokenNotFound $ getId tokenId
        Just silentDrop -> do
          unless (silentDrop.attempts > 0) $ throwError $ AuthBlocked "Attempts limit exceed."
          whenJust mbAttestationHeaders $ \attestationHeaders ->
            when (SAttestation.carriesNothing attestationHeaders) $ do
              mbClientIP <- extractClientIP mbXForwardedFor
              void $
                SAttestation.runGate
                  (cast silentDrop.merchantOperatingCityId)
                  SAttestation.GateRequest
                    { service = SAttestation.riderAppService,
                      endpoint = SAttestation.ResendEndpoint,
                      canonicalRequest = SAttestation.ResendRequest tokenId.getId,
                      headers = attestationHeaders,
                      userKind = SAttestation.NewUser,
                      usesWhatsappOtp = False,
                      clientIp = mbClientIP,
                      identifierHash = Nothing,
                      clientVersion = Nothing,
                      deviceType = Nothing,
                      device = Nothing
                    }
          SAttestation.useSilentDropAttempt silentDrop tokenId.getId
          return $ AuthRes tokenId (silentDrop.attempts - 1) SR.OTP Nothing Nothing False Nothing Nothing
  where
    resendOtp SR.RegistrationToken {..} = do
      person <- checkPersonExists entityId
      unless (attempts > 0) $ throwError $ AuthBlocked "Attempts limit exceed."
      let otpCode = authValueHash
      otpChannel <- getPersonOTPChannel person.id
      riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist $ "merchantOperatingCityId:- " <> person.merchantOperatingCityId.getId)
      mobileNumber <- mapM decrypt person.mobileNumber
      receiverEmail <- mapM decrypt person.email
      smsCfg <- asks (.smsCfg)

      -- Static-OTP test accounts (useFakeOtp) never get an SMS from auth; resending a fixed OTP gains nothing.
      unless (isJust person.useFakeOtp) $ do
        attestationVerdict <- case mbAttestationHeaders of
          Nothing -> pure SAttestation.Proceed
          Just attestationHeaders -> do
            mbClientIP <- extractClientIP mbXForwardedFor
            SAttestation.runGate
              person.merchantOperatingCityId
              SAttestation.GateRequest
                { service = SAttestation.riderAppService,
                  endpoint = SAttestation.ResendEndpoint,
                  canonicalRequest = SAttestation.ResendRequest tokenId.getId,
                  headers = attestationHeaders,
                  userKind = SAttestation.userKindOf person,
                  usesWhatsappOtp = otpChannel == SOTP.WHATSAPP,
                  clientIp = mbClientIP,
                  identifierHash = (.hash) <$> (person.mobileNumber <|> person.email),
                  clientVersion = person.clientSdkVersion,
                  deviceType = (.deviceType) <$> person.clientDevice,
                  device = Nothing
                }
        when (attestationVerdict == SAttestation.Proceed) $ do
          when (otpChannel == SOTP.SMS) $
            whenJust person.mobileCountryCode $ validateSmsOtpCountryCode riderConfig.smsOtpAllowedCountryCodes
          when (isNothing (useFakeSms smsCfg)) $
            SOTP.sendOTP
              otpChannel
              otpCode
              person.id
              person.merchantId
              person.merchantOperatingCityId
              person.language
              person.mobileCountryCode
              mobileNumber
              receiverEmail
              riderConfig.emailOtpConfig
              riderConfig.smsOtpAllowedCountryCodes
              mbSenderHash

      void $ RegistrationToken.updateAttempts (attempts - 1) id
      return $ AuthRes tokenId (attempts - 1) authType Nothing Nothing person.blocked Nothing Nothing

cleanCachedTokens :: (CacheFlow m r, EsqDBFlow m r, Redis.HedisFlow m r) => Id SP.Person -> m ()
cleanCachedTokens personId = do
  regTokens <- RegistrationToken.findAllByPersonId personId
  for_ regTokens $ \regToken -> do
    let key = authTokenCacheKey regToken.token
    void $ Redis.del key

logout :: Id SP.Person -> Flow APISuccess
logout personId = do
  -- the end push needs the device token, so running favourite-bus cards end before it is cleared
  endRunningFavouriteBusCards personId
  cleanCachedTokens personId
  void $ Person.updateDeviceToken Nothing personId
  -- The favourite-bus card is started remotely through this token, so it must not outlive the login on a shared phone.
  void $ Person.updateBusEtaPushToStartToken Nothing personId
  void $ RegistrationToken.deleteByPersonId personId
  DOpenMeter.autoEndRunningRides personId
  pure AP.Success

endRunningFavouriteBusCards :: Id SP.Person -> Flow ()
endRunningFavouriteBusCards personId =
  withTryCatch "logout:endFavouriteBusCards" endAll
    >>= either (\err -> logError $ "FAV_BUS_LOGOUT_END_FAILED riderId=" <> personId.getId <> " err=" <> show err) pure
  where
    endAll = do
      running <- filter (isJust . (.activityStartedAt)) <$> QSavedReqLocation.findAllBusRouteByRiderId personId
      unless (null running) $ do
        person <- Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
        for_ running $ endLiveCard person

authHitOTPChannel :: Id SP.Person -> Text
authHitOTPChannel personId = "BAP:Registration:auth" <> getId personId <> ":OtpChannel"

cachePersonOTPChannel :: (CacheFlow m r, MonadFlow m) => Id SP.Person -> SOTP.OTPChannel -> m ()
cachePersonOTPChannel personId otpChannel = do
  Hedis.setExp (authHitOTPChannel personId) otpChannel 1800 -- 30 min

getPersonOTPChannel :: (CacheFlow m r, MonadFlow m) => Id SP.Person -> m SOTP.OTPChannel
getPersonOTPChannel personId = do
  Hedis.get (authHitOTPChannel personId) >>= \case
    Just a -> pure a
    Nothing -> do
      pure SOTP.SMS

updatePersonIdForEmergencyContacts :: (CacheFlow m r, EsqDBFlow m r, EncFlow m r, EsqDBFlow m r) => Id SP.Person -> Text -> Id DMerchant.Merchant -> m ()
updatePersonIdForEmergencyContacts personId mobileNumber merchantId = do
  dbHash <- getDbHash mobileNumber
  QPDEN.updateEmergencyContactPersonId dbHash (cast personId) (cast merchantId)

generateCustomerReferralCode :: MonadFlow m => m Text
generateCustomerReferralCode = do
  aplhaNumericCode <- generateAplhaNumbericCode 5
  let referralCode = "C" <> aplhaNumericCode
  pure referralCode

-- | A login or sign-up by phone number, with nothing else known about the rider.
mobileNumberAuthReq :: ShortId DMerchant.Merchant -> Text -> Text -> AuthReq
mobileNumberAuthReq merchantShortId countryCode mobileNumber =
  AuthReq
    { mobileNumber = Just mobileNumber,
      mobileCountryCode = Just countryCode,
      identifierType = Just SP.MOBILENUMBER,
      merchantId = merchantShortId,
      deviceToken = Nothing,
      notificationToken = Nothing,
      whatsappNotificationEnroll = Nothing,
      firstName = Nothing,
      middleName = Nothing,
      lastName = Nothing,
      email = Nothing,
      businessEmail = Nothing,
      language = Nothing,
      gender = Nothing,
      otpChannel = Nothing,
      registrationLat = Nothing,
      registrationLon = Nothing,
      enableOtpLessRide = Nothing,
      allowBlockedUserLogin = Nothing,
      isOperatorReq = Nothing,
      reuseToken = Nothing,
      operatorBadgeToken = Nothing,
      deviceSerialNumber = Nothing,
      vehicleType = Nothing
    }

createPersonWithPhoneNumber ::
  ( HasFlowEnv m r '["version" ::: DeploymentVersion, "cloudType" ::: Maybe CloudType],
    EncFlow m r,
    EsqDBFlow m r,
    DB.EsqDBReplicaFlow m r,
    Redis.HedisFlow m r,
    CacheFlow m r,
    ClickhouseFlow m r
  ) =>
  Id DMerchant.Merchant ->
  Text ->
  Maybe Text ->
  m (Id SP.Person)
createPersonWithPhoneNumber merchantId phoneNumber countryCode' = do
  merchant <- QMerchant.findById merchantId >>= fromMaybeM (MerchantNotFound $ getId merchantId)
  mobileDbHash <- getDbHash phoneNumber
  let countryCode = fromMaybe "+91" countryCode'
  findPerson <- Person.findByMobileNumberAndMerchantId countryCode mobileDbHash merchantId
  case findPerson of
    Just foundPerson -> return $ foundPerson.id
    Nothing -> do
      cloudType <- asks (.cloudType)
      createdPerson <-
        createPerson (mobileNumberAuthReq merchant.shortId countryCode phoneNumber) SP.MOBILENUMBER Nothing Nothing Nothing Nothing Nothing Nothing cloudType merchant Nothing Nothing
      pure $ createdPerson.id

---------- Business Email Verification --------
data SendBusinessEmailVerificationReq = SendBusinessEmailVerificationReq
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

data SendBusinessEmailVerificationRes = SendBusinessEmailVerificationRes
  { message :: Text
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

data VerifyBusinessEmailReq = VerifyBusinessEmailReq
  { token :: Maybe Text, -- Magic link token from email
    otp :: Maybe Text -- OTP entered by user in app
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

validateVerifyBusinessEmailReq :: Validate VerifyBusinessEmailReq
validateVerifyBusinessEmailReq VerifyBusinessEmailReq {..} =
  sequenceA_
    [ -- If OTP is provided, validate it's 4 digits
      whenJust otp $ \otpValue -> validateField "otp" otpValue $ ExactLength 4 `And` star P.digit
    ]

data VerifyBusinessEmailRes = VerifyBusinessEmailRes
  { message :: Text,
    verified :: Bool
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

sendBusinessEmailVerification ::
  ( HasFlowEnv m r '["smsCfg" ::: SmsConfig, "apiRateLimitOptions" ::: APIRateLimitOptions],
    HasField "emailServiceConfig" r EmailServiceConfig,
    CacheFlow m r,
    EsqDBFlow m r,
    DB.EsqDBReplicaFlow m r,
    EncFlow m r
  ) =>
  Id SP.Person ->
  Id DMerchant.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  m APISuccess
sendBusinessEmailVerification personId merchantId merchantOperatingCityId = do
  -- Rate limit check
  checkSlidingWindowLimit (businessEmailSendHitsCountKey personId)
  person <- Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  businessEmail <- person.businessEmail & fromMaybeM (PersonFieldNotPresent "businessEmail")
  decryptedBusinessEmail <- decrypt businessEmail
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist $ "merchantOperatingCityId:- " <> merchantOperatingCityId.getId)
  emailBusinessVerificationConfig <- riderConfig.emailBusinessVerificationConfig & fromMaybeM (RiderConfigNotFound $ "emailBusinessVerificationConfig not found for merchantOperatingCityId:- " <> merchantOperatingCityId.getId)
  emailServiceConfig <- asks (.emailServiceConfig)
  -- a dev stack (useFakeSms) and a static-OTP test account (useFakeOtp) take the fixed code and send no email, as every
  -- other OTP of the app does
  smsCfg <- asks (.smsCfg)
  let useFakeOtpM = (show <$> useFakeSms smsCfg) <|> person.useFakeOtp

  -- Generate BOTH OTP and magic link token
  otp <- maybe generateOTPCode pure useFakeOtpM
  verificationToken <- L.generateGUID
  rtid <- L.generateGUID
  now <- getCurrentTime

  -- Create a RegistrationToken for business email verification
  -- Store OTP in authValueHash and magic link token in token field
  let regToken =
        SR.RegistrationToken
          { id = Id rtid,
            token = verificationToken, -- Magic link token
            attempts = 3,
            authMedium = SR.EMAIL,
            authType = SR.OTP,
            authValueHash = otp, -- Store OTP here for verification
            verified = False,
            authExpiry = 30, -- 30 minutes expiry for email verification
            tokenExpiry = 30, -- 30 minutes token expiry
            entityId = getId personId,
            merchantId = getId merchantId,
            merchantOperatingCityId = person.merchantOperatingCityId.getId,
            entityType = SR.USER,
            createdAt = now,
            updatedAt = now,
            info = Just "businessEmailVerification", -- Mark this as business email verification
            createdViaPartnerOrgId = Nothing
          }

  -- Store the token
  void $ RegistrationToken.create regToken

  -- Send email with BOTH OTP and magic link
  withLogTag ("personId_" <> getId personId) $
    if isJust useFakeOtpM
      then logInfo $ "business email verification: fixed OTP for " <> decryptedBusinessEmail <> ", no email sent"
      else do
        result <- withTryCatch "sendBusinessEmailVerification" $ L.runIO $ Email.sendBusinessVerificationEmail emailServiceConfig emailBusinessVerificationConfig [decryptedBusinessEmail] otp verificationToken
        case result of
          Left err -> throwError $ mapEmailError err
          Right _ -> return ()

  return AP.Success

-- | Maps exception error messages to user-readable EmailError types
mapEmailError :: SomeException -> EmailError
mapEmailError err =
  let errStr = T.pack $ show err
   in if T.isInfixOf "InvalidParameterValue" errStr || T.isInfixOf "MessageRejected" errStr
        then InvalidEmailAddress
        else
          if T.isInfixOf "Throttling" errStr
            then EmailRateLimitExceeded
            else
              if T.isInfixOf "MailFromDomainNotVerified" errStr || T.isInfixOf "ConfigurationSetDoesNotExist" errStr
                then EmailConfigurationError
                else EmailServiceUnavailable

verifyBusinessEmail ::
  ( HasFlowEnv m r '["apiRateLimitOptions" ::: APIRateLimitOptions],
    CacheFlow m r,
    EsqDBFlow m r,
    DB.EsqDBReplicaFlow m r,
    EncFlow m r
  ) =>
  Maybe (Id SP.Person) -> -- Optional personId (required for OTP verification)
  VerifyBusinessEmailReq ->
  m VerifyBusinessEmailRes
verifyBusinessEmail mbPersonId req = do
  runRequestValidation validateVerifyBusinessEmailReq req

  -- Rate limit check (use personId if available, otherwise use token for rate limiting)
  let rateLimitKey = case mbPersonId of
        Just personId -> businessEmailVerifyHitsCountKey personId
        Nothing -> maybe "BAP:Registration:businessEmail:verify:unknown:hitsCount" (\t -> "BAP:Registration:businessEmail:verify:token:" <> t <> ":hitsCount") req.token
  checkSlidingWindowLimit rateLimitKey

  -- Determine verification method and get registration token
  regToken <- case (req.token, req.otp, mbPersonId) of
    -- Magic Link verification
    (Just tokenValue, Nothing, _) -> do
      rt <- RegistrationToken.findByToken tokenValue >>= fromMaybeM (InvalidRequest "Invalid verification token")
      -- Check if it's for business email verification
      unless (rt.info == Just "businessEmailVerification") $ throwError (InvalidRequest "Invalid token type")
      -- Check if already verified
      when rt.verified $ throwError (AuthBlocked "Email already verified")
      return rt

    -- OTP verification
    (Nothing, Just otpValue, Just personId) -> do
      -- Find latest business email verification token for this person
      regTokens <- RegistrationToken.findAllByPersonId personId
      let sortedTokens = sortOn (Down . (.createdAt)) regTokens -- Sort by createdAt descending to get latest first
      rt <-
        find (\rt -> rt.info == Just "businessEmailVerification" && not rt.verified && rt.authValueHash == otpValue) sortedTokens
          & fromMaybeM (InvalidRequest "No pending business email verification found")
      return rt

    -- OTP without personId
    (Nothing, Just _, Nothing) ->
      throwError (InvalidRequest "Person ID is required for OTP verification")
    -- Invalid combination
    _ ->
      throwError (InvalidRequest "Either token or otp must be provided")

  -- Check expiry
  whenM (isExpired (realToFrac (regToken.authExpiry * 60)) regToken.updatedAt) $
    throwError BusinessEmailTokenExpired

  -- Get person
  person <- Person.findById (Id regToken.entityId) >>= fromMaybeM (PersonNotFound regToken.entityId)

  -- Mark as verified
  void $ RegistrationToken.setVerified True regToken.id
  void $ PersonExtra.updateBusinessProfileVerified person.id True

  return $ VerifyBusinessEmailRes {message = "Business email verified successfully", verified = True}

resendBusinessEmailVerification ::
  ( HasFlowEnv m r '["smsCfg" ::: SmsConfig, "apiRateLimitOptions" ::: APIRateLimitOptions],
    HasField "emailServiceConfig" r EmailServiceConfig,
    CacheFlow m r,
    EsqDBFlow m r,
    DB.EsqDBReplicaFlow m r,
    EncFlow m r
  ) =>
  Id SP.Person ->
  Id DMerchant.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  m APISuccess
resendBusinessEmailVerification personId _merchantId merchantOperatingCityId = do
  person <- Person.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  businessEmail <- person.businessEmail & fromMaybeM (PersonFieldNotPresent "businessEmail")
  decryptedBusinessEmail <- decrypt businessEmail

  -- Check if person's business email is already verified
  when (person.businessProfileVerified == Just True) $
    throwError $ AuthBlocked "Business email already verified"

  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist $ "merchantOperatingCityId:- " <> merchantOperatingCityId.getId)
  emailBusinessVerificationConfig <- riderConfig.emailBusinessVerificationConfig & fromMaybeM (RiderConfigNotFound $ "emailBusinessVerificationConfig not found for merchantOperatingCityId:- " <> merchantOperatingCityId.getId)
  emailServiceConfig <- asks (.emailServiceConfig)

  -- Find latest business email verification token for this person
  regTokens <- RegistrationToken.findAllByPersonId personId
  let sortedTokens = sortOn (Down . (.createdAt)) regTokens -- Sort by createdAt descending to get latest first
  regToken <-
    find (\rt -> rt.info == Just "businessEmailVerification" && not rt.verified) sortedTokens
      & fromMaybeM (InvalidRequest "No pending business email verification found. Please send a new verification request.")

  -- Check if attempts are remaining
  unless (regToken.attempts > 0) $ throwError $ AuthBlocked "Resend attempts limit exceeded. Please request a new verification."

  -- Check sliding window limit (similar to phone OTP resend)
  checkSlidingWindowLimit (verifyHitsCountKey personId)

  -- Check expiry - if expired, throw error asking for new verification
  whenM (isExpired (realToFrac (regToken.authExpiry * 60)) regToken.updatedAt) $
    throwError $ InvalidRequest "Verification token expired. Please request a new verification."

  -- Generate new OTP and magic link token (the fixed code on a dev stack or a static-OTP test account, with no email)
  smsCfg <- asks (.smsCfg)
  let useFakeOtpM = (show <$> useFakeSms smsCfg) <|> person.useFakeOtp
  newOtp <- maybe generateOTPCode pure useFakeOtpM
  newVerificationToken <- L.generateGUID
  now <- getCurrentTime

  -- Update the registration token with new OTP, token, decremented attempts, and updated timestamp
  void $ RegistrationToken.updateOtpAndToken regToken.id newOtp newVerificationToken (regToken.attempts - 1) now

  -- Send email with new OTP and magic link
  withLogTag ("personId_" <> getId personId) $
    if isJust useFakeOtpM
      then logInfo $ "business email verification: fixed OTP for " <> decryptedBusinessEmail <> ", no email sent"
      else do
        result <- withTryCatch "resendBusinessEmailVerification" $ L.runIO $ Email.sendBusinessVerificationEmail emailServiceConfig emailBusinessVerificationConfig [decryptedBusinessEmail] newOtp newVerificationToken
        case result of
          Left err -> throwError $ mapEmailError err
          Right _ -> return ()

  return AP.Success
