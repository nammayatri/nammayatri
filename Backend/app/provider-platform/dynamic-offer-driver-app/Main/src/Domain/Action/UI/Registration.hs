{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version.This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE.See the GNU Affero General Public License for more details.You should have received a copy of

 the GNU Affero General Public License along with this program.If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.UI.Registration
  ( AuthReq (..),
    AuthRes (..),
    AuthWithOtpRes (..),
    ResendAuthRes,
    AuthVerifyReq (..),
    AuthVerifyRes (..),
    MarketingParams (..),
    MarketEventReq (..),
    auth,
    authWithOtp,
    registerAppAttestKey,
    resolveAuthMerchantAndCity,
    resolveSignatureAuthMerchantAndCity,
    verify,
    resend,
    logout,
    cleanCachedTokens,
    createDriverWithDetails,
    findOrCreateOperatorPerson,
    makePerson,
    marketingEventsPreLogin,
    marketingEventsPostLogin,
    signatureAuth,
    generateTempAppCode,
    getToken,
    GetTokenReq (..),
    TempCodeRes (..),
    selfServiceTempCodeTtl,
    operatorLinkTempCodeTtl,
    shareLinkTempAppCodeCfg,
    driverTempAppCodeCfg,
    getDriverTempAppCodeCfg,
    getRedeemTempAppCodeCfg,
    operatorLinkTempAppCodeCfg,
    extractClientIP,
    isIPBlocked,
    checkAndUpdateAuthFraudByIP,
    authHitsCountKey,
    verifyHitsCountKey,
    mkPhoneAuthCounterKey,
  )
where

import qualified AppAttestation.KeyRegistry as Attestation
import BecknV2.FRFS.Enums (VehicleCategory (BUS))
import qualified Data.List as List
import Data.Maybe (listToMaybe)
import Data.OpenApi hiding (email, info, name, password, url)
import Data.Text hiding (elem)
import qualified Data.Text as T
import qualified Domain.Action.Internal.DriverMode as DDriverMode
import Domain.Action.UI.DriverReferral
import qualified Domain.Action.UI.Person as SP
import qualified Domain.Types.Common as DriverInfo
import qualified Domain.Types.DepotManager as DDepotManager
import qualified Domain.Types.DriverFlowStatus as DriverFlowStatus
import qualified Domain.Types.DriverInformation as DriverInfo
import qualified Domain.Types.DriverLicense as Fields
import qualified Domain.Types.Extra.Plan as DEP
import qualified Domain.Types.IntegratedBPPConfig as Fields
import Domain.Types.Lockable (lockable)
import qualified Domain.Types.Merchant as DO
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as SP
import qualified Domain.Types.RegistrationToken as SR
import qualified Domain.Types.SubscriptionConfig as Fields
import qualified Domain.Types.TransporterConfig as TC
import qualified Email.Types
import Environment (Flow)
import qualified Environment
-- import qualified EulerHS.Language as L
import EulerHS.Prelude hiding (id)
import Kernel.Beam.Functions
import qualified Kernel.Beam.Functions as B
import Kernel.External.Encryption
import Kernel.External.Notification.FCM.Types (FCMRecipientToken)
import Kernel.External.Whatsapp.Interface.Types as Whatsapp
import Kernel.Sms.Config
import qualified Kernel.Storage.Clickhouse.Config as CH
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer, KafkaProducerTools)
import qualified Kernel.Tools.Metrics.CoreMetrics as Metrics
import Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.City as City
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Common as BC
import Kernel.Types.HideSecrets (HideSecrets (..))
import Kernel.Types.Id
import qualified Kernel.Types.Predicate as P
import qualified Kernel.Types.SlidingWindowCounters as Fields
import Kernel.Types.SlidingWindowLimiter
import Kernel.Types.Version
import Kernel.Utils.Common
import qualified Kernel.Utils.Predicates as P
import qualified Kernel.Utils.SlidingWindowCounters as SWC
import Kernel.Utils.SlidingWindowLimiter
import Kernel.Utils.Validation
import Kernel.Utils.Version
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.GtfsDataServer.Flow as NandiFlow
import Lib.GtfsDataServer.Types (GimsEmployeeLoginReq (..), GimsEmployeeRole (..))
import qualified Lib.GtfsDataServer.Types as Fields
import Lib.IncentiveJourney.Storage.Beam.BeamFlow (BeamFlow)
import Lib.SessionizerMetrics.Types.Event
import qualified Lib.Yudhishthira.Tools.Utils as Yudhishthira
import qualified Lib.Yudhishthira.Types as LYT
import SMS.OtpCountryRestriction (validateSmsOtpCountryCode)
import qualified SharedLogic.AppAttestation as SAttestation
import SharedLogic.IntegratedBPPConfig (findFirstIbppConfigByCityAndVehicle, getGimsBaseUrl)
import SharedLogic.Merchant (defaultCountryDialCode)
import qualified SharedLogic.OTP as SOTP
import qualified SharedLogic.SocialLogin as SSL
import Storage.Beam.IncentiveJourney ()
import Storage.CachedQueries.Merchant as QMerchant
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.SubscriptionConfig as CQSC
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.DepotManager as QDepotManager
import qualified Storage.Queries.DriverInformation as QD
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.DriverLicense as QDL
import qualified Storage.Queries.DriverStats as QDriverStats
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.PersonExtra as QPExtra
import qualified Storage.Queries.RegistrationToken as QR
import qualified System.Environment as SE
import qualified TempAppCode.Flow as TempAppCode
import TempAppCode.Types
import qualified Text.Hex as Hex
import Tools.Auth (authTokenCacheKey, clearLtsTokenCache, decryptAES128)
import Tools.Error
import qualified Tools.Event as TE
import qualified Tools.EventTracking as ET
import Tools.MarketingEvents as TM
import Tools.Whatsapp as Whatsapp

data AuthReq = AuthReq
  { mobileNumber :: Maybe Text,
    mobileCountryCode :: Maybe Text,
    merchantId :: Text,
    merchantOperatingCity :: Maybe Context.City,
    email :: Maybe Text,
    -- | Employee/conductor id for GIMS_EMPLOYEE_ID_PASSWORD login. Added alongside the
    -- older type-specific identifier fields (email/mobileNumber) rather than replacing
    -- them, so existing flows are untouched.
    employeeId :: Maybe Text,
    password :: Maybe Text,
    name :: Maybe Text,
    identifierType :: Maybe SP.IdentifierType,
    registrationLat :: Maybe Double,
    registrationLon :: Maybe Double,
    otpChannel :: Maybe SOTP.OTPChannel,
    -- | Anna-app-partner (depot manager) login flag. Routes auth through the
    -- operator branch which looks up DepotManager and skips driver-artifact creation.
    isOperatorReq :: Maybe Bool
  }
  deriving (Generic, FromJSON, ToJSON, ToSchema)

instance HideSecrets AuthReq where
  type ReqWithoutSecrets AuthReq = AuthReq
  hideSecrets (req :: AuthReq) = req {email = "***" <$ req.email, password = "***" <$ req.password}

validateInitiateLoginReq :: Validate AuthReq
validateInitiateLoginReq AuthReq {..} =
  sequenceA_
    [ whenJust mobileNumber $ \justMobileNumber -> validateField "mobileNumber" justMobileNumber P.mobileNumber,
      whenJust mobileCountryCode $ \countryCode -> validateField "mobileCountryCode" countryCode P.mobileCountryCode
    ]

data AuthRes = AuthRes
  { authId :: Id SR.RegistrationToken,
    attempts :: Int,
    token :: Maybe Text,
    person :: Maybe SP.PersonAPIEntity
  }
  deriving (Generic, ToJSON, ToSchema)

newtype GetTokenReq = GetTokenReq
  {appSecretCode :: Text}
  deriving (Generic, ToJSON, FromJSON, ToSchema)

newtype TempCodeRes = TempCodeRes
  {tempCode :: Text}
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data AuthWithOtpRes = AuthWithOtpRes
  { authId :: Id SR.RegistrationToken,
    otpCode :: Text,
    attempts :: Int
  }
  deriving (Generic, ToJSON, ToSchema)

type ResendAuthRes = AuthRes

---------- Verify Login --------
data AuthVerifyReq = AuthVerifyReq
  { otp :: Text,
    deviceToken :: FCMRecipientToken,
    whatsappNotificationEnroll :: Maybe Whatsapp.OptApiMethods,
    socialLinkToken :: Maybe Text
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

validateAuthVerifyReq :: Validate AuthVerifyReq
validateAuthVerifyReq AuthVerifyReq {..} =
  sequenceA_
    [ validateField "otp" otp $ P.ExactLength 4 `P.And` P.star P.digit
    ]

data AuthVerifyRes = AuthVerifyRes
  { token :: Text,
    person :: SP.PersonAPIEntity,
    depotCode :: Maybe Text,
    isDepotAdmin :: Maybe Bool,
    isBlockAllowed :: Maybe Bool
  }
  deriving (Generic, FromJSON, ToJSON, Show, ToSchema)

data MarketingParams = MarketingParams
  { gclId :: Maybe Text,
    utmCampaign :: Maybe Text,
    utmContent :: Maybe Text,
    utmCreativeFormat :: Maybe Text,
    utmMedium :: Maybe Text,
    utmSource :: Maybe Text,
    utmTerm :: Maybe Text,
    appName :: Maybe Text,
    userType :: Maybe TE.UserType
  }
  deriving (Generic, FromJSON, ToJSON, ToSchema)

data MarketEventReq = MarketEventReq
  { marketingParams :: MarketingParams
  }
  deriving (Generic, FromJSON, ToJSON, ToSchema)

authHitsCountKey :: SP.Person -> Text
authHitsCountKey person = "BPP:Registration:auth:" <> getId person.id <> ":hitsCount"

operatorRoles :: [SP.Role]
operatorRoles = [SP.PT_PROVIDER]

-- Skipped for non-operators: depot_manager has no person_id-only index and this runs on every auth/verify/resend.
lookupOperatorDepot :: (CacheFlow m r, EsqDBFlow m r, MonadFlow m) => SP.Person -> m (Maybe DDepotManager.DepotManager, Bool)
lookupOperatorDepot person
  | person.role `notElem` operatorRoles = return (Nothing, False)
  | otherwise = QDepotManager.findOperatorScopeAndBlock person.id

-- | The role argument is the caller's assertion, so operator login (Nothing) never demotes a dispatcher the dashboard promoted.
findOrCreateOperatorPerson ::
  ( HasFlowEnv m r '["cloudType" ::: Maybe CloudType],
    EncFlow m r,
    EsqDBFlow m r,
    CacheFlow m r
  ) =>
  DO.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  AuthReq ->
  Maybe Version ->
  Maybe Version ->
  Maybe Version ->
  Maybe Text ->
  Maybe Text ->
  Bool ->
  m SP.Person
findOrCreateOperatorPerson merchant merchantOperatingCityId req mbBundleVersion mbClientVersion mbClientConfigVersion mbReactBundleVersion mbDevice isDashboard = do
  countryCode <- req.mobileCountryCode & fromMaybeM (InvalidRequest "MobileCountryCode is required for operator auth")
  mobileNumber <- req.mobileNumber & fromMaybeM (InvalidRequest "MobileNumber is required for operator auth")
  mobileHash <- getDbHash mobileNumber
  QPExtra.findByMobileNumberAndMerchantAndRoles countryCode mobileHash merchant.id operatorRoles >>= \case
    Just person -> pure person
    Nothing -> do
      transporterConfig <-
        getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing
          >>= fromMaybeM (TransporterConfigNotFound merchantOperatingCityId.getId)
      mbCloudType <- asks (.cloudType)
      basePerson <- makePerson req transporterConfig mbBundleVersion mbClientVersion mbClientConfigVersion mbReactBundleVersion mbDevice Nothing mbCloudType merchant.id merchantOperatingCityId isDashboard (Just SP.PT_PROVIDER)
      void $ QP.create basePerson
      pure basePerson

auth ::
  Bool ->
  AuthReq ->
  Maybe Version ->
  Maybe Version ->
  Maybe Version ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe SAttestation.AttestationHeaders ->
  Flow AuthRes
auth isDashboard req' mbBundleVersion mbClientVersion mbClientConfigVersion mbReactBundleVersion mbClientId mbDevice mbSenderHash mbXForwardedFor mbAttestationHeaders = do
  case fromMaybe SP.MOBILENUMBER req'.identifierType of
    SP.GIMS_EMAIL_PASSWORD -> do
      email <- req'.email & fromMaybeM (InvalidRequest "Email is required for GIMS_EMAIL_PASSWORD auth")
      password <- req'.password & fromMaybeM (InvalidRequest "Password is required for GIMS_EMAIL_PASSWORD auth")
      emailHashHex <- Hex.encodeHex . unDbHash <$> getDbHash email
      passwordHashHex <- Hex.encodeHex . unDbHash <$> getDbHash password
      let gimsReq =
            GimsEmployeeLoginReq
              { auth_type = Just "Email",
                email_hash = Just emailHashHex,
                employee_id = Nothing,
                password_hash = passwordHashHex
              }
      -- Match on the GIMS badge token first so we reuse a Person already created via the
      -- employeeId login (which stores no email); fall back to email for legacy/email-only accounts.
      runGimsEmployeeLogin req' mbBundleVersion mbClientVersion mbClientConfigVersion mbReactBundleVersion mbClientId mbDevice gimsReq $
        \merchant loginRole badgeToken ->
          QP.findByOperatorBadgeTokenAndMerchantId (Just badgeToken) merchant.id
            >>= maybe (QP.findByEmailAndMerchantIdAndRole (Just email) merchant.id loginRole) (pure . Just)
    SP.GIMS_EMPLOYEE_ID_PASSWORD -> do
      -- Trim first, then treat a whitespace-only value as absent so GIMS never receives a blank employee_id.
      employeeId <- (req'.employeeId >>= (\eid -> let stripped = strip eid in if stripped == "" then Nothing else Just stripped)) & fromMaybeM (InvalidRequest "EmployeeId is required for GIMS_EMPLOYEE_ID_PASSWORD auth")
      password <- req'.password & fromMaybeM (InvalidRequest "Password is required for GIMS_EMPLOYEE_ID_PASSWORD auth")
      passwordHashHex <- Hex.encodeHex . unDbHash <$> getDbHash password
      let gimsReq =
            GimsEmployeeLoginReq
              { auth_type = Just "EmployeeId",
                email_hash = Nothing,
                employee_id = Just employeeId,
                password_hash = passwordHashHex
              }
      -- We never persist the employeeId locally (see "reuse operatorBadgeToken"); the
      -- person is matched by the GIMS-issued badge token returned after verification.
      runGimsEmployeeLogin req' mbBundleVersion mbClientVersion mbClientConfigVersion mbReactBundleVersion mbClientId mbDevice gimsReq $
        \merchant _loginRole badgeToken -> QP.findByOperatorBadgeTokenAndMerchantId (Just badgeToken) merchant.id
    _ -> do
      authRes <- authWithOtp isDashboard req' mbBundleVersion mbClientVersion mbClientConfigVersion mbReactBundleVersion mbClientId mbDevice mbSenderHash mbXForwardedFor mbAttestationHeaders
      return $
        AuthRes
          { attempts = authRes.attempts,
            authId = authRes.authId,
            token = Nothing,
            person = Nothing
          }

-- | Shared driver-of-conductor login against GIMS. Both password-based identifier
-- types (email, employeeId) send their credential to GIMS to verify, and on success
-- find-or-create the local Person keyed off the GIMS badge token. The only thing that
-- varies is how the GIMS request is built and how an existing Person is matched, so
-- those are passed in by the caller.
runGimsEmployeeLogin ::
  AuthReq ->
  Maybe Version ->
  Maybe Version ->
  Maybe Version ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  GimsEmployeeLoginReq ->
  (DO.Merchant -> SP.Role -> Text -> Flow (Maybe SP.Person)) ->
  Flow AuthRes
runGimsEmployeeLogin req' mbBundleVersion mbClientVersion mbClientConfigVersion mbReactBundleVersion mbClientId mbDevice gimsReq findExistingPerson = do
  smsCfg <- asks (.smsCfg)
  deploymentVersion <- asks (.version)
  mbCloudType <- asks (.cloudType)
  (merchant, merchantOpCityId) <- resolveAuthMerchantAndCity req'.identifierType req'.merchantId req'.merchantOperatingCity
  integratedBPPConfig <- findFirstIbppConfigByCityAndVehicle merchantOpCityId (show BUS)
  baseUrl <- getGimsBaseUrl integratedBPPConfig
  let gtfsId = integratedBPPConfig.feedKey
  gimsResp <- NandiFlow.gimsEmployeeLogin baseUrl gtfsId gimsReq
  unless gimsResp.verified $ throwError $ InvalidRequest "GIMS verification failed"
  operatorBadgeToken <- gimsResp.token & fromMaybeM (InvalidRequest "GIMS did not return operator badge token")
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let loginRole = case gimsResp.role of
        Just GimsConductor -> SP.BUS_CONDUCTOR
        _ -> SP.BUS_DRIVER
  person <-
    findExistingPerson merchant loginRole operatorBadgeToken
      >>= maybe
        ( do
            basePerson <- makePerson req' transporterConfig mbBundleVersion mbClientVersion mbClientConfigVersion mbReactBundleVersion mbDevice Nothing mbCloudType merchant.id merchantOpCityId False (Just loginRole)
            let conductorPerson = basePerson {SP.operatorBadgeToken = Just operatorBadgeToken}
            void $ QP.create conductorPerson
            createDriverDetails conductorPerson.id merchant.id merchantOpCityId transporterConfig
            pure conductorPerson
        )
        ( \existingPerson ->
            if existingPerson.operatorBadgeToken == Just operatorBadgeToken
              then pure existingPerson
              else do
                let refreshedPerson = existingPerson {SP.operatorBadgeToken = Just operatorBadgeToken}
                QP.updateByPrimaryKey refreshedPerson
                pure refreshedPerson
        )
      >>= syncGimsMobileNumber merchant merchantOpCityId gimsResp.mobile_no
  checkSlidingWindowLimit (authHitsCountKey person)
  let entityId = getId person.id
      useFakeOtpM = (show <$> useFakeSms smsCfg) <|> person.useFakeOtp
      scfg = sessionConfig smsCfg
      mkId = getId merchant.id
  token <- makeSession scfg entityId mkId SR.USER useFakeOtpM merchantOpCityId.getId SR.SIGNATURE SR.DIRECT
  _ <- QR.create token
  void $ QP.updatePersonVersionsAndMerchantOperatingCity person mbBundleVersion mbClientVersion mbClientConfigVersion mbReactBundleVersion mbClientId mbDevice (Just $ deploymentVersion.getDeploymentVersion) merchantOpCityId mbCloudType
  cleanCachedTokens person.id
  QR.deleteByPersonIdExceptNew person.id token.id
  _ <- QR.setVerified True token.id
  when person.isNew $ QP.setIsNewFalse False person.id
  decPerson <- decrypt person
  let personAPIEntity = SP.makePersonAPIEntity decPerson
  return $
    AuthRes
      { authId = token.id,
        attempts = token.attempts,
        token = Just token.token,
        person = Just personAPIEntity
      }

syncGimsMobileNumber :: DO.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe Text -> SP.Person -> Flow SP.Person
syncGimsMobileNumber merchant merchantOpCityId mbMobileNumber person =
  case (person.role, mbMobileNumber) of
    (SP.BUS_DRIVER, Just mobileNumber) ->
      CQMOC.findById merchantOpCityId >>= \case
        Nothing -> do
          logError $ "GIMS login: merchant operating city " <> merchantOpCityId.getId <> " not found, not saving mobile number for person " <> person.id.getId
          pure person
        Just merchantOpCity -> do
          let dialCode = fromMaybe defaultCountryDialCode merchantOpCity.countryDialCode
          if not (P.pFun (P.getMobileNumberPredicate merchantOpCity.country) mobileNumber && P.pFun (P.getMobileCountryCodePredicate merchantOpCity.country) dialCode)
            then do
              logError $ "GIMS login: invalid mobile number or country dial code, not saving mobile number for person " <> person.id.getId
              pure person
            else do
              mobileNumberHash <- getDbHash mobileNumber
              if ((.hash) <$> person.mobileNumber) == Just mobileNumberHash && person.mobileCountryCode == Just dialCode
                then pure person
                else
                  QP.findByMobileNumberAndMerchantAndRole dialCode mobileNumberHash merchant.id SP.BUS_DRIVER >>= \case
                    Just otherPerson | otherPerson.id /= person.id -> do
                      logError $ "GIMS login: mobile number already used by person " <> otherPerson.id.getId <> ", not saving it for person " <> person.id.getId
                      pure person
                    _ -> do
                      encMobileNumber <- encrypt mobileNumber
                      let updatedPerson = person {SP.mobileNumber = Just encMobileNumber, SP.mobileCountryCode = Just dialCode}
                      withTryCatch "GimsLogin:saveMobileNumber" (QPExtra.updateMobileNumberAndCode updatedPerson) >>= \case
                        Left err -> do
                          logError $ "GIMS login: saving mobile number failed for person " <> person.id.getId <> ": " <> show err
                          pure person
                        Right () -> pure updatedPerson
    _ -> pure person

castChannelToMedium :: SOTP.OTPChannel -> SR.Medium
castChannelToMedium SOTP.SMS = SR.SMS
castChannelToMedium SOTP.EMAIL = SR.EMAIL
castChannelToMedium SOTP.WHATSAPP = SR.WHATSAPP

-- | "2e8eac28-9854-4f5d-aea6-a2f6502cfe37" -> YATRI_PARTNER_MERCHANT_ID, "7f7896dd-787e-4a0b-8675-e9e6fe93bb8f" -> NAMMA_YATRI_PARTNER_MERCHANT_ID
legacyPartnerMerchantRemap :: Text -> Maybe Context.City -> (Text, Maybe Context.City)
legacyPartnerMerchantRemap merchantId mbCity
  | merchantId == "2e8eac28-9854-4f5d-aea6-a2f6502cfe37" = ("7f7896dd-787e-4a0b-8675-e9e6fe93bb8f", Just (City.City "Kochi"))
  | otherwise = (merchantId, mbCity)

-- | Merchant and city for a login. Shared by the handlers and the cross-cloud proxy.
-- GIMS logins skip the legacy partner remap, as before.
resolveAuthMerchantAndCity :: Maybe SP.IdentifierType -> Text -> Maybe Context.City -> Flow (DO.Merchant, Id DMOC.MerchantOperatingCity)
resolveAuthMerchantAndCity mbIdentifierType merchantIdText mbCity = do
  let (servedMerchantId, servedCity)
        | isGimsLogin = (merchantIdText, mbCity)
        | otherwise = legacyPartnerMerchantRemap merchantIdText mbCity
  merchant <- QMerchant.findById (Id servedMerchantId) >>= fromMaybeM (MerchantNotFound servedMerchantId)
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant servedCity
  pure (merchant, merchantOpCityId)
  where
    isGimsLogin = mbIdentifierType `elem` [Just SP.GIMS_EMAIL_PASSWORD, Just SP.GIMS_EMPLOYEE_ID_PASSWORD]

-- | Merchant and city for a signature login (no legacy remap). Shared with the proxy.
resolveSignatureAuthMerchantAndCity :: Text -> Maybe Context.City -> Flow (DO.Merchant, Id DMOC.MerchantOperatingCity)
resolveSignatureAuthMerchantAndCity merchantIdText mbCity = do
  merchant <- QMerchant.findById (Id merchantIdText) >>= fromMaybeM (MerchantNotFound merchantIdText)
  merchantOpCityId <- CQMOC.getMerchantOpCityId Nothing merchant mbCity
  pure (merchant, merchantOpCityId)

registerAppAttestKey :: Maybe Text -> Attestation.RegisterKeyReq -> Flow Attestation.RegisterKeyRes
registerAppAttestKey mbXForwardedFor attestReq = do
  (merchant, merchantOpCityId) <- resolveAuthMerchantAndCity Nothing attestReq.merchantId attestReq.city
  mbClientIP <- extractClientIP mbXForwardedFor
  mbAttestationConfig <- SAttestation.findAttestationConfig merchantOpCityId
  Attestation.registerKey (cast merchant.id) (cast merchantOpCityId) mbAttestationConfig mbClientIP attestReq

authWithOtp ::
  Bool ->
  AuthReq ->
  Maybe Version ->
  Maybe Version ->
  Maybe Version ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe SAttestation.AttestationHeaders ->
  Flow AuthWithOtpRes
authWithOtp isDashboard req' mbBundleVersion mbClientVersion mbClientConfigVersion mbReactBundleVersion mbClientId mbDevice mbSenderHash mbXForwardedFor mbAttestationHeaders = do
  let (remappedMerchantId, remappedCity) = legacyPartnerMerchantRemap req'.merchantId req'.merchantOperatingCity
      req = req' {merchantId = remappedMerchantId, merchantOperatingCity = remappedCity} :: AuthReq
  deploymentVersion <- asks (.version)
  cloudType <- asks (.cloudType)
  runRequestValidation validateInitiateLoginReq req
  mbClientIP <- extractClientIP mbXForwardedFor
  let identifierType = fromMaybe SP.MOBILENUMBER req'.identifierType

  smsCfg <- asks (.smsCfg)
  (merchant, merchantOpCityId) <- resolveAuthMerchantAndCity req'.identifierType req'.merchantId req'.merchantOperatingCity
  whenJust mbClientIP $ \clientIP -> do
    logInfo $ "Driver auth request from IP: " <> clientIP
    ipBlocked <- isIPBlocked merchantOpCityId.getId clientIP
    when ipBlocked $ throwError IpHitsLimitExceeded

  let createDriver = createDriverWithDetails req mbBundleVersion mbClientVersion mbClientConfigVersion mbReactBundleVersion mbDevice (Just deploymentVersion.getDeploymentVersion) cloudType merchant.id merchantOpCityId isDashboard Nothing Nothing Nothing Nothing
  (mbExistingPerson, createNewPerson, otpChannel, attestedRequest, identifierHash) <-
    case identifierType of
      SP.MOBILENUMBER -> do
        countryCode <- req.mobileCountryCode & fromMaybeM (InvalidRequest "MobileCountryCode is required for mobileNumber auth")
        mobileNumber <- req.mobileNumber & fromMaybeM (InvalidRequest "MobileNumber is required for mobileNumber auth")
        let otpChannel = fromMaybe SOTP.defaultOTPChannel req.otpChannel
            attestedRequest = SAttestation.MobileAuthRequest req'.merchantId countryCode mobileNumber
        mobileNumberHash <- getDbHash mobileNumber
        if req.isOperatorReq == Just True
          then do
            mbPerson <- QPExtra.findByMobileNumberAndMerchantAndRoles countryCode mobileNumberHash merchant.id operatorRoles
            pure (mbPerson, findOrCreateOperatorPerson merchant merchantOpCityId req mbBundleVersion mbClientVersion mbClientConfigVersion mbReactBundleVersion mbDevice isDashboard, otpChannel, attestedRequest, mobileNumberHash)
          else do
            mbPerson <- QP.findByMobileNumberAndMerchantAndRole countryCode mobileNumberHash merchant.id SP.DRIVER
            pure (mbPerson, createDriver, otpChannel, attestedRequest, mobileNumberHash)
      SP.EMAIL -> do
        email <- req.email & fromMaybeM (InvalidRequest "Email is required for email auth")
        emailHash <- getDbHash email
        mbPerson <- QP.findByEmailAndMerchantIdAndRole (Just email) merchant.id SP.DRIVER
        pure (mbPerson, createDriver, SOTP.EMAIL, SAttestation.EmailAuthRequest req'.merchantId email, emailHash)
      SP.AADHAAR -> throwError $ InvalidRequest "Not implemented yet"
      SP.GIMS_EMAIL_PASSWORD -> throwError $ InvalidRequest "GIMS_EMAIL_PASSWORD does not use OTP auth"
      SP.GIMS_EMPLOYEE_ID_PASSWORD -> throwError $ InvalidRequest "GIMS_EMPLOYEE_ID_PASSWORD does not use OTP auth"
      SP.NO_LOGIN -> throwError $ InvalidRequest "This account has no login of its own"

  transporterConfig <-
    getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
      >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let usesStaticOtp = case mbExistingPerson of
        Just existingPerson -> isJust existingPerson.useFakeOtp
        Nothing -> case identifierType of
          SP.MOBILENUMBER -> maybe False (`elem` transporterConfig.fakeOtpMobileNumbers) req.mobileNumber
          SP.EMAIL -> maybe False (`elem` transporterConfig.fakeOtpEmails) req.email
          _ -> False
  attestationVerdict <- case mbAttestationHeaders of
    Just attestationHeaders
      | not usesStaticOtp ->
        SAttestation.runGateWithConfig
          transporterConfig.appAttestationConfig
          merchantOpCityId
          SAttestation.GateRequest
            { service = SAttestation.driverAppService,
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
    _ -> pure SAttestation.Proceed
  case attestationVerdict of
    SAttestation.SilentlyDrop -> do
      let scfg = sessionConfig smsCfg
      authId <- generateGUID
      SAttestation.markSilentlyDropped authId (cast merchantOpCityId) scfg.attempts
      return $ AuthWithOtpRes {attempts = scfg.attempts, authId = Id authId, otpCode = ""}
    SAttestation.Proceed -> do
      person <- maybe createNewPerson return mbExistingPerson
      whenJust mbClientIP $ \clientIP ->
        fork "Driver Auth IP Fraud Check" $
          checkAndUpdateAuthFraudByIP merchantOpCityId.getId clientIP transporterConfig
      -- Below the IP counters, so requests rejected here still count towards the IP limit.
      when (identifierType == SP.MOBILENUMBER && otpChannel == SOTP.SMS && isNothing person.useFakeOtp) $
        whenJust req.mobileCountryCode $ validateSmsOtpCountryCode transporterConfig.smsOtpAllowedCountryCodes

      -- Phone-number-based auth rate limit (hashed phone, two configurable sliding windows).
      -- Skipped for static-OTP test accounts (useFakeOtp): no SMS is sent for them, and shared
      -- store-review numbers would otherwise exhaust the windows. The per-person limit still applies.
      unless (isJust person.useFakeOtp) $
        whenJust ((.hash) <$> person.mobileNumber) $ \mobileNumberHash -> do
          let phoneNumberHashText = Hex.encodeHex (unDbHash mobileNumberHash)
          mbResetSeconds <- checkAuthLimitExceededByPhone merchantOpCityId.getId phoneNumberHashText transporterConfig
          whenJust mbResetSeconds $ \resetSeconds -> throwError (HitsLimitError resetSeconds)
          updateAuthCountersByPhone merchantOpCityId.getId phoneNumberHashText transporterConfig
      when (identifierType == SP.EMAIL && isNothing person.useFakeOtp) $
        whenJust req.email $ \email -> SSL.enforceEmailOtpLimit email transporterConfig
      checkSlidingWindowLimit (authHitsCountKey person)
      void $ cachePersonOTPChannel person.id otpChannel
      let entityId = getId $ person.id
          useFakeOtpM = (show <$> useFakeSms smsCfg) <|> person.useFakeOtp
          scfg = sessionConfig smsCfg
          mkId = getId merchant.id
          medium = castChannelToMedium otpChannel
      token <- makeSession scfg entityId mkId SR.USER useFakeOtpM merchantOpCityId.getId medium SR.OTP
      _ <- QR.create token
      QP.updatePersonVersionsAndMerchantOperatingCity person mbBundleVersion mbClientVersion mbClientConfigVersion mbReactBundleVersion mbClientId mbDevice (Just deploymentVersion.getDeploymentVersion) merchantOpCityId cloudType
      let otpCode = SR.authValueHash token
      whenNothing_ useFakeOtpM $ do
        SOTP.sendOTP
          otpChannel
          otpCode
          person.id
          person.merchantId
          merchantOpCityId
          transporterConfig
          person.language
          req.mobileCountryCode
          req.mobileNumber
          req.email
          mbSenderHash
      let attempts = SR.attempts token
          authId = SR.id token
      return $ AuthWithOtpRes {attempts, authId, otpCode}

createDriverDetails :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r, MonadFlow m) => Id SP.Person -> Id DO.Merchant -> Id DMOC.MerchantOperatingCity -> TC.TransporterConfig -> m ()
createDriverDetails personId merchantId merchantOpCityId transporterConfig = do
  now <- getCurrentTime
  let driverId = cast personId
  mbDriverLicense <- runInReplica $ QDL.findByDriverId driverId
  merchantOperatingCity <- CQMOC.findById merchantOpCityId >>= fromMaybeM (MerchantOperatingCityDoesNotExist merchantOpCityId.getId)
  mbPrepaidSubsConfig <- CQSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName merchantOpCityId Nothing DEP.PREPAID_SUBSCRIPTION
  let autoEnrollPrepaid = maybe False (fromMaybe False . (.autoEnrollNewDrivers)) mbPrepaidSubsConfig
  let driverInfo =
        DriverInfo.DriverInformation
          { driverId = personId,
            isNew = Nothing,
            adminId = Nothing,
            merchantId = Just merchantId,
            active = False,
            onRide = False,
            enabledReasonFlag = Nothing,
            specialLocWarriorEnabledAt = Nothing,
            enabled = False,
            blocked = False,
            numOfLocks = 0,
            verified = False,
            subscribed = True,
            isPetModeEnabled = False,
            paymentPending = False,
            autoPayStatus = Nothing,
            referralCode = Nothing,
            referredByFleetOwnerId = Nothing,
            referredByOperatorId = Nothing,
            referredByDriverId = Nothing,
            totalReferred = Just 0,
            lastEnabledOn = Nothing,
            canDowngradeToSedan = transporterConfig.canDowngradeToSedan,
            canDowngradeToHatchback = transporterConfig.canDowngradeToHatchback,
            canDowngradeToTaxi = transporterConfig.canDowngradeToTaxi,
            canSwitchToRental = lockable transporterConfig.canSwitchToRental,
            canSwitchToInterCity = lockable transporterConfig.canSwitchToInterCity,
            enableForAirport = DriverInfo.ENABLED,
            airportBlockExpiryTime = Nothing,
            canSwitchToIntraCity = lockable True,
            enableCashRide = lockable (Just True),
            aadhaarVerified = False,
            blockedReason = Nothing,
            blockExpiryTime = Nothing,
            mode = Just DriverInfo.OFFLINE,
            payerVpa = Nothing,
            blockStateModifier = Nothing,
            enabledAt = Nothing,
            firstVerifiedAt = Nothing,
            createdAt = now,
            updatedAt = now,
            compAadhaarImagePath = Nothing,
            availableUpiApps = Nothing,
            driverDob = (.driverDob) =<< mbDriverLicense,
            airConditionScore = Nothing,
            merchantOperatingCityId = Just merchantOpCityId,
            acRestrictionLiftCount = 0,
            acUsageRestrictionType = DriverInfo.NoRestriction,
            lastACStatusCheckedAt = Nothing,
            hasAdvanceBooking = False,
            tollRelatedIssueCount = Nothing,
            drunkAndDriveViolationCount = Nothing,
            extraFareMitigationFlag = Nothing,
            forwardBatchingEnabled = False,
            payoutVpa = Nothing,
            isInteroperable = False,
            payoutRegistrationOrderId = Nothing,
            latestScheduledPickup = Nothing,
            latestScheduledBooking = Nothing,
            payoutVpaStatus = Nothing,
            payoutVpaBankAccount = Nothing,
            payoutRegAmountRefunded = Nothing,
            dailyCancellationRateBlockingCooldown = Nothing,
            weeklyCancellationRateBlockingCooldown = Nothing,
            blockReasonFlag = Nothing,
            onNudgeRide = Nothing,
            onRideTripCategory = Nothing,
            preferredPrimarySpecialLocId = Nothing,
            preferredSecondarySpecialLocIds = [],
            isSpecialLocWarrior = False,
            driverTripEndLocation = Nothing,
            issueBreachCooldownTimes = Nothing,
            hasRideStarted = Nothing,
            softBlockExpiryTime = Nothing,
            softBlockReasonFlag = Nothing,
            softBlockStiers = Nothing,
            isBlockedForReferralPayout = Nothing,
            onboardingVehicleCategory = Nothing,
            servicesEnabledForSubscription = DEP.YATRI_SUBSCRIPTION : [DEP.PREPAID_SUBSCRIPTION | autoEnrollPrepaid],
            rideBillingModel = if autoEnrollPrepaid then Just DEP.PREPAID_SUBSCRIPTION else Nothing,
            driverFlowStatus = Just DriverFlowStatus.OFFLINE,
            onlineDurationRefreshedAt = Just now,
            panNumber = Nothing,
            tdsRate = (.rate) <$> transporterConfig.taxConfig.defaultTdsRate,
            aadhaarNumber = Nothing,
            dlNumber = Nothing,
            maxPickupRadius = Nothing,
            tripDistanceMaxThreshold = Nothing,
            tripDistanceMinThreshold = Nothing,
            rideRequestVolume = Nothing,
            isSilentModeEnabled = Nothing,
            isTTSEnabled = Nothing,
            isHighAccuracyLocationEnabled = Nothing,
            rideRequestVolumeEnabled = Nothing,
            lastOfflineTime = Just now,
            ruleBasedUpgradeTiers = Nothing,
            dailyExtraKms = Nothing,
            weeklyExtraKms = Nothing,
            onboardingAs = Nothing,
            onboardingType = Nothing,
            fleetSeeker = Nothing,
            tollRouteBlockedTill = Nothing,
            approved = Nothing,
            docsVerificationStatusUpdatedAt = Just now,
            address = Nothing,
            addressDocumentType = Nothing,
            nomineeName = Nothing,
            nomineeRelationship = Nothing,
            driverBankAccountDetails = Nothing,
            isBlockedForScheduledPayout = Nothing,
            disabledReasonFlag = Nothing,
            preferredMapProvider = Nothing,
            unhygienicVehicleViolationCount = Nothing,
            vehicleUnsafeViolationCount = Nothing,
            initiatedBy = Nothing
          }
  QDriverStats.createInitialDriverStats merchantOperatingCity.currency merchantOperatingCity.distanceUnit driverId
  QD.create driverInfo
  pure ()

makePerson ::
  ( EncFlow m r,
    EsqDBFlow m r,
    CacheFlow m r
  ) =>
  AuthReq ->
  TC.TransporterConfig ->
  Maybe Version ->
  Maybe Version ->
  Maybe Version ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe CloudType ->
  Id DO.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Bool ->
  Maybe SP.Role ->
  m SP.Person
makePerson req transporterConfig mbBundleVersion mbClientVersion mbClientConfigVersion mbReactBundleVersion mbDevice mbBackendApp mbCloudType merchantId merchantOperatingCityId isDashboard mbRole = do
  pid <- BC.generateGUID
  now <- getCurrentTime
  let identifierType = fromMaybe SP.MOBILENUMBER req.identifierType
  (email, encMobNum, useFakeOtp) <-
    case identifierType of
      SP.MOBILENUMBER -> do
        case (req.mobileNumber, req.mobileCountryCode) of
          (Just mobileNumber, Just _) -> do
            let useFakeOtp = if mobileNumber `elem` transporterConfig.fakeOtpMobileNumbers then Just "7891" else Nothing
            encMobNum <- encrypt mobileNumber
            return (Nothing, Just encMobNum, useFakeOtp)
          (_, _) -> throwError $ InvalidRequest "phone number and country code required"
      SP.EMAIL -> do
        case req.email of
          Just email -> do
            let useFakeOtp = if email `elem` transporterConfig.fakeOtpEmails then Just "7891" else Nothing
            pure (Just email, Nothing, useFakeOtp)
          Nothing -> throwError $ InvalidRequest "Email is required"
      SP.AADHAAR -> throwError $ InvalidRequest "Not implemented yet"
      SP.GIMS_EMAIL_PASSWORD -> do
        case req.email of
          Just email -> pure (Just email, Nothing, Nothing)
          Nothing -> throwError $ InvalidRequest "Email is required for GIMS_EMAIL_PASSWORD auth"
      -- Conductor/driver identified by the GIMS badge token (set on the Person right
      -- after this); no email or mobile is captured for the employeeId login.
      SP.GIMS_EMPLOYEE_ID_PASSWORD -> pure (Nothing, Nothing, Nothing)
      -- An entity that is a scope and not a login, such as a fleet, has no phone or email of its own.
      SP.NO_LOGIN -> pure (Nothing, Nothing, Nothing)
  safetyCohortNewTag <- Yudhishthira.fetchNammaTagExpiry (cast merchantOperatingCityId) $ LYT.TagNameValue "SafetyCohort#New"
  return $
    SP.Person
      { id = pid,
        firstName = fromMaybe "Driver" req.name,
        middleName = Nothing,
        lastName = Nothing,
        role = fromMaybe SP.DRIVER mbRole,
        gender = SP.UNKNOWN,
        hometown = Nothing,
        languagesSpoken = Nothing,
        identifierType = identifierType,
        email = email,
        emailVerified = Nothing,
        emailSource = Nothing,
        passwordHash = Nothing,
        mobileNumber = encMobNum,
        mobileCountryCode = req.mobileCountryCode,
        identifier = Nothing,
        merchantId = merchantId,
        merchantOperatingCityId = merchantOperatingCityId,
        isNew = True,
        onboardedFromDashboard = isDashboard,
        deviceToken = Nothing,
        language = Nothing,
        description = Nothing,
        createdAt = now,
        updatedAt = now,
        clientBundleVersion = mbBundleVersion,
        clientSdkVersion = mbClientVersion,
        clientConfigVersion = mbClientConfigVersion,
        clientDevice = getDeviceFromText mbDevice,
        backendConfigVersion = Nothing,
        backendAppVersion = mbBackendApp,
        whatsappNotificationEnrollStatus = Nothing,
        alternateMobileNumber = Nothing,
        faceImageId = Nothing,
        qrImageId = Nothing,
        totalEarnedCoins = 0,
        usedCoins = 0,
        registrationLat = req.registrationLat,
        registrationLon = req.registrationLon,
        useFakeOtp,
        clientId = Nothing,
        driverTag = Just [safetyCohortNewTag],
        maskedMobileDigits = fmap (takeEnd 4) req.mobileNumber,
        nyClubConsent = Just False,
        reactBundleVersion = mbReactBundleVersion,
        clientFeatures = Nothing,
        cloudType = mbCloudType,
        operatorBadgeToken = Nothing,
        acceptedPolicies = Nothing
      }

makeSession ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    MonadFlow m,
    EsqDBReplicaFlow m r
  ) =>
  SmsSessionConfig ->
  Text ->
  Text ->
  SR.RTEntityType ->
  Maybe Text ->
  Text ->
  SR.Medium ->
  SR.LoginType ->
  m SR.RegistrationToken
makeSession SmsSessionConfig {..} entityId merchantId entityType fakeOtp merchantOpCityId authMedium authType = do
  otp <- maybe generateOTPCode return fakeOtp
  rtid <- generateGUID
  token <- generateGUID
  altNumAttempts <- B.runInReplica $ QR.getAlternateNumberAttempts (Id entityId)
  now <- getCurrentTime
  return $
    SR.RegistrationToken
      { id = Id rtid,
        token = token,
        attempts = attempts,
        authMedium = authMedium,
        authType = authType,
        authValueHash = otp,
        verified = False,
        authExpiry = authExpiry,
        tokenExpiry = tokenExpiry,
        entityId = entityId,
        merchantId = merchantId,
        merchantOperatingCityId = merchantOpCityId,
        entityType = entityType,
        createdAt = now,
        updatedAt = now,
        info = Nothing,
        alternateNumberAttempts = altNumAttempts
      }

verifyHitsCountKey :: Id SP.Person -> Text
verifyHitsCountKey id = "BPP:Registration:verify:" <> getId id <> ":hitsCount"

createDriverWithDetails ::
  ( EncFlow m r,
    EsqDBFlow m r,
    CacheFlow m r,
    MonadFlow m
  ) =>
  AuthReq ->
  Maybe Version ->
  Maybe Version ->
  Maybe Version ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe CloudType ->
  Id DO.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Bool ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe SP.Gender ->
  m SP.Person
createDriverWithDetails req mbBundleVersion mbClientVersion mbClientConfigVersion mbReactBundleVersion mbDevice mbBackendApp mbCloudType merchantId merchantOpCityId isDashboard mbFirstName mbLastName mbEmail mbGender = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  person0 <- makePerson req transporterConfig mbBundleVersion mbClientVersion mbClientConfigVersion mbReactBundleVersion mbDevice mbBackendApp mbCloudType merchantId merchantOpCityId isDashboard Nothing
  -- Persons are normally created as stubs at login and later updated with these details;
  -- set these at the insert when the caller already knows them.
  let person =
        person0
          { SP.firstName = fromMaybe person0.firstName mbFirstName,
            SP.lastName = mbLastName <|> person0.lastName,
            SP.email = mbEmail <|> person0.email,
            SP.gender = fromMaybe person0.gender mbGender
          }
  void $ QP.create person
  createDriverDetails (person.id) merchantId merchantOpCityId transporterConfig
  pure person

verify ::
  ( HasFlowEnv m r '["apiRateLimitOptions" ::: APIRateLimitOptions],
    EsqDBFlow m r,
    EncFlow m r,
    CacheFlow m r,
    EsqDBReplicaFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    HasKafkaProducer r,
    Redis.HedisLTSFlowEnv r,
    SSL.SocialLoginFlowM m r
  ) =>
  Id SR.RegistrationToken ->
  AuthVerifyReq ->
  Maybe Text ->
  m AuthVerifyRes
verify tokenId req mbXForwardedFor = do
  runRequestValidation validateAuthVerifyReq req
  SR.RegistrationToken {..} <-
    QR.findById tokenId >>= \case
      Just foundToken -> pure foundToken
      Nothing -> do
        unlessM (SAttestation.isSilentlyDropped tokenId.getId) . throwError . TokenNotFound $ getId tokenId
        checkSlidingWindowLimit (verifyHitsCountKey $ Id tokenId.getId)
        throwError InvalidAuthData
  checkSlidingWindowLimit (verifyHitsCountKey $ Id entityId)
  when verified $ throwError $ AuthBlocked "Already verified."
  checkForExpiry authExpiry updatedAt
  unless (authValueHash == req.otp) $ throwError InvalidAuthData
  person <- checkPersonExists entityId
  whenJust req.socialLinkToken $ SSL.linkPendingIdentity person
  fork "generating the referral code for driver" $ do
    void $ generateReferralCode (Just person.role) (person.id, person.merchantId, Id merchantOperatingCityId)

  let isNewPerson = person.isNew
  let deviceToken = Just req.deviceToken
  when (isNothing person.deviceToken) $ do
    TM.notifyMarketingEvents person.id deviceToken TM.NEW_SIGNUP Nothing (TM.MerchantOperatingCityId (Id merchantOperatingCityId)) [TM.FIREBASE]
    fork "track driver signed up event" $ do
      mbCity <- CQMOC.findById (Id merchantOperatingCityId)
      ET.trackEvent (Id merchantOperatingCityId) $ ET.DriverSignedUp person.id.getId (maybe "unknown" (show . (.city)) mbCity)
  cleanCachedTokens person.id
  QR.deleteByPersonIdExceptNew person.id tokenId
  _ <- QR.setVerified True tokenId
  fork "Decrement Auth IP Counter" $ do
    mbClientIP <- extractClientIP mbXForwardedFor
    whenJust mbClientIP $ \clientIP -> do
      mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOperatingCityId}) Nothing
      whenJust mbTransporterConfig $ decrementAuthCountersByIP merchantOperatingCityId clientIP
  _ <- QP.updateDeviceToken deviceToken person.id
  when isNewPerson $
    QP.setIsNewFalse False person.id
  updPers <- QP.findById (Id entityId) >>= fromMaybeM (PersonNotFound entityId)
  decPerson <- decrypt updPers
  unless (decPerson.whatsappNotificationEnrollStatus == req.whatsappNotificationEnroll && isJust req.whatsappNotificationEnroll) $ do
    fork "whatsapp_opt_api_call" $ do
      case decPerson.mobileNumber of
        Nothing -> throwError $ AuthBlocked "Mobile Number is null"
        Just mobileNo -> callWhatsappOptApi mobileNo person.id req.whatsappNotificationEnroll person.merchantId (Id merchantOperatingCityId)
  (mbDepot, blockAllowed) <- lookupOperatorDepot updPers
  let personAPIEntity = SP.makePersonAPIEntity decPerson
  return $
    AuthVerifyRes
      { token = token,
        person = personAPIEntity,
        depotCode = mbDepot >>= (.depotCode),
        isDepotAdmin = (.isAdmin) <$> mbDepot,
        isBlockAllowed = Just blockAllowed
      }
  where
    checkForExpiry authExpiry updatedAt =
      whenM (isExpired (realToFrac (authExpiry * 60)) updatedAt) $
        throwError TokenExpired

callWhatsappOptApi ::
  ( EsqDBFlow m r,
    EncFlow m r,
    CacheFlow m r,
    HasKafkaProducer r
  ) =>
  Text ->
  Id SP.Person ->
  Maybe Whatsapp.OptApiMethods ->
  Id DO.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  m ()
callWhatsappOptApi mobileNo personId hasOptedIn merchantId merchantOpCityId = do
  let status = fromMaybe Whatsapp.OPT_IN hasOptedIn
  void $ Whatsapp.whatsAppOptAPI merchantId merchantOpCityId $ Whatsapp.OptApiReq {phoneNumber = mobileNo, method = status}
  QP.updateWhatsappNotificationEnrollStatus (Just status) personId

checkPersonExists :: (CacheFlow m r, EsqDBFlow m r, MonadFlow m) => Text -> m SP.Person
checkPersonExists entityId =
  QP.findById (Id entityId) >>= fromMaybeM (PersonNotFound entityId)

resend ::
  ( HasFlowEnv m r ["apiRateLimitOptions" ::: APIRateLimitOptions, "smsCfg" ::: SmsConfig, "kafkaProducerTools" ::: KafkaProducerTools],
    HasField "emailServiceConfig" r Email.Types.EmailServiceConfig,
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
  QR.findById tokenId >>= \case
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
                    { service = SAttestation.driverAppService,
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
          return $ AuthRes {authId = tokenId, attempts = silentDrop.attempts - 1, token = Nothing, person = Nothing}
  where
    resendOtp SR.RegistrationToken {..} = do
      person <- checkPersonExists entityId
      unless (attempts > 0) $ throwError $ AuthBlocked "Attempts limit exceed."
      let merchantOpCityId = Id merchantOperatingCityId
      let otpCode = authValueHash
      otpChannel <- getPersonOTPChannel person.id
      mobileNumber <- mapM decrypt person.mobileNumber
      let receiverEmail = person.email
      smsCfg <- asks (.smsCfg)

      -- Static-OTP test accounts (useFakeOtp) never get an SMS from auth; resending a fixed OTP gains nothing.
      unless (isJust person.useFakeOtp) $ do
        attestationVerdict <- case mbAttestationHeaders of
          Nothing -> pure SAttestation.Proceed
          Just attestationHeaders -> do
            mbClientIP <- extractClientIP mbXForwardedFor
            identifierHash <- maybe (pure Nothing) (fmap Just . getDbHash) receiverEmail
            SAttestation.runGate
              merchantOpCityId
              SAttestation.GateRequest
                { service = SAttestation.driverAppService,
                  endpoint = SAttestation.ResendEndpoint,
                  canonicalRequest = SAttestation.ResendRequest tokenId.getId,
                  headers = attestationHeaders,
                  userKind = SAttestation.userKindOf person,
                  usesWhatsappOtp = otpChannel == SOTP.WHATSAPP,
                  clientIp = mbClientIP,
                  identifierHash = ((.hash) <$> person.mobileNumber) <|> identifierHash,
                  clientVersion = person.clientSdkVersion,
                  deviceType = (.deviceType) <$> person.clientDevice,
                  device = Nothing
                }
        when (attestationVerdict == SAttestation.Proceed) $ do
          transporterConfig <-
            getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
              >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
          when (otpChannel == SOTP.SMS) $
            whenJust person.mobileCountryCode $ validateSmsOtpCountryCode transporterConfig.smsOtpAllowedCountryCodes
          when (isNothing (useFakeSms smsCfg)) $
            SOTP.sendOTP
              otpChannel
              otpCode
              person.id
              person.merchantId
              merchantOpCityId
              transporterConfig
              person.language
              person.mobileCountryCode
              mobileNumber
              receiverEmail
              mbSenderHash

      void $ QR.updateAttempts (attempts - 1) id
      return $
        AuthRes
          { authId = tokenId,
            attempts = attempts - 1,
            token = Nothing,
            person = Nothing
          }

cleanCachedTokens :: (EsqDBFlow m r, Redis.HedisFlow m r, CacheFlow m r, HasField "ltsHedisEnv" r Redis.HedisEnv) => Id SP.Person -> m ()
cleanCachedTokens personId = do
  regTokens <- QR.findAllByPersonId personId.getId
  for_ regTokens $ \regToken -> do
    let key = authTokenCacheKey regToken.token
    void $ Redis.del key
    clearLtsTokenCache regToken.token

authHitOTPChannel :: Id SP.Person -> Text
authHitOTPChannel personId = "BPP:Registration:auth" <> getId personId <> ":OtpChannel"

cachePersonOTPChannel :: (CacheFlow m r, MonadFlow m) => Id SP.Person -> SOTP.OTPChannel -> m ()
cachePersonOTPChannel personId otpChannel = do
  Redis.setExp (authHitOTPChannel personId) otpChannel 1800

getPersonOTPChannel :: (CacheFlow m r, MonadFlow m) => Id SP.Person -> m SOTP.OTPChannel
getPersonOTPChannel personId = do
  Redis.get (authHitOTPChannel personId) >>= \case
    Just a -> pure a
    Nothing -> pure SOTP.SMS

logout ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    BeamFlow m r,
    Metrics.CoreMetrics m,
    HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
    HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
    HasField "kafkaClickhouseCfg" r CH.ClickhouseCfg,
    HasField "kafkaClickhouseEnv" r CH.ClickhouseEnv,
    HasKafkaProducer r,
    HasField "ijBehaviorTickPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg),
    Redis.HedisLTSFlowEnv r
  ) =>
  (Id SP.Person, Id DO.Merchant, Id DMOC.MerchantOperatingCity) ->
  m APISuccess
logout (personId, _, merchantOpCityId) = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  cleanCachedTokens personId
  uperson <-
    QP.findById personId
      >>= fromMaybeM (PersonNotFound personId.getId)
  _ <- QP.updateDeviceToken Nothing uperson.id
  QR.deleteByPersonId personId.getId
  when (uperson.role == SP.DRIVER) $ do
    driverInfo <- QDI.findById personId >>= fromMaybeM DriverInfoNotFound
    let newFlowStatus = DDriverMode.getDriverFlowStatus (Just DriverInfo.OFFLINE) False
    DDriverMode.updateDriverModeAndFlowStatus uperson.id transporterConfig False (Just DriverInfo.OFFLINE) newFlowStatus driverInfo Nothing Nothing
  pure Success

marketingEventsPreLogin ::
  ( MonadFlow m,
    EncFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EventStreamFlow m r
  ) =>
  MarketEventReq ->
  m APISuccess
marketingEventsPreLogin req = do
  let params = req.marketingParams
  now <- getCurrentTime
  let marketingParamsData =
        TE.MarketingParamsEventPreLoginData
          { gclId = params.gclId,
            utmCampaign = params.utmCampaign,
            utmContent = params.utmContent,
            utmCreativeFormat = params.utmCreativeFormat,
            utmMedium = params.utmMedium,
            utmSource = params.utmSource,
            utmTerm = params.utmTerm,
            appName = params.appName,
            userType = params.userType,
            createdAt = now,
            updatedAt = now
          }
  TE.triggerMarketingParamEventPreLogin marketingParamsData
  pure Success

marketingEventsPostLogin ::
  ( MonadFlow m,
    EncFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EventStreamFlow m r
  ) =>
  (Id SP.Person, Id DO.Merchant, Id DMOC.MerchantOperatingCity) ->
  MarketEventReq ->
  m APISuccess
marketingEventsPostLogin (personId, merchantId, merchantOpCityId) req = do
  let params = req.marketingParams
  now <- getCurrentTime
  let marketingParamsData =
        TE.MarketingParamsEventData
          { personId = personId,
            gclId = params.gclId,
            utmCampaign = params.utmCampaign,
            utmContent = params.utmContent,
            utmCreativeFormat = params.utmCreativeFormat,
            utmMedium = params.utmMedium,
            utmSource = params.utmSource,
            utmTerm = params.utmTerm,
            appName = params.appName,
            userType = params.userType,
            merchantId = merchantId,
            merchantOperatingCityId = merchantOpCityId,
            createdAt = now,
            updatedAt = now
          }
  TE.triggerMarketingParamEvent marketingParamsData
  pure Success

signatureAuth ::
  AuthReq ->
  Maybe Version ->
  Maybe Version ->
  Maybe Version ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Flow AuthRes
signatureAuth req mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion mbDevice mbClientId = do
  runRequestValidation validateInitiateLoginReq req
  smsCfg <- asks (.smsCfg)
  countryCode <- req.mobileCountryCode & fromMaybeM (InvalidRequest "MobileCountryCode is required for signature auth")
  mobileNumber <- req.mobileNumber & fromMaybeM (InvalidRequest "MobileNumber is required for signature auth")
  deploymentVersion <- asks (.version)
  cloudType <- asks (.cloudType)
  (merchant, merchantOpCityId) <- resolveSignatureAuthMerchantAndCity req.merchantId req.merchantOperatingCity
  mobileNumberDecrypted <- decryptAES128 merchant.cipherText mobileNumber
  let reqWithMobileNumber = req {mobileNumber = Just mobileNumberDecrypted}
  mobileNumberHash <- getDbHash mobileNumberDecrypted
  person <-
    QP.findByMobileNumberAndMerchantAndRole countryCode mobileNumberHash merchant.id SP.DRIVER
      >>= maybe (createDriverWithDetails reqWithMobileNumber mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion mbDevice (Just $ deploymentVersion.getDeploymentVersion) cloudType merchant.id merchantOpCityId False Nothing Nothing Nothing Nothing) return -- Simple fallback for create, refining
  checkSlidingWindowLimit (authHitsCountKey person)
  let entityId = getId $ person.id
      useFakeOtpM = (show <$> useFakeSms smsCfg) <|> person.useFakeOtp
      scfg = sessionConfig smsCfg
      mkId = getId merchant.id
  -- Authentication flow
  token <- makeSession scfg entityId mkId SR.USER useFakeOtpM merchantOpCityId.getId SR.SIGNATURE SR.DIRECT
  _ <- QR.create token
  void $ QP.updatePersonVersionsAndMerchantOperatingCity person mbBundleVersion mbClientVersion mbClientConfigVersion mbRnVersion mbClientId mbDevice (Just $ deploymentVersion.getDeploymentVersion) merchantOpCityId cloudType
  fork "generating the referral code for driver" $ do
    void $ generateReferralCode (Just person.role) (person.id, person.merchantId, merchantOpCityId)
  cleanCachedTokens person.id
  QR.deleteByPersonIdExceptNew person.id token.id
  let isNewPerson = person.isNew
  _ <- QR.setVerified True token.id
  when isNewPerson $
    QP.setIsNewFalse False person.id
  decPerson <- decrypt person
  let personAPIEntity = SP.makePersonAPIEntity decPerson
  return $
    AuthRes
      { authId = token.id,
        attempts = token.attempts,
        token = Just token.token,
        person = Just personAPIEntity
      }

driverTempAppCodeCfg :: TempAppCodeCfg
driverTempAppCodeCfg =
  TempAppCodeCfg
    { keyPrefix = "driver-offer:temp-app-code:",
      limitKeyPrefix = "driver-offer:temp-app-code-attempts:",
      counterKey = "driver-offer:temp-app-code-counter:",
      codeStrategy = RandomCode 8,
      ttlSeconds = selfServiceTempCodeTtl,
      consumeOnRead = True,
      maxAttempts = 3,
      attemptWindowSeconds = 3600,
      globalFailureLimit = 100,
      globalFailureWindowSeconds = 60
    }

-- | The settings before the code was made unguessable and single use, kept while enforceSecurityChecks is off.
legacyDriverTempAppCodeCfg :: TempAppCodeCfg
legacyDriverTempAppCodeCfg =
  driverTempAppCodeCfg
    { codeStrategy = NumericCounter 10000,
      consumeOnRead = False
    }

getDriverTempAppCodeCfg :: HasFlowEnv m r '["enforceSecurityChecks" ::: Bool] => m TempAppCodeCfg
getDriverTempAppCodeCfg = do
  enforce <- asks (.enforceSecurityChecks)
  pure $ if enforce then driverTempAppCodeCfg else legacyDriverTempAppCodeCfg

-- | Redemption had no global failure limit before; it applies only while enforceSecurityChecks is on.
getRedeemTempAppCodeCfg :: HasFlowEnv m r '["enforceSecurityChecks" ::: Bool] => TempAppCodeCfg -> m TempAppCodeCfg
getRedeemTempAppCodeCfg cfg = do
  enforce <- asks (.enforceSecurityChecks)
  pure $ if enforce then cfg else cfg {globalFailureLimit = maxBound}

operatorLinkTempAppCodeCfg :: TempAppCodeCfg
operatorLinkTempAppCodeCfg =
  driverTempAppCodeCfg
    { codeStrategy = Guid,
      ttlSeconds = operatorLinkTempCodeTtl,
      consumeOnRead = False,
      maxAttempts = 3,
      attemptWindowSeconds = 300
    }

-- | Own prefix so a share code can never be redeemed as a login.
shareLinkTempAppCodeCfg :: TempAppCodeCfg
shareLinkTempAppCodeCfg =
  operatorLinkTempAppCodeCfg
    { keyPrefix = "driver-offer:onboarding-share-code:",
      limitKeyPrefix = "driver-offer:onboarding-share-code-attempts:"
    }

selfServiceTempCodeTtl :: Int
selfServiceTempCodeTtl = 120 -- 2 minutes

operatorLinkTempCodeTtl :: Int
operatorLinkTempCodeTtl = 24 * 60 * 60 -- 24 hours

generateTempAppCode :: TempAppCodeCfg -> Id SP.Person -> Flow TempAppCodeRes
generateTempAppCode cfg personId = do
  person <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  TempAppCode.generateTempAppCode cfg (getId person.id)

getToken :: GetTokenReq -> Flow AuthRes
getToken req = do
  redeemCfg <- getRedeemTempAppCodeCfg operatorLinkTempAppCodeCfg
  mbPersonId <- TempAppCode.redeemTempAppCode redeemCfg req.appSecretCode
  personId <- Id <$> mbPersonId & fromMaybeM (InvalidRequest "Invalid or expired code")
  person <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  -- A code is only ever made for a driver. Refuse anything else, with the same answer as a bad code.
  unless (person.role == SP.DRIVER) $ throwError (InvalidRequest "Invalid or expired code")
  -- An unverified token (a pending or failed OTP login) is refused by every authenticated API.
  mbToken <- List.find (.verified) <$> QR.findAllByPersonId personId.getId
  case mbToken of
    Just regToken -> do
      decPerson <- decrypt person
      pure $
        AuthRes
          { authId = regToken.id,
            attempts = regToken.attempts,
            token = Just regToken.token,
            person = Just $ SP.makePersonAPIEntity decPerson
          }
    Nothing -> mintSessionFor person
  where
    mintSessionFor :: SP.Person -> Flow AuthRes
    mintSessionFor person = do
      smsCfg <- asks (.smsCfg)
      merchant <- QMerchant.findById person.merchantId >>= fromMaybeM (MerchantNotFound person.merchantId.getId)
      let entityId = getId person.id
          useFakeOtpM = (show <$> useFakeSms smsCfg) <|> person.useFakeOtp
          scfg = sessionConfig smsCfg
          mkId = getId merchant.id
      token <- makeSession scfg entityId mkId SR.USER useFakeOtpM person.merchantOperatingCityId.getId SR.SIGNATURE SR.DIRECT
      _ <- QR.create token
      cleanCachedTokens person.id
      QR.deleteByPersonIdExceptNew person.id token.id
      _ <- QR.setVerified True token.id
      decPerson <- decrypt person
      pure $
        AuthRes
          { authId = token.id,
            attempts = token.attempts,
            token = Just token.token,
            person = Just $ SP.makePersonAPIEntity decPerson
          }

-- | Redis key for the phone-number-hashed auth sliding-window counter.
-- The phone number is passed as a hash (never the raw number) so no PII is stored in Redis.
-- Keyed by merchant-operating-city id for tenant isolation.
mkPhoneAuthCounterKey :: Text -> Text -> Text -> Text
mkPhoneAuthCounterKey mocId windowTag phoneNumberHash = "Driver:PhoneAuthCount:" <> phoneNumberHash <> ":" <> mocId <> ":" <> windowTag

-- | Returns @Just resetSeconds@ (the tripped window's length in seconds) when the phone
-- number has reached a configured sliding-window auth limit; @Nothing@ otherwise.
-- A window is enforced only when BOTH its threshold and window options are configured.
checkAuthLimitExceededByPhone ::
  (CacheFlow m r, MonadFlow m) =>
  Text ->
  Text ->
  TC.TransporterConfig ->
  m (Maybe Int)
checkAuthLimitExceededByPhone mocId phoneNumberHash transporterConfig = Redis.withNonCriticalCrossAppRedis $ do
  r1 <- windowExceeded "W1" transporterConfig.authPhoneNumberCountWindow1 transporterConfig.authPhoneNumberCountThreshold1
  case r1 of
    Just _ -> pure r1
    Nothing -> windowExceeded "W2" transporterConfig.authPhoneNumberCountWindow2 transporterConfig.authPhoneNumberCountThreshold2
  where
    windowExceeded windowTag mbWindow mbThreshold =
      case (mbWindow, mbThreshold) of
        (Just window, Just threshold) -> do
          authCount <- SWC.getCurrentWindowCount (mkPhoneAuthCounterKey mocId windowTag phoneNumberHash) window
          if authCount >= fromIntegral threshold
            then do
              logInfo $ "Phone-number auth rate limit hit for driver auth window " <> windowTag <> " with count " <> show authCount
              pure $ Just (fromIntegral window.period * fromIntegral (SWC.convertPeriodTypeToSeconds window.periodType) :: Int)
            else pure Nothing
        _ -> pure Nothing

-- | Increment both configured phone-number auth sliding windows. No-op for an unconfigured window.
updateAuthCountersByPhone ::
  (CacheFlow m r, MonadFlow m) =>
  Text ->
  Text ->
  TC.TransporterConfig ->
  m ()
updateAuthCountersByPhone mocId phoneNumberHash transporterConfig = Redis.withNonCriticalCrossAppRedis $ do
  whenJust transporterConfig.authPhoneNumberCountWindow1 $ SWC.incrementWindowCount (mkPhoneAuthCounterKey mocId "W1" phoneNumberHash)
  whenJust transporterConfig.authPhoneNumberCountWindow2 $ SWC.incrementWindowCount (mkPhoneAuthCounterKey mocId "W2" phoneNumberHash)

mkAuthIPCounterKey :: Text -> Text -> Text
mkAuthIPCounterKey mocId clientIP = "Driver:AuthCount:" <> clientIP <> ":" <> mocId

mkIPBlockKey :: Text -> Text -> Text
mkIPBlockKey mocId clientIP = "Driver:IPBlocked:" <> clientIP <> ":" <> mocId

lookupClientIPPositionFromRight :: IO Int
lookupClientIPPositionFromRight = fromMaybe 3 . (>>= readMaybe) <$> SE.lookupEnv "XFF_CLIENT_IP_POSITION_FROM_RIGHT"

extractClientIP :: MonadIO m => Maybe Text -> m (Maybe Text)
extractClientIP mbXForwardedFor = do
  clientIPPosition <- liftIO lookupClientIPPositionFromRight
  pure $
    mbXForwardedFor
      >>= \headerValue ->
        let ips = mapMaybe (\entry -> let s = T.strip entry in if T.null s then Nothing else Just s) (T.splitOn "," headerValue)
            idx = List.length ips - clientIPPosition
         in (if idx >= 0 then listToMaybe (List.drop idx ips) else Nothing) >>= \clientIP ->
              let ipWithoutPort = T.takeWhile (/= ':') clientIP
               in if T.null ipWithoutPort then Nothing else Just ipWithoutPort

isIPBlocked :: (CacheFlow m r, MonadFlow m) => Text -> Text -> m Bool
isIPBlocked mocId clientIP = Redis.withNonCriticalCrossAppRedis $ do
  blockResult <- Redis.get (mkIPBlockKey mocId clientIP)
  pure $ isJust (blockResult :: Maybe Text)

checkAndUpdateAuthFraudByIP :: (CacheFlow m r, MonadFlow m) => Text -> Text -> TC.TransporterConfig -> m ()
checkAndUpdateAuthFraudByIP mocId clientIP transporterConfig = Redis.withNonCriticalCrossAppRedis $
  whenJust transporterConfig.fraudAuthCountWindow $ \window -> do
    SWC.incrementWindowCount (mkAuthIPCounterKey mocId clientIP) window
    whenJust transporterConfig.fraudAuthCountThreshold $ \threshold -> do
      authCount <- SWC.getCurrentWindowCount (mkAuthIPCounterKey mocId clientIP) window
      when (authCount >= fromIntegral threshold) $ do
        logInfo $ "Driver auth fraud detected for IP " <> clientIP <> " with count " <> show authCount
        SWC.deleteCurrentWindowValues (mkAuthIPCounterKey mocId clientIP) window
        whenJust transporterConfig.authIpBlockedUntilInMins $ \mins -> do
          let ttlSeconds = fromIntegral mins * 60
          void $ Redis.setExp (mkIPBlockKey mocId clientIP) ("true" :: Text) ttlSeconds
          logInfo $ "Driver auth IP " <> clientIP <> " blocked for " <> show mins <> " minutes in city " <> mocId

decrementAuthCountersByIP :: (CacheFlow m r, MonadFlow m) => Text -> Text -> TC.TransporterConfig -> m ()
decrementAuthCountersByIP mocId clientIP transporterConfig =
  Redis.withNonCriticalCrossAppRedis $
    whenJust transporterConfig.fraudAuthCountWindow $
      SWC.decrementWindowCount (mkAuthIPCounterKey mocId clientIP)
