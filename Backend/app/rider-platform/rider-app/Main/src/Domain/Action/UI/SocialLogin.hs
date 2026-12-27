module Domain.Action.UI.SocialLogin where

import qualified API.Types.UI.SocialLogin as SL
import Data.Aeson
import qualified Data.Text as T
import Domain.Action.UI.FavouriteBus (refreshLiveTokens)
import qualified Domain.Action.UI.OpenMeter as DOpenMeter
import qualified Domain.Action.UI.Registration as PR
import qualified Domain.Action.UI.SocialLogin.Truecaller as Truecaller
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person
import qualified Domain.Types.Person as SP
import qualified Domain.Types.PersonSocialIdentity as DPSI
import qualified Domain.Types.RegistrationToken as SR
import qualified Environment
import qualified EulerHS.Language as L
import EulerHS.Prelude hiding (id)
import Kernel.External.Encryption (DbHash, decrypt, getDbHash)
import qualified Kernel.External.Encryption as Fields
import qualified Kernel.Prelude
import qualified Kernel.Sms.Config as Fields
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.APISuccess
import Kernel.Types.Id
import Kernel.Utils.Common
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimit)
import Lib.ConfigPilot.Interface.Types (getConfig)
import Network.HTTP.Client
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types.Status (statusCode)
import qualified SharedLogic.MerchantConfig as SMC
import qualified SharedLogic.OTP as SOTP
import qualified SharedLogic.SocialLogin as SSL
import qualified Storage.CachedQueries.Merchant as CQMOC
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMerchantOpCity
import Storage.ConfigPilot.Config.MerchantConfig (MerchantConfigDimensions (..))
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Person as PQ
import qualified Storage.Queries.PersonSocialIdentity as QPSI
import qualified Storage.Queries.RegistrationToken as QR
import Tools.Error
import qualified Tools.Fields as Fields
import qualified "utils" Utils.Common.CrossCloudProxy as CCP

googleTokenInfoUrl :: Text -> String -- TODO: change this to local validation as mentioned in this doc: https://developers.google.com/identity/sign-in/web/backend-auth#verify-the-integrity-of-the-id-token
googleTokenInfoUrl token = "https://oauth2.googleapis.com/tokeninfo?id_token=" <> T.unpack token

data TokenInfo = TokenInfo
  { email :: Text,
    email_verified :: Maybe String,
    name :: Maybe Text,
    picture :: Maybe Text
  }
  deriving (Show)

instance FromJSON TokenInfo where
  parseJSON = withObject "TokenInfo" $ \v ->
    TokenInfo
      <$> v .: "email"
      <*> v .:? "email_verified"
      <*> v .:? "name"
      <*> v .:? "picture"

fetchTokenInfo :: Text -> DPSI.SocialLoginProvider -> Text -> IO (Either String TokenInfo)
fetchTokenInfo iosValidateEnpoint provider token = do
  manager <- newManager tlsManagerSettings
  request <- parseRequest $ case provider of
    DPSI.GOOGLE -> googleTokenInfoUrl token
    DPSI.APPLE -> T.unpack $ iosValidateEnpoint <> token
  response <- httpLbs request manager
  let statusCode' = statusCode $ responseStatus response
  if statusCode' == 200
    then return $ eitherDecode $ responseBody response
    else return $ Left $ "Failed to fetch token info, status code: " ++ show statusCode'

linkableProviderOf :: SL.OAuthProvider -> Environment.Flow DPSI.SocialLoginProvider
linkableProviderOf oauthProvider =
  SSL.linkableProvider oauthProvider & fromMaybeM (InvalidRequest $ show oauthProvider <> " is only supported by /social/login/v2")

postSocialLogin :: SL.SocialLoginReq -> Environment.Flow SL.SocialLoginRes
postSocialLogin req = do
  iosValidateEnpoint <- asks (.iosValidateEnpoint)
  merchant <- CQMOC.findByShortId req.merchantShortId >>= fromMaybeM (MerchantDoesNotExist req.merchantShortId.getShortId)
  provider <- linkableProviderOf req.oauthProvider
  result <- L.runIO $ fetchTokenInfo iosValidateEnpoint provider req.tokenId
  case result of
    Right info -> do
      oldPerson <- PQ.findByEmailAndMerchantId merchant.id info.email
      (person, isNew) <-
        case oldPerson of
          Just person' -> pure (person', False)
          Nothing ->
            (,True) <$> do
              let authReq = buildAuthReq info.email
              cloudType <- asks (.cloudType)
              PR.createPerson authReq SP.EMAIL Nothing Nothing Nothing Nothing Nothing Nothing cloudType merchant Nothing Nothing
      QR.deleteByPersonId person.id
      token <- makeSession person.id.getId merchant.id.getId person.merchantOperatingCityId.getId
      QR.create token {SR.info = Just $ providerLabel provider}
      pure $ SL.SocialLoginRes isNew token.token
    Left _ -> throwError . InternalError $ show req.oauthProvider <> ", idToken: " <> req.tokenId <> " error: "
  where
    buildAuthReq email =
      PR.AuthReq
        { mobileNumber = Nothing,
          mobileCountryCode = Nothing,
          identifierType = Just SP.EMAIL,
          merchantId = req.merchantShortId,
          deviceToken = Nothing,
          notificationToken = Nothing,
          whatsappNotificationEnroll = Nothing,
          firstName = req.name,
          middleName = Nothing,
          lastName = Nothing,
          email = Just email,
          language = Nothing,
          businessEmail = Nothing,
          gender = Nothing,
          otpChannel = Nothing,
          registrationLat = req.registrationLat,
          registrationLon = req.registrationLon,
          -- The app sends False on every login without asking the rider, so only True is a choice.
          enableOtpLessRide = if req.enableOtpLessRide == Just True then Just True else Nothing,
          allowBlockedUserLogin = Nothing,
          isOperatorReq = Nothing,
          reuseToken = Nothing,
          operatorBadgeToken = Nothing,
          deviceSerialNumber = Nothing,
          vehicleType = Nothing
        }

-- | For the cross-cloud proxy: a v1 social login's city. Rider with the token's email,
-- else the default city. Token read unverified; the serving cloud verifies it.
resolveSocialLoginMerchantAndCity :: SL.SocialLoginReq -> Environment.Flow (Maybe (Id Domain.Types.Merchant.Merchant, Id DMOC.MerchantOperatingCity))
resolveSocialLoginMerchantAndCity req = do
  merchant <- CQMOC.findByShortId req.merchantShortId >>= fromMaybeM (MerchantDoesNotExist req.merchantShortId.getShortId)
  forM (CCP.readUnverifiedIdToken req.tokenId) $ \idToken -> do
    mbPerson <- maybe (pure Nothing) (PQ.findByEmailAndMerchantId merchant.id) idToken.idTokenEmail
    (merchant.id,) <$> PR.authCityOf merchant mbPerson

-- | For the cross-cloud proxy: a v2 social login's city. Linked rider, else trusted-email
-- account, else the default city. Token read unverified; the serving cloud verifies it.
-- A Truecaller login's city is its phone number's, which only Truecaller can tell.
resolveSocialLoginV2MerchantAndCity :: Maybe Text -> Maybe Text -> SL.SocialLoginV2Req -> Environment.Flow (Maybe (Id Domain.Types.Merchant.Merchant, Id DMOC.MerchantOperatingCity))
resolveSocialLoginV2MerchantAndCity mbXForwardedFor mbPackage req = case loginProofOf mbPackage req of
  Left _ -> pure Nothing
  Right (TruecallerProof loginCode) -> Truecaller.resolveMerchantAndCity mbXForwardedFor req.merchantShortId loginCode
  Right (IdTokenProof provider idToken) -> resolveIdTokenMerchantAndCity req.merchantShortId provider idToken

resolveIdTokenMerchantAndCity :: ShortId Domain.Types.Merchant.Merchant -> DPSI.SocialLoginProvider -> Text -> Environment.Flow (Maybe (Id Domain.Types.Merchant.Merchant, Id DMOC.MerchantOperatingCity))
resolveIdTokenMerchantAndCity merchantShortId provider rawIdToken = do
  merchant <- CQMOC.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  forM (CCP.readUnverifiedIdToken rawIdToken) $ \idToken -> do
    mbIdentity <- SSL.findIdentityBySubject merchant.id provider idToken.idTokenSubject
    mbPerson <- case mbIdentity of
      Just socialIdentity -> PQ.findById socialIdentity.personId
      Nothing -> SSL.findAccountByTrustedEmail merchant.id (SSL.trustedEmailOf idToken.idTokenEmail idToken.idTokenEmailVerified idToken.idTokenIsPrivateEmail)
    (merchant.id,) <$> PR.authCityOf merchant mbPerson

-- | For the cross-cloud proxy: an email login's city. Existing account: the city 'PR.auth'
-- picks (fallback merchant included); otherwise the default city.
resolveEmailAuthMerchantAndCity :: SL.EmailAuthV2Req -> Environment.Flow (Id Domain.Types.Merchant.Merchant, Id DMOC.MerchantOperatingCity)
resolveEmailAuthMerchantAndCity req = do
  merchant <- CQMOC.findByShortId req.merchantShortId >>= fromMaybeM (MerchantDoesNotExist req.merchantShortId.getShortId)
  SSL.findAccountByTrustedEmail merchant.id (Just req.email) >>= \case
    Just person -> do
      storedEmail <- maybe (pure req.email) decrypt person.email
      PR.resolveAuthMerchantAndCity (emailAuthReq req storedEmail)
    Nothing -> (merchant.id,) <$> PR.authCityOf merchant Nothing

makeSession ::
  Text ->
  Text ->
  Text ->
  Environment.Flow SR.RegistrationToken
makeSession entityId merchantId merchantOperatingCityId = do
  otp <- generateOTPCode
  rtid <- L.generateGUID
  token <- L.generateGUID
  now <- getCurrentTime
  return $
    SR.RegistrationToken
      { id = Id rtid,
        token = token,
        attempts = 3,
        authMedium = SR.EMAIL,
        authType = SR.OAUTH,
        authValueHash = otp,
        verified = True,
        authExpiry = 3,
        tokenExpiry = 356,
        entityId = entityId,
        merchantId = merchantId,
        merchantOperatingCityId = merchantOperatingCityId,
        entityType = SR.USER,
        createdAt = now,
        updatedAt = now,
        info = Nothing,
        createdViaPartnerOrgId = Nothing
      }

postSocialUpdateProfile ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    SL.SocialUpdateProfileReq ->
    Environment.Flow Kernel.Types.APISuccess.APISuccess
  )
postSocialUpdateProfile (mbPersonId, _) req = do
  personId <- maybe (throwError $ InternalError "Not Implemented for dashboard") pure mbPersonId
  person <- PQ.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  whenJust req.mobileNumber $ \mobileNumber -> do
    mobileNumberHash <- getDbHash mobileNumber
    unless ((person.mobileNumber <&> (.hash)) == Just mobileNumberHash) $
      throwError $ InvalidRequest "Mobile number can only be changed through OTP verification"
  let updatedPerson =
        person
          { SP.firstName = req.firstName <|> person.firstName,
            SP.lastName = req.lastName <|> person.lastName
          }
  PQ.updateByPrimaryKey updatedPerson
  pure Kernel.Types.APISuccess.Success

-- | What a v2 login proves itself with. An id token names a social account, which is linked to
-- a rider. A Truecaller code names a phone number, which is the rider's own; its @nonce@ is the
-- PKCE code verifier.
data LoginProof
  = IdTokenProof DPSI.SocialLoginProvider Text
  | TruecallerProof Truecaller.LoginCode

loginProofOf :: Maybe Text -> SL.SocialLoginV2Req -> Either GenericError LoginProof
loginProofOf mbPackage req = case req.oauthProvider of
  SL.Google -> Right $ IdTokenProof DPSI.GOOGLE req.tokenId
  SL.IOS -> Right $ IdTokenProof DPSI.APPLE req.tokenId
  SL.Truecaller -> case req.nonce of
    Just codeVerifier -> Right . TruecallerProof $ Truecaller.LoginCode {authorizationCode = req.tokenId, codeVerifier, mbPackage}
    Nothing -> Left $ InvalidRequest "nonce (the code verifier) is required for Truecaller login"

postSocialLoginV2 :: Maybe Text -> Maybe Text -> SL.SocialLoginV2Req -> Environment.Flow SL.SocialLoginV2Res
postSocialLoginV2 mbXForwardedFor mbPackage req =
  either throwError pure (loginProofOf mbPackage req) >>= \case
    IdTokenProof provider idToken -> loginWithIdToken mbPackage req provider idToken
    TruecallerProof loginCode -> Truecaller.findOrCreateRider mbXForwardedFor req.merchantShortId loginCode >>= loggedInWith mbPackage req "TRUECALLER"

loginWithIdToken :: Maybe Text -> SL.SocialLoginV2Req -> DPSI.SocialLoginProvider -> Text -> Environment.Flow SL.SocialLoginV2Res
loginWithIdToken mbPackage req provider idToken = do
  merchant <- CQMOC.findByShortId req.merchantShortId >>= fromMaybeM (MerchantDoesNotExist req.merchantShortId.getShortId)
  verifiedLogin <- SSL.verifySocialToken provider req.nonce req.authorizationCode idToken
  now <- getCurrentTime
  mbIdentity <- SSL.findIdentity merchant.id verifiedLogin
  case mbIdentity of
    Just socialIdentity | socialIdentity.validTill > now -> do
      person <- PQ.findById socialIdentity.personId >>= fromMaybeM (PersonDoesNotExist socialIdentity.personId.getId)
      SSL.recordLogin socialIdentity verifiedLogin
      loggedInWith mbPackage req (providerLabel provider) person
    _ -> do
      mbPerson <- if isJust mbIdentity then pure Nothing else SSL.findAccountByTrustedEmail merchant.id (SSL.trustedEmail verifiedLogin)
      case mbPerson of
        Just person -> do
          void $ SSL.linkIdentity person verifiedLogin
          loggedInWith mbPackage req (providerLabel provider) person
        Nothing -> linkRequired <$> SSL.storePendingLink merchant.id verifiedLogin

-- | Kept in the login's @registration_token.info@, so logins can be counted per provider.
providerLabel :: DPSI.SocialLoginProvider -> Text
providerLabel = show

-- | Ends the rider's other sessions and starts a new one. A blocked rider gets a session too, so
-- the app can tell them they are blocked.
loggedInWith :: Maybe Text -> SL.SocialLoginV2Req -> Text -> SP.Person -> Environment.Flow SL.SocialLoginV2Res
loggedInWith mbPackage req provider person = do
  when (isJust mbPackage && person.clientId /= mbPackage) $ PQ.updateClientId mbPackage person.id
  PR.cleanCachedTokens person.id
  QR.deleteByPersonId person.id
  DOpenMeter.autoEndRunningRides person.id
  whenJust req.deviceToken $ \deviceToken ->
    unless (T.null deviceToken) $ do
      -- Blocking a blocked rider again would turn a temporary block into a permanent one.
      unless person.blocked $ PR.blockIfDeviceBlocked person (Just deviceToken)
      PQ.updateDeviceToken (Just deviceToken) person.id
      refreshLiveTokens person (Just deviceToken) Nothing
  token <- makeOAuthSession person.id.getId person.merchantId.getId person.merchantOperatingCityId.getId
  QR.create token {SR.info = Just provider}
  pure SL.SocialLoginV2Res {status = SL.LOGGED_IN, token = Just token.token, linkToken = Nothing}

linkRequired :: Text -> SL.SocialLoginV2Res
linkRequired linkToken = SL.SocialLoginV2Res {status = SL.LINK_REQUIRED, token = Nothing, linkToken = Just linkToken}

makeOAuthSession :: Text -> Text -> Text -> Environment.Flow SR.RegistrationToken
makeOAuthSession entityId merchantId merchantOperatingCityId = do
  sessionCfg <- asks (.smsCfg.sessionConfig)
  session <- makeSession entityId merchantId merchantOperatingCityId
  pure session {SR.attempts = sessionCfg.attempts, SR.authExpiry = sessionCfg.authExpiry, SR.tokenExpiry = sessionCfg.tokenExpiry}

data PendingEmailAuth = PendingEmailAuth
  { pendingMerchantId :: Id Domain.Types.Merchant.Merchant,
    pendingEmail :: Text,
    pendingOtpHash :: DbHash,
    pendingMaxAttempts :: Int
  }
  deriving (Generic, ToJSON, FromJSON)

pendingEmailAuthKey :: Text -> Text
pendingEmailAuthKey authId = "SocialLogin:PendingEmailAuth:" <> authId

pendingEmailAuthAttemptsKey :: Text -> Text
pendingEmailAuthAttemptsKey authId = "SocialLogin:PendingEmailAuthAttempts:" <> authId

postAuthEmailV2 :: Maybe Text -> SL.EmailAuthV2Req -> Environment.Flow SL.EmailAuthV2Res
postAuthEmailV2 mbXForwardedFor req = do
  unless (SSL.isWellFormedEmail req.email) $ throwError InvalidEmailAddress
  merchant <- CQMOC.findByShortId req.merchantShortId >>= fromMaybeM (MerchantDoesNotExist req.merchantShortId.getShortId)
  emailHash <- getDbHash (SSL.normalizeEmail req.email)
  checkSlidingWindowLimit ("SocialLogin:EmailAuthHits:" <> merchant.id.getId <> ":" <> show emailHash)
  SSL.findAccountByTrustedEmail merchant.id (Just req.email) >>= \case
    Just person -> do
      storedEmail <- maybe (pure req.email) decrypt person.email
      authRes <- PR.auth (emailAuthReq req storedEmail) Nothing Nothing Nothing Nothing Nothing mbXForwardedFor Nothing Nothing Nothing
      pure SL.EmailAuthV2Res {authId = authRes.authId.getId, attempts = authRes.attempts}
    Nothing -> do
      mbClientIP <- PR.extractClientIP mbXForwardedFor
      whenJust mbClientIP $ \clientIP -> do
        ipBlocked <- SMC.isIPBlocked clientIP
        when ipBlocked $ throwError IpHitsLimitExceeded
      merchantOpCity <- CQMerchantOpCity.findByMerchantIdAndCity merchant.id merchant.defaultCity >>= fromMaybeM (MerchantOperatingCityNotFound $ show merchant.defaultCity)
      riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist merchantOpCity.id.getId)
      merchantConfigs <- getConfig (MerchantConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing
      whenJust mbClientIP $ \clientIP -> fork "Email Auth IP Fraud Check" $ do
        SMC.updateCustomerAuthCountersByIP clientIP merchantConfigs
        (isFraudDetected, mbMerchantConfigId) <- SMC.checkAuthFraudByIP merchantConfigs clientIP
        when isFraudDetected $
          whenJust mbMerchantConfigId $ \mcId ->
            SMC.blockCustomerByIP clientIP (Just mcId) riderConfig.blockedUntilInMins
      unless (req.email `elem` merchant.fakeOtpEmails) $
        SSL.enforceEmailOtpLimit merchantConfigs req.email
      smsCfg <- asks (.smsCfg)
      let sessionCfg = smsCfg.sessionConfig
      authId <- generateGUID
      let mbFakeOtp = if req.email `elem` merchant.fakeOtpEmails then Just "7891" else show <$> smsCfg.useFakeSms
      otp <- maybe generateOTPCode pure mbFakeOtp
      otpHash <- getDbHash otp
      Redis.setExp (pendingEmailAuthKey authId) PendingEmailAuth {pendingMerchantId = merchant.id, pendingEmail = req.email, pendingOtpHash = otpHash, pendingMaxAttempts = sessionCfg.attempts} (sessionCfg.authExpiry * 60)
      when (isNothing mbFakeOtp) $
        SOTP.sendOTP SOTP.EMAIL otp (Id authId) merchant.id merchantOpCity.id Nothing Nothing Nothing (Just req.email) riderConfig.emailOtpConfig riderConfig.smsOtpAllowedCountryCodes Nothing
      pure SL.EmailAuthV2Res {authId, attempts = sessionCfg.attempts}

emailAuthReq :: SL.EmailAuthV2Req -> Text -> PR.AuthReq
emailAuthReq req authEmail =
  PR.AuthReq
    { mobileNumber = Nothing,
      mobileCountryCode = Nothing,
      identifierType = Just SP.EMAIL,
      merchantId = req.merchantShortId,
      deviceToken = Nothing,
      notificationToken = Nothing,
      whatsappNotificationEnroll = Nothing,
      firstName = Nothing,
      middleName = Nothing,
      lastName = Nothing,
      email = Just authEmail,
      language = Nothing,
      businessEmail = Nothing,
      gender = Nothing,
      otpChannel = Nothing,
      registrationLat = Nothing,
      registrationLon = Nothing,
      enableOtpLessRide = Nothing,
      allowBlockedUserLogin = Just True,
      isOperatorReq = Nothing,
      reuseToken = Nothing,
      operatorBadgeToken = Nothing,
      deviceSerialNumber = Nothing,
      vehicleType = Nothing
    }

postAuthEmailVerifyV2 :: Text -> Maybe Text -> SL.EmailAuthVerifyV2Req -> Environment.Flow SL.SocialLoginV2Res
postAuthEmailVerifyV2 authId mbPackage req =
  Redis.safeGet (pendingEmailAuthKey authId) >>= \case
    Just (pending :: PendingEmailAuth) -> do
      sessionCfg <- asks (.smsCfg.sessionConfig)
      attemptsUsed <- Redis.incr Redis.ApproxCounter (pendingEmailAuthAttemptsKey authId)
      when (attemptsUsed == 1) $ Redis.expire (pendingEmailAuthAttemptsKey authId) (sessionCfg.authExpiry * 60)
      when (attemptsUsed > fromIntegral pending.pendingMaxAttempts) $ throwError (AuthBlocked "Too many incorrect attempts")
      otpHash <- getDbHash req.otp
      unless (otpHash == pending.pendingOtpHash) $ throwError InvalidAuthData
      Redis.del (pendingEmailAuthKey authId)
      linkRequired <$> SSL.storePendingEmailLink pending.pendingMerchantId pending.pendingEmail
    Nothing -> do
      verifyRes <-
        PR.verify
          (Id authId)
          PR.AuthVerifyReq
            { otp = req.otp,
              deviceToken = req.deviceToken,
              whatsappNotificationEnroll = Nothing,
              userPasswordString = Nothing,
              commsConsent = Nothing,
              socialLinkToken = Nothing
            }
          mbPackage
          Nothing
      pure SL.SocialLoginV2Res {status = SL.LOGGED_IN, token = Just verifyRes.token, linkToken = Nothing}

postSocialLink ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    SL.SocialLinkReq ->
    Environment.Flow Kernel.Types.APISuccess.APISuccess
  )
postSocialLink (mbPersonId, _) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  person <- PQ.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  provider <- linkableProviderOf req.oauthProvider
  verifiedLogin <- SSL.verifySocialToken provider req.nonce req.authorizationCode req.tokenId
  void $ SSL.linkIdentity person verifiedLogin
  pure Kernel.Types.APISuccess.Success

postSocialUnlink ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    SL.SocialUnlinkReq ->
    Environment.Flow Kernel.Types.APISuccess.APISuccess
  )
postSocialUnlink (mbPersonId, _) req = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  linkableProviderOf req.oauthProvider >>= SSL.unlinkProvider personId
  pure Kernel.Types.APISuccess.Success

getSocialLinkedAccounts ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Environment.Flow SL.LinkedSocialAccountsRes
  )
getSocialLinkedAccounts (mbPersonId, _) = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  identities <- QPSI.findAllByPersonId personId
  accounts <-
    forM identities $ \socialIdentity -> do
      email <- mapM decrypt socialIdentity.email
      pure SL.LinkedSocialAccount {oauthProvider = SSL.toApiProvider socialIdentity.provider, email, isPrivateEmail = socialIdentity.isPrivateEmail, validTill = socialIdentity.validTill}
  pure SL.LinkedSocialAccountsRes {accounts}
