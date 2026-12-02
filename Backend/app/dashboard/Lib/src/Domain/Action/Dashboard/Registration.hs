{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# OPTIONS_GHC -Wwarn=x-partial #-}

module Domain.Action.Dashboard.Registration where

import qualified Data.HashMap.Strict as HM
import Data.List (groupBy, sort, sortOn)
import qualified Data.Text as T
import qualified Domain.Action.Dashboard.Person as DP
import qualified Domain.Types.DashboardActionType as DashAuth
import qualified Domain.Types.Entity as Entity
import qualified Domain.Types.EntityAccess as Fields
import qualified Domain.Types.Merchant as DMerchant
import qualified Domain.Types.MerchantAccess as DAccess
import Domain.Types.Person as DP
import qualified Domain.Types.Person.Type as PT
import qualified Domain.Types.RegistrationToken as DR
import Domain.Types.Role as DRole
import qualified Domain.Types.ServerName as DTServer
import qualified Domain.Types.Transaction as DT
import qualified EulerHS.Language as L
import Kernel.Beam.Functions as B
import Kernel.External.Encryption (DbHash, decrypt, encrypt, getDbHash)
import qualified Kernel.External.Encryption as Fields
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess (APISuccess (Success))
import qualified Kernel.Types.Beckn.City as City
import Kernel.Types.Common hiding (id)
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Types.Predicate
import Kernel.Types.SlidingWindowLimiter
import Kernel.Utils.Common
import qualified Kernel.Utils.Predicates as P
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions)
import Kernel.Utils.Validation
import qualified SharedLogic.Transaction as STransaction
import Storage.Beam.BeamFlow
import qualified Storage.Queries.Entity as QEntity
import qualified Storage.Queries.EntityAccess as QEntityAccess
import qualified Storage.Queries.Merchant as QMerchant
import qualified Storage.Queries.MerchantAccess as QAccess
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.RegistrationToken as QR
import qualified Storage.Queries.Role as QRole
import qualified Storage.Queries.Transaction as QT
import Tools.Auth.Capability (isSuperAdmin)
import qualified Tools.Auth.Common as Auth
import Tools.Auth.Dashboard
import Tools.Auth.Merchant
import Tools.Error
import qualified Tools.InternalClient as InternalClient
import qualified Tools.Utils as Utils

data LoginReq = LoginReq
  { email :: Maybe Text,
    mobileNumber :: Maybe Text,
    mobileCountryCode :: Maybe Text,
    password :: Maybe Text,
    tokenNo :: Maybe Text,
    otp :: Maybe Text
  }
  deriving (Show, Generic, FromJSON, ToJSON, ToSchema)

data VerifyMobileOtpReq = VerifyMobileOtpReq
  { requestId :: Text,
    otp :: Text
  }
  deriving (Show, Generic, FromJSON, ToJSON, ToSchema)

-- otpHash, not plaintext: unlike Pending2FASetupData, nothing else stands between a leaked tokenNo and a session.
data PendingMobileOtpLogin = PendingMobileOtpLogin
  { personId :: Id DP.Person,
    otpHash :: DbHash
  }
  deriving (Show, Generic, FromJSON, ToJSON)

data Initiate2FASetupReq = Initiate2FASetupReq
  { email :: Maybe Text,
    password :: Maybe Text,
    merchantId :: Maybe (ShortId DMerchant.Merchant), -- Optional when token is provided
    city :: Maybe City.City,
    otp :: Maybe Text, -- Existing authenticator TOTP for re-setup (skip phone OTP)
    token :: Maybe Text -- Auth token for logged-in users (e.g., during merchant switch)
  }
  deriving (Show, Generic, FromJSON, ToJSON, ToSchema)

newtype Enable2FARes = Enable2FARes
  { qrcode :: Text
  }
  deriving (Show, Generic, FromJSON, ToJSON, ToSchema)

data Initiate2FASetupRes = Initiate2FASetupRes
  { requestId :: Maybe Text, -- Present when phone OTP flow is initiated
    qrcode :: Maybe Text, -- Present when TOTP verified and new QR code generated
    message :: Text
  }
  deriving (Show, Generic, FromJSON, ToJSON, ToSchema)

data Verify2FASetupReq = Verify2FASetupReq
  { requestId :: Text,
    otp :: Text
  }
  deriving (Show, Generic, FromJSON, ToJSON, ToSchema)

-- Stored in Redis for pending 2FA setup requests
data Pending2FASetupData = Pending2FASetupData
  { personId :: Id DP.Person,
    merchantId :: Id DMerchant.Merchant,
    merchantShortId :: ShortId DMerchant.Merchant,
    city :: City.City,
    otp :: Text,
    email :: Text
  }
  deriving (Show, Generic, FromJSON, ToJSON)

-- The trailing Maybe fields keep the legacy email+password wire shape additive; tokenNo login
-- populates them for the PT welcome screen. entityName is deprecated in favour of entityShortIds
-- but stays on the wire so a frontend can be released after the backend.
data LoginRes = LoginRes
  { authToken :: Text,
    is2faMandatory :: Bool,
    is2faEnabled :: Bool,
    message :: Text,
    city :: City.City,
    merchantId :: ShortId DMerchant.Merchant,
    enforcementDeadline :: Maybe UTCTime,
    role :: Maybe Text,
    firstName :: Maybe Text,
    lastName :: Maybe Text,
    entityName :: Maybe Text,
    entityShortIds :: [ShortId Entity.Entity],
    -- | authToken is empty until verifyMobileOtp succeeds; False/Nothing elsewhere.
    otpVerificationRequired :: Bool,
    otpRequestId :: Maybe Text
  }
  deriving (Show, Generic, FromJSON, ToJSON, ToSchema)

data TwoFaStatusRes = TwoFaStatusRes
  { is2faRequired :: Bool,
    is2faEnabled :: Bool,
    is2faExempt :: Bool,
    enforcementDeadline :: Maybe UTCTime,
    daysRemaining :: Maybe Int,
    mustEnrollNow :: Bool
  }
  deriving (Show, Generic, FromJSON, ToJSON, ToSchema)

data SwitchMerchantAndCityReq = SwitchMerchantAndCityReq
  { merchantId :: ShortId DMerchant.Merchant,
    city :: City.City,
    otp :: Maybe Text
  }
  deriving (Show, Generic, FromJSON, ToJSON, ToSchema)

data SwitchMerchantReq = SwitchMerchantReq
  { merchantId :: ShortId DMerchant.Merchant,
    otp :: Maybe Text
  }
  deriving (Show, Generic, FromJSON, ToJSON, ToSchema)

newtype LogoutRes = LogoutRes {message :: Text}
  deriving (Show, Generic, FromJSON, ToJSON, ToSchema)

data FleetRegisterReq = FleetRegisterReq
  { firstName :: Text,
    lastName :: Text,
    mobileNumber :: Text,
    mobileCountryCode :: Text,
    merchantId :: ShortId DMerchant.Merchant,
    fleetType :: Maybe FleetType,
    city :: Maybe City.City,
    email :: Maybe Text
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data FleetType = RENTAL_FLEET | NORMAL_FLEET | BUSINESS_FLEET | BOAT_FLEET
  deriving (Generic, ToJSON, FromJSON, ToSchema)

login ::
  ( BeamFlow m r,
    Redis.HedisFlow m r,
    MonadFlow m,
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text],
    HasFlowEnv m r '["dataServers" ::: [DTServer.DataServer]],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["loginRateLimitOptions" ::: APIRateLimitOptions],
    HasFlowEnv m r '["passwordExpiryDays" ::: Maybe Int],
    HasFlowEnv m r '["is2faMandatory" ::: Bool],
    HasFlowEnv m r '["twoFaEnforcementDeadline" ::: Maybe UTCTime],
    HasFlowEnv m r '["totpStepSize" ::: Maybe Int],
    HasFlowEnv m r '["totpClockSkew" ::: Maybe Int],
    HasFlowEnv m r '["mobileOtpLoginTTLInSecs" ::: Maybe Int],
    EncFlow m r
  ) =>
  LoginReq ->
  m LoginRes
login rawReq = do
  let LoginReq {..} = sanitizeLoginReq rawReq
  case (mobileNumber, mobileCountryCode, tokenNo, email, password) of
    -- tokenNo branch keeps the error generic so callers can't tell
    -- "phone not registered" from "wrong token".
    (Just mob, Just cc, Just tkn, _, _) -> do
      rateLimitOpts <- asks (.loginRateLimitOptions)
      checkSlidingWindowLimitWithOptions (makeMobileHitsCountKey cc mob) rateLimitOpts
      tokenDbHash <- getDbHash tkn
      mbPerson <- QP.findByMobileNumber mob cc
      person <- case mbPerson of
        -- Defense in depth: require DASHBOARD_USER tier so a mistakenly-set
        -- tokenNo on any admin never becomes a login credential.
        Just p
          | (p.tokenNo <&> (.hash)) == Just tokenDbHash,
            p.dashboardAccessType == Just DRole.DASHBOARD_USER ->
            pure p
        _ -> throwError (InvalidRequest "Invalid mobile number or token")
      twoFaRequired <- is2FARequired person
      -- 2FA required means authenticator-only, no SMS branch at all: enroll and use the TOTP code.
      if twoFaRequired
        then finishLogin person otp
        else initiateMobileOtpLogin person
    (_, _, _, Just em, Just pwd) -> do
      loginRateLimitOptions <- asks (.loginRateLimitOptions)
      checkSlidingWindowLimitWithOptions (DP.makeEmailHitsCountKey (Just em)) loginRateLimitOptions
      p <- QP.findByEmailAndPassword em pwd >>= fromMaybeM (PersonDoesNotExist em)
      Auth.checkForcedPasswordChange p
      Auth.checkPasswordExpiry p
      finishLogin p otp
    _ ->
      throwError $
        InvalidRequest "Provide email+password, or mobileNumber+mobileCountryCode+tokenNo"

-- | Verifies the OTP 'login' sent, then runs the same 'finishLogin' tail as any other path.
verifyMobileOtpLogin ::
  ( BeamFlow m r,
    Redis.HedisFlow m r,
    MonadFlow m,
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text],
    HasFlowEnv m r '["is2faMandatory" ::: Bool],
    HasFlowEnv m r '["twoFaEnforcementDeadline" ::: Maybe UTCTime],
    HasFlowEnv m r '["totpStepSize" ::: Maybe Int],
    HasFlowEnv m r '["totpClockSkew" ::: Maybe Int],
    HasFlowEnv m r '["mobileOtpLoginMaxVerifyAttempts" ::: Maybe Int],
    HasFlowEnv m r '["mobileOtpLoginVerifyFailureWindowInSecs" ::: Maybe Int],
    HasFlowEnv m r '["mobileOtpLoginVerifyLockoutInSecs" ::: Maybe Int],
    EncFlow m r
  ) =>
  VerifyMobileOtpReq ->
  m LoginRes
verifyMobileOtpLogin req = do
  let pendingKey = makeMobileOtpLoginKey req.requestId
  pendingData <- Redis.get @PendingMobileOtpLogin pendingKey >>= fromMaybeM (InvalidRequest "OTP request expired or not found")
  maxAttempts <- fromMaybe mobileOtpVerifyMaxFailures <$> asks (.mobileOtpLoginMaxVerifyAttempts)
  failureWindowSecs <- fromMaybe mobileOtpVerifyFailureWindowSecs <$> asks (.mobileOtpLoginVerifyFailureWindowInSecs)
  lockoutSecs <- fromMaybe mobileOtpVerifyLockoutSecs <$> asks (.mobileOtpLoginVerifyLockoutInSecs)
  let failKey = makeMobileOtpVerifyFailKey pendingData.personId
      lockKey = makeMobileOtpVerifyLockKey pendingData.personId
  locked <- Redis.get @Bool lockKey
  when (locked == Just True) $
    throwError (InvalidRequest "Too many failed attempts. Try again in a few minutes.")
  -- Claim an attempt slot atomically before comparing, so a burst of concurrent guesses (right or wrong) can't exceed the budget.
  attemptNo <- Redis.incr failKey
  when (attemptNo == 1) $ Redis.expire failKey failureWindowSecs
  when (attemptNo > fromIntegral maxAttempts) $ do
    Redis.setExp lockKey True lockoutSecs
    Redis.del failKey
    Redis.del pendingKey
    throwError (InvalidRequest "Too many failed attempts. Try again in a few minutes.")
  otpHash <- getDbHash req.otp
  unless (otpHash == pendingData.otpHash) $
    throwError (InvalidRequest "Invalid OTP")
  -- A correct guess alone can't complete login twice: claim completion atomically before finishLogin runs.
  claimed <- Redis.setNxExpire (makeMobileOtpCompleteClaimKey req.requestId) mobileOtpCompleteClaimTTLSecs True
  unless claimed $ throwError (InvalidRequest "This OTP is already being verified")
  Redis.del failKey
  person <- QP.findById pendingData.personId >>= fromMaybeM (PersonNotFound pendingData.personId.getId)
  -- No TOTP here: 'login' only reaches this flow for a person without enforced 2FA already.
  loginRes <- finishLogin person Nothing
  if not (T.null loginRes.authToken)
    then Redis.del pendingKey
    else Redis.del (makeMobileOtpCompleteClaimKey req.requestId) -- release so a transient failure can retry without a new SMS
  pure loginRes

-- | Shared tail of every successful-credential login path.
finishLogin ::
  ( BeamFlow m r,
    Redis.HedisFlow m r,
    MonadFlow m,
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text],
    HasFlowEnv m r '["is2faMandatory" ::: Bool],
    HasFlowEnv m r '["twoFaEnforcementDeadline" ::: Maybe UTCTime],
    HasFlowEnv m r '["totpStepSize" ::: Maybe Int],
    HasFlowEnv m r '["totpClockSkew" ::: Maybe Int],
    EncFlow m r
  ) =>
  DP.Person ->
  Maybe Text ->
  m LoginRes
finishLogin person otp = do
  (merchant', city') <- resolveMerchantAndCity person.id
  loginRes <- generateLoginRes person merchant' otp city'
  when (not $ T.null loginRes.authToken) $ do
    buildAndCreateAuthTransaction DT.DashboardUserLogin person merchant'
  pure loginRes

-- | A person's merchant comes from their merchant_access grants, not person.merchantId (home
-- merchant is Maybe and can be unset, e.g. for migrated rows) -- shared so every login path agrees.
resolveMerchantAndCity :: BeamFlow m r => Id DP.Person -> m (DMerchant.Merchant, City.City)
resolveMerchantAndCity personId = do
  merchantAccessList <- B.runInReplica $ QAccess.findAllMerchantAccessByPersonId personId
  case merchantAccessList of
    [] -> throwError (InvalidRequest "No access to any merchant")
    merchantAccessList' -> do
      let sortedMerchantAccessList = sortOn DAccess.merchantShortId merchantAccessList'
      let groupedByMerchant = groupBy ((==) `on` DAccess.merchantShortId) sortedMerchantAccessList
      let merchantIds = map DAccess.merchantShortId $ map head groupedByMerchant
      merchants <- QMerchant.findAllByShortIds merchantIds
      let enabledMerchants = filter (\merchant -> merchant.enabled == Just True) merchants
      case enabledMerchants of
        [] -> throwError (InvalidRequest "Account deactivated. Please check with Admin")
        _ -> do
          let merchant = head enabledMerchants
              merchantWithCityList = map (.operatingCity) $ filter (\ma -> ma.merchantId == merchant.id) merchantAccessList'
              defaultCityPresent = elem merchant.defaultOperatingCity merchantWithCityList
              city' = if defaultCityPresent then merchant.defaultOperatingCity else head merchantWithCityList
          pure (merchant, city')

-- | Sends the login OTP and returns a pending LoginRes; no token issued yet.
initiateMobileOtpLogin ::
  ( BeamFlow m r,
    Redis.HedisFlow m r,
    MonadFlow m,
    HasFlowEnv m r '["dataServers" ::: [DTServer.DataServer]],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["mobileOtpLoginTTLInSecs" ::: Maybe Int],
    EncFlow m r
  ) =>
  DP.Person ->
  m LoginRes
initiateMobileOtpLogin person = do
  locked <- Redis.get @Bool (makeMobileOtpVerifyLockKey person.id)
  when (locked == Just True) $
    throwError (InvalidRequest "Too many failed attempts. Try again in a few minutes.")
  (merchant, city) <- resolveMerchantAndCity person.id
  mobile <- decrypt person.mobileNumber
  let sendSMSReq =
        InternalClient.SendSMSReq
          { phoneNumber = person.mobileCountryCode <> mobile,
            messageKey = "SEND_DASHBOARD_LOGIN_OTP",
            templateVars = mempty,
            isOtp = Just True
          }
      -- Same BAP-vs-BPP routing as the email OTP in initiate2FASetup: `_PARTNER` is the driver-app's own suffix.
      callInternalSendSMS =
        if "_PARTNER" `T.isSuffixOf` getShortId merchant.shortId
          then InternalClient.callBPPInternalSendSMS
          else InternalClient.callBAPInternalSendSMS
  smsRes <- callInternalSendSMS (getShortId merchant.shortId) city sendSMSReq
  otpCode <- smsRes.otp & fromMaybeM (InternalError "OTP not returned from internal SMS service")
  otpHash <- getDbHash otpCode
  reqId <- generateGUID
  envOtpTTL <- asks (.mobileOtpLoginTTLInSecs)
  let otpTTL = fromMaybe 300 envOtpTTL
  Redis.setExp (makeMobileOtpLoginKey reqId) (PendingMobileOtpLogin {personId = person.id, otpHash}) otpTTL
  logInfo $ "Dashboard mobile-OTP login sent for person: " <> person.id.getId
  pure
    LoginRes
      { authToken = "",
        is2faMandatory = False,
        is2faEnabled = person.is2faEnabled,
        message = "OTP sent to registered mobile number",
        city = city,
        merchantId = merchant.shortId,
        enforcementDeadline = Nothing,
        role = Nothing,
        firstName = Nothing,
        lastName = Nothing,
        entityName = Nothing,
        entityShortIds = [],
        otpVerificationRequired = True,
        otpRequestId = Just reqId
      }

makeMobileOtpLoginKey :: Text -> Text
makeMobileOtpLoginKey requestId = "Dashboard:MobileOtpLogin:Pending:" <> requestId

-- Defaults when the dhall config below is unset. Keyed by person, not requestId -- otherwise a fresh OTP send resets the attacker's guess budget for free.
mobileOtpVerifyMaxFailures :: Int
mobileOtpVerifyMaxFailures = 5

mobileOtpVerifyFailureWindowSecs :: Int
mobileOtpVerifyFailureWindowSecs = 300

mobileOtpVerifyLockoutSecs :: Int
mobileOtpVerifyLockoutSecs = 900

makeMobileOtpVerifyFailKey :: Id DP.Person -> Text
makeMobileOtpVerifyFailKey personId = "Dashboard:MobileOtpLogin:Verify:Fail:" <> personId.getId

makeMobileOtpVerifyLockKey :: Id DP.Person -> Text
makeMobileOtpVerifyLockKey personId = "Dashboard:MobileOtpLogin:Verify:Lock:" <> personId.getId

-- Bounds how long a completion claim can block a retry if finishLogin hard-throws; not a security knob, so hardcoded.
mobileOtpCompleteClaimTTLSecs :: Int
mobileOtpCompleteClaimTTLSecs = 60

makeMobileOtpCompleteClaimKey :: Text -> Text
makeMobileOtpCompleteClaimKey requestId = "Dashboard:MobileOtpLogin:Complete:" <> requestId

makeMobileHitsCountKey :: Text -> Text -> Text
makeMobileHitsCountKey cc mobile = "MobileTokenLogin:" <> cc <> ":" <> mobile <> ":hitsCount"

-- Trims every field and collapses Just "" to Nothing so blank submissions
-- don't slip into the lookup branches with empty credentials.
sanitizeLoginReq :: LoginReq -> LoginReq
sanitizeLoginReq r =
  LoginReq
    { email = nonBlank r.email,
      mobileNumber = nonBlank r.mobileNumber,
      mobileCountryCode = nonBlank r.mobileCountryCode,
      password = nonBlank r.password,
      tokenNo = nonBlank r.tokenNo,
      otp = nonBlank r.otp
    }
  where
    nonBlank = (>>= \v -> let s = T.strip v in if T.null s then Nothing else Just s)

-- Merchant / city switching happens post-authentication (the request carries
-- a valid TokenInfo). We do NOT re-check 2FA here — the user already passed
-- the TOTP gate at login. Re-prompting on every switch is friction without
-- adding meaningful security (the token itself is the auth proof).
switchMerchant ::
  ( BeamFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text],
    HasFlowEnv m r '["dataServers" ::: [DTServer.DataServer]],
    HasFlowEnv m r '["is2faMandatory" ::: Bool],
    HasFlowEnv m r '["twoFaEnforcementDeadline" ::: Maybe UTCTime],
    EncFlow m r
  ) =>
  TokenInfo ->
  SwitchMerchantReq ->
  m LoginRes
switchMerchant authToken req = do
  merchant <- QMerchant.findByShortId req.merchantId >>= fromMaybeM (MerchantDoesNotExist req.merchantId.getShortId)
  merchantServerAccessCheck merchant
  person <- QP.findById authToken.personId >>= fromMaybeM (PersonDoesNotExist authToken.personId.getId)
  generateLoginResWithoutOtp person merchant merchant.defaultOperatingCity

switchMerchantAndCity ::
  ( BeamFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text],
    HasFlowEnv m r '["dataServers" ::: [DTServer.DataServer]],
    HasFlowEnv m r '["is2faMandatory" ::: Bool],
    HasFlowEnv m r '["twoFaEnforcementDeadline" ::: Maybe UTCTime],
    EncFlow m r
  ) =>
  TokenInfo ->
  SwitchMerchantAndCityReq ->
  m LoginRes
switchMerchantAndCity authToken req = do
  merchant <- QMerchant.findByShortId req.merchantId >>= fromMaybeM (MerchantDoesNotExist req.merchantId.getShortId)
  merchantServerAccessCheck merchant
  person <- QP.findById authToken.personId >>= fromMaybeM (PersonDoesNotExist authToken.personId.getId)
  generateLoginResWithoutOtp person merchant req.city

generateLoginRes ::
  ( BeamFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text],
    HasFlowEnv m r '["is2faMandatory" ::: Bool],
    HasFlowEnv m r '["twoFaEnforcementDeadline" ::: Maybe UTCTime],
    HasFlowEnv m r '["totpStepSize" ::: Maybe Int],
    HasFlowEnv m r '["totpClockSkew" ::: Maybe Int],
    EncFlow m r
  ) =>
  DP.Person ->
  DMerchant.Merchant ->
  Maybe Text ->
  City.City ->
  m LoginRes
generateLoginRes person merchant otp city = do
  _merchantAccess <- QAccess.findByPersonIdAndMerchantIdAndCity person.id merchant.id city >>= fromMaybeM AccessDenied
  twoFaRequired <- is2FARequired person
  deadline <- asks (.twoFaEnforcementDeadline)
  (isToken, msg) <- check2FA person twoFaRequired otp
  token <-
    if isToken
      then generateToken False person.id
      else pure ""
  (mbRoleName, personEntities) <- lookupRoleAndEntities person merchant.id
  pure
    LoginRes
      { authToken = token,
        is2faMandatory = twoFaRequired,
        is2faEnabled = person.is2faEnabled,
        message = msg,
        city = city,
        merchantId = merchant.shortId,
        enforcementDeadline = deadline,
        role = mbRoleName,
        firstName = Just person.firstName,
        lastName = Just person.lastName,
        entityName = listToMaybe personEntities <&> (.entityName),
        entityShortIds = personEntities <&> (.entityShortId),
        otpVerificationRequired = False,
        otpRequestId = Nothing
      }

generateLoginResWithoutOtp ::
  ( BeamFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text],
    HasFlowEnv m r '["is2faMandatory" ::: Bool],
    HasFlowEnv m r '["twoFaEnforcementDeadline" ::: Maybe UTCTime],
    EncFlow m r
  ) =>
  DP.Person ->
  DMerchant.Merchant ->
  City.City ->
  m LoginRes
generateLoginResWithoutOtp person merchant city = do
  _merchantAccess <- QAccess.findByPersonIdAndMerchantIdAndCity person.id merchant.id city >>= fromMaybeM AccessDenied
  token <- generateToken False person.id
  twoFaRequired <- is2FARequired person
  deadline <- asks (.twoFaEnforcementDeadline)
  (mbRoleName, personEntities) <- lookupRoleAndEntities person merchant.id
  pure
    LoginRes
      { authToken = token,
        is2faMandatory = twoFaRequired,
        is2faEnabled = person.is2faEnabled,
        message = "Logged in successfully",
        city = city,
        merchantId = merchant.shortId,
        enforcementDeadline = deadline,
        role = mbRoleName,
        firstName = Just person.firstName,
        lastName = Just person.lastName,
        entityName = listToMaybe personEntities <&> (.entityName),
        entityShortIds = personEntities <&> (.entityShortId),
        otpVerificationRequired = False,
        otpRequestId = Nothing
      }

-- Best-effort: a missing Role or Entity does not fail the login.
-- Merchant-scoped: a person may hold depots under several merchants, and a session for one
-- must never surface another merchant's grants.
lookupRoleAndEntities :: BeamFlow m r => DP.Person -> Id DMerchant.Merchant -> m (Maybe Text, [Entity.Entity])
lookupRoleAndEntities person merchantId = do
  mbRole <- QRole.findById person.roleId
  entityGrants <- QEntityAccess.findAllByPersonIdsAndMerchantId [person.id] merchantId
  let grantedEntityIds = entityGrants <&> (.entityId)
  personEntities <- QEntity.findAllByIdsOrdered grantedEntityIds
  let missingEntityIds = filter (`notElem` (personEntities <&> (.id))) grantedEntityIds
  unless (null missingEntityIds) $
    logError $
      "Dangling entity grants for person " <> person.id.getId <> ": "
        <> T.intercalate ", " (missingEntityIds <&> (.getId))
  pure (mbRole <&> (.name), filter (not . (.deleted)) personEntities)

-- 2FA is required for a person when the deployment enforces it (is2faMandatory)
-- AND neither the person (person.twoFaExempt) nor their role (role.twoFaExempt)
-- is exempt. Both are flipped through POST /user/twoFaExempt, SUPER_ADMIN only.
is2FARequired ::
  ( BeamFlow m r,
    HasFlowEnv m r '["is2faMandatory" ::: Bool]
  ) =>
  DP.Person ->
  m Bool
is2FARequired person = do
  mandatory <- asks (.is2faMandatory)
  if not mandatory || person.twoFaExempt
    then pure False
    else do
      mbRole <- QRole.findById person.roleId
      pure $ maybe True (not . (.twoFaExempt)) mbRole

check2FA ::
  ( EncFlow m r,
    Redis.HedisFlow m r,
    MonadFlow m,
    HasFlowEnv m r '["twoFaEnforcementDeadline" ::: Maybe UTCTime],
    HasFlowEnv m r '["totpStepSize" ::: Maybe Int],
    HasFlowEnv m r '["totpClockSkew" ::: Maybe Int]
  ) =>
  DP.Person ->
  Bool ->
  Maybe Text ->
  m (Bool, Text)
check2FA person twoFaRequired otp =
  case (twoFaRequired, person.is2faEnabled) of
    (True, True) -> handle2FA person.id person.secretKey otp
    (True, False) -> do
      -- Grace period: if the enforcement deadline is still in the future, let
      -- the user log in without 2FA. Frontend will route them into the setup
      -- flow (skippable). After the deadline (or if no deadline is set), block.
      now <- getCurrentTime
      deadline <- asks (.twoFaEnforcementDeadline)
      let inGrace = maybe False (>= now) deadline
      if inGrace
        then pure (True, "Two-factor authentication not yet enabled. Please enrol before the enforcement date.")
        else pure (False, "2 Factor authentication is not enabled, it is mandatory for this deployment")
    _ -> pure (True, "Logged in successfully")

-- 2FA verify rate limit: 5 failed attempts in 5 min, then locked out for 15 min.
twoFaVerifyMaxFailures :: Int
twoFaVerifyMaxFailures = 5

twoFaVerifyFailureWindowSecs :: Int
twoFaVerifyFailureWindowSecs = 300

twoFaVerifyLockoutSecs :: Int
twoFaVerifyLockoutSecs = 900

make2FAVerifyFailKey :: Id DP.Person -> Text
make2FAVerifyFailKey personId = "Dashboard:2FA:Verify:Fail:" <> personId.getId

make2FAVerifyLockKey :: Id DP.Person -> Text
make2FAVerifyLockKey personId = "Dashboard:2FA:Verify:Lock:" <> personId.getId

handle2FA ::
  ( EncFlow m r,
    Redis.HedisFlow m r,
    MonadFlow m,
    HasFlowEnv m r '["totpStepSize" ::: Maybe Int],
    HasFlowEnv m r '["totpClockSkew" ::: Maybe Int]
  ) =>
  Id DP.Person ->
  Maybe Text ->
  Maybe Text ->
  m (Bool, Text)
handle2FA personId secretKey otp = do
  stepSize <- asks (.totpStepSize)
  clockSkew <- asks (.totpClockSkew)
  -- Check lockout first
  locked <- Redis.get @Bool (make2FAVerifyLockKey personId)
  case locked of
    Just True -> pure (False, "Too many failed attempts. Try again in a few minutes.")
    _ -> case (secretKey, otp) of
      (Just key, Just userOtp) -> do
        isValid <- Utils.verifyTOTP stepSize clockSkew key userOtp
        if isValid
          then do
            Redis.del (make2FAVerifyFailKey personId)
            pure (True, "Logged in successfully")
          else do
            failCount <- fromMaybe 0 <$> Redis.get @Int (make2FAVerifyFailKey personId)
            let newCount = failCount + 1
            if newCount >= twoFaVerifyMaxFailures
              then do
                Redis.setExp (make2FAVerifyLockKey personId) True twoFaVerifyLockoutSecs
                Redis.del (make2FAVerifyFailKey personId)
                pure (False, "Too many failed attempts. Try again in a few minutes.")
              else do
                Redis.setExp (make2FAVerifyFailKey personId) newCount twoFaVerifyFailureWindowSecs
                pure (False, "Authenticator OTP does not match")
      (_, Nothing) -> pure (False, "Authenticator OTP is required")
      (Nothing, _) -> pure (False, "Secret key not found for 2FA")

-- Redis keys for 2FA setup flow
make2FASetupKey :: Text -> Text
make2FASetupKey requestId = "Dashboard:2FA:Setup:" <> requestId

make2FASetupAttemptsKey :: Text -> Text
make2FASetupAttemptsKey requestId = "Dashboard:2FA:Attempts:" <> requestId

-- | Validate credentials and either:
-- 1. If user provides a valid TOTP (has existing authenticator): regenerate secret, return new QR code directly
-- 2. Otherwise: send OTP to registered phone, return requestId for verify2FaSetup
initiate2FASetup ::
  ( BeamFlow m r,
    Redis.HedisFlow m r,
    Auth.AuthFlow m r,
    HasFlowEnv m r '["loginRateLimitOptions" ::: APIRateLimitOptions],
    HasFlowEnv m r '["dataServers" ::: [DTServer.DataServer]],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["totpStepSize" ::: Maybe Int],
    HasFlowEnv m r '["totpClockSkew" ::: Maybe Int],
    HasFlowEnv m r '["twoFaOtpTTLInSecs" ::: Maybe Int],
    HasFlowEnv m r '["twoFaIssuerName" ::: Text],
    EncFlow m r
  ) =>
  Initiate2FASetupReq ->
  m Initiate2FASetupRes
initiate2FASetup Initiate2FASetupReq {..} = do
  -- Resolve the person from the token (identity-only) or from credentials.
  person <- case token of
    Just authToken -> do
      personId <- Auth.verifyPerson authToken
      QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
    Nothing -> do
      email_ <- email & fromMaybeM (InvalidRequest "Email is required when token is not provided")
      password_ <- password & fromMaybeM (InvalidRequest "Password is required when token is not provided")
      loginRateLimitOptions <- asks (.loginRateLimitOptions)
      checkSlidingWindowLimitWithOptions (DP.makeEmailHitsCountKey (Just email_)) loginRateLimitOptions
      QP.findByEmailAndPassword email_ password_ >>= fromMaybeM (PersonDoesNotExist email_)
  personEmail <- case email of
    Just e -> pure e
    Nothing -> do
      encEmail <- person.email & fromMaybeM (InvalidRequest "Person does not have an email set")
      decrypt encEmail
  -- Resolve merchant only for BAP-vs-BPP routing of the internal email OTP call;
  -- 2FA state itself lives on Person (deployment-wide, not per-merchant). The
  -- token no longer carries a merchant, so the request must name one.
  merchant <- case merchantId of
    Just msid -> QMerchant.findByShortId msid >>= fromMaybeM (MerchantDoesNotExist msid.getShortId)
    Nothing -> throwError $ InvalidRequest "merchantId is required"
  let city' = fromMaybe merchant.defaultOperatingCity city
  stepSize <- asks (.totpStepSize)
  clockSkew <- asks (.totpClockSkew)
  -- If user has existing authenticator and provides valid TOTP, re-setup directly
  case (person.secretKey, otp) of
    (Just existingKey, Just userOtp) -> do
      isValid <- Utils.verifyTOTP stepSize clockSkew existingKey userOtp
      if isValid
        then do
          newKey <- L.runIO Utils.generateSecretKey
          QP.updatePerson2FaSecret person.id newKey
          issuer <- asks (.twoFaIssuerName)
          let qrCodeUri = Utils.generateAuthenticatorURI stepSize newKey personEmail issuer
          pure $ Initiate2FASetupRes {requestId = Nothing, qrcode = Just qrCodeUri, message = "2FA re-setup successful"}
        else throwError (InvalidRequest "Invalid authenticator code")
    _ -> do
      -- No existing authenticator or no TOTP provided: email OTP flow
      reqId <- generateGUID
      let emailReq = InternalClient.SendEmailOTPReq {email = personEmail}
      -- Pick the platform from the merchant's own short id, not from
      -- serverNames. Post-unification the BPP row (`X_PARTNER`) advertises
      -- APP_BACKEND too, so a serverNames test always chose BAP and then handed
      -- rider-app a `_PARTNER` short id it has never heard of — surfacing as
      -- "No merchant matches passed data" from one hop downstream.
      --
      -- The suffix is the reliable signal: `X_PARTNER` is the driver-app's own
      -- short id, `X` is the rider-app's. Routing by it means the short id we
      -- forward is always one the target already knows, with no translation.
      let callInternalSendEmailOTP =
            if "_PARTNER" `T.isSuffixOf` getShortId merchant.shortId
              then InternalClient.callBPPInternalSendEmailOTP
              else InternalClient.callBAPInternalSendEmailOTP
      emailRes <- callInternalSendEmailOTP (getShortId merchant.shortId) city' emailReq
      otpCode <- emailRes.otp & fromMaybeM (InternalError "OTP not returned from internal email service")
      let pendingData =
            Pending2FASetupData
              { personId = person.id,
                merchantId = merchant.id,
                merchantShortId = merchant.shortId,
                city = city',
                otp = otpCode,
                email = personEmail
              }
      envOtpTTL <- asks (.twoFaOtpTTLInSecs)
      let otpTTL = fromMaybe 900 envOtpTTL
      Redis.setExp (make2FASetupKey reqId) pendingData otpTTL
      logInfo $ "2FA setup email OTP sent for person: " <> person.id.getId
      pure $ Initiate2FASetupRes {requestId = Just reqId, qrcode = Nothing, message = "Reset code sent to registered email"}

-- | Step 2: Verify phone OTP, generate TOTP secret, return QR code.
-- Works for both first-time setup and reset.
verify2FASetup ::
  ( BeamFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["totpStepSize" ::: Maybe Int],
    HasFlowEnv m r '["twoFaOtpTTLInSecs" ::: Maybe Int],
    HasFlowEnv m r '["twoFaMaxOtpVerifyAttempts" ::: Maybe Int],
    HasFlowEnv m r '["twoFaIssuerName" ::: Text],
    EncFlow m r
  ) =>
  Verify2FASetupReq ->
  m Enable2FARes
verify2FASetup Verify2FASetupReq {..} = do
  let redisKey = make2FASetupKey requestId
      attemptsKey = make2FASetupAttemptsKey requestId
  pendingData <- Redis.get @Pending2FASetupData redisKey >>= fromMaybeM (InvalidRequest "2FA setup request expired or not found")
  envMaxAttempts <- asks (.twoFaMaxOtpVerifyAttempts)
  envOtpTTL <- asks (.twoFaOtpTTLInSecs)
  stepSize <- asks (.totpStepSize)
  issuer <- asks (.twoFaIssuerName)
  let maxAttempts = fromMaybe 5 envMaxAttempts
      otpTTL = fromMaybe 900 envOtpTTL
  -- Check attempt limit
  attempts <- fromMaybe 0 <$> Redis.get @Int attemptsKey
  when (attempts >= maxAttempts) $ do
    Redis.del redisKey
    Redis.del attemptsKey
    throwError (InvalidRequest "Too many OTP attempts. Please initiate 2FA setup again.")
  -- Verify OTP
  if pendingData.otp == otp
    then do
      -- Clean up Redis
      Redis.del redisKey
      Redis.del attemptsKey
      -- Generate TOTP secret and enable 2FA on the Person row
      key <- L.runIO Utils.generateSecretKey
      QP.updatePerson2FaSecret pendingData.personId key
      let qrCodeUri = Utils.generateAuthenticatorURI stepSize key pendingData.email issuer
      pure $ Enable2FARes qrCodeUri
    else do
      Redis.setExp attemptsKey (attempts + 1) otpTTL
      throwError (InvalidRequest "Invalid OTP")

-- | One token per person, identity-only. By default wipes any existing tokens
-- for the person and mints exactly one, so every login is single-session. When
-- @allowMultiSession@ is True the existing tokens are kept and the new one is
-- added alongside them, so the person can be logged in from several places at
-- once (used for fleet owners). The token carries no merchant/city; URL +
-- merchant_access govern access on every request.
generateToken ::
  ( BeamFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text]
  ) =>
  Bool ->
  Id DP.Person ->
  m Text
generateToken allowMultiSession personId = do
  regToken <- buildRegistrationToken personId
  unless allowMultiSession $ do
    Auth.cleanCachedTokens personId
    QR.deleteAllByPersonId personId
  QR.create regToken
  pure $ regToken.token

logout ::
  ( BeamFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text]
  ) =>
  TokenInfo ->
  m LogoutRes
logout tokenInfo = do
  let personId = tokenInfo.personId
  person <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  -- Fleet owners may hold several concurrent sessions, so logout ends only the
  -- token this request authenticated with. Every other role is single-session,
  -- so wipe all of their tokens (matching the login-time wipe). Use
  -- 'logoutAllMerchants' to end every session regardless of role.
  -- this function uses tokens from db, so should be called before transaction
  let allowMultiSession = maybe False DRole.allowsMultiSession person.dashboardAccessType
  case allowMultiSession of
    True -> do
      Auth.cleanCachedToken tokenInfo.token
      QR.deleteByToken tokenInfo.token
    _ -> do
      Auth.cleanCachedTokens personId
      QR.deleteAllByPersonId personId
  -- The token no longer names a merchant; audit the logout against the person's
  -- home merchant when it is set and configured to track login/logout.
  auditPersonHomeMerchant DT.DashboardUserLogout person
  pure $ LogoutRes "Logged out successfully"

logoutAllMerchants ::
  ( BeamFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text]
  ) =>
  TokenInfo ->
  m LogoutRes
logoutAllMerchants tokenInfo = do
  let personId = tokenInfo.personId
  person <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  -- this function uses tokens from db, so should be called before transaction
  Auth.cleanCachedTokens personId
  QR.deleteAllByPersonId person.id
  auditPersonHomeMerchant DT.DashboardUserLogout person
  pure $ LogoutRes "Logged out successfully from all servers"

-- | Write a login/logout audit transaction against the person's home merchant,
-- when it is set. One token per person means there is no session merchant to
-- attribute to; the home merchant (person.merchantId) is the stable stand-in,
-- and the per-merchant trackLoginLogoutForRoles gate still applies via
-- 'buildAndCreateAuthTransaction'.
auditPersonHomeMerchant ::
  BeamFlow m r =>
  DT.Endpoint DashAuth.DashboardActionType ->
  DP.Person ->
  m ()
auditPersonHomeMerchant endpoint person =
  whenJust person.merchantId $ \mId -> do
    mbMerchant <- QMerchant.findById mId
    whenJust mbMerchant $ \merchant -> buildAndCreateAuthTransaction endpoint person merchant

buildRegistrationToken :: MonadFlow m => Id DP.Person -> m DR.RegistrationToken
buildRegistrationToken personId = do
  rtid <- generateGUID
  token <- generateGUID
  now <- getCurrentTime
  return $
    DR.RegistrationToken
      { id = Id rtid,
        token = token,
        personId = personId,
        createdAt = now,
        enabled = True
      }

buildAndCreateAuthTransaction ::
  BeamFlow m r =>
  DT.Endpoint DashAuth.DashboardActionType ->
  DP.Person ->
  DMerchant.Merchant ->
  m ()
buildAndCreateAuthTransaction endpoint person merchant =
  whenJust person.dashboardAccessType $ \dashboardAccessType ->
    when (dashboardAccessType `elem` merchant.trackLoginLogoutForRoles) $ do
      transaction <- STransaction.buildDashboardAuthTransaction endpoint person.id (Just merchant.id)
      QT.createDashboardTransaction transaction

registerFleetOwner ::
  ( BeamFlow m r,
    EncFlow m r,
    HasFlowEnv m r '["dataServers" ::: [DTServer.DataServer]]
  ) =>
  FleetRegisterReq ->
  Id DP.Person ->
  m APISuccess
registerFleetOwner req personId = do
  (merchant, fleetOwnerRole) <- validateFleetOwnerRegistration req
  createFleetOwnerDashboardOnly fleetOwnerRole merchant req personId
  return Success

-- | Every check 'registerFleetOwner' makes, with nothing written.
--
-- Separate so a caller that also writes the fleet owner to an application
-- database can run these first: otherwise a request the dashboard side rejects
-- would leave a fleet owner there with no dashboard login.
validateFleetOwnerRegistration ::
  ( BeamFlow m r,
    EncFlow m r,
    HasFlowEnv m r '["dataServers" ::: [DTServer.DataServer]]
  ) =>
  FleetRegisterReq ->
  m (DMerchant.Merchant, DRole.Role)
validateFleetOwnerRegistration req = do
  merchant <-
    QMerchant.findByShortId req.merchantId
      >>= fromMaybeM (MerchantDoesNotExist req.merchantId.getShortId)
  let validateFn = if fromMaybe True merchant.isStrongNameCheckRequired then validateFleetOwner else weakValidateFleetOwner
  runRequestValidation validateFn req
  unlessM (isNothing <$> QP.findByMobileNumber req.mobileNumber req.mobileCountryCode) $ throwError (InvalidRequest "Phone already registered")
  fleetOwnerRole <- QRole.findByDashboardAccessType (getFleetRole req.fleetType) >>= fromMaybeM (RoleDoesNotExist (show $ getFleetRole req.fleetType))
  merchantServerAccessCheck merchant
  pure (merchant, fleetOwnerRole)
  where
    getFleetRole mbFleetType = case mbFleetType of
      Just RENTAL_FLEET -> RENTAL_FLEET_OWNER
      Just NORMAL_FLEET -> FLEET_OWNER
      Just BUSINESS_FLEET -> FLEET_OWNER
      Just BOAT_FLEET -> FLEET_OWNER
      Nothing -> FLEET_OWNER

buildFleetOwner :: (EncFlow m r) => FleetRegisterReq -> Id DP.Person -> Id DRole.Role -> DRole.DashboardAccessType -> Id DMerchant.Merchant -> m PT.Person
buildFleetOwner req pid roleId dashboardAccessType merchantId = do
  now <- getCurrentTime
  mobileNumber <- encrypt req.mobileNumber
  email <- forM req.email encrypt
  return
    PT.Person
      { id = pid,
        firstName = req.firstName,
        lastName = req.lastName,
        roleId = roleId,
        email = email,
        mobileNumber = mobileNumber,
        mobileCountryCode = req.mobileCountryCode,
        passwordHash = Nothing,
        dashboardAccessType = Just dashboardAccessType,
        receiveNotification = Nothing,
        createdAt = now,
        updatedAt = now,
        verified = Nothing,
        rejectionReason = Nothing,
        rejectedAt = Nothing,
        dashboardType = DEFAULT_DASHBOARD,
        passwordUpdatedAt = Just now,
        forcePasswordChange = Nothing,
        merchantId = Just merchantId,
        approvedBy = Nothing,
        rejectedBy = Nothing,
        language = Nothing,
        secretKey = Nothing,
        is2faEnabled = False,
        twoFaExempt = False,
        tokenNo = Nothing,
        vpa = Nothing
      }

validateFleetOwner :: Validate FleetRegisterReq
validateFleetOwner FleetRegisterReq {..} =
  sequenceA_
    [ validateField "firstName" firstName $ MinLength 3 `And` P.name,
      validateField "lastName" lastName $ NotEmpty `And` P.name,
      validateField "mobileNumber" mobileNumber P.mobileNumber,
      validateField "mobileCountryCode" mobileCountryCode P.mobileCountryCode
    ]

weakValidateFleetOwner :: Validate FleetRegisterReq
weakValidateFleetOwner FleetRegisterReq {..} =
  sequenceA_
    [ validateField "firstName" firstName $ MinLength 3 `And` P.nameWithSymbols,
      validateField "mobileNumber" mobileNumber P.mobileNumber,
      validateField "mobileCountryCode" mobileCountryCode P.mobileCountryCode
    ]

createFleetOwnerDashboardOnly ::
  ( BeamFlow m r,
    EncFlow m r,
    HasFlowEnv m r '["dataServers" ::: [DTServer.DataServer]]
  ) =>
  DRole.Role ->
  DMerchant.Merchant ->
  FleetRegisterReq ->
  Id DP.Person ->
  m ()
createFleetOwnerDashboardOnly fleetOwnerRole merchant req personId = do
  fleetOwner <- buildFleetOwner req personId fleetOwnerRole.id fleetOwnerRole.dashboardAccessType merchant.id
  let city' = fromMaybe merchant.defaultOperatingCity req.city
  merchantAccess <- DP.buildMerchantAccess fleetOwner.id merchant.id merchant.shortId city'
  let mbBoolVerified = Just (not (fromMaybe False merchant.requireAdminApprovalForFleetOnboarding) && (merchant.verifyFleetWhileLogin == Just True))
  QP.create fleetOwner{verified = mbBoolVerified}
  QAccess.create merchantAccess

-- | Create the dashboard-side operator.

--
-- @operatorId@ is the id the application server allocated, so the dashboard
-- person and the application person share it.
registerOperatorDashboardOnly ::
  ( BeamFlow m r,
    EncFlow m r,
    HasFlowEnv m r '["dataServers" ::: [DTServer.DataServer]]
  ) =>
  City.City ->
  Maybe Text ->
  Text ->
  Text ->
  Text ->
  Text ->
  Maybe Text ->
  Id DP.Person ->
  DMerchant.Merchant ->
  Maybe Text ->
  m ()
registerOperatorDashboardOnly opCity email mobileNumber mobileCountryCode firstName lastName password operatorId merchant mbRoleId = do
  operatorRole <-
    case mbRoleId of
      Just roleId -> QRole.findById (Id roleId) >>= fromMaybeM (RoleNotFound roleId)
      Nothing -> QRole.findByDashboardAccessType DRole.DASHBOARD_OPERATOR >>= fromMaybeM (RoleNotFound "OPERATOR")
  operator <- buildOperator email mobileNumber mobileCountryCode firstName lastName password operatorId operatorRole merchant.id
  merchantAccess <- DP.buildMerchantAccess operator.id merchant.id merchant.shortId opCity
  QP.create operator
  QAccess.create merchantAccess

buildOperator ::
  (EncFlow m r) =>
  Maybe Text ->
  Text ->
  Text ->
  Text ->
  Text ->
  Maybe Text ->
  Id DP.Person ->
  DRole.Role ->
  Id DMerchant.Merchant ->
  m PT.Person
buildOperator emailUnencrypted mobileNumberUnencrypted mobileCountryCode firstName lastName password operatorId role merchantId = do
  now <- getCurrentTime
  mobileNumber <- encrypt mobileNumberUnencrypted
  email <- forM emailUnencrypted encrypt
  passwordHash <- getDbHash `mapM` password
  return
    PT.Person
      { id = operatorId,
        firstName = firstName,
        lastName = lastName,
        roleId = role.id,
        email = email,
        mobileNumber,
        mobileCountryCode = mobileCountryCode,
        passwordHash,
        dashboardAccessType = Just role.dashboardAccessType,
        receiveNotification = Nothing,
        createdAt = now,
        updatedAt = now,
        verified = Just True,
        rejectionReason = Nothing,
        rejectedAt = Nothing,
        dashboardType = PT.DEFAULT_DASHBOARD,
        passwordUpdatedAt = Nothing,
        forcePasswordChange = Nothing,
        merchantId = Just merchantId,
        approvedBy = Nothing,
        rejectedBy = Nothing,
        language = Nothing,
        secretKey = Nothing,
        is2faEnabled = False,
        twoFaExempt = False,
        tokenNo = Nothing,
        vpa = Nothing
      }

-- 2FA status endpoint - used by frontend banner + post-login modal to show
-- countdown and route to enrollment.

getTwoFaStatus ::
  ( BeamFlow m r,
    EncFlow m r,
    HasFlowEnv m r '["is2faMandatory" ::: Bool],
    HasFlowEnv m r '["twoFaEnforcementDeadline" ::: Maybe UTCTime]
  ) =>
  TokenInfo ->
  m TwoFaStatusRes
getTwoFaStatus tokenInfo = do
  person <- QP.findById tokenInfo.personId >>= fromMaybeM (PersonNotFound tokenInfo.personId.getId)
  is2faRequired <- is2FARequired person
  enforcementDeadline <- asks (.twoFaEnforcementDeadline)
  now <- getCurrentTime
  let daysRemaining =
        enforcementDeadline <&> \deadline ->
          floor (realToFrac (diffUTCTime deadline now) / 86400 :: Double) :: Int
      pastGrace = maybe True (< now) enforcementDeadline
      is2faEnabled = person.is2faEnabled
      is2faExempt = person.twoFaExempt
      mustEnrollNow = is2faRequired && pastGrace && not is2faEnabled
  pure TwoFaStatusRes {..}

-- Admin reset - lets a DASHBOARD_ADMIN invalidate someone else's TOTP so they
-- can re-enroll. Force-logs the target out and audit-logs the action.

data TwoFaAdminResetReq = TwoFaAdminResetReq
  { targetPersonId :: Id DP.Person
  }
  deriving (Show, Generic, FromJSON, ToJSON, ToSchema)

-- | One switch for both exemption levels. Exactly one of email (a person) or roleName (every
-- holder of the role) must be given. Keyed by the natural identifier an operator has to hand,
-- not by id, so no list/search round-trip is needed first.
data TwoFaExemptReq = TwoFaExemptReq
  { email :: Maybe Text,
    roleName :: Maybe Text,
    exempt :: Bool
  }
  deriving (Show, Generic, FromJSON, ToJSON, ToSchema)

-- | What gets written to the transaction audit row. The request body is not stored as-is
-- because it carries the email (PII); the target id plus the flag is enough to tell a grant
-- from a revocation and which level it applied to.
data TwoFaExemptAudit = TwoFaExemptAudit
  { personId :: Maybe (Id DP.Person),
    roleId :: Maybe (Id DRole.Role),
    exempt :: Bool
  }
  deriving (Generic, ToJSON)

-- | Flip the 2FA exemption for a person or for a whole role. SUPER_ADMIN only: this is a
-- deliberate hole in a deployment-wide security control, so the DASHBOARD_ADMIN tier the
-- route requires is not enough. There is no DashboardAuth tier for SUPER_ADMIN (it is an
-- admin_tier, not a DashboardAccessType), hence the explicit isSuperAdmin check, done before
-- any lookup so a non-super-admin cannot probe which emails or role names exist.
--
-- Revoking must take effect on the next request, not whenever the session lapses: the
-- affected persons' cached and registration tokens are dropped so they go back through
-- login and 2FA. Granting changes nothing about an already-authenticated session.
setTwoFaExempt ::
  ( BeamFlow m r,
    EncFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text]
  ) =>
  TokenInfo ->
  TwoFaExemptReq ->
  m APISuccess
setTwoFaExempt tokenInfo req = do
  unlessM (isSuperAdmin tokenInfo.personId) $
    throwError AccessDenied
  affected <- case (req.email, req.roleName) of
    (Just emailRaw, Nothing) -> do
      runRequestValidation validateTwoFaExemptEmail emailRaw
      let email = T.toLower emailRaw
      person <- QP.findByEmail email >>= fromMaybeM (PersonDoesNotExist email)
      QP.updatePersonTwoFaExempt person.id req.exempt
      recordExemptChange TwoFaExemptAudit {personId = Just person.id, roleId = Nothing, exempt = req.exempt}
      pure [person]
    (Nothing, Just roleName) -> do
      role <- QRole.findByName roleName >>= fromMaybeM (RoleNotFound roleName)
      QRole.updateRoleTwoFaExempt role.id req.exempt
      recordExemptChange TwoFaExemptAudit {personId = Nothing, roleId = Just role.id, exempt = req.exempt}
      QP.findAllByRole role.id
    _ -> throwError $ InvalidRequest "Exactly one of email or roleName must be provided"
  unless req.exempt $
    forM_ affected $ \person -> do
      Auth.cleanCachedTokens person.id
      QR.deleteAllByPersonId person.id
  pure Success
  where
    recordExemptChange audit = do
      -- Identity token: attribute the super-admin's exempt change to their home
      -- merchant when set (the token no longer names one).
      mbRequestor <- QP.findById tokenInfo.personId
      transaction <- STransaction.buildDashboardAuthTransaction (DT.DashboardTwoFactorExemptChange :: DT.Endpoint DashAuth.DashboardActionType) tokenInfo.personId (mbRequestor >>= (.merchantId))
      QT.createDashboardTransaction transaction {DT.request = Just $ encodeToText audit}

validateTwoFaExemptEmail :: Validate Text
validateTwoFaExemptEmail email = validateField "email" email P.email

newtype TwoFaAdminResetRes = TwoFaAdminResetRes
  { message :: Text
  }
  deriving (Show, Generic, FromJSON, ToJSON, ToSchema)

adminResetTwoFa ::
  ( BeamFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text],
    EncFlow m r
  ) =>
  TokenInfo ->
  TwoFaAdminResetReq ->
  m TwoFaAdminResetRes
adminResetTwoFa tokenInfo TwoFaAdminResetReq {..} = do
  requestor <- QP.findById tokenInfo.personId >>= fromMaybeM (PersonNotFound tokenInfo.personId.getId)
  unless (requestor.dashboardAccessType == Just DRole.DASHBOARD_ADMIN) $
    throwError AccessDenied
  target <- QP.findById targetPersonId >>= fromMaybeM (PersonNotFound targetPersonId.getId)
  DP.assertMayManagePerson tokenInfo target
  -- Clear TOTP secret and disable 2FA on the Person row
  QP.clearPerson2Fa target.id
  -- Force logout across all sessions
  Auth.cleanCachedTokens target.id
  QR.deleteAllByPersonId target.id
  -- Audit log. Identity token carries no merchant; attribute to the admin's home merchant when set.
  STransaction.buildDashboardAuthTransaction (DT.DashboardTwoFactorAdminReset :: DT.Endpoint DashAuth.DashboardActionType) requestor.id requestor.merchantId >>= QT.createDashboardTransaction
  logInfo $ "2FA admin reset: requestor=" <> requestor.id.getId <> " target=" <> target.id.getId
  pure $ TwoFaAdminResetRes "2FA reset for target user. They must re-enroll on next login."

-- Deadline notification dispatch. Cron-triggered (external scheduler hits the
-- admin-authenticated endpoint below). Sends email nudges at 30/14/7/2/1 days
-- before the merchant's enforcementDeadline. Idempotent per (person, bucket)
-- via a Redis key that lives until the deadline passes.

data DispatchNotificationsRes = DispatchNotificationsRes
  { emailsSent :: Int,
    skipped :: Int
  }
  deriving (Show, Generic, FromJSON, ToJSON, ToSchema)

-- Buckets we dispatch at (days before deadline). Ordered largest-first so
-- if a user has been skipped, they get the tightest applicable warning today.
twoFaNotificationBuckets :: [Int]
twoFaNotificationBuckets = [30, 14, 7, 2, 1]

make2FANotifyKey :: Id DP.Person -> Int -> Text
make2FANotifyKey personId bucket = "Dashboard:2FA:Notify:" <> personId.getId <> ":" <> show bucket

pickBucket :: Int -> Maybe Int
pickBucket daysRemaining = find (\b -> daysRemaining <= b) (reverse (sort twoFaNotificationBuckets))

dispatchTwoFaDeadlineNotifications ::
  ( BeamFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["dataServers" ::: [DTServer.DataServer]],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["is2faMandatory" ::: Bool],
    HasFlowEnv m r '["twoFaEnforcementDeadline" ::: Maybe UTCTime],
    EncFlow m r
  ) =>
  TokenInfo ->
  m DispatchNotificationsRes
dispatchTwoFaDeadlineNotifications tokenInfo = do
  requestor <- QP.findById tokenInfo.personId >>= fromMaybeM (PersonNotFound tokenInfo.personId.getId)
  unless (requestor.dashboardAccessType == Just DRole.DASHBOARD_ADMIN) $
    throwError AccessDenied
  is2faMandatory <- asks (.is2faMandatory)
  enforcementDeadline <- asks (.twoFaEnforcementDeadline)
  unless is2faMandatory $ pure ()
  case enforcementDeadline of
    Nothing -> pure $ DispatchNotificationsRes {emailsSent = 0, skipped = 0}
    Just deadline -> do
      now <- getCurrentTime
      let daysRemaining = floor (realToFrac (diffUTCTime deadline now) / 86400 :: Double) :: Int
      case pickBucket daysRemaining of
        Nothing -> pure $ DispatchNotificationsRes {emailsSent = 0, skipped = 0}
        Just bucket -> do
          -- Any merchant will do for BAP-vs-BPP routing on the internal SendEmailOTP
          -- call — 2FA state is deployment-wide, but the internal email endpoint
          -- lives on a specific downstream service.
          merchants <- QMerchant.findAllMerchants
          case find (\m -> m.enabled == Just True) merchants of
            Nothing -> pure $ DispatchNotificationsRes {emailsSent = 0, skipped = 0}
            Just anyMerchant -> do
              accessRows <- QAccess.findAllUserAccountForMerchant anyMerchant.id
              foldM
                ( \acc access -> do
                    mbPerson <- QP.findById access.personId
                    case mbPerson of
                      Nothing -> pure acc
                      Just person
                        | person.is2faEnabled -> pure acc
                        | otherwise -> do
                          let notifyKey = make2FANotifyKey person.id bucket
                          alreadyNotified <- Redis.get @Bool notifyKey
                          case alreadyNotified of
                            Just True -> pure acc {skipped = acc.skipped + 1}
                            _ -> case person.email of
                              Nothing -> pure acc {skipped = acc.skipped + 1}
                              Just encEmail -> do
                                email <- decrypt encEmail
                                let emailReq = InternalClient.SendEmailOTPReq {email = email}
                                let callInternalSendEmail =
                                      if DTServer.APP_BACKEND `elem` anyMerchant.serverNames
                                        then InternalClient.callBAPInternalSendEmailOTP
                                        else InternalClient.callBPPInternalSendEmailOTP
                                _ <- callInternalSendEmail (getShortId anyMerchant.shortId) access.operatingCity emailReq
                                Redis.setExp notifyKey True (86400 * 35)
                                logInfo $ "2FA deadline notification sent: person=" <> person.id.getId <> " bucket=" <> show bucket
                                pure acc {emailsSent = acc.emailsSent + 1}
                )
                (DispatchNotificationsRes 0 0)
                accessRows
