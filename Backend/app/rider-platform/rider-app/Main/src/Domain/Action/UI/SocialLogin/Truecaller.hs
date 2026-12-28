{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

  is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

  or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

  the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Truecaller as a login provider. The app sends only the one-time code it got from
-- Truecaller; the phone number comes from Truecaller itself, never from the app.
module Domain.Action.UI.SocialLogin.Truecaller
  ( LoginCode (..),
    findOrCreateRider,
    resolveMerchantAndCity,
  )
where

import Control.Applicative ((<|>))
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as LBS
import qualified Data.Text.Encoding as TE
import qualified Domain.Action.UI.Registration as DReg
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantClientConfig as DMCC
import Domain.Types.MerchantOperatingCity (MerchantOperatingCity)
import qualified Domain.Types.Person as SP
import Environment
import qualified EulerHS.Language as L
import EulerHS.Types (AwaitingError (..), Microseconds (..))
import Kernel.External.Encryption (Encrypted, decrypt, encrypt)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Types.Version (DeviceType (..))
import Kernel.Utils.Common hiding (Microseconds)
import Kernel.Utils.SlidingWindowLimiter (slidingWindowLimiter)
import qualified SharedLogic.MerchantConfig as SMC
import qualified Storage.Queries.MerchantClientConfig as QMCC
import qualified Storage.Queries.Person as QPerson
import Tools.Error
import qualified Truecaller.Client as Truecaller
import Truecaller.Error
import Truecaller.Types

-- | The one-time code Truecaller gave the app, the secret that proves the app asked for it, and
-- the app's package name, which tells whose client id the code was given to.
data LoginCode = LoginCode
  { authorizationCode :: Text,
    codeVerifier :: Text,
    mbPackage :: Maybe Text
  }

-- | What came of a login's code, kept between finding the rider's city and logging them in,
-- which can happen on different clouds. The profile is encrypted.
data LoginRecord
  = VerifiedLogin (Encrypted Text)
  | RefusedLogin
  deriving (Generic, FromJSON, ToJSON)

-- | A login from an app that has Truecaller login on.
data EnabledLogin = EnabledLogin
  { tokenReq :: TokenReq,
    maxPerIpPerMinute :: Int,
    recordKey :: Text
  }

enabledLogin :: DM.Merchant -> LoginCode -> Flow EnabledLogin
enabledLogin merchant LoginCode {authorizationCode, codeVerifier, mbPackage} = do
  unless (plausibleCredentials authorizationCode codeVerifier) $ throwError (InvalidRequest "Invalid Truecaller login")
  config <- maybe (pure Nothing) (findClientConfig merchant.id) mbPackage >>= fromMaybeM TruecallerLoginDisabled
  let tokenReq = TokenReq {clientId = config.clientId, authorizationCode, codeVerifier}
  pure
    EnabledLogin
      { tokenReq,
        maxPerIpPerMinute = config.loginsPerIpPerMinute,
        recordKey = loginRecordKey merchant.shortId.getShortId tokenReq
      }

-- | The rider who owns the number Truecaller verified, created if new.
findOrCreateRider :: Maybe Text -> ShortId DM.Merchant -> LoginCode -> Flow SP.Person
findOrCreateRider mbXForwardedFor merchantShortId loginCode = do
  merchant <- DReg.findAuthMerchant merchantShortId
  login <- enabledLogin merchant loginCode
  mbProfile <-
    takeLoginRecord login >>= \case
      Just (VerifiedLogin encProfile) -> A.decodeStrict . TE.encodeUtf8 <$> decrypt encProfile
      Just RefusedLogin -> pure Nothing
      Nothing -> verifyWithTruecaller mbXForwardedFor login
  profile <- mbProfile & fromMaybeM TruecallerVerificationFailed
  rider <- findOrCreate merchant profile $ verifiedNumberReq merchant.shortId profile
  DReg.restorePassesInBackground rider
  pure rider
  where
    findOrCreate merchant profile authReq =
      DReg.findAuthPerson merchant authReq >>= \case
        Just person -> do
          now <- getCurrentTime
          when (person.authBlocked == Just True && maybe False (now <) person.blockedUntil) $ throwError IpHitsLimitExceeded
          -- A rider who asked for an OTP but never entered it is still new, with no name.
          when person.isNew $ QPerson.setIsNewFalse False person.id
          when (isNothing person.firstName && isJust profile.firstName) $
            QPerson.updateFirstAndLastName profile.firstName (person.lastName <|> profile.lastName) person.id
          pure person
        Nothing -> do
          cloudType <- asks (.cloudType)
          person <- DReg.createPerson authReq SP.MOBILENUMBER Nothing Nothing Nothing Nothing Nothing Nothing cloudType merchant Nothing Nothing
          QPerson.setIsNewFalse False person.id
          pure person

-- | For the cross-cloud proxy: the rider's merchant and city. The code works once, so its
-- result is kept for 'findOrCreateRider', on this cloud or the one that owns the city.
resolveMerchantAndCity :: Maybe Text -> ShortId DM.Merchant -> LoginCode -> Flow (Maybe (Id DM.Merchant, Id MerchantOperatingCity))
resolveMerchantAndCity mbXForwardedFor merchantShortId loginCode = do
  merchant <- DReg.findAuthMerchant merchantShortId
  login <- enabledLogin merchant loginCode
  mbProfile <- verifyWithTruecaller mbXForwardedFor login
  case mbProfile of
    Just profile -> do
      encProfile <- encrypt . TE.decodeUtf8 . LBS.toStrict $ A.encode profile
      Redis.setExp login.recordKey (VerifiedLogin encProfile) loginRecordTtlSeconds
    -- The same code sent twice is refused the second time. That must not replace the first result.
    Nothing -> void $ Redis.setNxExpire login.recordKey loginRecordTtlSeconds RefusedLogin
  forM mbProfile $ \profile -> do
    mbPerson <- DReg.findAuthPerson merchant (verifiedNumberReq merchant.shortId profile)
    (merchant.id,) <$> DReg.authCityOf merchant mbPerson

-- | Asks Truecaller who a login's code belongs to. 'Nothing' if it does not vouch for a usable number.
verifyWithTruecaller :: Maybe Text -> EnabledLogin -> Flow (Maybe VerifiedProfile)
verifyWithTruecaller mbXForwardedFor login = do
  DReg.extractClientIP mbXForwardedFor >>= mapM_ (checkClientIp login.maxPerIpPerMinute)
  awaitable <- awaitableFork "truecaller-login-verify" . liftIO . Truecaller.withinDeadline truecallerTimeoutMicros $ Truecaller.fetchUserInfo login.tokenReq
  -- The calls end at their own deadline. This wait is longer, so it only matters if they cannot be cancelled.
  L.await (Just . Microseconds $ truecallerTimeoutMicros + 500000) awaitable >>= \case
    Right (Right userInfo) -> do
      let mbProfile = toVerifiedProfile userInfo
      when (isNothing mbProfile) $ logWarning "Truecaller login refused: the number is not a verified Indian mobile number"
      pure mbProfile
    Right (Left (Truecaller.Refused reason)) -> do
      logWarning $ "Truecaller login refused: " <> reason
      pure Nothing
    Right (Left (Truecaller.Unavailable reason)) -> unavailable reason
    Left AwaitingTimeout -> unavailable "no answer in time, and the call could not be cancelled"
    Left (ForkedFlowError _) -> unavailable "the call crashed"
  where
    unavailable reason = do
      logError $ "Truecaller API unavailable, login failed: " <> reason
      pure Nothing

checkClientIp :: Int -> Text -> Flow ()
checkClientIp maxPerMinute clientIp = do
  ipBlocked <- SMC.isIPBlocked clientIp
  when ipBlocked $ throwError IpHitsLimitExceeded
  whitelisted <- SMC.isIPWhitelisted clientIp
  unless whitelisted $ do
    withinLimit <- slidingWindowLimiter ("Truecaller:Login:IpHits:" <> clientIp) maxPerMinute 60
    unless withinLimit $ throwError IpHitsLimitExceeded

-- | The record of this login, usable once. On this cloud, else on the one that received the login.
takeLoginRecord :: EnabledLogin -> Flow (Maybe LoginRecord)
takeLoginRecord login =
  Redis.runInMultiCloudRedisMaybeResult . Redis.withMasterRedis $
    Redis.safeGet login.recordKey >>= \case
      Nothing -> pure Nothing
      Just loginRecord -> do
        firstUse <- Redis.setNxExpire (login.recordKey <> ":Used") loginRecordTtlSeconds True
        Redis.del login.recordKey
        pure $ if firstUse then Just loginRecord else Just RefusedLogin

-- | An app's Truecaller settings, if it is set up to log in to this merchant. Only the Android
-- SDK gives a code to exchange. Settings that cannot be read count as off.
findClientConfig :: Id DM.Merchant -> Text -> Flow (Maybe TruecallerClientConfig)
findClientConfig merchantId packageId =
  withTryCatch "truecallerClientConfig" (QMCC.findByPackageOSAndService DMCC.ClientTruecallerService (Just ANDROID) packageId) >>= \case
    Left err -> do
      logError $ "Truecaller login is off for " <> packageId <> ": could not read its settings: " <> show err
      pure Nothing
    Right Nothing -> pure Nothing
    Right (Just clientConfig)
      | clientConfig.merchantId == Just merchantId -> do
        let DMCC.ClientTruecallerServiceConfig truecallerConfig = clientConfig.clientServiceConfig
        pure $ Just truecallerConfig
      | otherwise -> do
        logWarning $ "Truecaller login refused: " <> packageId <> " is not set up for merchant " <> merchantId.getId
        pure Nothing

verifiedNumberReq :: ShortId DM.Merchant -> VerifiedProfile -> DReg.AuthReq
verifiedNumberReq merchantShortId profile =
  (DReg.mobileNumberAuthReq merchantShortId profile.mobileCountryCode profile.mobileNumber)
    { DReg.firstName = profile.firstName,
      DReg.lastName = profile.lastName
    }

loginRecordTtlSeconds :: Int
loginRecordTtlSeconds = 120

truecallerTimeoutMicros :: Num a => a
truecallerTimeoutMicros = 5000000
