{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Tools.Auth.Common (verifyPerson, cacheVerifiedToken, cacheSeconds, cleanCachedTokens, cleanCachedToken, clearTokenCache, filterActiveTokens, AuthFlow, authTokenCacheKey, tokenActivityCacheKey, checkPasswordExpiry, checkForcedPasswordChange) where

import qualified Domain.Types.PasswordPolicy as DPP
import qualified Domain.Types.Person as DP
import qualified Domain.Types.RegistrationToken as DR
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.App
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Kernel.Utils.Common as Utils
import Storage.Beam.BeamFlow
import qualified Storage.CachedQueries.Merchant as CQMerchant
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.RegistrationToken as QR
import Tools.Error

type AuthFlow m r =
  ( BeamFlow m r,
    HasFlowEnv m r ["authTokenCacheExpiry" ::: Seconds, "registrationTokenExpiry" ::: Days, "registrationTokenInactivityTimeout" ::: Maybe Seconds],
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text]
  )

-- | One token per person: the token resolves to a person id only. Merchant and
-- city are no longer carried by the token -- they arrive with each request (URL
-- for direct-dashboard, body/param for the legacy management endpoints) and are
-- authorized against the person's merchant_access set there.
--
-- The auth cache now stores just the person id. Entries written by the previous
-- (personId, merchantId, city) format simply fail to decode as an 'Id Person'
-- and fall through to a DB verify -- one extra read per stale entry during
-- rollout, no incorrect result.
verifyPerson ::
  (AuthFlow m r, Redis.HedisFlow m r) =>
  RegToken ->
  m (Id DP.Person)
verifyPerson token = do
  key <- authTokenCacheKey token
  authTokenCacheExpiry <- getSeconds <$> asks (.authTokenCacheExpiry)
  currentTime <- getCurrentTime

  -- First check if token exists in cache
  mbPersonId <- getKeyRedis key
  case mbPersonId of
    Just personId -> do
      -- For cached tokens, check activity in Redis
      checkTokenActivityInRedis token currentTime
      return personId
    Nothing -> do
      -- For tokens not in cache, verify from DB
      -- Use catchAny to handle errors and clean up activity keys
      sr <-
        catchAny
          (verifyToken token)
          ( \e -> do
              -- Clean up any activity keys if verification fails
              mbInactivityTimeout <- asks (.registrationTokenInactivityTimeout)
              whenJust mbInactivityTimeout $ \_ -> do
                activityKey <- tokenActivityCacheKey token
                Redis.del activityKey
              throwM e
          )
      let personId = sr.personId
      checkTokenActivityInRedis token currentTime
      registrationTokenExpiry <- asks (.registrationTokenExpiry)
      let tokenExpiresAt = addUTCTime (realToFrac $ daysToSeconds registrationTokenExpiry) sr.createdAt
      -- Add token back to Redis with fresh expiry
      cacheVerifiedToken token personId $ cacheSeconds authTokenCacheExpiry (diffUTCTime tokenExpiresAt currentTime)
      return personId
  where
    getKeyRedis :: Redis.HedisFlow m r => Text -> m (Maybe (Id DP.Person))
    getKeyRedis = Redis.get

-- | How long a verified token stays cached: never past the token's own expiry, so the cache cannot
-- accept a token the DB would reject.
cacheSeconds :: Int -> NominalDiffTime -> Int
cacheSeconds authTokenCacheExpiry untilTokenExpires = max 1 $ min authTokenCacheExpiry (floor untilTokenExpires)

-- | Cache a token that was just verified against the DB, unless it was revoked meanwhile.
-- The marker is read after the write: a revocation either marks the token before this read, and
-- the entry is dropped here, or marks it later and then deletes the entry itself.
cacheVerifiedToken ::
  ( Redis.HedisFlow m r,
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text]
  ) =>
  RegToken ->
  Id DP.Person ->
  Int ->
  m ()
cacheVerifiedToken token personId cacheExpiry = do
  key <- authTokenCacheKey token
  Redis.setExp key personId cacheExpiry
  revokedKey <- tokenRevokedKey token
  mbRevoked <- Redis.get @Bool revokedKey
  when (isJust mbRevoked) $ deleteTokenCacheKeys token

authTokenCacheKey ::
  HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text] =>
  RegToken ->
  m Text
authTokenCacheKey regToken = do
  authTokenCacheKeyPrefix <- asks (.authTokenCacheKeyPrefix)
  pure $ authTokenCacheKeyPrefix <> regToken

tokenActivityCacheKey ::
  HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text] =>
  RegToken ->
  m Text
tokenActivityCacheKey regToken = do
  authTokenCacheKeyPrefix <- asks (.authTokenCacheKeyPrefix)
  pure $ authTokenCacheKeyPrefix <> "activity:" <> regToken

tokenRevokedKey ::
  HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text] =>
  RegToken ->
  m Text
tokenRevokedKey regToken = do
  authTokenCacheKeyPrefix <- asks (.authTokenCacheKeyPrefix)
  pure $ authTokenCacheKeyPrefix <> "revoked:" <> regToken

-- | Has to outlast any request that read the token from the DB before it was revoked.
tokenRevokedMarkerSecs :: Int
tokenRevokedMarkerSecs = 300

-- Check if token has been inactive for too long
checkTokenActivityInRedis ::
  (AuthFlow m r, Redis.HedisFlow m r) =>
  RegToken ->
  UTCTime ->
  m ()
checkTokenActivityInRedis token currentTime = do
  mbInactivityTimeout <- asks (.registrationTokenInactivityTimeout)
  -- Skip activity tracking completely when timeout is not configured
  whenJust mbInactivityTimeout $ \inactivityTimeout -> do
    key <- tokenActivityCacheKey token
    mbLastActivity <- Redis.get key

    -- Check inactivity timeout with Redis data if we have previous activity
    whenJust mbLastActivity $ \lastActivity -> do
      let timeDiff = diffUTCTime currentTime lastActivity
      when (timeDiff > fromIntegral (getSeconds inactivityTimeout)) $ do
        -- When token is expired due to inactivity, delete it from database first
        mbToken <- QR.findByToken token
        whenJust mbToken $ \regToken ->
          QR.deleteById regToken.id

        -- Clean up Redis keys (common for both cases)
        cleanCachedToken token
        -- Throw token expired error
        Utils.throwError TokenExpired

    -- Update activity timestamp (happens for both new and existing activities)
    updateTokenActivityInRedis token currentTime

-- Update token activity timestamp in Redis
updateTokenActivityInRedis ::
  (AuthFlow m r, Redis.HedisFlow m r) =>
  RegToken ->
  UTCTime ->
  m ()
updateTokenActivityInRedis token currentTime = do
  key <- tokenActivityCacheKey token
  -- Set activity with a TTL slightly longer than token expiry to ensure cleanup
  registrationTokenExpiry <- asks (.registrationTokenExpiry)
  let ttl = daysToSeconds registrationTokenExpiry + 86400 -- Add 1 day buffer
  Redis.setExp key currentTime (fromIntegral ttl)

verifyToken ::
  ( BeamFlow m r,
    HasFlowEnv m r '["registrationTokenExpiry" ::: Days]
  ) =>
  RegToken ->
  m DR.RegistrationToken
verifyToken regToken = do
  QR.findByToken regToken
    >>= Utils.fromMaybeM (InvalidToken regToken)
    >>= validateToken

validateToken ::
  ( BeamFlow m r,
    HasFlowEnv m r '["registrationTokenExpiry" ::: Days]
  ) =>
  DR.RegistrationToken ->
  m DR.RegistrationToken
validateToken sr = do
  unless (sr.enabled) $ Utils.throwError UserDisabled
  registrationTokenExpiry <- asks (.registrationTokenExpiry)
  let nominal = realToFrac . daysToSeconds $ registrationTokenExpiry
  expired <- Utils.isExpired nominal sr.createdAt
  when expired $ do
    QR.deleteById sr.id
    Utils.throwError TokenExpired
  -- No merchant/city check here any more: the token is identity-only. Whether
  -- the person may act on a given merchant/city is decided per request against
  -- merchant_access (handler entry for direct-dashboard; verifyDashboard and the
  -- management handlers for the legacy tree).
  return sr

-- | The sessions that would still be accepted on their next request. Expired rows stay in the table
-- until their token is used again, so a row alone does not mean the person is logged in.
filterActiveTokens ::
  (AuthFlow m r, Redis.HedisFlow m r) =>
  [DR.RegistrationToken] ->
  m [DR.RegistrationToken]
filterActiveTokens regTokens = do
  now <- getCurrentTime
  registrationTokenExpiry <- asks (.registrationTokenExpiry)
  mbInactivityTimeout <- asks (.registrationTokenInactivityTimeout)
  flip filterM regTokens $ \regToken -> do
    expired <- Utils.isExpired (realToFrac $ daysToSeconds registrationTokenExpiry) regToken.createdAt
    inactive <- case mbInactivityTimeout of
      Nothing -> pure False
      Just inactivityTimeout -> do
        mbLastActivity <- Redis.get =<< tokenActivityCacheKey regToken.token
        pure $ maybe False (\lastActivity -> diffUTCTime now lastActivity > fromIntegral (getSeconds inactivityTimeout)) mbLastActivity
    pure $ regToken.enabled && not expired && not inactive

cleanCachedTokens ::
  ( BeamFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text]
  ) =>
  Id DP.Person ->
  m ()
cleanCachedTokens personId = QR.findAllByPersonId personId >>= clearTokenCache

-- | Drop the Redis auth and activity entries for already-fetched tokens, so a caller handling
-- many people can load all their tokens in one query instead of one per person.
clearTokenCache ::
  ( Redis.HedisFlow m r,
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text]
  ) =>
  [DR.RegistrationToken] ->
  m ()
clearTokenCache regTokens =
  for_ regTokens $ \regToken -> cleanCachedToken regToken.token

-- | Drop the Redis cache (auth + activity) for a single token, leaving the
-- person's other sessions untouched. Used on logout so one session can be
-- ended without evicting the others.
--
-- The token is first marked as revoked, so a request that already read it from the DB does not
-- cache it again ('cacheVerifiedToken'). The marker only stops caching, it never rejects: this
-- also runs when a person is enabled, where the token stays valid.
cleanCachedToken ::
  ( Redis.HedisFlow m r,
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text]
  ) =>
  RegToken ->
  m ()
cleanCachedToken token = do
  revokedKey <- tokenRevokedKey token
  Redis.setExp revokedKey True tokenRevokedMarkerSecs
  deleteTokenCacheKeys token

deleteTokenCacheKeys ::
  ( Redis.HedisFlow m r,
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text]
  ) =>
  RegToken ->
  m ()
deleteTokenCacheKeys token = do
  key <- authTokenCacheKey token
  void $ Redis.del key
  activityKey <- tokenActivityCacheKey token
  void $ Redis.del activityKey

checkPasswordExpiry ::
  ( BeamFlow m r,
    HasFlowEnv m r '["passwordExpiryDays" ::: Maybe Int]
  ) =>
  DP.Person ->
  m ()
checkPasswordExpiry person = do
  when (isJust person.passwordHash) $ do
    now <- getCurrentTime
    envExpiryDays <- asks (.passwordExpiryDays)
    (mbPolicy :: Maybe DPP.PasswordPolicy) <- maybe (pure Nothing) CQMerchant.getPasswordPolicy person.merchantId
    let passwordExpiryDays = maybe envExpiryDays Just (mbPolicy >>= (.expiryDays))
    whenJust passwordExpiryDays $ \days -> do
      when (isNothing person.passwordUpdatedAt) $
        QPerson.updatePersonPasswordUpdatedAt person.id
      let passwordUpdatedAt = fromMaybe now person.passwordUpdatedAt
          secondsSinceUpdate = diffUTCTime now passwordUpdatedAt
          expiryLimit = fromIntegral days * 86400
      when (secondsSinceUpdate > expiryLimit) $
        throwError PasswordExpired

-- | An admin-assigned password is a one-shot credential: it may be exchanged for a new password
-- via changePasswordAfterExpiry, but never for a session. Enforced independently of
-- passwordExpiryDays so it holds even when password expiry is switched off.
--
-- Called both at login and at every token verification. The login check alone would be adequate
-- only because changePasswordByAdmin also destroys existing sessions; enforcing it here too means
-- the gate does not silently depend on that cleanup being remembered by future reset paths.
checkForcedPasswordChange ::
  (BeamFlow m r) =>
  DP.Person ->
  m ()
checkForcedPasswordChange person =
  when (person.forcePasswordChange == Just True) $
    -- A super-admin force reset can only be completed through the emailed link, so a leaked
    -- current password cannot complete it; an admin-assigned temporary password uses the popup.
    if person.forcePasswordResetViaEmail == Just True
      then throwError PasswordResetEmailRequired
      else throwError PasswordChangeRequired
