{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Tools.Auth.Common
  ( verifyPerson,
    VerifiedSession (..),
    Rotation (..),
    currentSuccessor,
    seedTokenActivity,
    cacheVerifiedToken,
    cacheSeconds,
    cleanCachedTokens,
    cleanCachedToken,
    clearTokenCache,
    filterActiveTokens,
    AuthFlow,
    SessionPolicyFlow,
    authTokenCacheKey,
    tokenActivityCacheKey,
    checkPasswordExpiry,
    checkForcedPasswordChange,
  )
where

import qualified Domain.Types.PasswordPolicy as DPP
import qualified Domain.Types.Person as DP
import qualified Domain.Types.RegistrationToken as DR
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.App
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Storage.Beam.BeamFlow
import qualified Storage.CachedQueries.Merchant as CQMerchant
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.RegistrationToken as QR
import Tools.Auth.SessionPolicy
import Tools.Error

type AuthFlow m r =
  ( BeamFlow m r,
    SessionPolicyFlow m r,
    HasFlowEnv m r '["authTokenCacheExpiry" ::: Seconds]
  )

-- | What decides whether a session token is still accepted.
type SessionPolicyFlow m r =
  ( Redis.HedisFlow m r,
    HasFlowEnv m r ["registrationTokenExpiry" ::: Days, "registrationTokenInactivityTimeout" ::: Maybe Seconds, "dashboardSessionRotation" ::: Maybe SessionRotationConfig],
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text]
  )

-- | A verified session, by the token it holds now. That is not the token the request presented when this request
-- replaced it, or when the presented one was replaced moments ago: whatever reads or ends the session by token
-- (its fleet selection, logout) must use this one.
data VerifiedSession = VerifiedSession
  { personId :: Id DP.Person,
    token :: RegToken
  }

-- | Whether the request can hand a replacement token back to the browser. Only a direct-dashboard request carrying
-- its token in the @token@ header can ('Tools.Auth.RotatedToken'). A replacement nobody hands back would end the
-- session once its grace period passes and the browser presents the replaced token again.
data Rotation = MayRotate | NeverRotate

-- | One token per person: the token resolves to a person id only. Merchant and
-- city are no longer carried by the token -- they arrive with each request (URL
-- for direct-dashboard, body/param for the legacy management endpoints) and are
-- authorized against the person's merchant_access set there.
--
-- Rotation replaces a login's token on its row and keeps the token it replaced ('DR.PreviousToken'). Presented within
-- the grace period, that previous token stands for the current one. Presented after it, it is a stolen or leaked copy,
-- or the browser lost the replacement: either way the login ends. Every server sharing the table reads this from the
-- row, whichever of them rotated the token.
verifyPerson ::
  AuthFlow m r =>
  Rotation ->
  RegToken ->
  m VerifiedSession
verifyPerson rotation presented = do
  -- Rotated on this server within its grace period: its Redis already names the current token.
  token <- fromMaybe presented <$> currentSuccessor presented
  key <- authTokenCacheKey token
  Redis.get key >>= \case
    Just personId -> do
      checkTokenActivity token
      pure VerifiedSession {personId, token}
    Nothing -> verifyFromDb rotation presented

verifyFromDb ::
  AuthFlow m r =>
  Rotation ->
  RegToken ->
  m VerifiedSession
verifyFromDb rotation presented = do
  regToken <- QR.findByTokenOrPrevious presented >>= fromMaybeM (InvalidToken presented)
  when (regToken.token /= presented) $ previousTokenPresented presented regToken
  let token = regToken.token
  unless regToken.enabled $ throwError UserDisabled
  -- No merchant/city check here: the token is identity-only. Whether the person may act on a given merchant/city is
  -- decided per request against merchant_access.
  checkTokenActivity token
  now <- getCurrentTime
  registrationTokenExpiry <- asks (.registrationTokenExpiry)
  mbRotation <- asks (.dashboardSessionRotation)
  let current = VerifiedSession {personId = regToken.personId, token}
  case tokenVerdict registrationTokenExpiry mbRotation now regToken of
    TokenLive deadline -> do
      authTokenCacheExpiry <- getSeconds <$> asks (.authTokenCacheExpiry)
      cacheVerifiedToken token regToken.personId $ cacheSeconds authTokenCacheExpiry (diffUTCTime deadline now)
      pure current
    TokenDueForRotation
      | MayRotate <- rotation,
        Just rotationCfg <- mbRotation -> do
        successor <- rotateToken rotationCfg regToken
        pure current {token = successor}
      -- Not cached, so the next request that can rotate it does.
      | otherwise -> pure current
    TokenLifetimeOver -> do
      endLogin regToken
      throwError TokenExpired
    SessionOver -> do
      endLogin regToken
      throwError TokenExpired

-- | A request presented the token its login's current one replaced.
previousTokenPresented :: AuthFlow m r => RegToken -> DR.RegistrationToken -> m ()
previousTokenPresented presented regToken = do
  now <- getCurrentTime
  mbRotation <- asks (.dashboardSessionRotation)
  case replacedVerdict mbRotation now <$> regToken.previous of
    Just (ReplacedWithinGrace secondsLeft) -> do
      -- So this server hands the current token back too ('Tools.Auth.RotatedToken'), whichever server rotated it.
      rotatedKey <- tokenRotatedKey presented
      void $ Redis.setNxExpire rotatedKey secondsLeft regToken.token
    _ -> do
      logWarning $ "Replaced dashboard token presented after its grace period; ending login " <> regToken.id.getId
      endLogin regToken
      throwError $ InvalidToken presented

-- | Replace a login's token. Requests racing on the same token all end up with one replacement: on one server the
-- first to claim it in Redis wins; across servers, the row says which replacement stands.
rotateToken ::
  AuthFlow m r =>
  SessionRotationConfig ->
  DR.RegistrationToken ->
  m RegToken
rotateToken rotationCfg old = do
  successor <- generateGUID
  now <- getCurrentTime
  let gracePeriod = getSeconds rotationCfg.gracePeriod
  rotatedKey <- tokenRotatedKey old.token
  won <- Redis.setNxExpire rotatedKey gracePeriod successor
  if won
    then do
      QR.rotateToken old.token successor now
      current <- maybe successor (.token) <$> QR.findById old.id
      when (current /= successor) $ Redis.setExp rotatedKey current gracePeriod
      seedTokenActivity current
      cleanCachedToken old.token
      pure current
    else awaitRotation (20 :: Int) old.id =<< (Redis.get rotatedKey >>= fromMaybeM (InvalidToken old.token))

-- | The winner of a rotation claim writes the row just after claiming. Wait for it, so that a request that lost the
-- claim goes on with a token the row already holds.
awaitRotation :: BeamFlow m r => Int -> Id DR.RegistrationToken -> RegToken -> m RegToken
awaitRotation attempts rowId successor = do
  rotated <- maybe True ((== successor) . (.token)) <$> QR.findById rowId
  if rotated || attempts <= 0
    then pure successor
    else do
      threadDelayMilliSec 50
      awaitRotation (attempts - 1) rowId successor

-- | End a login: its row, and this server's cache of its token.
endLogin ::
  ( BeamFlow m r,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text]
  ) =>
  DR.RegistrationToken ->
  m ()
endLogin regToken = do
  cleanCachedToken regToken.token
  QR.deleteById regToken.id

-- | The token that replaced this one on this server, following replacements made within their grace periods.
currentSuccessor ::
  ( Redis.HedisFlow m r,
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text]
  ) =>
  RegToken ->
  m (Maybe RegToken)
currentSuccessor = followReplacements (3 :: Int) Nothing

followReplacements ::
  ( Redis.HedisFlow m r,
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text]
  ) =>
  Int ->
  Maybe RegToken ->
  RegToken ->
  m (Maybe RegToken)
followReplacements 0 found _ = pure found
followReplacements hops found token = do
  rotatedKey <- tokenRotatedKey token
  Redis.get rotatedKey >>= \case
    Nothing -> pure found
    Just successor -> followReplacements (hops - 1) (Just successor) successor

-- | How long a verified token stays cached: never past the token's own next deadline, so the cache cannot
-- accept a token the DB would reject or skip a rotation that is due.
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
authTokenCacheKey = prefixedKey ""

tokenActivityCacheKey ::
  HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text] =>
  RegToken ->
  m Text
tokenActivityCacheKey = prefixedKey "activity:"

tokenRevokedKey ::
  HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text] =>
  RegToken ->
  m Text
tokenRevokedKey = prefixedKey "revoked:"

-- | Set when a token is replaced, for its grace period: the token that replaced it.
tokenRotatedKey ::
  HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text] =>
  RegToken ->
  m Text
tokenRotatedKey = prefixedKey "rotated:"

prefixedKey ::
  HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text] =>
  Text ->
  RegToken ->
  m Text
prefixedKey kind regToken = do
  authTokenCacheKeyPrefix <- asks (.authTokenCacheKeyPrefix)
  pure $ authTokenCacheKeyPrefix <> kind <> regToken

-- | Has to outlast any request that read the token from the DB before it was revoked.
tokenRevokedMarkerSecs :: Int
tokenRevokedMarkerSecs = 300

-- | With an inactivity timeout, each request records when the token was last used, and a token unused for longer
-- than the timeout ends its session.
checkTokenActivity ::
  AuthFlow m r =>
  RegToken ->
  m ()
checkTokenActivity token = do
  now <- getCurrentTime
  idle <- tokenIdle now token
  when idle $ do
    QR.findByToken token >>= traverse_ endLogin
    cleanCachedToken token
    throwError TokenExpired
  seedTokenActivity token

-- | Record that a token is in use now. Nothing to do without an inactivity timeout.
--
-- The record outlives the token, so a token left idle is still seen as idle when it comes back.
seedTokenActivity ::
  ( Redis.HedisFlow m r,
    HasFlowEnv m r ["registrationTokenExpiry" ::: Days, "registrationTokenInactivityTimeout" ::: Maybe Seconds],
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text]
  ) =>
  RegToken ->
  m ()
seedTokenActivity token = do
  mbInactivityTimeout <- asks (.registrationTokenInactivityTimeout)
  whenJust mbInactivityTimeout $ \_ -> do
    now <- getCurrentTime
    registrationTokenExpiry <- asks (.registrationTokenExpiry)
    key <- tokenActivityCacheKey token
    Redis.setExp key now (fromIntegral $ daysToSeconds registrationTokenExpiry + 86400)

-- | Whether a token went unused for longer than the inactivity timeout. A token with no record is not idle: each
-- server keeps its own record, and a token in use on another server has none here yet.
tokenIdle ::
  ( Redis.HedisFlow m r,
    HasFlowEnv m r '["registrationTokenInactivityTimeout" ::: Maybe Seconds],
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text]
  ) =>
  UTCTime ->
  RegToken ->
  m Bool
tokenIdle now token =
  asks (.registrationTokenInactivityTimeout) >>= \case
    Nothing -> pure False
    Just inactivityTimeout -> do
      mbLastUsed <- Redis.get @UTCTime =<< tokenActivityCacheKey token
      pure $ maybe False (\lastUsed -> diffUTCTime now lastUsed > fromIntegral (getSeconds inactivityTimeout)) mbLastUsed

-- | The sessions that would still be accepted on their next request. Expired rows stay in the table
-- until their token is used again, so a row alone does not mean the person is logged in.
filterActiveTokens ::
  SessionPolicyFlow m r =>
  [DR.RegistrationToken] ->
  m [DR.RegistrationToken]
filterActiveTokens regTokens = do
  now <- getCurrentTime
  registrationTokenExpiry <- asks (.registrationTokenExpiry)
  mbRotation <- asks (.dashboardSessionRotation)
  flip filterM regTokens $ \regToken -> do
    idle <- tokenIdle now regToken.token
    pure $ regToken.enabled && not idle && accepted (tokenVerdict registrationTokenExpiry mbRotation now regToken)
  where
    accepted = \case
      TokenLive _ -> True
      TokenDueForRotation -> True
      TokenLifetimeOver -> False
      SessionOver -> False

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
