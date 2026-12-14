{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# LANGUAGE PackageImports #-}

-- | Redis state of the emailed one-time reset links (forgot password, force reset), shared by the
-- code that issues and uses links (ForgotPassword) and the code that must cancel them when a
-- password changes some other way (Person).
--
-- Only hashes are stored: sha256(token) -> person id, and person -> sha256(token) of their newest link.
module Domain.Action.Dashboard.ResetLink
  ( sha256Hex,
    tokenKey,
    claimKey,
    personLinkKey,
    issueLockKey,
    withIssueLock,
    cancelResetLink,
    cancelResetLinks,
    issueResetLink,
  )
where

-- Package-qualified: the passkey feature adds a crypton dependency, which also exposes
-- Crypto.Hash. This binding is cryptonite's (unchanged behaviour).
import "cryptonite" Crypto.Hash (SHA256 (..), hashWith)
import "cryptonite" Crypto.Random (getRandomBytes)
import Data.ByteArray.Encoding (Base (Base64URLUnpadded), convertToBase)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Domain.Types.Person as DP
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common

sha256Hex :: Text -> Text
sha256Hex = show . hashWith SHA256 . TE.encodeUtf8

tokenKey :: Text -> Text
tokenKey tokenHash = "Dashboard:ForgotPassword:Token:" <> tokenHash

-- | Set once, atomically, by the request that uses the link.
claimKey :: Text -> Text
claimKey tokenHash = "Dashboard:ForgotPassword:Claimed:" <> tokenHash

personLinkKey :: Id DP.Person -> Text
personLinkKey personId = "Dashboard:ForgotPassword:Person:" <> personId.getId

-- | Serialises issuing links for one person, so two simultaneous requests cannot both leave a live link.
issueLockKey :: Id DP.Person -> Text
issueLockKey personId = "Dashboard:ForgotPassword:Issue:" <> personId.getId

-- | Runs the action holding the person's issue lock, waiting up to ~5 s for it. If the lock is
-- still held after that (e.g. a crashed request; the lock itself expires after 5 s), the action
-- runs anyway: issuing the link matters more than the rare chance of two live links.
withIssueLock :: (MonadFlow m, MonadMask m, Redis.HedisFlow m r) => Id DP.Person -> m () -> m ()
withIssueLock personId action = attempt (50 :: Int)
  where
    key = issueLockKey personId
    attempt retriesLeft = do
      locked <- Redis.tryLockRedis key 5
      if locked
        then action `finally` Redis.unlockRedis key
        else
          if retriesLeft <= 0
            then action
            else threadDelayMilliSec 100 >> attempt (retriesLeft - 1)

-- | Any password change cancels the person's outstanding reset link.
cancelResetLink :: (MonadFlow m, Redis.HedisFlow m r) => Id DP.Person -> m ()
cancelResetLink personId = do
  Redis.get @Text (personLinkKey personId) >>= mapM_ (Redis.del . tokenKey)
  Redis.del (personLinkKey personId)

cancelResetLinks :: (MonadFlow m, Redis.HedisFlow m r) => [Id DP.Person] -> m ()
cancelResetLinks = mapM_ cancelResetLink

issueResetLink ::
  (MonadFlow m, MonadMask m, Redis.HedisFlow m r, HasFlowEnv m r '["controlCentreUrl" ::: Maybe Text]) =>
  Int ->
  Id DP.Person ->
  m (Maybe Text)
issueResetLink ttlInSecs personId = do
  mbControlCentreUrl <- asks (.controlCentreUrl)
  forM mbControlCentreUrl $ \controlCentreUrl -> do
    randomBytes <- liftIO (getRandomBytes 32 :: IO BS.ByteString)
    let token = TE.decodeUtf8 (convertToBase Base64URLUnpadded randomBytes)
        tokenHash = sha256Hex token
    withIssueLock personId $ do
      cancelResetLink personId
      Redis.setExp (tokenKey tokenHash) personId.getId ttlInSecs
      Redis.setExp (personLinkKey personId) tokenHash ttlInSecs
    pure $ T.dropWhileEnd (== '/') controlCentreUrl <> "/reset-password#token=" <> token
