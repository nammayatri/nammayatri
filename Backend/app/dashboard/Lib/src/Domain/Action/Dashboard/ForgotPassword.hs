{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# LANGUAGE PackageImports #-}

-- | Self-service "forgot password" for Control Centre users, by email link.
--
-- 1. 'forgotPassword' (no login): for an eligible account, issue a random one-time token and email
--    a link @{controlCentreUrl}/reset-password#token=…@. The answer is the same for every email,
--    so the endpoint cannot be used to find out which emails have accounts.
-- 2. 'resetPassword' (no login): the token proves the person opened that email; set the new
--    password, end every session, write an audit row and send a "password changed" email.
--
-- Only a SHA-256 hash of the token is kept (in Redis, 30 minutes), so a Redis dump cannot be used to
-- reset anyone. Requesting a new link invalidates the previous one.
module Domain.Action.Dashboard.ForgotPassword
  ( ForgotPasswordReq (..),
    ForgotPasswordRes (..),
    ResetPasswordReq (..),
    forgotPassword,
    resetPassword,
  )
where

-- Package-qualified: the passkey feature adds a crypton dependency, which also exposes
-- Crypto.Random. This binding is cryptonite's (unchanged behaviour).
import "cryptonite" Crypto.Random (getRandomBytes)
import Data.ByteArray.Encoding (Base (Base64URLUnpadded), convertToBase)
import qualified Data.ByteString as BS
import qualified Data.HashMap.Strict as HM
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Domain.Action.Dashboard.PasswordEmail (buildPasswordEmailTargets, sendPasswordEmail)
import Domain.Action.Dashboard.Person (validateStrongPassword)
import Domain.Action.Dashboard.ResetLink
import qualified Domain.Types.Person as DP
import qualified Domain.Types.ServerName as DTServer
import qualified Domain.Types.Transaction as DT
import Kernel.External.Encryption (getDbHash)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.APISuccess (APISuccess (..))
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Types.SlidingWindowLimiter (APIRateLimitOptions (..))
import Kernel.Utils.Common
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions)
import qualified SharedLogic.Transaction as STransaction
import Storage.Beam.BeamFlow
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.RegistrationToken as QReg
import qualified Storage.Queries.Transaction as QT
import qualified Tools.Auth.Common as Auth
import qualified Tools.InternalClient as InternalClient

newtype ForgotPasswordReq = ForgotPasswordReq
  { email :: Text
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

newtype ForgotPasswordRes = ForgotPasswordRes
  { message :: Text
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

-- | Carries the one-time token and the new password: never log it.
data ResetPasswordReq = ResetPasswordReq
  { token :: Text,
    newPassword :: Text
  }
  deriving (Generic, FromJSON, ToJSON, ToSchema)

linkTtlInSecs :: Int
linkTtlInSecs = 30 * 60

-- | At most 3 link requests per email per day (sliding 24-hour window).
forgotPasswordRateLimit :: APIRateLimitOptions
forgotPasswordRateLimit = APIRateLimitOptions {limit = 3, limitResetTimeInSec = 24 * 60 * 60}

sameAnswer :: Text
sameAnswer = "If an account exists for this email, we've sent a link to reset your password. The link expires in 30 minutes."

invalidLink :: Text
invalidLink = "This reset link is invalid or has expired. Request a new one."

-- | Every forgotPassword answer takes at least this long, so the time to answer does not reveal
-- whether the email has an account (a real account does a little more work before answering).
minimumAnswerTime :: NominalDiffTime
minimumAnswerTime = 0.3

-- | The rate-limit key holds the email's hash, never the email.
hitsCountKey :: Text -> Text
hitsCountKey email = "Dashboard:ForgotPassword:HitsCount:" <> sha256Hex email

-- | Only users who log in with an email and a password can reset this way.
isEligible :: DP.Person -> Bool
isEligible p = isJust p.passwordHash && isJust p.email

forgotPassword ::
  ( BeamFlow m r,
    MonadMask m,
    EncFlow m r,
    CoreMetrics m,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["controlCentreUrl" ::: Maybe Text],
    HasFlowEnv m r '["dataServers" ::: [DTServer.DataServer]],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl]
  ) =>
  ForgotPasswordReq ->
  m ForgotPasswordRes
forgotPassword req = do
  startedAt <- getCurrentTime
  let email = T.toLower (T.strip req.email)
  checkSlidingWindowLimitWithOptions (hitsCountKey email) forgotPasswordRateLimit
  mbPerson <-
    if T.isInfixOf "@" email
      then QP.findByEmail email
      else pure Nothing
  whenJust (mfilter isEligible mbPerson) $ \person -> do
    mbControlCentreUrl <- asks (.controlCentreUrl)
    case mbControlCentreUrl of
      Nothing -> logWarning $ "controlCentreUrl is not configured; no forgot password link sent for person " <> person.id.getId
      Just controlCentreUrl -> do
        randomBytes <- liftIO (getRandomBytes 32 :: IO BS.ByteString)
        let token = TE.decodeUtf8 (convertToBase Base64URLUnpadded randomBytes)
            tokenHash = sha256Hex token
            -- After '#', so the token never reaches web server logs or Referer headers.
            link = T.dropWhileEnd (== '/') controlCentreUrl <> "/reset-password#token=" <> token
        -- Only the newest link works. The lock makes "cancel the previous link, store the new one"
        -- one step, so two simultaneous requests cannot both leave a working link.
        withIssueLock person.id $ do
          cancelResetLink person.id
          Redis.setExp (tokenKey tokenHash) person.id.getId linkTtlInSecs
          Redis.setExp (personLinkKey person.id) tokenHash linkTtlInSecs
        targets <- buildPasswordEmailTargets [person]
        fork "forgotPassword:email" $ forM_ targets (sendPasswordEmail InternalClient.FORGOT_PASSWORD (Just link))
        logInfo $ "Forgot password link issued for person " <> person.id.getId
  -- Same answer, and at least the same time, for every email.
  elapsed <- (`diffUTCTime` startedAt) <$> getCurrentTime
  when (elapsed < minimumAnswerTime) $
    threadDelayMilliSec (Milliseconds $ ceiling ((minimumAnswerTime - elapsed) * 1000))
  pure ForgotPasswordRes {message = sameAnswer}

resetPassword ::
  ( BeamFlow m r,
    MonadMask m,
    EncFlow m r,
    CoreMetrics m,
    Redis.HedisFlow m r,
    HasFlowEnv m r '["authTokenCacheKeyPrefix" ::: Text],
    HasFlowEnv m r '["dataServers" ::: [DTServer.DataServer]],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl]
  ) =>
  ResetPasswordReq ->
  m APISuccess
resetPassword req = do
  let tokenHash = sha256Hex (T.strip req.token)
  personIdText <- Redis.get @Text (tokenKey tokenHash) >>= fromMaybeM (InvalidRequest invalidLink)
  let personId = Id personIdText :: Id DP.Person
  person <- QP.findById personId >>= fromMaybeM (InvalidRequest invalidLink)
  unless (isEligible person) $ throwError (InvalidRequest invalidLink)
  -- Password rules are checked before the token is used up, so a rejected password does not
  -- cost the user their link.
  validateStrongPassword req.newPassword
  newHash <- getDbHash req.newPassword
  when (Just newHash == person.passwordHash) $
    throwError $ InvalidRequest "New password must be different from your current password."
  -- One use only, even when the link is submitted twice at the same moment: only the request
  -- that claims it (an atomic SET NX) goes on.
  claimed <- Redis.setNxExpire (claimKey tokenHash) linkTtlInSecs True
  unless claimed $ throwError (InvalidRequest invalidLink)
  -- Sessions end before the password is saved, and the link is used up only after both have
  -- succeeded: a failure part-way releases the claim, so the same link can simply be retried, and
  -- a new password is never left in place next to sessions opened with the old one.
  -- Session rows are deleted before the Redis entries are cleared, as in forcePasswordReset.
  result <- try @_ @SomeException $ do
    tokens <- QReg.findAllByPersonIds [personId]
    QReg.deleteAllByPersonIds [personId]
    Auth.clearTokenCache tokens
    QP.updatePersonPassword personId newHash
  case result of
    Left err -> do
      Redis.del (claimKey tokenHash)
      throwM err
    Right () -> cancelResetLink personId
  transaction <- STransaction.buildDashboardAuthTransaction DT.DashboardUserResetPasswordViaEmail personId person.merchantId
  QT.createDashboardTransaction transaction {DT.request = Just personId.getId}
  targets <- buildPasswordEmailTargets [person]
  fork "resetPassword:passwordChangedEmail" $ forM_ targets (sendPasswordEmail InternalClient.PASSWORD_CHANGED Nothing)
  logInfo $ "Password reset by email link for person " <> personId.getId
  pure Success
