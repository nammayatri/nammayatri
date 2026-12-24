-- | Citizen sign-in. Permit sessions live only in Redis under their own keys, so
-- a permit token is never accepted by the host's own token checks.
module SharedLogic.Permit.Auth
  ( PermitSession (..),
    sendLoginOtp,
    verifyLoginOtp,
    authenticate,
    logout,
  )
where

import qualified Crypto.Random as Random
import Data.ByteArray.Encoding (Base (Base64URLUnpadded), convertToBase)
import qualified Data.ByteString as BS
import qualified Data.Text.Encoding as TE
import Domain.Types.Merchant (Merchant)
import Domain.Types.MerchantOperatingCity (MerchantOperatingCity)
import Domain.Types.Person (Person)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import SharedLogic.Permit.Otp
import SharedLogic.Permit.Types (PermitFlow, isMobileNumber)

data PermitSession = PermitSession
  { applicantId :: Id Person,
    merchantId :: Id Merchant,
    merchantOperatingCityId :: Id MerchantOperatingCity
  }
  deriving (Generic, ToJSON, FromJSON)

sessionTtlSeconds :: Int
sessionTtlSeconds = 24 * 3600

sessionKey :: Text -> Text
sessionKey token = "permit:citizenSession:" <> sha256Hex token

loginSlot :: Id Merchant -> Text -> Text -> OtpSlot
loginSlot merchant countryCode mobile = OtpSlot ("login:" <> merchant.getId <> ":" <> sha256Hex (countryCode <> mobile))

randomToken :: MonadIO m => m Text
randomToken = do
  bytes <- liftIO (Random.getRandomBytes 32 :: IO BS.ByteString)
  pure $ TE.decodeUtf8 (convertToBase Base64URLUnpadded bytes)

sendLoginOtp :: (CacheFlow m r, MonadFlow m) => PermitHost m -> Id Merchant -> Maybe Text -> Text -> Text -> m ()
sendLoginOtp host merchant mbClientAddress countryCode mobile = do
  unless (isMobileNumber mobile) $ throwError $ InvalidRequest "Enter a 10-digit mobile number starting with 6, 7, 8 or 9."
  limitHits ("loginOtp:" <> merchant.getId <> ":" <> sha256Hex (countryCode <> mobile)) 5 600
  limitHits ("loginOtpAddress:" <> sha256Hex (fromMaybe "unknown" mbClientAddress)) 50 600
  issueOtp host (loginSlot merchant countryCode mobile) "" countryCode mobile

verifyLoginOtp ::
  PermitFlow m r =>
  PermitHost m ->
  Id Merchant ->
  Id MerchantOperatingCity ->
  Text ->
  Text ->
  Text ->
  m Text
verifyLoginOtp host merchant city countryCode mobile code = do
  let slot = loginSlot merchant countryCode mobile
  checkOtp slot "" code
  discardOtp slot
  applicantId <- host.citizenFor countryCode mobile
  token <- randomToken
  Redis.setExp (sessionKey token) PermitSession {applicantId, merchantId = merchant, merchantOperatingCityId = city} sessionTtlSeconds
  pure token

authenticate :: (CacheFlow m r, MonadFlow m) => Maybe Text -> m PermitSession
authenticate mbToken = do
  token <- mbToken & fromMaybeM (InvalidToken "missing")
  Redis.safeGet (sessionKey token) >>= fromMaybeM (InvalidToken "expired or unknown")

logout :: (CacheFlow m r, MonadFlow m) => Maybe Text -> m ()
logout = traverse_ (Redis.del . sessionKey)
