{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Which requests are logins, the login routing switch, and small readers the
-- cross-cloud proxy uses to find where a login belongs.
module Utils.Common.CrossCloudProxy.LoginRoutes
  ( AuthRoute (..),
    LoginKind (..),
    authRouteOf,
    forwarderConfigId,
    parseForwarderEnabled,
    LoginRoutingConfig (..),
    loginRoutingConfigId,
    loginRoutingOff,
    parseLoginRoutingConfig,
    routesLoginForCity,
    UnverifiedIdToken (..),
    readUnverifiedIdToken,
    appSecretCodeOf,
    cloudOfAuthId,
    cloudOfShortId,
    cloudOfAnyId,
    WebhookIdSource (..),
    WebhookResolve (..),
    WebhookCloudRule (..),
    webhookIdOf,
    webhookForwarderConfigId,
    cloudBaseUrlsFrom,
    firstCompleteOwner,
  )
where

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as AKey
import qualified Data.Aeson.KeyMap as AKM
import qualified Data.Aeson.Types as A
import qualified Data.ByteString.Lazy as LBS
import qualified Data.List as L
import qualified Data.Map as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import Kernel.Prelude
import Kernel.Types.CloudTag (cloudCodeOfId, cloudCodeOfShortId)
import Kernel.Types.Version (CloudType (..), cloudTypeFromCode)
import qualified Network.HTTP.Types as HttpTypes
import qualified Network.Wai as Wai
import qualified Web.JWT as JWT

data AuthRoute
  = -- | A login's first call, routed by the city in its body
    LoginStart LoginKind
  | -- | @verify@, @resend@, email @verify/v2@: routed by the cloud tag on @authId@
    AuthById Text
  | -- | @get-token@: routed by the cloud tag on @appSecretCode@ (old numeric codes stay local)
    ByTempAppCode
  deriving (Eq, Show)

data LoginKind
  = -- | @POST <prefix>/auth@
    OtpLogin
  | -- | @POST <prefix>/auth/email/v2@
    EmailOtpLogin
  | -- | @POST <prefix>/social/login@
    SocialLogin
  | -- | @POST <prefix>/social/login/v2@, with its @x-forwarded-for@ and @x-package@: finding a
    -- Truecaller login's rider calls Truecaller, which is limited per user IP and set up per app
    SocialLoginV2 (Maybe Text) (Maybe Text)
  | -- | @POST <prefix>/auth/signature@
    SignatureLogin
  | -- | @POST <prefix>/auth/password@
    PasswordLogin
  | -- | @POST <prefix>/auth/attestation/ios/key@
    AttestKeyRegistration
  deriving (Eq, Show)

-- | Login endpoints, identical in both apps after the UI prefix.
authRouteOf :: Wai.Request -> Maybe AuthRoute
authRouteOf req
  | Wai.requestMethod req /= HttpTypes.methodPost = Nothing
  | otherwise = case drop 1 (Wai.pathInfo req) of
    ["auth"] -> Just (LoginStart OtpLogin)
    ["auth", "email", "v2"] -> Just (LoginStart EmailOtpLogin)
    ["social", "login"] -> Just (LoginStart SocialLogin)
    ["social", "login", "v2"] -> Just (LoginStart (SocialLoginV2 (headerText "x-forwarded-for") (headerText "x-package")))
    ["auth", "signature"] -> Just (LoginStart SignatureLogin)
    ["auth", "password"] -> Just (LoginStart PasswordLogin)
    ["auth", "attestation", "ios", "key"] -> Just (LoginStart AttestKeyRegistration)
    ["auth", "get-token"] -> Just ByTempAppCode
    ["auth", authId, "verify"] -> Just (AuthById authId)
    ["auth", "otp", authId, "resend"] -> Just (AuthById authId)
    ["auth", "email", authId, "verify", "v2"] -> Just (AuthById authId)
    _ -> Nothing
  where
    headerText headerName = TE.decodeUtf8With TE.lenientDecode <$> L.lookup headerName (Wai.requestHeaders req)

forwarderConfigId :: Text
forwarderConfigId = "cross_cloud_forwarder"

newtype ForwarderConfig = ForwarderConfig Bool

instance FromJSON ForwarderConfig where
  parseJSON = A.withObject "ForwarderConfig" $ \obj -> ForwarderConfig <$> obj A..: "enabled"

parseForwarderEnabled :: Text -> Either String Bool
parseForwarderEnabled raw = (\(ForwarderConfig isEnabled) -> isEnabled) <$> A.eitherDecodeStrict (TE.encodeUtf8 raw)

-- | Login routing switch (system config), e.g.
-- @{"enabled": true, "merchantOperatingCityIds": ["<id>"]}@.
-- Empty city list = every city. Missing or invalid = off.
data LoginRoutingConfig = LoginRoutingConfig
  { enabled :: Bool,
    merchantOperatingCityIds :: [Text]
  }
  deriving (Eq, Show)

instance FromJSON LoginRoutingConfig where
  parseJSON = A.withObject "LoginRoutingConfig" $ \obj ->
    LoginRoutingConfig
      <$> obj A..:? "enabled" A..!= False
      <*> obj A..:? "merchantOperatingCityIds" A..!= []

loginRoutingConfigId :: Text
loginRoutingConfigId = "route_auth_by_city"

loginRoutingOff :: LoginRoutingConfig
loginRoutingOff = LoginRoutingConfig False []

parseLoginRoutingConfig :: Text -> Either String LoginRoutingConfig
parseLoginRoutingConfig = A.eitherDecodeStrict . TE.encodeUtf8

-- | True if a login for this city should be routed.
routesLoginForCity :: LoginRoutingConfig -> Text -> Bool
routesLoginForCity routingConfig cityId =
  routingConfig.enabled && (null routingConfig.merchantOperatingCityIds || cityId `elem` routingConfig.merchantOperatingCityIds)

-- | Google/Apple token claims, read WITHOUT checking the token. Only used to pick a
-- cloud; that cloud verifies the token. Never use it to log anyone in.
data UnverifiedIdToken = UnverifiedIdToken
  { idTokenSubject :: Text,
    idTokenEmail :: Maybe Text,
    idTokenEmailVerified :: Bool,
    idTokenIsPrivateEmail :: Bool
  }
  deriving (Eq, Show)

-- | Reads claims the same way the real verifier does. 'Nothing' if malformed or no subject.
readUnverifiedIdToken :: Text -> Maybe UnverifiedIdToken
readUnverifiedIdToken idToken = do
  unverified <- JWT.decode idToken
  let claimsSet = JWT.claims unverified
      extraClaims = JWT.unClaimsMap (JWT.unregisteredClaims claimsSet)
  subject <- JWT.stringOrURIToText <$> JWT.sub claimsSet
  pure
    UnverifiedIdToken
      { idTokenSubject = subject,
        idTokenEmail = case Map.lookup "email" extraClaims of
          Just (A.String email) -> Just email
          _ -> Nothing,
        idTokenEmailVerified = claimBool "email_verified" extraClaims,
        idTokenIsPrivateEmail = claimBool "is_private_email" extraClaims
      }
  where
    claimBool claimName tokenClaims = case Map.lookup claimName tokenClaims of
      Just (A.Bool claimValue) -> claimValue
      Just (A.String "true") -> True
      _ -> False

-- | The @appSecretCode@ of a @get-token@ body.
appSecretCodeOf :: LBS.ByteString -> Maybe Text
appSecretCodeOf getTokenBody = A.decode getTokenBody >>= A.parseMaybe (A.withObject "GetTokenReq" (A..: "appSecretCode"))

cloudOfShortId :: Text -> Maybe CloudType
cloudOfShortId shortId = cloudCodeOfShortId (dropGatewayPrefix "P-" (dropGatewayPrefix "test-" shortId)) >>= cloudTypeFromCode
  where
    dropGatewayPrefix prefix t = fromMaybe t (T.stripPrefix prefix t)

-- | The cloud that created an id, from its cloud tag; 'Nothing' for an untagged id.
cloudOfAuthId :: Text -> Maybe CloudType
cloudOfAuthId authId = cloudCodeOfId authId >>= cloudTypeFromCode

cloudOfAnyId :: Text -> Maybe CloudType
cloudOfAnyId anyId = case cloudOfAuthId anyId of
  Just cloud -> Just cloud
  Nothing -> cloudOfShortId anyId

-- | Where a webhook carries the identifier of the thing it is about.
data WebhookIdSource
  = FromBodyField [Text]
  | FromQueryParam Text
  | FromHeader Text
  | NoIdentifier
  deriving (Eq, Show)

-- | How that identifier names the cloud that holds the thing: its own cloud tag, or
-- a lookup of the thing (by the name the app registers) that returns the cloud it lives in.
data WebhookResolve
  = TaggedAny
  | TaggedId
  | -- | A short id whose last character is the cloud digit (ids from @generateShortId@)
    TaggedShortId
  | LookupEntity Text
  | FixedCloud CloudType
  deriving (Eq, Show)

-- | Where a webhook's identifier is and how it names the cloud. The webhook is handled on
-- that cloud, whichever cloud it arrived on.
data WebhookCloudRule = WebhookCloudRule
  { webhookIdSource :: WebhookIdSource,
    webhookResolve :: WebhookResolve
  }
  deriving (Eq, Show)

webhookIdOf :: WebhookIdSource -> Wai.Request -> Maybe A.Value -> Maybe Text
webhookIdOf source req mbBody = case source of
  FromBodyField path -> mbBody >>= digString path
  FromQueryParam name -> case lookup (TE.encodeUtf8 name) (Wai.queryString req) of
    Just (Just value) -> Just (TE.decodeUtf8With TE.lenientDecode value)
    _ -> Nothing
  FromHeader name -> TE.decodeUtf8With TE.lenientDecode <$> L.lookup (fromString (T.unpack name)) (Wai.requestHeaders req)
  NoIdentifier -> Nothing
  where
    digString [] = \case
      A.String text -> Just text
      _ -> Nothing
    digString (key : rest) = \case
      A.Object obj -> AKM.lookup (AKey.fromText key) obj >>= digString rest
      _ -> Nothing

webhookForwarderConfigId :: Text
webhookForwarderConfigId = "cross_cloud_webhook_forwarder"

-- | Each cloud's URL, from the Cloud Switch rows (cities, then merchants). First complete row wins.
cloudBaseUrlsFrom :: [(Maybe CloudType, Maybe BaseUrl)] -> [(CloudType, BaseUrl)]
cloudBaseUrlsFrom rows =
  L.nubBy (\a b -> fst a == fst b) [(cloud, url) | (Just cloud, Just url) <- rows, cloud /= UNAVAILABLE]

-- | A city's owning cloud: the city's row, else its merchant's. Stops at the first complete row.
firstCompleteOwner :: Monad m => [m (Maybe CloudType, Maybe BaseUrl)] -> m (Maybe (CloudType, BaseUrl))
firstCompleteOwner = \case
  [] -> pure Nothing
  lookupRow : laterRows ->
    lookupRow >>= \case
      (Just cloud, Just url) -> pure (Just (cloud, url))
      _ -> firstCompleteOwner laterRows
