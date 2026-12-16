{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

  is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

  or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

  the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Truecaller.Types
  ( TruecallerLoginConfig (..),
    truecallerLoginConfigId,
    parseTruecallerLoginConfig,
    clientIdFor,
    TokenReq (..),
    TokenRes (..),
    UserInfo (..),
    VerifiedProfile (..),
    toVerifiedProfile,
    plausibleCredentials,
    loginRecordKey,
  )
where

import Crypto.Hash (SHA256 (..), hashWith)
import qualified Data.Aeson as A
import Data.ByteString (ByteString)
import Data.Char (isAlphaNum, isAscii, isControl, isDigit, isSpace)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Kernel.Prelude
import Web.FormUrlEncoded (ToForm (..))

-- | Truecaller login switch (system config @truecaller_login@): our Truecaller client id
-- for each merchant, e.g. @{"clientIds": {"NAMMA_YATRI": "<client id>"}}@.
-- A merchant that is not listed has Truecaller login off.
-- @loginsPerIpPerMinute@ is optional. Many riders can share one mobile network IP.
data TruecallerLoginConfig = TruecallerLoginConfig
  { clientIds :: Map.Map Text Text,
    loginsPerIpPerMinute :: Int
  }
  deriving (Show, Eq)

instance FromJSON TruecallerLoginConfig where
  parseJSON = A.withObject "TruecallerLoginConfig" $ \obj ->
    TruecallerLoginConfig
      <$> obj A..:? "clientIds" A..!= Map.empty
      <*> obj A..:? "loginsPerIpPerMinute" A..!= 30

truecallerLoginConfigId :: Text
truecallerLoginConfigId = "truecaller_login"

parseTruecallerLoginConfig :: Text -> Either String TruecallerLoginConfig
parseTruecallerLoginConfig = A.eitherDecodeStrict . TE.encodeUtf8

clientIdFor :: Text -> TruecallerLoginConfig -> Maybe Text
clientIdFor merchantShortId config =
  Map.lookup merchantShortId config.clientIds >>= \clientId ->
    if T.null clientId then Nothing else Just clientId

data TokenReq = TokenReq
  { clientId :: Text,
    authorizationCode :: Text,
    codeVerifier :: Text
  }

instance ToForm TokenReq where
  toForm TokenReq {..} =
    toForm
      ( [ ("grant_type", "authorization_code"),
          ("client_id", clientId),
          ("code", authorizationCode),
          ("code_verifier", codeVerifier)
        ] ::
          [(Text, Text)]
      )

newtype TokenRes = TokenRes
  { accessToken :: Text
  }

instance FromJSON TokenRes where
  parseJSON = A.withObject "TokenRes" $ \obj -> TokenRes <$> obj A..: "access_token"

data UserInfo = UserInfo
  { phoneNumber :: Text,
    phoneNumberVerified :: Bool,
    phoneNumberCountryCode :: Text,
    givenName :: Maybe Text,
    familyName :: Maybe Text
  }

instance FromJSON UserInfo where
  parseJSON = A.withObject "UserInfo" $ \obj ->
    UserInfo
      <$> obj A..: "phone_number"
      <*> obj A..:? "phone_number_verified" A..!= False
      <*> obj A..: "phone_number_country_code"
      <*> obj A..:? "given_name"
      <*> obj A..:? "family_name"

-- | A phone number Truecaller vouches for, in the form the apps store it.
data VerifiedProfile = VerifiedProfile
  { mobileCountryCode :: Text,
    mobileNumber :: Text,
    firstName :: Maybe Text,
    lastName :: Maybe Text
  }
  deriving (Eq, Generic, ToJSON, FromJSON)

-- | 'Nothing' unless Truecaller marks the number verified and it is an Indian mobile number.
toVerifiedProfile :: UserInfo -> Maybe VerifiedProfile
toVerifiedProfile userInfo = do
  guard userInfo.phoneNumberVerified
  guard (T.toUpper userInfo.phoneNumberCountryCode == "IN")
  mobileNumber <- indianMobileNumber userInfo.phoneNumber
  pure
    VerifiedProfile
      { mobileCountryCode = "+91",
        mobileNumber,
        firstName = cleanName userInfo.givenName,
        lastName = cleanName userInfo.familyName
      }

-- | The 10-digit number out of @+919876543210@, @919876543210@ or @9876543210@.
indianMobileNumber :: Text -> Maybe Text
indianMobileNumber rawNumber = do
  let digits = fromMaybe rawNumber (T.stripPrefix "+" rawNumber)
  localNumber <- if T.length digits == 12 then T.stripPrefix "91" digits else Just digits
  guard (T.length localNumber == 10 && T.all isDigit localNumber)
  guard (T.take 1 localNumber `elem` ["6", "7", "8", "9"])
  pure localNumber

cleanName :: Maybe Text -> Maybe Text
cleanName mbName = do
  name <- T.take 100 . T.strip <$> mbName
  guard (not $ T.null name)
  pure name

-- | Cheap shape check before any outside call. A code verifier is 43 to 128 unreserved
-- characters (RFC 7636); the code's own format is Truecaller's.
plausibleCredentials :: Text -> Text -> Bool
plausibleCredentials authorizationCode codeVerifier =
  not (T.null authorizationCode)
    && T.length authorizationCode <= 2048
    && T.all (\c -> isAscii c && not (isSpace c) && not (isControl c)) authorizationCode
    && T.length codeVerifier >= 43
    && T.length codeVerifier <= 128
    && T.all (\c -> isAscii c && (isAlphaNum c || c `elem` ['-', '.', '_', '~'])) codeVerifier

-- | Redis key of a login's record, for one merchant. Holds a hash, never the code or the verifier.
loginRecordKey :: Text -> Text -> Text -> Text
loginRecordKey merchantShortId authorizationCode codeVerifier =
  "Truecaller:Login:" <> merchantShortId <> ":" <> show (hashWith SHA256 (TE.encodeUtf8 (authorizationCode <> "|" <> codeVerifier) :: ByteString))
