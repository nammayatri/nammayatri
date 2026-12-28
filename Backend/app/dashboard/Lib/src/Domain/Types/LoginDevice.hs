{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The browser a dashboard login came from, as far as its request headers tell.
--
-- Everything here is reported by the client and can be forged. It is for showing a person their
-- sessions and for tracing logins; it must never decide whether a login is allowed.
module Domain.Types.LoginDevice
  ( LoginDevice (..),
    LoginMethod (..),
    LoginAudit (..),
    SessionLogoutAudit (..),
    DeviceHeaders (..),
    mkLoginDevice,
    unknownDevice,
    clientIpFromForwardedFor,
  )
where

import Data.Char (isControl)
import Data.IP (IP)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.UUID (UUID)
import Kernel.Prelude
import Network.HTTP.Types.URI (urlDecode)
import qualified Utils.Common.RateLimit as RL

data LoginDevice = LoginDevice
  { -- | Random id the frontend generates once per browser. Tells apart devices that share a name.
    deviceId :: Maybe UUID,
    -- | The name the person gave the device, if any, e.g. "Front Desk PC".
    deviceName :: Maybe Text,
    -- | As sent. The frontend turns it into a label such as "Chrome on Windows".
    userAgent :: Maybe Text,
    ipAddress :: Maybe IP
  }
  deriving (Show, Eq, Generic)

unknownDevice :: LoginDevice
unknownDevice = LoginDevice Nothing Nothing Nothing Nothing

data LoginMethod = PASSWORD | TOKEN_NO | PASSKEY | FLEET_OTP | FLEET_REGISTRATION
  deriving (Show, Eq, Generic, ToJSON)

-- | What a login's transaction row stores in @request@. @registrationTokenId@ is the registration_token row
-- id, never the token itself.
data LoginAudit = LoginAudit
  { loginMethod :: LoginMethod,
    registrationTokenId :: Text,
    deviceId :: Maybe UUID,
    deviceName :: Maybe Text,
    userAgent :: Maybe Text,
    -- | Text, so the log does not depend on how 'IP' encodes to JSON.
    ipAddress :: Maybe Text
  }
  deriving (Show, Generic, ToJSON)

-- | The raw header values.
-- | What the login log records when a person signs out their other devices.
data SessionLogoutAudit = SessionLogoutAudit
  { -- | The session that asked.
    registrationTokenId :: Maybe Text,
    endedRegistrationTokenIds :: [Text]
  }
  deriving (Show, Generic, ToJSON)

data DeviceHeaders = DeviceHeaders
  { -- | Lenient: a value that is not a UUID arrives as 'Left' instead of failing the request.
    xDeviceId :: Maybe (Either Text UUID),
    -- | Percent-encoded, since a header cannot carry arbitrary Unicode.
    xDeviceName :: Maybe Text,
    userAgentHeader :: Maybe Text,
    xForwardedFor :: Maybe Text
  }

mkLoginDevice :: Int -> DeviceHeaders -> LoginDevice
mkLoginDevice clientIpPositionFromRight DeviceHeaders {..} =
  LoginDevice
    { -- A bad id is dropped: it must never stop anyone logging in.
      deviceId = xDeviceId >>= either (const Nothing) Just,
      deviceName = xDeviceName >>= cleanText 60 . percentDecode,
      userAgent = userAgentHeader >>= cleanText 512,
      ipAddress = xForwardedFor >>= clientIpFromForwardedFor clientIpPositionFromRight
    }
  where
    percentDecode = TE.decodeUtf8With lenientDecode . urlDecode False . TE.encodeUtf8

cleanText :: Int -> Text -> Maybe Text
cleanText maxLength raw = do
  let cleaned = T.strip . T.take maxLength . T.strip $ T.filter (not . isControl) raw
  guard . not $ T.null cleaned
  pure cleaned

-- | The client is a fixed number of hops from the right, where our own proxies append; anything
-- further left was sent by the client and can be forged.
clientIpFromForwardedFor :: Int -> Text -> Maybe IP
clientIpFromForwardedFor positionFromRight headerValue =
  -- The rate limiter's reading of the header. Anything that isn't an IP is dropped.
  readMaybe . T.unpack =<< RL.clientIpFromXff positionFromRight [] headerValue
