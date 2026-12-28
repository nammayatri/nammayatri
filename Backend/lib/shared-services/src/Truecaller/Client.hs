{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

  is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

  or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

  the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Truecaller's OAuth calls: a one-time code in, a verified phone number out. They do not use
-- 'callAPI', which logs whole requests and responses: these hold the code, its verifier, the
-- access token and the phone number.
module Truecaller.Client
  ( FetchFailure (..),
    fetchUserInfo,
    withinDeadline,
    statusFailure,
    connectionFailure,
  )
where

import qualified Data.Aeson as A
import qualified Data.Text.Encoding as TE
import Kernel.Prelude
import qualified Network.HTTP.Client as Http
import qualified Network.HTTP.Client.TLS as Http
import Network.HTTP.Types (hAuthorization, hContentType, statusCode)
import System.Timeout (timeout)
import Truecaller.Types
import Web.FormUrlEncoded (urlEncodeAsForm)

-- | Why there is no profile. The reasons are safe to log.
data FetchFailure
  = -- | Truecaller answered, and does not accept this login.
    Refused Text
  | -- | Truecaller could not be reached, or did not answer properly.
    Unavailable Text
  deriving (Eq, Show)

-- | The host that serves Indian users.
truecallerUrl :: String
truecallerUrl = "https://oauth-account-noneu.truecaller.com"

-- | Cancels a call that takes longer than this many microseconds.
withinDeadline :: Int -> IO (Either FetchFailure a) -> IO (Either FetchFailure a)
withinDeadline micros call = fromMaybe (Left $ Unavailable "no answer in time") <$> timeout micros call

-- | The profile behind a login's code.
fetchUserInfo :: TokenReq -> IO (Either FetchFailure UserInfo)
fetchUserInfo tokenReq = do
  tokenRequest <- Http.parseRequest $ truecallerUrl <> "/v1/token"
  tokenResult <-
    send "token call" $
      tokenRequest
        { Http.method = "POST",
          Http.requestHeaders = [(hContentType, "application/x-www-form-urlencoded")],
          Http.requestBody = Http.RequestBodyLBS $ urlEncodeAsForm tokenReq
        }
  case tokenResult of
    Left failure -> pure $ Left failure
    Right TokenRes {accessToken} -> do
      userInfoRequest <- Http.parseRequest $ truecallerUrl <> "/v1/userinfo"
      send "userinfo call" $
        userInfoRequest {Http.requestHeaders = [(hAuthorization, "Bearer " <> TE.encodeUtf8 accessToken)]}

send :: FromJSON a => Text -> Http.Request -> IO (Either FetchFailure a)
send call request =
  handle (pure . Left . connectionFailure call) $ do
    manager <- Http.getGlobalManager
    response <- Http.httpLbs request {Http.redirectCount = 0} manager
    let status = statusCode $ Http.responseStatus response
    pure $
      if status /= 200
        then Left $ statusFailure call status
        else maybe (Left . Unavailable $ call <> ": unexpected response") Right $ A.decode (Http.responseBody response)

statusFailure :: Text -> Int -> FetchFailure
statusFailure call status
  | status `elem` [400, 401, 403] = Refused $ call <> ": refused with status " <> show status
  | otherwise = Unavailable $ call <> ": failed with status " <> show status

-- | Never shows the whole exception: it holds the request.
connectionFailure :: Text -> Http.HttpException -> FetchFailure
connectionFailure call exception =
  Unavailable $
    call <> case exception of
      Http.HttpExceptionRequest _ Http.ConnectionTimeout -> ": connection timed out"
      Http.HttpExceptionRequest _ Http.ResponseTimeout -> ": no response in time"
      Http.HttpExceptionRequest _ (Http.ConnectionFailure err) -> ": could not connect: " <> show err
      Http.HttpExceptionRequest _ (Http.InternalException err) -> ": connection failed: " <> show err
      _ -> ": HTTP error"
