{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The user's IP on a request one cloud forwards to another: signed by the sender,
-- checked by the receiver, so IP checks on the receiving cloud see the user.
module Utils.Common.CrossCloudProxy.SignedClientIp
  ( forwardedFromHeader,
    signingHeaders,
    ForwardSecrets (..),
    lookupForwardSecrets,
    ForwardSigning (..),
    canSignForwards,
    signForward,
    verifyForward,
    signedClientIpHeaders,
    forwardedClientIpMiddleware,
    xffWithClientIp,
    throttledLogger,
  )
where

import Crypto.Hash (SHA256)
import Crypto.MAC.HMAC (HMAC, hmac, hmacGetDigest)
import qualified Data.Aeson as A
import Data.Bits (xor, (.|.))
import qualified Data.ByteString as BS
import Data.IORef (atomicModifyIORef', newIORef)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import Data.Time.Clock.POSIX (getPOSIXTime)
import Kernel.Prelude hiding (app)
import Kernel.Types.Version (CloudType)
import qualified Network.HTTP.Types as HttpTypes
import qualified Network.Wai as Wai
import System.Environment (lookupEnv)
import Utils.Common.CrossCloudProxy.LoginRoutes (authRouteOf)
import qualified Utils.Common.RateLimit as RL

forwardedFromHeader :: HttpTypes.HeaderName
forwardedFromHeader = "x-ny-forwarded-from"

-- | Headers a cloud adds when it forwards a request: the user's IP, the time, and a
-- signature over both.
clientIpHeader, forwardedAtHeader, forwardSignatureHeader :: HttpTypes.HeaderName
clientIpHeader = "x-ny-client-ip"
forwardedAtHeader = "x-ny-forwarded-at"
forwardSignatureHeader = "x-ny-forward-signature"

signingHeaders :: [HttpTypes.HeaderName]
signingHeaders = [clientIpHeader, forwardedAtHeader, forwardSignatureHeader]

-- | Secret shared by all clouds to sign forwards. The previous secret is still accepted,
-- so the secret can be rotated.
data ForwardSecrets = ForwardSecrets
  { signingSecret :: Maybe BS.ByteString,
    previousSecret :: Maybe BS.ByteString
  }

lookupForwardSecrets :: IO ForwardSecrets
lookupForwardSecrets =
  ForwardSecrets <$> readSecret "CROSS_CLOUD_FORWARD_SECRET" <*> readSecret "CROSS_CLOUD_FORWARD_SECRET_PREVIOUS"
  where
    readSecret envVar = (>>= nonBlank . TE.encodeUtf8 . T.strip . T.pack) <$> lookupEnv envVar
    nonBlank secretBytes = if BS.null secretBytes then Nothing else Just secretBytes

-- | What a cloud needs to sign and check forwards. Read once at startup.
data ForwardSigning = ForwardSigning
  { forwardSecrets :: ForwardSecrets,
    -- | Where the user's IP sits in @X-Forwarded-For@, counted from the right
    xffClientIpPosition :: Int
  }

-- | Without a secret, this cloud can't sign the user's IP, so it doesn't route logins.
canSignForwards :: ForwardSigning -> Bool
canSignForwards signing = isJust signing.forwardSecrets.signingSecret

-- | Signature (HMAC-SHA256, hex) over the forwarding cloud, the user's IP and the time.
signForward :: BS.ByteString -> Text -> Text -> Text -> Text
signForward secret fromCloud clientIp forwardedAt =
  show . hmacGetDigest $ (hmac secret (TE.encodeUtf8 (T.intercalate "|" [fromCloud, clientIp, forwardedAt])) :: HMAC SHA256)

-- | True if signed with the current or previous secret, within 'forwardMaxAgeSeconds'.
verifyForward :: ForwardSecrets -> Int -> Text -> Text -> Text -> Text -> Bool
verifyForward knownSecrets now fromCloud clientIp forwardedAt providedSignature =
  isFresh && any matches (catMaybes [knownSecrets.signingSecret, knownSecrets.previousSecret])
  where
    isFresh = maybe False (\signedAt -> abs (now - signedAt) <= forwardMaxAgeSeconds) (readMaybe (T.unpack forwardedAt))
    matches secret = constantTimeEq (TE.encodeUtf8 (signForward secret fromCloud clientIp forwardedAt)) (TE.encodeUtf8 providedSignature)

forwardMaxAgeSeconds :: Int
forwardMaxAgeSeconds = 60

constantTimeEq :: BS.ByteString -> BS.ByteString -> Bool
constantTimeEq a b = BS.length a == BS.length b && foldl' (.|.) 0 (BS.zipWith xor a b) == 0

-- | Signed headers with the user's IP, for a request this cloud forwards. Empty without
-- a secret or a readable IP.
signedClientIpHeaders :: ForwardSigning -> CloudType -> Wai.Request -> IO [HttpTypes.Header]
signedClientIpHeaders signing podCloud req = do
  now :: Int <- floor <$> getPOSIXTime
  let fromCloud = show podCloud :: Text
      forwardedAt = show now :: Text
      mbClientIp = lookup "x-forwarded-for" (Wai.requestHeaders req) >>= RL.clientIpFromXff signing.xffClientIpPosition [] . TE.decodeUtf8With TE.lenientDecode
  pure $ case (signing.forwardSecrets.signingSecret, mbClientIp) of
    (Just secret, Just clientIp) ->
      [ (clientIpHeader, TE.encodeUtf8 clientIp),
        (forwardedAtHeader, TE.encodeUtf8 forwardedAt),
        (forwardSignatureHeader, TE.encodeUtf8 (signForward secret fromCloud clientIp forwardedAt))
      ]
    _ -> []

-- | Runs before the rate limiter, for requests another cloud forwarded.
-- Valid signature: puts the user's IP in @X-Forwarded-For@, so IP checks see the user.
-- Bad signature on a login: refused (502), else the other cloud's IP would count as
-- the user's and soon get blocked. Bad signature on anything else: passed on as is.
-- Requests without signing headers are untouched.
forwardedClientIpMiddleware :: ForwardSigning -> (Text -> IO ()) -> Wai.Middleware
forwardedClientIpMiddleware signing logErrorIO app req respond
  | not (any ((`elem` signingHeaders) . fst) headers) = app req respond
  | otherwise = do
    now <- floor <$> getPOSIXTime
    let mbClientIp = do
          fromCloud <- headerText forwardedFromHeader
          clientIp <- headerText clientIpHeader
          forwardedAt <- headerText forwardedAtHeader
          providedSignature <- headerText forwardSignatureHeader
          guard (verifyForward signing.forwardSecrets now fromCloud clientIp forwardedAt providedSignature)
          pure clientIp
    case mbClientIp of
      Just clientIp -> do
        let xff = xffWithClientIp signing.xffClientIpPosition clientIp (headerText "x-forwarded-for")
        app req {Wai.requestHeaders = ("x-forwarded-for", TE.encodeUtf8 xff) : filter ((/= "x-forwarded-for") . fst) unsignedHeaders} respond
      Nothing
        | isJust (authRouteOf req) -> do
          logErrorIO $ "Refused a login forwarded with a missing or invalid signature from " <> forwardingCloud <> checkSecretAndClock
          respond $ errorResponse HttpTypes.badGateway502 "CROSS_CLOUD_FORWARD_UNVERIFIED"
        | otherwise -> do
          logErrorIO $ "Ignored a cross-cloud forward with a missing or invalid signature from " <> forwardingCloud <> checkSecretAndClock
          app req {Wai.requestHeaders = unsignedHeaders} respond
  where
    headers = Wai.requestHeaders req
    -- Log only a real cloud name (any cloud in 'CloudType'): the header can come from a client.
    forwardingCloud = maybe "an unknown cloud" show (headerText forwardedFromHeader >>= \name -> readMaybe (T.unpack name) :: Maybe CloudType)
    checkSecretAndClock = "; check CROSS_CLOUD_FORWARD_SECRET and clock sync on both clouds"
    headerText headerName = TE.decodeUtf8With TE.lenientDecode <$> lookup headerName headers
    unsignedHeaders = filter ((`notElem` signingHeaders) . fst) headers

-- | @X-Forwarded-For@ with the user's IP, then this cloud's own last @xffPosition - 1@ hops.
xffWithClientIp :: Int -> Text -> Maybe Text -> Text
xffWithClientIp xffPosition clientIp mbXff =
  let entries = maybe [] (filter (not . T.null) . map T.strip . T.splitOn ",") mbXff
      ownHops = reverse (take (xffPosition - 1) (reverse entries))
   in T.intercalate ", " (clientIp : ownHops)

-- | Error in the apps' format. No message: the apps show their own text.
errorResponse :: HttpTypes.Status -> Text -> Wai.Response
errorResponse status errorCode =
  Wai.responseLBS status [("content-type", "application/json")] . A.encode $
    A.object ["errorCode" A..= errorCode, "errorMessage" A..= A.Null, "errorPayload" A..= A.Null]

-- | Logs at most once a minute, with a count of skipped lines. For errors a client can trigger.
throttledLogger :: (Text -> IO ()) -> IO (Text -> IO ())
throttledLogger logIO = do
  throttle <- newIORef (0 :: Int, 0 :: Int)
  pure $ \message -> do
    now <- floor <$> getPOSIXTime
    mbSkipped <- atomicModifyIORef' throttle $ \(lastLoggedAt, skipped) ->
      if now - lastLoggedAt >= 60
        then ((now, 0), Just skipped)
        else ((lastLoggedAt, skipped + 1), Nothing)
    whenJust mbSkipped $ \skipped ->
      logIO $ message <> (if skipped > 0 then " (" <> show skipped <> " more since the last report)" else "")
