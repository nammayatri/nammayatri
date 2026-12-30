{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Hands a replaced dashboard session token back to the browser, in an @x-auth-token@ response header, so no API
-- response type has to carry it.
module Tools.Auth.RotatedToken (rotatedTokenMiddleware) where

import Kernel.Prelude
import Kernel.Types.App (RegToken)
import Network.HTTP.Types (Header)
import Network.Wai (Middleware, mapResponseHeaders, pathInfo, requestHeaders)

-- | @lookupSuccessor@ is 'Tools.Auth.Common.currentSuccessor' run in the server's flow. Only dashboard requests that
-- carry a token pay for the lookup.
rotatedTokenMiddleware :: (RegToken -> IO (Maybe RegToken)) -> Middleware
rotatedTokenMiddleware lookupSuccessor application req respond =
  case (pathInfo req, lookup "token" (requestHeaders req)) of
    -- Server-to-server routes never replace a token, and must not hand one out to a caller they refused.
    ("direct-dashboard" : "internal" : _, _) -> application req respond
    ("direct-dashboard" : _, Just presented) ->
      application req $ \response -> do
        -- A failed lookup leaves the response as it is: the next request presents the token again.
        mbSuccessor <- either (const Nothing) identity <$> try @_ @SomeException (lookupSuccessor (decodeUtf8 presented))
        respond $ maybe response (\successor -> mapResponseHeaders (<> successorHeaders successor) response) mbSuccessor
    _ -> application req respond

successorHeaders :: RegToken -> [Header]
successorHeaders successor =
  [ ("x-auth-token", encodeUtf8 successor),
    ("Access-Control-Expose-Headers", "x-auth-token")
  ]
