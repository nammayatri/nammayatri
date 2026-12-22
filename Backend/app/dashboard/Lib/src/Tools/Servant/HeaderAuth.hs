{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Tools.Servant.HeaderAuth where

import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Typeable (typeRep)
import GHC.Base (Symbol)
import GHC.TypeLits (KnownSymbol, symbolVal)
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics (HasCoreMetrics)
import Kernel.Types.App
import Kernel.Types.Error
import Kernel.Types.Flow
import Kernel.Utils.Common
import Kernel.Utils.IOLogging (HasLog)
import Kernel.Utils.Servant.HeaderAuth (VerificationMethod (..), addResponse401, addSecurityRequirement)
import Kernel.Utils.Servant.Server
import Network.HTTP.Types (decodePathSegments)
import Network.Wai (Request (..))
import Servant hiding (ResponseHeader (..), throwError)
import Servant.Client
import qualified Servant.OpenApi as S
import qualified Servant.OpenApi.Internal as S
import Servant.Server.Internal.Delayed (addAuthCheck)
import Servant.Server.Internal.DelayedIO (DelayedIO, withRequest)

-- | Adds authentication via a header to API
--
-- Verify type argument defines what verification logic is supposed to do.
-- Normally you should define a type alias for this which fixes the
-- verification method.
-- Payload type argument define additional info for access checkings
data HeaderAuthWithPayload (header :: Symbol) (verify :: Type) (payload :: Type)

-- | How token verification with payload is performed.
class VerificationMethod verify => VerificationMethodWithPayload verify where
  -- | Verification payload type, phantom type will be converted
  -- to this usual data type and used in access checkings.
  type VerificationPayloadType verify

-- | Verification payload should have instance of this class for converting
-- phantom data types to usual types.
class VerificationPayload payloadType payload where
  toPayloadType :: Proxy payload -> payloadType

-- | Implementation of verification with payload.
data VerificationActionWithPayload verify m = VerificationMethodWithPayload verify =>
  VerificationActionWithPayload
  { -- | Check given header value and extract the information which
    -- identifies the current user.
    -- This is allowed to fail with 'ServantError'.
    -- The request's path segments are passed too (Layer C reads the scoped
    -- endpoint's resource id from a `{param}` path capture; see verifyApi).
    runVerifyMethodWithPayload :: VerificationPayloadType verify -> [Text] -> Text -> m (VerificationResult verify)
  }

-- | Run an extra check, with the verifier's own arguments, before the
-- verifier itself. The check can only reject (throw); on success the original
-- verification runs unchanged.
guardVerification ::
  Monad m =>
  (VerificationPayloadType verify -> [Text] -> Text -> m ()) ->
  VerificationActionWithPayload verify m ->
  VerificationActionWithPayload verify m
guardVerification check (VerificationActionWithPayload verify) =
  VerificationActionWithPayload $ \payload pathSegments token -> do
    check payload pathSegments token
    verify payload pathSegments token

-- | 'guardVerification' for the S2S action, taking the same token-only check shape. An x-api-key is
-- not a lookup token, so the guard (e.g. the issue-lookup whitelist) runs only when a token is
-- present and no key — letting both app servers pass their existing 'issueLookupCheck' unchanged.
guardVerificationS2S ::
  Monad m =>
  (VerificationPayloadType verify -> [Text] -> Text -> m ()) ->
  VerificationActionWithPayloadS2S verify m ->
  VerificationActionWithPayloadS2S verify m
guardVerificationS2S check (VerificationActionWithPayloadS2S verify) =
  VerificationActionWithPayloadS2S $ \payload pathSegments mbApiKey mbToken mbXff -> do
    case (mbApiKey, mbToken) of
      (Nothing, Just token) -> check payload pathSegments token
      _ -> pure ()
    verify payload pathSegments mbApiKey mbToken mbXff

-- -- | This server part implementation accepts token in @token@header,
-- -- verifies it and puts @'VerificationResult'@to your endpoint.
instance
  ( HasServer api ctx,
    HasEnvEntry r ctx,
    HasContextEntry ctx (VerificationActionWithPayload verify (FlowR r)),
    VerificationMethodWithPayload verify,
    VerificationPayload (VerificationPayloadType verify) payload,
    KnownSymbol header,
    HasLog r,
    HasCoreMetrics r
  ) =>
  HasServer (HeaderAuthWithPayload header verify payload :> api) ctx
  where
  type
    ServerT (HeaderAuthWithPayload header verify payload :> api) m =
      VerificationResult verify -> ServerT api m

  route _ ctx subserver =
    route (Proxy @api) ctx $
      subserver `addAuthCheck` withRequest authCheck
    where
      authCheck :: Request -> DelayedIO (VerificationResult verify)
      authCheck req = runFlowRDelayedIO env . apiHandler $ do
        let headerName = fromString $ symbolVal (Proxy @header)
        requestHeaders req
          & (lookup headerName >>> fromMaybeM (MissingHeader headerName))
          >>= (parseHeader >>> fromEitherM (InvalidHeader headerName))
          -- NB: use rawPathInfo, not pathInfo. By the time this auth check runs,
          -- Servant's router has already consumed pathInfo while matching the
          -- route, so `pathInfo req` is empty here. rawPathInfo is the full,
          -- unconsumed request path — decode it back into segments for Layer C.
          >>= verifyMethod (toPayloadType (Proxy @payload)) (decodePathSegments (rawPathInfo req))
      env = getEnvEntry ctx
      VerificationActionWithPayload verifyMethod = getContextEntry ctx :: VerificationActionWithPayload verify (FlowR r)

  hoistServerWithContext _ ctxp hst serv =
    hoistServerWithContext (Proxy @api) ctxp hst . serv

-- | This client part implementation simply accepts token and passes it to
-- the call.
instance
  (HasClient m api, KnownSymbol header) =>
  HasClient m (HeaderAuthWithPayload header verify payload :> api)
  where
  type Client m (HeaderAuthWithPayload header verify payload :> api) = RegToken -> Client m api

  clientWithRoute mp _ req =
    clientWithRoute
      mp
      (Proxy @(Header header Text :> api))
      req
      . Just

  hoistClientMonad mp _ hst cli = hoistClientMonad mp (Proxy @api) hst . cli

instance
  ( S.HasOpenApi api,
    VerificationMethodWithPayload verify,
    Typeable verify,
    KnownSymbol header
  ) =>
  S.HasOpenApi (HeaderAuthWithPayload header verify payload :> api)
  where
  toOpenApi _ =
    S.toOpenApi (Proxy @api)
      & addSecurityRequirement methodName (verificationDescription @verify) headerName
      & S.addDefaultResponse400 headerName
      & addResponse401
    where
      headerName = toText $ symbolVal (Proxy @header)
      methodName = show $ typeRep (Proxy @verify)

-- | Server-to-server variant of 'HeaderAuthWithPayload': reads x-api-key / token /
-- x-forwarded-for and hands all three to the verifier. Distinct combinator so only opted-in
-- endpoints accept a key; a request with neither x-api-key nor token is rejected.
data HeaderAuthS2SWithPayload (verify :: Type) (payload :: Type)

-- | Receives the payload, path segments, then the optional headers x-api-key, token,
-- x-forwarded-for (raw), in that order.
data VerificationActionWithPayloadS2S verify m = VerificationMethodWithPayload verify =>
  VerificationActionWithPayloadS2S
  { runVerifyMethodWithPayloadS2S ::
      VerificationPayloadType verify ->
      [Text] ->
      Maybe Text ->
      Maybe Text ->
      Maybe Text ->
      m (VerificationResult verify)
  }

instance
  ( HasServer api ctx,
    HasEnvEntry r ctx,
    HasContextEntry ctx (VerificationActionWithPayloadS2S verify (FlowR r)),
    VerificationMethodWithPayload verify,
    VerificationPayload (VerificationPayloadType verify) payload,
    HasLog r,
    HasCoreMetrics r
  ) =>
  HasServer (HeaderAuthS2SWithPayload verify payload :> api) ctx
  where
  type
    ServerT (HeaderAuthS2SWithPayload verify payload :> api) m =
      VerificationResult verify -> ServerT api m

  route _ ctx subserver =
    route (Proxy @api) ctx $
      subserver `addAuthCheck` withRequest authCheck
    where
      authCheck :: Request -> DelayedIO (VerificationResult verify)
      authCheck req = runFlowRDelayedIO env . apiHandler $ do
        let hdrs = requestHeaders req
            dec = TE.decodeUtf8With lenientDecode
            mbApiKey = dec <$> lookup "x-api-key" hdrs
            mbToken = dec <$> lookup "token" hdrs
            mbXff = dec <$> lookup "x-forwarded-for" hdrs
        when (isNothing mbApiKey && isNothing mbToken) $ throwError (MissingHeader "token")
        -- See HeaderAuthWithPayload: rawPathInfo, not pathInfo, because the router
        -- has already consumed pathInfo by the time this auth check runs.
        verifyMethod
          (toPayloadType (Proxy @payload))
          (decodePathSegments (rawPathInfo req))
          mbApiKey
          mbToken
          mbXff
      env = getEnvEntry ctx
      VerificationActionWithPayloadS2S verifyMethod = getContextEntry ctx :: VerificationActionWithPayloadS2S verify (FlowR r)

  hoistServerWithContext _ ctxp hst serv =
    hoistServerWithContext (Proxy @api) ctxp hst . serv

-- | Generated Haskell clients authenticate with a session token; external S2S
-- callers use their own HTTP client, so the client view mirrors the token path.
instance
  (HasClient m api) =>
  HasClient m (HeaderAuthS2SWithPayload verify payload :> api)
  where
  type Client m (HeaderAuthS2SWithPayload verify payload :> api) = RegToken -> Client m api

  clientWithRoute mp _ req =
    clientWithRoute
      mp
      (Proxy @(Header "token" Text :> api))
      req
      . Just

  hoistClientMonad mp _ hst cli = hoistClientMonad mp (Proxy @api) hst . cli

instance
  ( S.HasOpenApi api,
    VerificationMethodWithPayload verify,
    Typeable verify
  ) =>
  S.HasOpenApi (HeaderAuthS2SWithPayload verify payload :> api)
  where
  toOpenApi _ =
    S.toOpenApi (Proxy @api)
      & addSecurityRequirement methodName (verificationDescription @verify) "x-api-key"
      & S.addDefaultResponse400 "x-api-key"
      & addResponse401
    where
      methodName = show $ typeRep (Proxy @verify)
