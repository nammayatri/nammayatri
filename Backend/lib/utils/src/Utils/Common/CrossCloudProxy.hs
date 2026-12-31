{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Utils.Common.CrossCloudProxy
  ( crossCloudProxyMiddleware,
    AuthRouting (..),
    module Utils.Common.CrossCloudProxy.CloudRoute,
    module Utils.Common.CrossCloudProxy.LoginRoutes,
    module Utils.Common.CrossCloudProxy.SignedClientIp,
  )
where

import qualified Data.Aeson as A
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.IORef (atomicModifyIORef', newIORef)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import qualified EulerHS.Runtime as R
import Kernel.Prelude hiding (app)
import Kernel.Types.Flow
import Kernel.Types.Version (CloudType (..))
import Kernel.Utils.Common
import Kernel.Utils.IOLogging (HasLog)
import qualified Network.HTTP.Client as Http
import qualified Network.HTTP.Types as HttpTypes
import qualified Network.Wai as Wai
import Utils.Common.CrossCloudProxy.CloudRoute
import Utils.Common.CrossCloudProxy.LoginRoutes
import Utils.Common.CrossCloudProxy.SignedClientIp

-- | Forwards a UI request landing on the wrong cloud to the cloud owning the
-- person's merchant operating city and relays the response back verbatim.
-- The @cross_cloud_forwarder@ system config turns all forwarding off.
-- Resolution errors fail open (request served locally); once the forward is
-- attempted there is no local fallback — a failed forward responds 502, so a
-- non-idempotent operation can never execute on both clouds.
crossCloudProxyMiddleware ::
  HasLog env =>
  R.FlowRuntime ->
  env ->
  CloudType ->
  [Text] ->
  Http.Manager ->
  ForwardSigning ->
  (Text -> FlowR env (Maybe (CloudType, BaseUrl))) ->
  AuthRouting env ->
  Wai.Middleware
crossCloudProxyMiddleware flowRt appEnv podCloud uiPrefixes manager forwardSigning resolveOwner authRouting app req respond
  | Just rule <- authRouting.webhookRuleOf (Wai.pathInfo req) =
    routeWebhook rule
  | not isEligiblePath = app req respond
  | isJust (lookup forwardedFromHeader (Wai.requestHeaders req)) = app req respond
  | otherwise = do
    forwarderOn <- loadForwarderSwitch
    if not forwarderOn
      then app req respond
      else case lookup "token" (Wai.requestHeaders req) of
        Nothing
          | Just authRoute <- authRouteOf req -> routeLogin authRoute
        Nothing -> app req respond
        Just token -> do
          mbTarget <-
            runFlowR flowRt appEnv (withLogTag "CrossCloudProxy" $ resolveOwner (TE.decodeUtf8With TE.lenientDecode token))
              `catch` \(SomeException _) -> pure Nothing
          case mbTarget of
            Just (ownerCloud, ownerUrl)
              | isOtherCloud ownerCloud -> do
                -- Token calls are forwarded as before, signed when possible.
                clientIpHeaders <- signedClientIpHeaders forwardSigning podCloud req
                forward clientIpHeaders Nothing ownerCloud ownerUrl
            _ -> app req respond
  where
    isEligiblePath = case Wai.pathInfo req of
      (firstSegment : _) -> firstSegment `elem` uiPrefixes
      [] -> False

    isOtherCloud cloud = cloud /= podCloud && cloud /= UNAVAILABLE

    -- A route marked with a cloud rule (any method) sticks to the cloud that holds what it is about:
    -- the rule says where the identifier is and how it names a cloud (its tag, a lookup of the
    -- thing, or a fixed cloud). Handled on this cloud when that is the one, when it cannot be told,
    -- or while the webhook switch is off. Same loop guard and no-local-retry rule as UI calls.
    routeWebhook rule
      | isJust (lookup forwardedFromHeader (Wai.requestHeaders req)) = app req respond
      | otherwise = do
        (mbBody, replayReq) <- case rule.webhookIdSource of
          FromBodyField _ -> do
            (bodyBytes, bufferedReq) <- bufferRequestBody req
            pure (Just bodyBytes, bufferedReq)
          _ -> pure (Nothing, req)
        let mbEntityId = webhookIdOf rule.webhookIdSource req (mbBody >>= A.decode)
        mbCloud <- case (mbEntityId, rule.webhookResolve) of
          (_, FixedCloud cloud) -> pure (Just cloud)
          (Nothing, _) -> pure Nothing
          (Just entityId, TaggedAny) -> pure (cloudOfAnyId entityId)
          (Just entityId, TaggedId) -> pure (cloudOfAuthId entityId)
          (Just entityId, TaggedShortId) -> pure (cloudOfShortId entityId)
          (Just entityId, LookupEntity entityKind) -> runLookup flowRt appEnv (authRouting.resolveEntityCloud entityKind entityId)
        case mbCloud of
          Just ownerCloud | isOtherCloud ownerCloud -> do
            forwarderOn <- loadForwarderSwitch
            webhookOn <- loadWebhookSwitch
            if not (forwarderOn && webhookOn)
              then app replayReq respond
              else
                runLookup flowRt appEnv (authRouting.resolveCloudOwner ownerCloud) >>= \case
                  Just (cloud, url) -> forward [] mbBody cloud url
                  Nothing -> do
                    runFlowR flowRt appEnv . withLogTag "CrossCloudProxy" $
                      logError $ "No owner url for " <> show ownerCloud <> " on " <> TE.decodeUtf8 (Wai.rawPathInfo req) <> ", responding 503 so the sender retries"
                    respond $
                      Wai.responseLBS
                        HttpTypes.serviceUnavailable503
                        [("content-type", "application/json")]
                        ( A.encode $
                            A.object
                              [ "errorCode" A..= ("CROSS_CLOUD_OWNER_UNAVAILABLE" :: Text),
                                "errorMessage" A..= ("owner cloud url could not be resolved" :: Text),
                                "errorPayload" A..= A.Null
                              ]
                        )
          _ -> app replayReq respond

    -- Login calls (no token), only while routing is on and this cloud can sign:
    -- first call: to the cloud that owns the user's city.
    -- verify, resend, get-token: to the cloud that started the login (id's cloud tag).
    routeLogin authRoute = do
      routingConfig <- loadRoutingConfig
      if not (routingConfig.enabled && canSignForwards forwardSigning)
        then app req respond
        else case authRoute of
          LoginStart loginKind -> do
            (loginBody, bufferedReq) <- bufferRequestBody req
            mbCityOwner <- runLookup flowRt appEnv (authRouting.resolveAuthOwner loginKind loginBody)
            let mbOwner = do
                  (cityId, owner) <- mbCityOwner
                  guard (routesLoginForCity routingConfig cityId)
                  pure owner
            forwardLoginOrServe mbOwner bufferedReq (Just loginBody)
          AuthById authId -> do
            mbOwner <- ownerOfTaggedId authId
            forwardLoginOrServe mbOwner req Nothing
          ByTempAppCode -> do
            (loginBody, bufferedReq) <- bufferRequestBody req
            mbOwner <- maybe (pure Nothing) ownerOfTaggedId (appSecretCodeOf loginBody)
            forwardLoginOrServe mbOwner bufferedReq (Just loginBody)

    -- A missing row or a failed read leaves the forwarder on.
    loadForwarderSwitch =
      fromMaybe True
        <$> runLookup flowRt appEnv (Just <$> (authRouting.loadForwarderConfig >>= decodeForwarderConfig))

    -- Webhook switch, cached by the app. A missing row, or any failure = off.
    loadWebhookSwitch =
      fromMaybe False
        <$> runLookup flowRt appEnv (Just <$> (authRouting.loadWebhookForwarderConfig >>= decodeWebhookForwarderConfig))

    -- Routing switch, cached by the app, so no restart to turn it off. Any failure = off.
    loadRoutingConfig =
      fromMaybe loginRoutingOff
        <$> runLookup flowRt appEnv (Just <$> (authRouting.loadLoginRoutingConfig >>= decodeLoginRoutingConfig))

    -- The cloud in an id's tag, if it's another cloud.
    ownerOfTaggedId taggedId = case cloudOfAuthId taggedId of
      Just cloud | isOtherCloud cloud -> runLookup flowRt appEnv (authRouting.resolveCloudOwner cloud)
      _ -> pure Nothing

    -- Forward a login only with a signed user IP; otherwise serve it here, as today.
    forwardLoginOrServe mbOwner localReq mbBody = case mbOwner of
      Just (ownerCloud, ownerUrl)
        | isOtherCloud ownerCloud -> do
          clientIpHeaders <- signedClientIpHeaders forwardSigning podCloud req
          if null clientIpHeaders
            then app localReq respond
            else forward clientIpHeaders mbBody ownerCloud ownerUrl
      _ -> app localReq respond

    forward clientIpHeaders mbBody ownerCloud ownerUrl = do
      reqBody <- maybe (Wai.strictRequestBody req) pure mbBody
      result <- try @_ @SomeException $ do
        baseReq <- Http.parseRequest (T.unpack $ showBaseUrl ownerUrl)
        let basePath = if "/" `BS.isSuffixOf` Http.path baseReq then BS.init (Http.path baseReq) else Http.path baseReq
            fullPath = basePath <> Wai.rawPathInfo req
            fwdHeaders =
              filter (\(h, _) -> h `notElem` requestHopHeaders && h `notElem` signingHeaders) (Wai.requestHeaders req)
                <> [(forwardedFromHeader, TE.encodeUtf8 podCloudText)]
                <> clientIpHeaders
            fwdReq =
              baseReq
                { Http.method = Wai.requestMethod req,
                  Http.path = fullPath,
                  Http.queryString = Wai.rawQueryString req,
                  Http.requestHeaders = fwdHeaders,
                  Http.requestBody = Http.RequestBodyLBS reqBody,
                  Http.redirectCount = 0,
                  Http.responseTimeout = Http.responseTimeoutMicro 60000000
                }
        Http.httpLbs fwdReq manager
      case result of
        Right resp -> do
          runFlowR flowRt appEnv . withLogTag "CrossCloudProxy" $
            logInfo $ "Forwarded " <> TE.decodeUtf8 (Wai.rawPathInfo req) <> " from " <> show podCloud <> " to " <> show ownerCloud <> ", status: " <> show (HttpTypes.statusCode $ Http.responseStatus resp)
          let respHeaders = filter (\(h, _) -> h `notElem` responseHopHeaders) (Http.responseHeaders resp)
          respond $ Wai.responseLBS (Http.responseStatus resp) respHeaders (Http.responseBody resp)
        Left err -> do
          runFlowR flowRt appEnv . withLogTag "CrossCloudProxy" $
            logError $ "Forward to " <> show ownerCloud <> " failed, responding 502: " <> show err
          respond $
            Wai.responseLBS
              HttpTypes.badGateway502
              [("content-type", "application/json")]
              ( A.encode $
                  A.object
                    [ "errorCode" A..= ("CROSS_CLOUD_FORWARD_FAILURE" :: Text),
                      "errorMessage" A..= (show err :: Text),
                      "errorPayload" A..= A.Null
                    ]
              )

    podCloudText :: Text
    podCloudText = show podCloud

    requestHopHeaders :: [HttpTypes.HeaderName]
    requestHopHeaders = ["host", "content-length", "transfer-encoding", "connection", "accept-encoding", "expect"]

    responseHopHeaders :: [HttpTypes.HeaderName]
    responseHopHeaders = ["content-length", "transfer-encoding", "connection", "content-encoding"]

-- | What each app gives for login routing: the routing switch, a login's city and its
-- owning cloud, the app's URL on a given cloud, and for webhooks: their switch, their routes, and
-- the cloud a named kind of thing lives in. 'Nothing' = don't route.
data AuthRouting env = AuthRouting
  { loadLoginRoutingConfig :: FlowR env (Maybe Text),
    resolveAuthOwner :: LoginKind -> LBS.ByteString -> FlowR env (Maybe (Text, (CloudType, BaseUrl))),
    resolveCloudOwner :: CloudType -> FlowR env (Maybe (CloudType, BaseUrl)),
    loadForwarderConfig :: FlowR env (Maybe Text),
    loadWebhookForwarderConfig :: FlowR env (Maybe Text),
    webhookRuleOf :: [Text] -> Maybe WebhookCloudRule,
    resolveEntityCloud :: Text -> Text -> FlowR env (Maybe CloudType)
  }

decodeWebhookForwarderConfig :: HasLog env => Maybe Text -> FlowR env Bool
decodeWebhookForwarderConfig = \case
  Nothing -> pure False
  Just raw -> case parseForwarderEnabled raw of
    Right isEnabled -> pure isEnabled
    Left err -> do
      logError $ "Webhook forwarding stays off: system config " <> webhookForwarderConfigId <> " is invalid: " <> T.pack err
      pure False

decodeForwarderConfig :: HasLog env => Maybe Text -> FlowR env Bool
decodeForwarderConfig = \case
  Nothing -> pure True
  Just raw -> case parseForwarderEnabled raw of
    Right isEnabled -> pure isEnabled
    Left err -> do
      logError $ "Cross-cloud forwarder stays on: system config " <> forwarderConfigId <> " is invalid: " <> T.pack err
      pure True

-- | Parses the switch; invalid = off (and logged).
decodeLoginRoutingConfig :: HasLog env => Maybe Text -> FlowR env LoginRoutingConfig
decodeLoginRoutingConfig = \case
  Nothing -> pure loginRoutingOff
  Just raw -> case parseLoginRoutingConfig raw of
    Right routingConfig -> pure routingConfig
    Left err -> do
      logError $ "Login routing is off: system config " <> loginRoutingConfigId <> " is invalid: " <> T.pack err
      pure loginRoutingOff

-- | Runs a lookup. Any error = no owner, so the request is served here.
runLookup :: HasLog env => R.FlowRuntime -> env -> FlowR env (Maybe a) -> IO (Maybe a)
runLookup flowRt appEnv action =
  runFlowR flowRt appEnv (withLogTag "CrossCloudProxy" action)
    `catch` \(SomeException _) -> pure Nothing

-- | Reads the body and returns a request that replays it, so the handler still gets it.
bufferRequestBody :: Wai.Request -> IO (LBS.ByteString, Wai.Request)
bufferRequestBody req = do
  bodyBytes <- Wai.strictRequestBody req
  remaining <- newIORef (LBS.toChunks bodyBytes)
  let nextChunk = atomicModifyIORef' remaining $ \case
        [] -> ([], BS.empty)
        (chunk : later) -> (later, chunk)
  pure (bodyBytes, Wai.setRequestBodyChunks nextChunk req)
