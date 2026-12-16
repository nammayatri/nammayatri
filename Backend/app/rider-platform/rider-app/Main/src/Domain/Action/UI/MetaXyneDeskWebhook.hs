{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Relay for the Meta webhooks of the Xyne desk's Facebook Page and
-- Instagram channels. GET = verification handshake, answered here. POST =
-- verify the signature, then forward the SAME raw bytes and the SAME
-- @X-Hub-Signature-256@ header to Xyne's ingest route, which verifies them
-- again and creates the ticket. Nothing is decoded or stored here.
--
-- Unlike @Domain.Action.UI.MetaWhatsappWebhook@ this does not ack first: the
-- forward runs before the response, and a failed forward fails the request,
-- so Meta redelivers and Xyne (which drops repeats) loses nothing.
module Domain.Action.UI.MetaXyneDeskWebhook
  ( MetaDeskPlatform (..),
    getWebhookChallenge,
    postWebhook,
  )
where

import qualified Data.Aeson as A
import qualified Data.Text as T
import Environment
import EulerHS.Prelude hiding (id)
import qualified EulerHS.Types as ET
import qualified Kernel.External.Meta as Meta
import Kernel.External.Meta.Webhook (RawByteString, RawJson)
import Kernel.Prelude (showBaseUrl)
import Kernel.Types.APISuccess (APISuccess (Success))
import Kernel.Utils.Common
import Servant (Capture, Header, JSON, Post, ReqBody, (:>))
import Tools.Error (ExternalAPICallError (ExternalAPICallError), MetaXyneDeskWebhookError (MetaXyneDeskAppSecretNotConfigured, MetaXyneDeskSignatureInvalid, MetaXyneDeskVerifyFailed))

data MetaDeskPlatform = Facebook | Instagram

-- | The @sourceName@ segment of Xyne's ingest route for this platform.
xyneSourceName :: MetaDeskPlatform -> Text
xyneSourceName = \case
  Facebook -> "facebook"
  Instagram -> "instagram"

-- | Xyne's ingest route. 'RawJson' sends the bytes as they are with
-- @Content-Type: application/json@, so the forwarded signature still matches.
type XyneDeskIngestAPI =
  "api"
    :> "external-source-sync"
    :> Capture "sourceName" Text
    :> "ingest"
    :> Header "X-Hub-Signature-256" Text
    :> ReqBody '[RawJson] RawByteString
    :> Post '[JSON] A.Value

xyneDeskIngestAPI :: Proxy XyneDeskIngestAPI
xyneDeskIngestAPI = Proxy

-- | GET verification handshake. One verify token covers both platforms: it
-- is the token typed into the Meta App dashboard next to this callback URL.
-- An empty configured token never matches, so an unset config fails closed.
getWebhookChallenge :: Maybe Text -> Maybe Text -> Maybe Text -> Flow Text
getWebhookChallenge mMode mToken mChallenge = withLogTag "MetaXyneDeskWebhook" $ do
  verifyToken <- asks (.xyneDeskMetaVerifyToken)
  when (T.null verifyToken) $ throwError MetaXyneDeskVerifyFailed
  fromMaybeM MetaXyneDeskVerifyFailed $
    Meta.metaVerifyChallenge verifyToken mMode mToken mChallenge

-- | POST delivery. Signature and secret failures reject before anything is
-- forwarded. After that the response is Xyne's: 2xx acks, anything else fails
-- the request so Meta redelivers.
postWebhook :: MetaDeskPlatform -> Maybe Text -> RawByteString -> Flow APISuccess
postWebhook platform mbSig rawBody = withLogTag "MetaXyneDeskWebhook" $ do
  appSecret <- case platform of
    Facebook -> asks (.xyneDeskFacebookAppSecret)
    Instagram -> asks (.xyneDeskInstagramAppSecret)
  -- Fail-closed: an empty appSecret makes the HMAC forgeable (empty key).
  when (T.null appSecret) $ throwError MetaXyneDeskAppSecretNotConfigured
  unless (Meta.verifyMetaSignaturePure appSecret mbSig (Meta.getRawByteString rawBody)) $
    throwError MetaXyneDeskSignatureInvalid
  forwardToXyneDesk platform mbSig rawBody
  pure Success

forwardToXyneDesk :: MetaDeskPlatform -> Maybe Text -> RawByteString -> Flow ()
forwardToXyneDesk platform mbSig rawBody = do
  xyneUrl <- asks (.xyneDeskIngestUrl)
  let sourceName = xyneSourceName platform
  logInfo $ "Forwarding Meta " <> sourceName <> " webhook to " <> showBaseUrl xyneUrl
  let ingestClient = ET.client xyneDeskIngestAPI sourceName mbSig rawBody
  void $
    callAPI xyneUrl ingestClient "xyneDeskMetaIngest" xyneDeskIngestAPI
      >>= fromEitherM (ExternalAPICallError (Just "UNABLE_TO_FORWARD_META_WEBHOOK_TO_XYNE_DESK") xyneUrl)
