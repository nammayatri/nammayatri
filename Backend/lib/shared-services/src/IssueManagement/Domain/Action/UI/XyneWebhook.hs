{-# OPTIONS_GHC -Wno-orphans #-}

{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Process inbound Xyne Spaces @DESK_REPLY@ webhooks.
--
-- The handler is shared between rider-app and driver-app. Each app supplies:
--
--   * the @signingSecret@ for the Xyne app this request came from — the
--     per-app secret from @XyneSpacesCfg@ when the URL carries @mocId@, else
--     the deployment-wide env var,
--   * @mbExpectedMerchantId@: the merchant owning that Xyne app, or 'Nothing'
--     on the legacy param-less URL (see 'assertXyneMerchantScope'),
--   * a @lookupXyneCfg@ that resolves the per-merchant @XyneSpacesCfg@ from
--     @MerchantServiceConfig@ (used for the fallback agent id and the
--     @convertHtmlToPlainText@ flag),
--   * the @dashboardIssueHandle@ and @Identifier@ for that app's reply context.
--
-- The handler then verifies the HMAC, dedups on @externalId@ via Redis, fetches
-- the IssueReport by @threadId@, optionally strips HTML, materialises Xyne
-- attachments as @MediaFile@ rows (URL-only — no S3 rehosting), and forwards to
-- 'sendDashboardChatMessage'. Driver-app's chat-notification slot stays
-- 'Nothing'; the chat row still persists.
module IssueManagement.Domain.Action.UI.XyneWebhook
  ( processXyneWebhook,
    processXyneBearerWebhook,
    fetchXyneIssues,
    XyneWebhookAck (..),
  )
where

import qualified AWS.S3 as S3
import qualified Data.Aeson as A
import Data.List (sortOn)
import qualified Data.Map as Map
import Data.OpenApi (NamedSchema (..), ToSchema (declareNamedSchema), toInlinedSchema)
import qualified Data.Text as T
import Data.Time.Format.ISO8601 (iso8601Show)
import qualified IssueManagement.Common as Common
import qualified IssueManagement.Common.Dashboard.Issue as DCI
import qualified IssueManagement.Common.UI.Issue as Fields
import qualified IssueManagement.Domain.Action.Dashboard.Issue as DDI
import qualified IssueManagement.Domain.Action.UI.Issue as DUI
import qualified IssueManagement.Domain.Types.Issue.ChatMessage as DCM
import qualified IssueManagement.Domain.Types.Issue.IssueCategory as Fields
import qualified IssueManagement.Domain.Types.Issue.IssueReport as DIR
import qualified IssueManagement.Domain.Types.MediaFile as DMF
import IssueManagement.Storage.BeamFlow
import qualified IssueManagement.Storage.CachedQueries.Issue.IssueCategory as CQIC
import qualified IssueManagement.Storage.CachedQueries.MediaFile as CQMF
import qualified IssueManagement.Storage.Queries.Issue.ChatMessage as QCM
import qualified IssueManagement.Storage.Queries.Issue.IssueReport as QIR
import qualified IssueManagement.Storage.Queries.MediaFile as QMF
import IssueManagement.Tools.Error ()
import IssueManagement.Utils.Html (stripHtml)
import qualified IssueManagement.Utils.RemoteFile as RF
import qualified Kernel.External.Ticket.XyneSpaces.Config as Xyne
import qualified Kernel.External.Ticket.XyneSpaces.Types as Xyne
import Kernel.External.Ticket.XyneSpaces.Webhook (RawByteString (..), verifyXyneSignature)
import Kernel.Prelude
import qualified Kernel.Storage.Esqueleto.Config as Esq
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Tools.Metrics.CoreMetrics
import Kernel.Types.APISuccess (APISuccess (..))
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Text.Show as Show

-- | What we 2xx back to Xyne. The @externalId@ is the same id 'fetchXyneIssues'
-- reports for the persisted reply, so Xyne can dedup it on their side.
newtype XyneWebhookAck = XyneWebhookAck
  { externalId :: Text
  }
  deriving stock (Generic)
  deriving anyclass (A.ToJSON, A.FromJSON, ToSchema)

instance Show.Show XyneWebhookAck where
  show ack = "XyneWebhookAck { externalId = " <> T.unpack ack.externalId <> " }"

dedupTtlSeconds :: Int
dedupTtlSeconds = 7 * 24 * 60 * 60

dedupKey :: Text -> Text
dedupKey externalId = "xyne:webhook:dedup:" <> externalId

-- | Authorize an inbound @DESK_REPLY@ against the Xyne app it authenticated as.
--
-- Signature verification only proves the caller holds /some/ secret this
-- deployment accepts; the ticket is then found by @threadId@, which is
-- attacker-supplied. With one shared secret those were equivalent. With a
-- secret per Xyne app they are not, so two independent things must hold.
--
-- 1. If the URL named an app, the ticket must belong to that app's merchant.
--    Otherwise one merchant's valid signature plus another's @threadId@ would
--    write into that other merchant's chat.
--
-- 2. If the ticket's own operating city has a configured secret, the request
--    must have authenticated with a configured secret rather than the env
--    fallback. Checking only (1) left a hole: a merchant with city A seeded
--    and city B not could be reached at @?mocId=B@ with the env secret, which
--    resolves to the fallback, passes (1) because the merchant matches, and
--    then writes to a ticket in A. Anyone holding the env secret — including
--    the legacy Xyne app — could bypass A's own secret that way.
--
-- (2) subsumes the legacy param-less URL, which always uses the fallback, so
-- seeding a city closes the old door for it with no extra config. Scope is
-- deliberately per merchant, not per city: one Xyne app registers a single
-- anchor @mocId@ but receives replies for tickets in every city of that
-- merchant, so comparing city ids would reject legitimate traffic from any
-- non-anchor city. The invariant that makes that safe is that all rows of a
-- merchant carry the same secret.
assertXyneMerchantScope ::
  (Log m, MonadThrow m) =>
  -- | Merchant named by the URL, 'Nothing' on the legacy param-less URL.
  Maybe (Id Common.Merchant) ->
  -- | Whether the request authenticated with a configured per-app secret
  -- rather than the deployment-wide env fallback.
  Bool ->
  -- | Merchant owning the ticket.
  Id Common.Merchant ->
  -- | Whether the ticket's own operating city has a configured secret.
  Bool ->
  m ()
assertXyneMerchantScope mbExpectedMerchantId usedConfiguredSecret merchantId ticketCityHasConfiguredSecret = do
  whenJust mbExpectedMerchantId $ \expectedMerchantId ->
    unless (merchantId == expectedMerchantId) $ do
      logError $ "Xyne webhook: merchant scope mismatch, expected=" <> expectedMerchantId.getId <> " actual=" <> merchantId.getId
      throwError (InvalidRequest "INVALID_XYNE_SIGNATURE")
  when (ticketCityHasConfiguredSecret && not usedConfiguredSecret) $ do
    logError $ "Xyne webhook: fallback secret rejected, ticket city of merchant=" <> merchantId.getId <> " has its own secret"
    throwError (InvalidRequest "INVALID_XYNE_SIGNATURE")

processXyneWebhook ::
  ( Esq.EsqDBReplicaFlow m r,
    BeamFlow m r,
    CoreMetrics m,
    Redis.HedisFlow m r,
    HasField "s3Env" r (S3.S3Env m)
  ) =>
  -- | Signing secret for the calling Xyne app: its own from @XyneSpacesCfg@
  -- when the URL carries @mocId@, else the deployment-wide env value.
  Text ->
  -- | Merchant owning the Xyne app this request authenticated as; 'Nothing' on
  -- the legacy param-less URL.
  Maybe (Id Common.Merchant) ->
  -- | Whether 'signingSecret' is that app's configured secret rather than the
  -- deployment-wide env fallback.
  Bool ->
  -- | Resolve the per-merchant Xyne config (token, agent fallback id, html-strip flag).
  (Id Common.Merchant -> Id Common.MerchantOperatingCity -> m Xyne.XyneSpacesCfg) ->
  -- | The app's dashboard service handle (same one used by @sendDashboardChatMessage@).
  DUI.ServiceHandle m ->
  -- | CUSTOMER for rider-app, DRIVER for driver-app.
  Common.Identifier ->
  -- | Value of @X-Xyne-Signature@ header.
  Maybe Text ->
  -- | Raw bytes of the request body.
  RawByteString ->
  m XyneWebhookAck
processXyneWebhook signingSecret mbExpectedMerchantId usedConfiguredSecret lookupXyneCfg issueHandle identifier mbSigHeader rawBody =
  withLogTag "xyneWebhook" $ do
    sigHeader <- mbSigHeader & fromMaybeM (InvalidRequest "X-Xyne-Signature header missing")
    verifyXyneSignature signingSecret sigHeader rawBody
    event <- case A.eitherDecode (getRawByteString rawBody) of
      Right e -> pure (e :: Xyne.XyneWebhookEvent)
      Left err -> do
        logError $ "Xyne webhook: body parse failed: " <> T.pack err
        throwError (InvalidRequest "XYNE_WEBHOOK_PARSE_FAILED")
    case event.eventType of
      "DESK_REPLY" -> handleDeskReply mbExpectedMerchantId usedConfiguredSecret lookupXyneCfg issueHandle identifier event.payload
      other -> do
        logError $ "Xyne webhook: ignoring unsupported eventType=" <> other
        -- 2xx so Xyne does not retry; nothing to correlate.
        pure $ XyneWebhookAck {externalId = ""}

handleDeskReply ::
  ( Esq.EsqDBReplicaFlow m r,
    BeamFlow m r,
    CoreMetrics m,
    Redis.HedisFlow m r,
    HasField "s3Env" r (S3.S3Env m)
  ) =>
  Maybe (Id Common.Merchant) ->
  Bool ->
  (Id Common.Merchant -> Id Common.MerchantOperatingCity -> m Xyne.XyneSpacesCfg) ->
  DUI.ServiceHandle m ->
  Common.Identifier ->
  Xyne.XyneDeskReplyPayload ->
  m XyneWebhookAck
handleDeskReply mbExpectedMerchantId usedConfiguredSecret lookupXyneCfg issueHandle identifier payload = do
  let key = dedupKey payload.externalId
  mbCached <- Redis.safeGet key
  case mbCached of
    Just cachedMsgId -> do
      logError $ "Xyne webhook: duplicate externalId=" <> payload.externalId <> " -> " <> cachedMsgId
      pure $ XyneWebhookAck {externalId = cachedMsgId}
    Nothing -> do
      let issueReportId = Id payload.threadId :: Id DIR.IssueReport
      mbIssueReport <- QIR.findById issueReportId
      case mbIssueReport of
        Nothing -> do
          -- Not an in-app issue thread. Desk-external tickets (e.g. Control
          -- Center / RADAR-created, whose threadIds are not IssueReport ids)
          -- arrive on this same webhook because they share the Xyne app.
          -- Ack so Xyne does not retry; the Control Center reads replies
          -- from Xyne directly, so there is nothing to persist here.
          logInfo $ "Xyne webhook: DESK_REPLY for non-issue thread, acking. threadId=" <> payload.threadId <> " externalId=" <> payload.externalId
          Redis.setExp key payload.externalId dedupTtlSeconds
          pure $ XyneWebhookAck {externalId = payload.externalId}
        Just issueReport -> do
          merchantId <-
            issueReport.merchantId
              & fromMaybeM (InternalError $ "IssueReport " <> payload.threadId <> " has no merchantId")
          mocId <-
            issueReport.merchantOperatingCityId
              & fromMaybeM (InternalError $ "IssueReport " <> payload.threadId <> " has no merchantOperatingCityId")
          cfg <- lookupXyneCfg merchantId mocId
          assertXyneMerchantScope mbExpectedMerchantId usedConfiguredSecret merchantId (isJust cfg.webhookSigningSecret)
          merchant <-
            issueHandle.findByMerchantId merchantId
              >>= fromMaybeM (MerchantDoesNotExist merchantId.getId)
          moCity <-
            issueHandle.findMOCityById mocId
              >>= fromMaybeM (MerchantOperatingCityNotFound mocId.getId)
          let messageText =
                if fromMaybe True cfg.convertHtmlToPlainText
                  then stripHtml payload.body
                  else payload.body
              senderUserIdText = fromMaybe cfg.xyneAgentUserId payload.replierUserId
          merchantConfig <- issueHandle.findMerchantConfig merchantId mocId (Just $ cast issueReport.personId)
          mediaIds <-
            maybe
              (pure [])
              (mapM $ xyneAttachmentToMediaFile merchantConfig identifier issueReport.personId)
              payload.attachments
          let req =
                DCI.SendChatMessageByUserReq
                  { DCI.message = messageText,
                    DCI.mediaFileIds = if null mediaIds then Nothing else Just mediaIds,
                    DCI.userId = Id senderUserIdText
                  }
          resp <-
            DDI.sendDashboardChatMessage
              merchant.shortId
              moCity.city
              issueReport.id
              issueHandle
              identifier
              -- Nothing: this message came from Xyne, so it must not be forwarded
              -- back to Xyne.
              Nothing
              req
          let ackExternalId = DUI.xyneLiveMessageExternalId (Id resp.messageId) issueReport.id
          Redis.setExp key ackExternalId dedupTtlSeconds
          pure $ XyneWebhookAck {externalId = ackExternalId}

-- | Persist a Xyne attachment and rehost it on our own S3.
--
-- The row is created pointing at the third-party url first, then upgraded in
-- place once the copy lands. That ordering is deliberate: a working url already
-- exists, so starting from @PENDING@ (as the rider upload path does, where the
-- file genuinely is not available yet) would hide the attachment for the
-- duration of the fetch, and hide it permanently if the fetch failed. Creating
-- it ready and upgrading on success means a failed rehost degrades to the old
-- url-only behaviour instead of losing the attachment.
xyneAttachmentToMediaFile ::
  ( BeamFlow m r,
    HasField "s3Env" r (S3.S3Env m)
  ) =>
  Common.MerchantConfig ->
  Common.Identifier ->
  Id Common.Person ->
  Xyne.XyneAttachment ->
  m (Id DMF.MediaFile)
xyneAttachmentToMediaFile merchantConfig identifier personId att = do
  fid <- generateGUID
  now <- getCurrentTime
  let fileType = mimeTypeToFileType att.mimeType
      mf =
        DMF.MediaFile
          { DMF.id = fid,
            DMF._type = fileType,
            DMF.url = att.url,
            DMF.s3FilePath = Nothing,
            -- COMPLETED, not CONFIRMED: the readiness checks that gate media on
            -- the way out (toChatMessageItem, mkMediaFiles, recreateIssueChats)
            -- only accept COMPLETED or a null status, so anything else is
            -- silently filtered out of the chat response. There is no async
            -- upload to wait on here — the Xyne URL is stored as-is — so the
            -- row is ready the moment it is written.
            DMF.status = Just DMF.COMPLETED,
            DMF.fileHash = Nothing,
            DMF.name = Just att.name,
            DMF.size = att.size,
            DMF.createdAt = now,
            DMF.updatedAt = Just now
          }
  QMF.create mf
  fork "S3 Put Xyne Attachment" $ rehostToS3 merchantConfig identifier personId att fileType fid
  pure fid

-- | Copy a Xyne-hosted attachment into our own S3 and repoint the row at it.
--
-- Best effort by design: every failure path leaves the row untouched, still
-- serving the original third-party url, so a rehost problem degrades to the
-- previous behaviour rather than breaking the attachment.
rehostToS3 ::
  ( BeamFlow m r,
    HasField "s3Env" r (S3.S3Env m)
  ) =>
  Common.MerchantConfig ->
  Common.Identifier ->
  Id Common.Person ->
  Xyne.XyneAttachment ->
  S3.FileType ->
  Id DMF.MediaFile ->
  m ()
rehostToS3 merchantConfig identifier personId att fileType fid =
  handleFailure $ case mimeTypeToExtension att.mimeType of
    -- No sensible extension: leave it pointing at Xyne rather than storing a
    -- file we cannot label or serve correctly.
    Nothing ->
      logWarning $ "Xyne rehost skipped, unsupported mimeType=" <> fromMaybe "<none>" att.mimeType <> " mediaFileId=" <> fid.getId
    Just ext -> do
      -- Cheap pre-screen on the size Xyne advertises, before spending a fetch.
      if maybe False (> merchantConfig.mediaFileSizeUpperLimit) att.size
        then logWarning $ "Xyne rehost skipped, advertised size exceeds limit, mediaFileId=" <> fid.getId
        else
          RF.fetchRemoteFile att.url merchantConfig.mediaFileSizeUpperLimit >>= \case
            Nothing -> logWarning $ "Xyne rehost skipped, body exceeded size limit, mediaFileId=" <> fid.getId
            Just remote -> do
              filePath <- S3.createFilePath "issue-media/" ("xyne-" <> personId.getId) fileType ext
              -- Store the raw bytes, not base64: a presigned download of this
              -- object has to serve a file the browser/player can use directly.
              -- Prefer Xyne's declared type, fall back to what the server sent,
              -- then to a generic type.
              let contentType =
                    fromMaybe "application/octet-stream" $
                      find (not . T.null) [fromMaybe "" att.mimeType, remote.contentType]
              S3.putRaw (T.unpack filePath) remote.content (T.unpack contentType)
              let fileUrl =
                    merchantConfig.mediaFileUrlPattern
                      & T.replace "<DOMAIN>" "issue"
                      & T.replace "<FILE_PATH>" filePath
              QMF.updateRehostedById fileUrl filePath fid
              -- Without this the pre-rehost row stays cached and clients keep
              -- being handed the third-party url until the entry expires.
              CQMF.clearMediaFileByIdCache identifier fid
              logInfo $ "Xyne attachment rehosted to " <> filePath
  where
    handleFailure action =
      action `catch` \(e :: SomeException) ->
        logError $ "Xyne rehost failed for mediaFileId=" <> fid.getId <> ", keeping original url: " <> show e

mimeTypeToFileType :: Maybe Text -> S3.FileType
mimeTypeToFileType Nothing = S3.PDF
mimeTypeToFileType (Just mt)
  | "image/" `T.isPrefixOf` mt = S3.Image
  | "audio/" `T.isPrefixOf` mt = S3.Audio
  | "video/" `T.isPrefixOf` mt = S3.Video
  | mt == "application/pdf" = S3.PDF
  | otherwise = S3.PDF

-- | Extension for the S3 object key. Deliberately separate from
-- 'validateContentType', which is the rider-upload allowlist and rejects
-- @application/pdf@ outright — agents can attach documents that customers
-- cannot upload. 'Nothing' means "do not rehost this".
mimeTypeToExtension :: Maybe Text -> Maybe Text
mimeTypeToExtension Nothing = Nothing
mimeTypeToExtension (Just mt) = case T.toLower (T.strip (T.takeWhile (/= ';') mt)) of
  "image/png" -> Just "png"
  "image/jpeg" -> Just "jpg"
  "image/jpg" -> Just "jpg"
  "image/gif" -> Just "gif"
  "image/webp" -> Just "webp"
  "image/heic" -> Just "heic"
  "image/heif" -> Just "heif"
  "application/pdf" -> Just "pdf"
  "audio/mpeg" -> Just "mp3"
  "audio/mp3" -> Just "mp3"
  "audio/mp4" -> Just "m4a"
  "audio/aac" -> Just "aac"
  "audio/wav" -> Just "wav"
  "audio/wave" -> Just "wav"
  "audio/webm" -> Just "webm"
  "audio/ogg" -> Just "ogg"
  "video/mp4" -> Just "mp4"
  "video/webm" -> Just "webm"
  _ -> Nothing

-- | Payload for a Xyne @TICKET_STATUS_UPDATED@ event, delivered to the
-- Bearer-token webhook. Independent of the DESK_REPLY event/payload used by
-- 'processXyneWebhook' — Xyne sends this as a separate notification shape.
data XyneTicketStatusUpdatedPayload = XyneTicketStatusUpdatedPayload
  { ticketId :: Text,
    xyneTicketId :: Text,
    conversationId :: Text,
    channelId :: Text,
    status :: Text,
    performedByUserId :: Text
  }
  deriving stock (Generic)
  deriving anyclass (A.FromJSON)

data XyneBearerWebhookEvent = XyneBearerWebhookEvent
  { eventType :: Text,
    payload :: XyneTicketStatusUpdatedPayload
  }
  deriving stock (Generic)
  deriving anyclass (A.FromJSON)

-- | Bearer-token webhook for Xyne @TICKET_STATUS_UPDATED@ notifications,
-- delivered at @/internal/xyne/webhook/bearer@.
processXyneBearerWebhook ::
  ( Esq.EsqDBReplicaFlow m r,
    EncFlow m r,
    BeamFlow m r
  ) =>
  Text ->
  DUI.ServiceHandle m ->
  Common.Identifier ->
  Maybe Text ->
  RawByteString ->
  m APISuccess
processXyneBearerWebhook bearerToken issueHandle identifier mbAuthHeader rawBody = do
  unless (mbAuthHeader == Just ("Bearer " <> bearerToken)) $
    throwError $ AuthBlocked "Invalid Authorization header"
  event <- case A.eitherDecode (getRawByteString rawBody) of
    Right e -> pure (e :: XyneBearerWebhookEvent)
    Left err -> do
      logError $ "Xyne bearer webhook: body parse failed: " <> T.pack err
      throwError (InvalidRequest "XYNE_BEARER_WEBHOOK_PARSE_FAILED")
  case event.eventType of
    "TICKET_STATUS_UPDATED" -> do
      -- Look up the ticket BEFORE parsing the status. RADAR board stages
      -- ("BACKLOG", "IN PROGRESS", "NOT REQUIRED", …) are not Common.IssueStatus
      -- values; parsing them first made every RADAR stage change 4xx and
      -- retry forever. The status only needs to parse for real in-app issues.
      mbIssueReport <- QIR.findByTicketIdOrAdditional event.payload.ticketId
      case mbIssueReport of
        Nothing ->
          -- Desk-external ticket (e.g. Control Center / RADAR-created): not an
          -- in-app issue, nothing to sync locally. Ack so Xyne does not retry.
          logInfo $ "Xyne bearer webhook: status update for non-issue ticketId=" <> event.payload.ticketId <> ", acking"
        Just issueReport ->
          case readMaybe (T.unpack (T.toUpper event.payload.status)) :: Maybe Common.IssueStatus of
            Nothing -> do
              logError $ "Xyne bearer webhook: unrecognized status=" <> event.payload.status <> " for issue " <> issueReport.id.getId
              throwError (InvalidRequest "XYNE_BEARER_WEBHOOK_INVALID_STATUS")
            Just status -> do
              merchantId <-
                issueReport.merchantId
                  & fromMaybeM (InternalError $ "IssueReport " <> issueReport.id.getId <> " has no merchantId")
              mocId <-
                issueReport.merchantOperatingCityId
                  & fromMaybeM (InternalError $ "IssueReport " <> issueReport.id.getId <> " has no merchantOperatingCityId")
              merchant <-
                issueHandle.findByMerchantId merchantId
                  >>= fromMaybeM (MerchantDoesNotExist merchantId.getId)
              moCity <-
                issueHandle.findMOCityById mocId
                  >>= fromMaybeM (MerchantOperatingCityNotFound mocId.getId)
              void $
                DDI.issueUpdate
                  merchant.shortId
                  moCity.city
                  issueReport.id
                  issueHandle
                  identifier
                  DCI.IssueUpdateByUserReq
                    { status = Just status,
                      assignee = Nothing,
                      userId = cast issueReport.personId
                    }
    other ->
      logWarning $ "Xyne bearer webhook: ignoring unsupported eventType=" <> other
  pure Success

-- | 'Xyne.XyneInboundReq' is defined upstream (Kernel package) without a
-- 'ToSchema' instance; it's exposed here as an API response type, so
-- something needs to give the OpenAPI generator a schema for it. Treated as
-- opaque JSON rather than derived field-by-field — its hand-written
-- 'ToJSON' already drops 'Nothing' fields, and 'additionalFormFields' is an
-- untyped @Map Text Text@, so a generic per-field schema would be
-- misleading anyway.
instance ToSchema Xyne.XyneInboundReq where
  declareNamedSchema _ = pure $ NamedSchema (Just "XyneInboundReq") $ toInlinedSchema (Proxy :: Proxy A.Value)

maxXyneIssuesPageSize :: Int
maxXyneIssuesPageSize = 100

-- | Bearer-token authenticated read endpoint for Xyne to pull issues created
-- within a date range, delivered at @/internal/xyne/webhook/issues@. Exists
-- because some Xyne messages/status syncs are getting dropped in transit;
-- this lets Xyne page through and catch up on whatever it missed,
-- independent of the webhook-push path. 'mbEndDate' (inclusive) lets a
-- caller page through a bounded window instead of an open-ended tail, so a
-- fetch loop has a real stopping point (the window's last page) instead of
-- having to guess from an empty response, which can also happen mid-range
-- when a page's issues simply have no messages.
--
-- Returns the same 'Xyne.XyneInboundReq' shape used for the real outbound
-- push (one entry per chat message, 'threadId' = 'IssueReport.id', reusing
-- their existing single-message ingestion as-is) rather than a bespoke
-- shape — a message only has room for one 'body', so recovering N missed
-- messages for an issue means N entries here, same as N separate pushes.
-- Everything 'ChatMessageItem' carries that 'XyneInboundReq' has no
-- dedicated field for (message id, content type, media, delivered/read
-- timestamps) is packed into 'externalId'/'additionalFormFields' rather
-- than dropped, so this flat shape loses no detail relative to a
-- per-issue/nested response. 'senderEmail' stays 'Nothing' — there's no
-- reliable email data to attach per message.
--
-- @mbChannelId@ (Xyne's channel) limits the feed to issues from the cities
-- whose XyneSpaces config carries that channel, so each Xyne channel only
-- pulls its own cities. The cities come from 'listXyneChannelCities', which
-- reads the same config the response uses for 'channelId'. A failure while
-- reading that config fails the request, so the caller retries the page
-- instead of taking an empty page as the end of the window. The filter is
-- applied in the query, not on the page, so offset paging stays stable and
-- an empty page still means the window is done. Omitted, every city is
-- returned, as before; supplied but empty, the request is rejected.
fetchXyneIssues ::
  (Esq.EsqDBReplicaFlow m r, BeamFlow m r) =>
  Text ->
  (Id Common.Merchant -> Id Common.MerchantOperatingCity -> m Xyne.XyneSpacesCfg) ->
  m [(Id Common.MerchantOperatingCity, Text)] ->
  DUI.ServiceHandle m ->
  Common.Identifier ->
  Maybe Text ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  m [Xyne.XyneInboundReq]
fetchXyneIssues bearerToken lookupXyneCfg listXyneChannelCities issueHandle identifier mbChannelId mbSince mbEndDate mbLimit mbOffset mbAuthHeader = do
  unless (mbAuthHeader == Just ("Bearer " <> bearerToken)) $
    throwError $ AuthBlocked "Invalid Authorization header"
  let cappedLimit = min maxXyneIssuesPageSize (fromMaybe maxXyneIssuesPageSize mbLimit)
  mbMocIds <- forM mbChannelId $ \channelId -> do
    when (T.null (T.strip channelId)) $ throwError $ InvalidRequest "channelId must not be empty"
    mocIds <- findMocIdsForChannel channelId
    when (null mocIds) $ logWarning $ "Xyne issues feed: no city has XyneSpaces channelId " <> channelId
    pure mocIds
  case mbMocIds of
    Just [] -> pure []
    _ -> do
      issueReports <- QIR.findAllCreatedAfter mbMocIds mbSince mbEndDate (Just cappedLimit) mbOffset
      concat <$> mapM safeToXyneInboundReqs issueReports
  where
    -- Matching a channel walks every city's config, and Xyne pages through a
    -- window with one request per page, so the match is kept in Redis for a
    -- few minutes instead of being redone on every page. An empty match is
    -- not kept, so a channel that was just configured is picked up at once.
    findMocIdsForChannel channelId = do
      let key = channelMocIdsKey channelId
      Redis.safeGet key >>= \case
        Just mocIds -> pure mocIds
        Nothing -> do
          cities <- listXyneChannelCities
          let mocIds = [mocId.getId | (mocId, cityChannelId) <- cities, cityChannelId == channelId]
          unless (null mocIds) $ Redis.setExp key mocIds channelMocIdsTtlSeconds
          pure mocIds
    channelMocIdsKey channelId = "XyneIssuesFeed:channelMocIds:" <> T.pack (show identifier) <> ":" <> channelId
    channelMocIdsTtlSeconds = 300 :: Int
    safeToXyneInboundReqs issue =
      withTryCatch "fetchXyneIssues:issue" (toXyneInboundReqs issue) >>= \case
        Right reqs -> pure reqs
        Left err -> do
          logError $ "Xyne issues feed: skipping issue " <> issue.id.getId <> ": " <> show err
          pure []
    toXyneInboundReqs issue = do
      mbCategory <- maybe (pure Nothing) (`CQIC.findById` identifier) issue.categoryId
      defaultChannelId <- resolveDefaultChannelId issue
      let channelId = fromMaybe defaultChannelId (mbCategory >>= (.xyneChannelId))
          subject = maybe issue.description (.category) mbCategory
      chatMessages <- QCM.findChatMessagesAfter issue.id Nothing Nothing
      liveReqs <- forM chatMessages $ \chatMessage -> do
        item <- DUI.toChatMessageItem identifier chatMessage
        senderName <- resolveSenderName chatMessage
        pure (item.createdAt, toXyneInboundReq channelId subject issue senderName item)
      historicalReqs <- resolveHistoricalReqs issue channelId subject
      -- Bot-flow history and live chat come from separate stores, so merge them
      -- by message time. sortOn is stable: messages sharing a timestamp keep
      -- their stored order.
      pure $ withTicketFormFields issue.ticketFormFields (map snd $ sortOn fst (historicalReqs <> liveReqs))
    resolveDefaultChannelId issue = case (issue.merchantId, issue.merchantOperatingCityId) of
      (Just merchantId, Just mocId) -> either (const "") (.channelId) <$> withTryCatch "fetchXyneIssues:lookupXyneCfg" (lookupXyneCfg merchantId mocId)
      _ -> pure ""
    resolveSenderName chatMessage = case chatMessage.senderType of
      DCM.SENDER_OPERATOR -> pure $ senderLabel DCM.SENDER_OPERATOR
      senderType -> do
        mbPerson <- issueHandle.findPersonById chatMessage.senderId
        pure $ fromMaybe (senderLabel senderType) (mbPerson >>= personFullName)

    personFullName p =
      let full = T.strip $ fromMaybe "" p.firstName <> " " <> fromMaybe "" p.lastName
       in if T.null full then Nothing else Just full
    resolveHistoricalReqs issue channelId subject =
      case (issue.merchantId, issue.merchantOperatingCityId) of
        (Just merchantId, Just mocId) -> do
          mbIssueConfig <- issueHandle.findIssueConfig mocId identifier
          case mbIssueConfig of
            Nothing -> pure []
            Just issueConfig -> do
              language <- DUI.getLanguage issue.personId Nothing issueHandle
              resolvePlaceholder <- case issue.rideId of
                Nothing | isNothing issue.rideBookingId -> pure (DUI.getConfigValue language issueConfig Nothing)
                Nothing ->
                  withTryCatch "fetchXyneIssues:getBookingRideInfo" (DUI.reportRideInfo issueHandle language merchantId mocId issue) >>= \case
                    Right mbRideInfo -> pure (DUI.getConfigValue language issueConfig mbRideInfo)
                    Left err -> do
                      logWarning $ "Xyne issues feed: booking ride info unavailable for issue " <> issue.id.getId <> ", keeping ride placeholders unresolved: " <> show err
                      pure (DUI.getConfigValueWithoutRideInfo language issueConfig)
                Just rideId ->
                  withTryCatch "fetchXyneIssues:getRideInfo" (DUI.getRideInfoWithFareLabels issueHandle language merchantId mocId rideId) >>= \case
                    Right rideInfo -> pure (DUI.getConfigValue language issueConfig (Just rideInfo))
                    Left err -> do
                      logWarning $ "Xyne issues feed: ride info unavailable for issue " <> issue.id.getId <> " ride " <> rideId.getId <> ", keeping ride placeholders unresolved: " <> show err
                      pure (DUI.getConfigValueWithoutRideInfo language issueConfig)
              customerName <- resolvePersonName issue.personId
              let historicalChats = filter (\c -> c.chatType `elem` [Common.IssueMessage, Common.IssueOption, Common.IssueDescription]) issue.chats
                  issueForHistory = issue {DIR.chats = historicalChats}
              chatDetails <- DUI.recreateIssueChatsWith resolvePlaceholder issueForHistory language identifier
              pure $ catMaybes $ zipWith (\chat chatDetail -> (chatDetail.timestamp,) <$> toHistoricalReq channelId subject issue customerName chat chatDetail) historicalChats chatDetails
        _ -> pure []
    withTicketFormFields (Just formFields) (firstReq : rest)
      | not (Map.null formFields) =
        firstReq {Xyne.additionalFormFields = Just (maybe formFields (`Map.union` formFields) firstReq.additionalFormFields)} : rest
    withTicketFormFields _ reqs = reqs
    resolvePersonName personId = do
      mbPerson <- issueHandle.findPersonById personId
      pure $ fromMaybe "Customer" (mbPerson >>= personFullName)

    toHistoricalReq channelId subject issue customerName chat chatDetail = do
      text <- chatDetail.content
      let externalId = case chat.chatType of
            Common.IssueDescription -> DUI.xyneDescriptionExternalId issue.id
            _ -> DUI.xyneChatExternalId issue.id chat
      pure $
        Xyne.XyneInboundReq
          { channelId = channelId,
            threadId = issue.id.getId,
            subject = subject,
            body = text,
            externalId = Just externalId,
            senderName =
              Just $ case chatDetail.sender of
                Common.BOT -> "Auto Reply"
                Common.USER -> customerName,
            senderEmail = Nothing,
            additionalFormFields = Just (buildHistoricalFormFields chatDetail)
          }

    buildHistoricalFormFields chatDetail =
      Map.fromList $
        catMaybes
          [ Just ("messageCreatedAt", tshow8601 chatDetail.timestamp),
            ("title",) <$> chatDetail.title,
            ("actionText",) <$> chatDetail.actionText,
            ("label",) <$> chatDetail.label
          ]

    toXyneInboundReq channelId subject issue senderName item =
      Xyne.XyneInboundReq
        { channelId = channelId,
          threadId = issue.id.getId,
          subject = subject,
          body = item.text,
          externalId = Just $ DUI.xyneLiveMessageExternalId (Id item.messageId) issue.id,
          senderName = Just senderName,
          senderEmail = Nothing,
          additionalFormFields = Just (buildFormFields item)
        }
    buildFormFields item =
      Map.fromList $
        catMaybes
          [ Just ("chatContentType", tshow item.chatContentType),
            Just ("messageCreatedAt", tshow8601 item.createdAt),
            ("readAt",) . tshow8601 <$> item.readAt,
            ("deliveredAt",) . tshow8601 <$> item.deliveredAt,
            notEmpty "mediaFileIds" (T.intercalate "," (map getId item.mediaFileIds)),
            notEmpty "mediaFileUrls" (T.intercalate "," (map (.url) item.mediaFiles))
          ]

    notEmpty key value = if T.null value then Nothing else Just (key, value)
    tshow = T.pack . show
    tshow8601 = T.pack . iso8601Show

    senderLabel DCM.SENDER_OPERATOR = "Support Agent"
    -- fallback if sender name is not resolved
    senderLabel DCM.SENDER_RIDER = "Customer"
    senderLabel DCM.SENDER_DRIVER = "Driver"
