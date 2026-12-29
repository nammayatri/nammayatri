-- | Support refunds raised by ops in Control Center (refunds to customers for a ride or a ticket
-- booking): raise (draft, proof, submit), approval steps by band, then HELD or PAYOUT_PENDING. Nothing
-- here pays the customer: the refund is paid outside, and recorded here as PAID or PAYOUT_FAILED.
--
-- Who may act is decided here from the caller's city-operations.support_refund.* capabilities on
-- top of the endpoint's own. Every state change runs under the request lock and re-reads the
-- request inside it. A decision is on record before the request moves.
module Domain.Action.DashboardAuth.Management.SupportRefund
  ( getSupportRefundRidePrefill,
    getSupportRefundTicketPrefill,
    postSupportRefundDraft,
    postSupportRefundSubmit,
    postSupportRefundEdit,
    postSupportRefundCancel,
    postSupportRefundReraise,
    postSupportRefundProof,
    getSupportRefundList,
    getSupportRefundInfo,
    getSupportRefundProof,
    postSupportRefundReveal,
    postSupportRefundApprove,
    postSupportRefundReject,
    postSupportRefundHoldRelease,
    postSupportRefundMarkPaid,
    postSupportRefundMarkFailed,
  )
where

import qualified API.Types.RiderPlatform.Management.SupportRefund as API
import qualified AWS.S3 as S3
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as Base64
import Data.Either (isRight)
import Data.List (sortOn)
import Data.Ord (Down (..))
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.RefundRequest as DRR
import Domain.Types.SupportRefund (SupportRefundMode (..), SupportRefundPool (..), SupportRefundStatus (..))
import qualified Domain.Types.SupportRefund as DSR
import Domain.Types.SupportRefundConfig (SupportRefundBandRule (..))
import qualified Domain.Types.SupportRefundEvent as DEvent
import Domain.Types.TranslationKey (textAsReceived)
import Environment
import FileManagement.Common.UI.File (looksLikeImage)
import qualified IssueManagement.Domain.Types.MediaFile as DMF
import qualified IssueManagement.Storage.Queries.MediaFile as QMediaFile
import Kernel.Prelude
import Kernel.Types.APISuccess (APISuccess (Success))
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Kernel.Utils.Text as KText
import SharedLogic.Merchant (findMerchantAndCity)
import SharedLogic.SupportRefund.Core
import SharedLogic.SupportRefund.Evaluate
import qualified SharedLogic.SupportRefund.Policy as Policy
import SharedLogic.SupportRefund.Subject
import SharedLogic.SupportRefund.View
import Storage.Beam.IssueManagement ()
import qualified Storage.Queries.SupportRefund as QSR
import qualified Storage.Queries.SupportRefundEvent as QEvent
import Tools.Auth.DashboardUser (DashboardUser, dashboardRequestorId, dashboardRequestorName, requestorCapabilityCheck)
import Tools.Error
import Utils.Common.Text (nonBlank)

---------------------------------------------------------------------------------------------------
-- Raise

getSupportRefundRidePrefill :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> Flow API.PrefillRes
getSupportRefundRidePrefill merchantShortId city _ rideId = do
  (_, moc) <- findMerchantAndCity merchantShortId city
  prefill moc RIDE_REFUND rideId

getSupportRefundTicketPrefill :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> Flow API.PrefillRes
getSupportRefundTicketPrefill merchantShortId city _ bookingId = do
  (_, moc) <- findMerchantAndCity merchantShortId city
  prefill moc TICKET_REFUND bookingId

prefill :: DMOC.MerchantOperatingCity -> SupportRefundMode -> Text -> Flow API.PrefillRes
prefill moc mode subjectId = do
  cfg <- enabledConfigFor moc.id
  subject <- loadSubject moc mode subjectId
  buildPrefill cfg subject

-- | Saves the form as a draft (new, or the caller's own draft). Nothing is checked beyond the
--   ride or booking being in this city.
postSupportRefundDraft :: ShortId DM.Merchant -> Context.City -> DashboardUser -> API.SaveDraftReq -> Flow API.StatusRes
postSupportRefundDraft merchantShortId city dashboardUser req = do
  (merchant, moc) <- findMerchantAndCity merchantShortId city
  void $ enabledConfigFor moc.id
  let me = actorOf dashboardUser
  subject <- loadSubject moc req.form.mode req.form.subjectId
  case req.draftId of
    Nothing -> do
      draft <- newRequest merchant moc me subject req.form >>= applyForm subject req.form
      QSR.create draft
      logEvent draft DEvent.DRAFT_SAVED (Just me) noEventFields
      pure $ statusRes draft
    Just draftId -> do
      draftId' <- (.id) <$> getRequestInCity moc draftId
      withRequestLock draftId' $ do
        draft <- getRequestInCity moc draftId
        unless (draft.status == DRAFT) $ throwError (SupportRefundWrongStatus $ show draft.status)
        ensureRaiser me draft
        ensureSameSubject subject draft
        updated <- applyForm subject req.form draft
        QSR.update updated
        pure $ statusRes updated

-- | Submits the form (from a draft, when proof was uploaded to it). A form that fails any check
--   is refused with all of them listed. A retried submit with the same idempotency key returns the
--   request it made. The ride or booking is locked while the band is worked out, so two requests
--   submitted together can't both land in a lower band.
postSupportRefundSubmit :: ShortId DM.Merchant -> Context.City -> DashboardUser -> API.SubmitReq -> Flow API.SubmitRes
postSupportRefundSubmit merchantShortId city dashboardUser req = do
  (merchant, moc) <- findMerchantAndCity merchantShortId city
  when (T.null $ T.strip req.idempotencyKey) $ throwError (InvalidRequest "idempotencyKey is required")
  cfg <- enabledConfigFor moc.id
  hasCap <- requestorCapabilityCheck dashboardUser
  let me = actorOf dashboardUser
  withSupportRefundLock ("Subject:" <> req.form.subjectId) $ do
    subject <- loadSubject moc req.form.mode req.form.subjectId
    raised <- QSR.findAllBySubjectId req.form.subjectId
    case find ((== Just req.idempotencyKey) . (.details.idempotencyKey)) raised of
      Just existing -> do
        unless (existing.merchantOperatingCityId == moc.id) $ throwError (SupportRefundNotFound req.idempotencyKey)
        unless (existing.raisedById == me.actorId && existing.reason == req.form.reason && existing.amount == req.form.amount) $
          throwError (SupportRefundNotAllowed "this idempotency key was already used for a different refund")
        submitRes cfg existing
      Nothing -> withDraftLock req.draftId $ do
        mbDraft <- forM req.draftId $ \draftId -> do
          draft <- getRequestInCity moc draftId
          unless (draft.status == DRAFT) $ throwError (SupportRefundWrongStatus $ show draft.status)
          ensureRaiser me draft
          ensureSameSubject subject draft
          pure draft
        let proofCount = maybe 0 (length . (.details.proofFileIds)) mbDraft
        ev <- evaluate cfg hasCap subject ((.id) <$> mbDraft) req.form
        let checks =
              ev.checks
                <> payoutVpaChecks (payoutVpaFor req.form (mbDraft >>= (.details.payoutVpa)))
                <> [API.PROOF_REQUIRED | maybe False (.proofRequired) ev.rule, proofCount == 0]
                <> [API.PAID_SAME_REASON_NOTE_REQUIRED | ev.paidSameReason, isNothing (nonBlank req.paidSameReasonNote)]
        unless (null checks) $ throwError (SupportRefundFormInvalid $ T.intercalate ", " (show <$> checks))
        rule <- ev.rule & fromMaybeM (InternalError "Support refund: no band after checks passed")
        base <- maybe (newRequest merchant moc me subject req.form) pure mbDraft
        now <- getCurrentTime
        filled <- applyForm subject req.form base
        let submitted =
              filled
                { DSR.status = PENDING_APPROVAL,
                  DSR.details =
                    (withRule rule ev filled.details)
                      { DRR.paidSameReasonNote = nonBlank req.paidSameReasonNote,
                        DRR.idempotencyKey = Just req.idempotencyKey
                      },
                  DSR.updatedAt = now
                }
        started <- startApproval submitted
        if isJust mbDraft then QSR.update started else QSR.create started
        logEvent started DEvent.SUBMITTED (Just me) (bandFields rule.band ev.cumulative)
        submitRes cfg started

-- | The raiser changes a draft or a request nobody has decided on yet. A submitted request goes
--   back to fresh approval with its band worked out again.
postSupportRefundEdit :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> API.RefundForm -> Flow API.StatusRes
postSupportRefundEdit merchantShortId city dashboardUser requestId form = do
  (_, moc) <- findMerchantAndCity merchantShortId city
  cfg <- enabledConfigFor moc.id
  hasCap <- requestorCapabilityCheck dashboardUser
  let me = actorOf dashboardUser
  req0 <- getRequestInCity moc requestId
  unless (form.subjectId == req0.subjectId) $ throwError (SupportRefundNotAllowed "moving a request to another ride or booking; cancel and raise a new one")
  withSupportRefundLock ("Subject:" <> req0.subjectId) $
    withRequestLock req0.id $ do
      subject <- loadSubject moc form.mode form.subjectId
      req <- getRequestInCity moc requestId
      ensureRaiser me req
      events <- QEvent.findAllByRequestId req.id
      ensureUndecided req events
      updated <- applyForm subject form req
      case req.status of
        DRAFT -> do
          QSR.update updated
          pure $ statusRes updated
        _ -> do
          let proofCount = length req.details.proofFileIds
          ev <- evaluate cfg hasCap subject (Just req.id) form
          let checks = ev.checks <> payoutVpaChecks updated.details.payoutVpa <> [API.PROOF_REQUIRED | maybe False (.proofRequired) ev.rule, proofCount == 0]
          unless (null checks) $ throwError (SupportRefundFormInvalid $ T.intercalate ", " (show <$> checks))
          -- The paid-same-reason note is given on submit for the reason submitted; an edit has none.
          when (ev.paidSameReason && (form.reason /= req.reason || isNothing req.details.paidSameReasonNote)) $
            throwError (SupportRefundNotAllowed "a refund for this reason was already paid on this ride or booking; cancel this one and raise a new one, with a note")
          rule <- ev.rule & fromMaybeM (InternalError "Support refund: no band after checks passed")
          now <- getCurrentTime
          let edited =
                updated {DSR.details = withRule rule ev updated.details, DSR.updatedAt = now}
          started <- startApproval edited
          QSR.update started
          logEvent started DEvent.EDITED (Just me) (bandFields rule.band ev.cumulative)
          pure $ statusRes started

-- | The raiser withdraws a draft or a request nobody has decided on yet.
postSupportRefundCancel :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> API.ReasonReq -> Flow API.StatusRes
postSupportRefundCancel merchantShortId city dashboardUser requestId body = do
  (_, moc) <- findMerchantAndCity merchantShortId city
  let me = actorOf dashboardUser
  reason <- requireReason body.reason
  req0 <- getRequestInCity moc requestId
  withRequestLock req0.id $ do
    req <- getRequestInCity moc requestId
    ensureRaiser me req
    events <- QEvent.findAllByRequestId req.id
    ensureUndecided req events
    now <- getCurrentTime
    let cancelled = clearStep req {DSR.status = CANCELLED, DSR.updatedAt = now}
    QSR.update cancelled
    -- The event keeps the step that was waiting, so the cancelled step still shows its deadline.
    logEvent cancelled DEvent.CANCELLED (Just me) (stepFields (currentStepOf req) (Just reason))
    pure $ statusRes cancelled

-- | Copies a closed request (cancelled, rejected or failed payout) into a new linked draft, proof
--   included, for the caller to correct and submit. A request is re-raised once.
postSupportRefundReraise :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> Flow API.StatusRes
postSupportRefundReraise merchantShortId city dashboardUser requestId = do
  (_, moc) <- findMerchantAndCity merchantShortId city
  void $ enabledConfigFor moc.id
  let me = actorOf dashboardUser
  req0 <- getRequestInCity moc requestId
  withRequestLock req0.id $ do
    old <- getRequestInCity moc requestId
    unless (old.status `elem` [CANCELLED, REJECTED, PAYOUT_FAILED]) $ throwError (SupportRefundWrongStatus $ show old.status)
    onSubject <- QSR.findAllBySubjectId old.subjectId
    whenJust (find ((== Just old.id) . (.details.reraisedFromId)) onSubject) $ \existing ->
      throwError (SupportRefundNotAllowed $ "this refund was already re-raised as " <> existing.id.getId)
    newId <- generateGUID
    now <- getCurrentTime
    let draft =
          old{DSR.id = newId,
              DSR.status = DRAFT,
              DSR.raisedById = me.actorId,
              DSR.currentPool = Nothing,
              DSR.currentDeadline = Nothing,
              DSR.details =
                old.details
                  { DRR.band = Nothing,
                    DRR.approvalSteps = [],
                    DRR.cumulativeAtSubmit = Nothing,
                    DRR.currentStepNo = Nothing,
                    DRR.heldAt = Nothing,
                    DRR.paidSameReasonNote = Nothing,
                    DRR.raisedByName = me.actorName,
                    DRR.idempotencyKey = Nothing,
                    DRR.paidUtr = Nothing,
                    DRR.paidOn = Nothing,
                    DRR.reraisedFromId = Just old.id
                  },
              DSR.createdAt = now,
              DSR.updatedAt = now
             }
    QSR.create draft
    logEvent old DEvent.RERAISED (Just me) noEventFields {eventLinkedRequest = Just draft.id}
    logEvent draft DEvent.DRAFT_SAVED (Just me) noEventFields {eventLinkedRequest = Just old.id}
    pure $ statusRes draft

-- | Adds a proof file (base64 PNG, JPEG or PDF, up to 10 MB) to a draft or a request nobody has
--   decided on yet.
postSupportRefundProof :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> API.ProofUploadReq -> Flow APISuccess
postSupportRefundProof merchantShortId city dashboardUser requestId body = do
  (_, moc) <- findMerchantAndCity merchantShortId city
  let me = actorOf dashboardUser
  extension <- case (body.fileType, body.reqContentType) of
    (S3.Image, "image/png") -> pure "png"
    (S3.Image, "image/jpeg") -> pure "jpg"
    (S3.PDF, "application/pdf") -> pure "pdf"
    (_, contentType) -> throwError $ FileFormatNotSupported contentType
  bytes <- either (\_ -> throwError (SupportRefundFormInvalid "the proof file is not valid base64")) pure $ Base64.decode (TE.encodeUtf8 body.content)
  when (BS.length bytes > maxProofBytes) $ throwError (SupportRefundFormInvalid "proof files are limited to 10 MB")
  unless (if body.fileType == S3.PDF then "%PDF-" `BS.isPrefixOf` bytes else looksLikeImage bytes) $
    throwError (SupportRefundFormInvalid "the proof file's content doesn't match its type")
  req0 <- getRequestInCity moc requestId
  withRequestLock req0.id $ do
    req <- getRequestInCity moc requestId
    ensureRaiser me req
    events <- QEvent.findAllByRequestId req.id
    ensureUndecided req events
    when (length req.details.proofFileIds >= Policy.maxProofFiles) $ throwError (SupportRefundFormInvalid $ "at most " <> show Policy.maxProofFiles <> " proof files")
    fileId <- generateGUID
    pathPrefix <- asks (.s3Env.pathPrefix)
    let path = pathPrefix <> "/support-refunds/org-" <> req.merchantId.getId <> "/" <> req.id.getId <> "/" <> fileId.getId <> "." <> extension
    -- The file is in S3 before its row exists, so the row is COMPLETED from the start.
    S3.put (T.unpack path) body.content
    attached <- withTryCatch "supportRefund:attachProof" $ do
      now <- getCurrentTime
      QMediaFile.create
        DMF.MediaFile
          { id = fileId,
            _type = body.fileType,
            url = "/supportRefund/" <> req.id.getId <> "/proof/" <> fileId.getId,
            s3FilePath = Just path,
            status = Just DMF.COMPLETED,
            fileHash = Nothing,
            name = Nothing,
            size = Nothing,
            createdAt = now,
            updatedAt = Just now
          }
      -- Attached only if the request is as it was read: the lock may have run out during the upload.
      unchanged <- (== Just req.updatedAt) . fmap (.updatedAt) <$> QSR.findById req.id
      when unchanged $ QSR.update req {DSR.details = req.details {DRR.proofFileIds = req.details.proofFileIds <> [fileId]}, DSR.updatedAt = now}
      pure unchanged
    case attached of
      Right True -> pure ()
      failed -> do
        void . withTryCatch "supportRefund:removeProof" $ S3.delete (T.unpack path)
        either throwM (\_ -> throwError SupportRefundInProgress) failed
  pure Success
  where
    maxProofBytes = 10 * 1024 * 1024

---------------------------------------------------------------------------------------------------
-- Read

getSupportRefundList ::
  ShortId DM.Merchant ->
  Context.City ->
  DashboardUser ->
  Maybe API.SupportRefundListView ->
  Maybe DSR.SupportRefundStatus ->
  Maybe Text ->
  Maybe Text ->
  Maybe Int ->
  Maybe Int ->
  Flow API.SupportRefundListRes
getSupportRefundList merchantShortId city dashboardUser mbListView mbStatus mbSubjectId mbCustomerId mbLimit mbOffset = do
  (_, moc) <- findMerchantAndCity merchantShortId city
  now <- getCurrentTime
  let limit = min 100 . max 1 $ fromMaybe 20 mbLimit
      offset = max 0 $ fromMaybe 0 mbOffset
      me = actorOf dashboardUser
      inCity mbStatusIs mbRaisedBy = QSR.findAllInCity moc.id mbStatusIs mbSubjectId mbCustomerId mbRaisedBy limit offset
  items <- case fromMaybe API.ALL mbListView of
    API.PENDING_FOR_ME -> do
      hasCap <- requestorCapabilityCheck dashboardUser
      case filter (any hasCap . Policy.poolCapabilities) allPools of
        [] -> pure []
        myPools -> do
          pending <- QSR.findAllPendingApprovalInCity moc.id myPools me.actorId mbSubjectId mbCustomerId
          -- A decision of the caller's on the step waiting now is one whose request write failed:
          -- they can still finish it. One on an earlier step takes the request off their queue.
          myDecisions <-
            if null pending
              then pure []
              else filter isDecision <$> QEvent.findAllByActorIdAndRequestIds (Just me.actorId) ((.id) <$> pending)
          let decidedEarlier req = any (\e -> e.requestId == req.id && (e.stepNo, e.pool) /= (req.details.currentStepNo, req.currentPool)) myDecisions
          pure . take limit . drop offset $ filter (not . decidedEarlier) pending
    API.HELD -> inCity (Just HELD) Nothing
    API.TO_PAY -> inCity (Just PAYOUT_PENDING) Nothing
    API.FAILED -> inCity (Just PAYOUT_FAILED) Nothing
    API.MINE -> inCity mbStatus (Just me.actorId)
    API.ALL -> inCity mbStatus Nothing
  if null items
    then pure API.SupportRefundListRes {items = []}
    else do
      cfg <- configFor moc.id
      pure API.SupportRefundListRes {items = toItem cfg now <$> items}

getSupportRefundInfo :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> Flow API.SupportRefundDetailRes
getSupportRefundInfo merchantShortId city dashboardUser requestId = do
  (_, moc) <- findMerchantAndCity merchantShortId city
  hasCap <- requestorCapabilityCheck dashboardUser
  let me = actorOf dashboardUser
  req <- getRequestInCity moc requestId
  cfg <- configFor moc.id
  now <- getCurrentTime
  events <- sortedEvents <$> QEvent.findAllByRequestId req.id
  proofs <- proofFilesOf req
  history <- filter ((/= req.id) . (.id)) <$> QSR.findAllBySubjectId req.subjectId
  contacts <- subjectContactsOf moc req
  let lastOf eventType = find ((== eventType) . (.eventType)) (reverse events)
      reasonOf eventType = textAsReceived <$> (lastOf eventType >>= (.decisionReason))
  pure
    API.SupportRefundDetailRes
      { request = toItem cfg now req,
        source = req.details.source,
        issueType = textAsReceived <$> req.details.issueType,
        subjectInfo = contacts.info,
        rideId = if DSR.modeOf req == RIDE_REFUND then Just req.subjectId else Nothing,
        frfsBookingId = if DSR.modeOf req == TICKET_REFUND then Just req.subjectId else Nothing,
        customerId = req.customerId.getId,
        cumulativeAtSubmit = req.details.cumulativeAtSubmit,
        bandRange = req.details.band >>= bandRangeOf cfg,
        proofRequired = req.details.proofRequired,
        holdApplies = req.details.holdApplies,
        holdOverrideReason = reasonOf DEvent.HOLD_OVERRIDDEN,
        holdReleaseReason = reasonOf DEvent.HOLD_RELEASED,
        noTicketReason = textAsReceived <$> req.details.noTicketReason,
        notes = textAsReceived <$> req.details.notes,
        customerMessage = textAsReceived <$> req.details.customerMessage,
        paidSameReasonNote = textAsReceived <$> req.details.paidSameReasonNote,
        payoutVpaMasked = KText.maskText <$> req.details.payoutVpa,
        paidUtr = req.details.paidUtr,
        paidOn = req.details.paidOn,
        paidByName = lastOf DEvent.PAID >>= (.actorName),
        failureReason = reasonOf DEvent.PAYOUT_FAILED,
        reraisedFromId = (.getId) <$> req.details.reraisedFromId,
        steps = stepsOf req events,
        events = toEventItem <$> events,
        proofs = (\p -> API.SupportRefundProofItem {id = p.id.getId, fileType = maybe "" proofContentType p.s3FilePath, createdAt = p.createdAt}) <$> proofs,
        subjectHistory = toItem cfg now <$> sortOn (Down . (.createdAt)) history,
        canApprove = req.status == PENDING_APPROVAL && maybe False (isRight . canActOn hasCap me req events) (currentStepOf req),
        canReleaseHold = req.status == HELD && req.raisedById /= me.actorId && any hasCap Policy.holdReleaseCapabilities,
        canRecordPayout = req.status == PAYOUT_PENDING && hasCap Policy.capPayoutRecord,
        canEdit = req.raisedById == me.actorId && req.status `elem` [DRAFT, PENDING_APPROVAL] && not (anyDecided events)
      }

getSupportRefundProof :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> Text -> Flow API.ProofRes
getSupportRefundProof merchantShortId city _ requestId proofId = do
  (_, moc) <- findMerchantAndCity merchantShortId city
  req <- getRequestInCity moc requestId
  unless (Id proofId `elem` req.details.proofFileIds) $ throwError (SupportRefundNotFound proofId)
  proof <- QMediaFile.findById (Id proofId) >>= fromMaybeM (SupportRefundNotFound proofId)
  path <- proof.s3FilePath & fromMaybeM (InternalError $ "Support refund proof " <> proofId <> " has no S3 path")
  content <- S3.get (T.unpack path)
  pure API.ProofRes {fileType = proofContentType path, content}

-- | The request's proof files, in upload order.
proofFilesOf :: DSR.SupportRefund -> Flow [DMF.MediaFile]
proofFilesOf req = do
  files <- QMediaFile.findAllIn req.details.proofFileIds
  pure $ mapMaybe (\fid -> find ((== fid) . (.id)) files) req.details.proofFileIds

-- | The content type of a proof, from the extension its upload gave the S3 path.
proofContentType :: Text -> Text
proofContentType path
  | ".png" `T.isSuffixOf` path = "image/png"
  | ".jpg" `T.isSuffixOf` path = "image/jpeg"
  | otherwise = "application/pdf"

-- | The unmasked phone numbers and the customer's UPI id. Every reveal is logged on the request.
postSupportRefundReveal :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> Flow API.RevealRes
postSupportRefundReveal merchantShortId city dashboardUser requestId = do
  (_, moc) <- findMerchantAndCity merchantShortId city
  req <- getRequestInCity moc requestId
  contacts <- subjectContactsOf moc req
  logEvent req DEvent.PII_REVEALED (Just $ actorOf dashboardUser) noEventFields
  pure API.RevealRes {customerPhone = contacts.customerPhone, driverPhone = contacts.driverPhone, payoutVpa = req.details.payoutVpa}

---------------------------------------------------------------------------------------------------
-- Approve

-- | Approves the active step. On the TL step the approver may turn the hold on or off (with a
--   reason). After the last step the refund is HELD, or PAYOUT_PENDING.
postSupportRefundApprove :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> API.ApproveReq -> Flow API.StatusRes
postSupportRefundApprove merchantShortId city dashboardUser requestId body = do
  (_, moc) <- findMerchantAndCity merchantShortId city
  hasCap <- requestorCapabilityCheck dashboardUser
  let me = actorOf dashboardUser
  req0 <- getRequestInCity moc requestId
  withRequestLock req0.id $ do
    req <- getRequestInCity moc requestId
    unless (req.status == PENDING_APPROVAL) $ throwError (SupportRefundWrongStatus $ show req.status)
    step <- currentStepOf req & fromMaybeM (SupportRefundWrongStatus "without a pending approval step")
    events <- QEvent.findAllByRequestId req.id
    case recordedDecision req events of
      Just recorded -> do
        -- The same approval retried with a different hold choice is refused: the one on record stands.
        let recordedHoldOn = fromMaybe req.details.holdApplies recorded.holdOn
        when (isMine me recorded && maybe False (/= recordedHoldOn) body.holdOverride) $
          throwError (SupportRefundNotAllowed $ "your approval of this step is on record with the hold " <> (if recordedHoldOn then "on" else "off") <> "; approve again without changing the hold")
        finishRecorded hasCap me req step recorded DEvent.STEP_APPROVED
      Nothing -> approveStep hasCap me req events step body

approveStep :: (Text -> Bool) -> Actor -> DSR.SupportRefund -> [DEvent.SupportRefundEvent] -> StepRef -> API.ApproveReq -> Flow API.StatusRes
approveStep hasCap me req events step body = do
  either (throwError . SupportRefundNotAllowed) pure $ canActOn hasCap me req events step
  whenJust body.seenUpdatedAt $ \seen ->
    when (abs (diffUTCTime seen req.updatedAt) >= 0.001) $ throwError (SupportRefundNotAllowed "the refund has changed since you opened it; check it again")
  (req', mbOverrideReason) <- case body.holdOverride of
    Nothing -> pure (req, Nothing)
    Just hold -> do
      unless (step.pool == TL) $ throwError (SupportRefundNotAllowed "only the TL step can change the hold")
      -- A hold waits for the driver to pay back; with the company bearing the cost nothing would end it.
      when (hold && req.details.costBearer /= Just DSR.DRIVER) $ throwError (SupportRefundNotAllowed "only a refund the driver bears can be held")
      overrideReason <- nonBlank body.holdOverrideReason & fromMaybeM (SupportRefundFormInvalid "a reason is needed to change the hold")
      pure $ if hold == req.details.holdApplies then (req, Nothing) else (req {DSR.details = req.details {DRR.holdApplies = hold}}, Just overrideReason)
  now <- getCurrentTime
  let nextPool = listToMaybe (drop step.stepNo req.details.approvalSteps)
  -- On record before the request moves; a failed request write is finished by the next action
  -- on the step ('finishRecorded').
  whenJust mbOverrideReason $ \overrideReason ->
    logEvent req' DEvent.HOLD_OVERRIDDEN (Just me) noEventFields {eventReason = Just overrideReason, eventHoldOn = Just req'.details.holdApplies}
  logEvent req' DEvent.STEP_APPROVED (Just me) (stepFields (Just step) Nothing) {eventHoldOn = Just req'.details.holdApplies}
  final <- case nextPool of
    Just pool -> openStep req' (step.stepNo + 1) pool
    Nothing -> pure $ outcomeOnFinalApproval (clearStep req') now
  QSR.update final
  when (isNothing nextPool) $ logOutcome final
  pure $ statusRes final

postSupportRefundReject :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> API.ReasonReq -> Flow API.StatusRes
postSupportRefundReject merchantShortId city dashboardUser requestId body = do
  (_, moc) <- findMerchantAndCity merchantShortId city
  hasCap <- requestorCapabilityCheck dashboardUser
  let me = actorOf dashboardUser
  reason <- requireReason body.reason
  req0 <- getRequestInCity moc requestId
  withRequestLock req0.id $ do
    req <- getRequestInCity moc requestId
    unless (req.status == PENDING_APPROVAL) $ throwError (SupportRefundWrongStatus $ show req.status)
    step <- currentStepOf req & fromMaybeM (SupportRefundWrongStatus "without a pending approval step")
    events <- QEvent.findAllByRequestId req.id
    case recordedDecision req events of
      Just recorded -> finishRecorded hasCap me req step recorded DEvent.REJECTED
      Nothing -> do
        either (throwError . SupportRefundNotAllowed) pure $ canActOn hasCap me req events step
        now <- getCurrentTime
        logEvent req DEvent.REJECTED (Just me) (stepFields (Just step) (Just reason))
        let rejected = clearStep req {DSR.status = REJECTED, DSR.updatedAt = now}
        QSR.update rejected
        pure $ statusRes rejected

-- | A decision on the waiting step is on record but its request write failed. Whoever acts next
--   on the step finishes it: its maker retrying the same decision gets their result; anyone else
--   is told the step was already decided.
finishRecorded :: (Text -> Bool) -> Actor -> DSR.SupportRefund -> StepRef -> DEvent.SupportRefundEvent -> DEvent.SupportRefundEventType -> Flow API.StatusRes
finishRecorded hasCap me req step recorded asked = do
  when (req.raisedById == me.actorId) $ throwError (SupportRefundNotAllowed "approving a refund you raised")
  unless (any hasCap (Policy.poolCapabilities step.pool)) $ throwError (SupportRefundNotAllowed $ "you are not in the " <> show step.pool <> " approver pool")
  final <- applyRecordedDecision req recorded
  if isMine me recorded && recorded.eventType == asked
    then pure $ statusRes final
    else
      throwError . SupportRefundNotAllowed $
        "this step was already " <> (if recorded.eventType == DEvent.REJECTED then "rejected" else "approved") <> " by " <> fromMaybe "another approver" recorded.actorName <> "; that decision is now complete"

-- | Releases a held refund (a reason is required): it moves to PAYOUT_PENDING.
--   For now this is the only way a hold ends.
postSupportRefundHoldRelease :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> API.ReasonReq -> Flow API.StatusRes
postSupportRefundHoldRelease merchantShortId city dashboardUser requestId body = do
  (_, moc) <- findMerchantAndCity merchantShortId city
  hasCap <- requestorCapabilityCheck dashboardUser
  let me = actorOf dashboardUser
  reason <- requireReason body.reason
  unless (any hasCap Policy.holdReleaseCapabilities) $ throwError (SupportRefundNotAllowed "releasing holds needs a TL or Ops approver")
  req0 <- getRequestInCity moc requestId
  withRequestLock req0.id $ do
    req <- getRequestInCity moc requestId
    unless (req.status == HELD) $ throwError (SupportRefundWrongStatus $ show req.status)
    when (req.raisedById == me.actorId) $ throwError (SupportRefundNotAllowed "releasing a hold on a refund you raised")
    now <- getCurrentTime
    let released = req {DSR.status = PAYOUT_PENDING, DSR.updatedAt = now}
    logEvent released DEvent.HOLD_RELEASED (Just me) (stepFields Nothing (Just reason))
    QSR.update released
    logEvent released DEvent.PAYOUT_PENDING Nothing noEventFields
    pure $ statusRes released

---------------------------------------------------------------------------------------------------
-- Payment: made outside, recorded here

-- | Records an approved refund as paid. Only the status changes; the payment reference and date are kept
--   when they are given. Recording it again changes nothing.
postSupportRefundMarkPaid :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> API.MarkPaidReq -> Flow API.StatusRes
postSupportRefundMarkPaid merchantShortId city dashboardUser requestId body = do
  (_, moc) <- findMerchantAndCity merchantShortId city
  let mbUtr = nonBlank body.utr
  when (maybe False ((> 100) . T.length) mbUtr) $ throwError (SupportRefundFormInvalid "the payment reference is too long")
  now <- getCurrentTime
  let paidOn = fromMaybe now body.paidOn
  when (paidOn > addUTCTime 300 now) $ throwError (SupportRefundFormInvalid "the payment date is in the future")
  req0 <- getRequestInCity moc requestId
  withRequestLock req0.id $ do
    req <- getRequestInCity moc requestId
    if req.status == PAID
      then pure $ statusRes req
      else do
        unless (req.status == PAYOUT_PENDING) $ throwError (SupportRefundWrongStatus $ show req.status)
        let paid = req {DSR.status = PAID, DSR.details = req.details {DRR.paidUtr = mbUtr, DRR.paidOn = Just paidOn}, DSR.updatedAt = now}
        logEvent paid DEvent.PAID (Just $ actorOf dashboardUser) noEventFields {eventUtr = mbUtr}
        QSR.update paid
        pure $ statusRes paid

-- | An approved refund that could not be paid, or should not be: it closes, and can be re-raised for
--   fresh approval.
postSupportRefundMarkFailed :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> API.ReasonReq -> Flow API.StatusRes
postSupportRefundMarkFailed merchantShortId city dashboardUser requestId body = do
  (_, moc) <- findMerchantAndCity merchantShortId city
  reason <- requireReason body.reason
  req0 <- getRequestInCity moc requestId
  withRequestLock req0.id $ do
    req <- getRequestInCity moc requestId
    unless (req.status == PAYOUT_PENDING) $ throwError (SupportRefundWrongStatus $ show req.status)
    now <- getCurrentTime
    let failed = req {DSR.status = PAYOUT_FAILED, DSR.updatedAt = now}
    logEvent failed DEvent.PAYOUT_FAILED (Just $ actorOf dashboardUser) (stepFields Nothing (Just reason))
    QSR.update failed
    pure $ statusRes failed

---------------------------------------------------------------------------------------------------
-- State changes

-- | Opens the request's first approval step. The caller writes the request.
startApproval :: DSR.SupportRefund -> Flow DSR.SupportRefund
startApproval req = case req.details.approvalSteps of
  pool : _ -> openStep req 1 pool
  [] -> throwError $ InternalError $ "Support refund " <> req.id.getId <> " has no approval steps"

-- | The approval the form gets, as worked out on this submit or edit.
withRule :: SupportRefundBandRule -> Evaluation -> DRR.SupportRefundDetails -> DRR.SupportRefundDetails
withRule rule ev details =
  details
    { DRR.band = Just rule.band,
      DRR.approvalSteps = rule.steps,
      DRR.cumulativeAtSubmit = Just ev.cumulative,
      DRR.proofRequired = rule.proofRequired,
      DRR.holdApplies = ev.holdApplies
    }

bandFields :: DSR.SupportRefundBand -> HighPrecMoney -> EventFields
bandFields band cumulative = noEventFields {eventBand = Just band, eventCumulative = Just cumulative}

---------------------------------------------------------------------------------------------------
-- Rules on who may act

-- | Whether the caller may approve or reject the request's active step. A decision of theirs on
--   that step is one not applied yet ('finishRecorded'); one on any other step refuses them.
canActOn :: (Text -> Bool) -> Actor -> DSR.SupportRefund -> [DEvent.SupportRefundEvent] -> StepRef -> Either Text ()
canActOn hasCap me req events step
  | req.raisedById == me.actorId = Left "approving a refund you raised"
  | any (\e -> isDecision e && isMine me e && not (onThisStep e)) events = Left "approving two steps of the same refund"
  | not (any hasCap (Policy.poolCapabilities step.pool)) = Left $ "you are not in the " <> show step.pool <> " approver pool"
  | otherwise = Right ()
  where
    onThisStep e = e.stepNo == Just step.stepNo && e.pool == Just step.pool

isMine :: Actor -> DEvent.SupportRefundEvent -> Bool
isMine me e = e.actorId == Just me.actorId

allPools :: [SupportRefundPool]
allPools = [TL, CITY_OPS, OPS_OR_FINANCE, FINANCE_MANAGER, OPS_MANAGER]

ensureRaiser :: Actor -> DSR.SupportRefund -> Flow ()
ensureRaiser me req = unless (req.raisedById == me.actorId) $ throwError (SupportRefundNotAllowed "changing a refund someone else raised")

-- | Drafts, and submitted requests before any step is decided, can still change.
ensureUndecided :: DSR.SupportRefund -> [DEvent.SupportRefundEvent] -> Flow ()
ensureUndecided req events = do
  unless (req.status `elem` [DRAFT, PENDING_APPROVAL]) $ throwError (SupportRefundWrongStatus $ show req.status)
  when (anyDecided events) $ throwError (SupportRefundNotAllowed "changing or cancelling a refund once an approver has decided; the next approver can reject it, then it can be re-raised")

-- | A draft stays on the ride or booking it was raised for: its proof is about that one.
ensureSameSubject :: Subject -> DSR.SupportRefund -> Flow ()
ensureSameSubject subject req =
  unless (subject.subjectId == req.subjectId) $ throwError (SupportRefundNotAllowed "moving a request to another ride or booking; cancel and raise a new one")

---------------------------------------------------------------------------------------------------
-- Helpers

getRequestInCity :: DMOC.MerchantOperatingCity -> Text -> Flow DSR.SupportRefund
getRequestInCity moc requestId = do
  req <- QSR.findById (Id requestId) >>= fromMaybeM (SupportRefundNotFound requestId)
  unless (req.merchantOperatingCityId == moc.id) $ throwError (SupportRefundNotFound requestId)
  pure req

-- | Submitting a draft holds its lock (the draft becomes the request); a new request has none yet.
withDraftLock :: Maybe Text -> Flow a -> Flow a
withDraftLock Nothing action = action
withDraftLock (Just draftId) action = withRequestLock (Id draftId) action

actorOf :: DashboardUser -> Actor
actorOf dashboardUser = Actor {actorId = dashboardRequestorId dashboardUser, actorName = dashboardRequestorName dashboardUser}

newRequest :: DM.Merchant -> DMOC.MerchantOperatingCity -> Actor -> Subject -> API.RefundForm -> Flow DSR.SupportRefund
newRequest merchant moc me subject form = do
  requestId <- generateGUID
  now <- getCurrentTime
  pure
    DSR.SupportRefund
      { id = requestId,
        subjectId = subject.subjectId,
        purpose = subject.purpose,
        customerId = subject.customerId,
        reason = form.reason,
        amount = form.amount,
        amountCollected = fromMaybe 0 subject.amountCollected,
        currency = subject.currency,
        status = DRAFT,
        raisedById = me.actorId,
        currentPool = Nothing,
        currentDeadline = Nothing,
        details =
          DRR.SupportRefundDetails
            { source = Nothing,
              issueType = Nothing,
              costBearer = Nothing,
              band = Nothing,
              approvalSteps = [],
              cumulativeAtSubmit = Nothing,
              proofRequired = False,
              holdApplies = False,
              currentStepNo = Nothing,
              heldAt = Nothing,
              xyneTicketId = Nothing,
              noTicketReason = Nothing,
              notes = Nothing,
              customerMessage = Nothing,
              payoutVpa = Nothing,
              paidSameReasonNote = Nothing,
              raisedByName = me.actorName,
              idempotencyKey = Nothing,
              paidUtr = Nothing,
              paidOn = Nothing,
              reraisedFromId = Nothing,
              proofFileIds = []
            },
        merchantId = merchant.id,
        merchantOperatingCityId = moc.id,
        createdAt = now,
        updatedAt = now
      }

-- | Copies the form onto a request.
applyForm :: Subject -> API.RefundForm -> DSR.SupportRefund -> Flow DSR.SupportRefund
applyForm subject form req = do
  now <- getCurrentTime
  pure
    req{DSR.subjectId = subject.subjectId,
        DSR.purpose = subject.purpose,
        DSR.customerId = subject.customerId,
        DSR.reason = form.reason,
        DSR.amount = form.amount,
        DSR.amountCollected = fromMaybe 0 subject.amountCollected,
        DSR.currency = subject.currency,
        DSR.details =
          req.details
            { DRR.source = form.source,
              DRR.issueType = nonBlank form.issueType,
              DRR.costBearer = costBearerFor form,
              DRR.xyneTicketId = nonBlank form.xyneTicketId,
              DRR.noTicketReason = nonBlank form.noTicketReason,
              DRR.notes = nonBlank form.notes,
              DRR.customerMessage = nonBlank form.customerMessage,
              DRR.payoutVpa = payoutVpaFor form req.details.payoutVpa
            },
        DSR.updatedAt = now
       }

payoutVpaChecks :: Maybe Text -> [API.SupportRefundCheck]
payoutVpaChecks mbVpa = [API.PAYOUT_VPA_INVALID | maybe False (not . Policy.isValidVpa) mbVpa]

requireReason :: Text -> Flow Text
requireReason = fromMaybeM (SupportRefundFormInvalid "a reason is required") . nonBlank . Just
