-- | Support refunds raised by ops in Control Center (phase 1: refunds to customers for a ride
-- or a ticket booking). Flow:
--
--   raise (draft, proof, submit) -> approval steps by band -> HELD or PAYOUT_PENDING
--   -> Finance pays by hand and records PAID (with UTR) or PAYOUT_FAILED (re-raise to retry)
--
-- Who may act is decided here from the caller's city-operations.support_refund.* capabilities (on top of the
-- endpoint's own capability): the raiser never approves, nobody approves two steps of one request,
-- and only members of the active step's pool act on it. Every state change runs under the
-- request lock and re-reads the request inside it.
--
-- The request holds the step waiting now (current_step_no, current_pool, current_deadline); who
-- decided each step, escalations and the reasons given are its events, and the steps the API
-- shows are worked out from those.
--
-- Nothing joins the request, its events and the ledger in one transaction, so each change writes
-- in the order that leaves a state the next action can finish: a decision is on record before the
-- request moves (SharedLogic.SupportRefund.Core), and a ledger entry follows the request that owes
-- or paid it, so no entry can stand for a request that didn't move. Posting is idempotent, so the
-- next step re-posts anything a failure left out.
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
import Control.Applicative ((<|>))
import qualified Data.Char as Char
import Data.Either (isRight)
import Data.List (sortOn)
import Data.Ord (Down (..))
import qualified Data.Text as T
import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.FRFSTicketBooking as DFRFS
import qualified Domain.Types.FRFSTicketBookingPayment as DFRFSPayment
import qualified Domain.Types.FRFSTicketBookingStatus as FRFSStatus
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.RefundRequest as DRefundRequest
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.SupportRefundEvent as DEvent
import Domain.Types.SupportRefundRequest (SupportRefundCostBearer (..), SupportRefundMode (..), SupportRefundPool (..), SupportRefundStatus (..))
import qualified Domain.Types.SupportRefundRequest as DSR
import Environment
import qualified IssueManagement.Domain.Types.MediaFile as DMF
import qualified IssueManagement.Storage.Queries.MediaFile as QMediaFile
import Kernel.External.Encryption (decrypt, encrypt)
import qualified Kernel.External.Payment.Interface.Types as Payment
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess (APISuccess (Success))
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Kernel.Utils.Text as KText
import qualified Lib.Payment.Domain.Types.PaymentOrder as DPaymentOrder
import qualified Lib.Payment.Domain.Types.Refunds as DRefunds
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QPaymentOrder
import qualified Lib.Payment.Storage.Queries.Refunds as QRefunds
import qualified SharedLogic.Payment as SPayment
import SharedLogic.SupportRefund.Core
import qualified SharedLogic.SupportRefund.Ledger as SRLedger
import qualified SharedLogic.SupportRefund.Policy as Policy
import Storage.Beam.IssueManagement ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.FRFSTicketBooking as QFRFSTicketBooking
import qualified Storage.Queries.FRFSTicketBookingPayment as QFRFSTicketBookingPayment
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.RefundRequest as QRefundRequest
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.SupportRefundEvent as QEvent
import qualified Storage.Queries.SupportRefundRequest as QSR
import Tools.Auth.DashboardUser (DashboardUser, dashboardRequestorId, dashboardRequestorName, requestorCapabilityCheck)
import Tools.Error

---------------------------------------------------------------------------------------------------
-- Raise

getSupportRefundRidePrefill :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> Flow API.PrefillRes
getSupportRefundRidePrefill merchantShortId city _ rideId = do
  (_, moc) <- cityOf merchantShortId city
  loadSubject moc RIDE_REFUND rideId >>= buildPrefill

getSupportRefundTicketPrefill :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> Flow API.PrefillRes
getSupportRefundTicketPrefill merchantShortId city _ bookingId = do
  (_, moc) <- cityOf merchantShortId city
  loadSubject moc TICKET_REFUND bookingId >>= buildPrefill

-- | Saves the form as a draft (new, or the caller's own draft). Nothing is checked beyond the
--   ride or booking being in this city.
postSupportRefundDraft :: ShortId DM.Merchant -> Context.City -> DashboardUser -> API.SaveDraftReq -> Flow API.StatusRes
postSupportRefundDraft merchantShortId city dashboardUser req = do
  (merchant, moc) <- cityOf merchantShortId city
  let me = actorOf dashboardUser
  subject <- loadSubject moc req.form.mode req.form.subjectId
  case req.draftId of
    Nothing -> do
      draft <- newRequest merchant moc me subject >>= applyForm subject req.form
      QSR.create draft
      logEvent draft DEvent.DRAFT_SAVED (Just me) Nothing
      pure $ statusRes draft
    Just draftId -> do
      draftId' <- (.id) <$> getRequestInCity moc draftId
      withRequestLock draftId' $ do
        draft <- getRequestInCity moc draftId
        unless (draft.status == DRAFT) $ throwError (SupportRefundWrongStatus $ show draft.status)
        ensureRaiser me draft
        ensureSameSubject subject draft
        updated <- applyForm subject req.form draft
        QSR.updateByPrimaryKey updated
        pure $ statusRes updated

-- | Submits the form (from a draft, when proof was uploaded to it). Every check runs here: a form
--   that fails any of them is refused with all of them listed. The response says what was decided
--   (band, approvers in order, hold) for the raiser to see at once. A retried submit with the same
--   idempotency key returns the request it made. The ride or booking is locked while the band is
--   worked out, so two requests submitted together can't both land in a lower band.
postSupportRefundSubmit :: ShortId DM.Merchant -> Context.City -> DashboardUser -> API.SubmitReq -> Flow API.SubmitRes
postSupportRefundSubmit merchantShortId city dashboardUser req = do
  (merchant, moc) <- cityOf merchantShortId city
  when (T.null $ T.strip req.idempotencyKey) $ throwError (InvalidRequest "idempotencyKey is required")
  hasCap <- requestorCapabilityCheck dashboardUser
  let me = actorOf dashboardUser
  -- The key is locked as well as the ride or booking: two submits with one key on different rides
  -- hold different subject locks, and the second would hit the key's unique index.
  withIdempotencyKeyLock req.idempotencyKey . withSubjectLock req.form.subjectId $ do
    -- Read inside the lock, so the refunds counted for the band are the ones there when it is set.
    subject <- loadSubject moc req.form.mode req.form.subjectId
    QSR.findByIdempotencyKey (Just req.idempotencyKey) >>= \case
      Just existing -> do
        unless (existing.merchantOperatingCityId == moc.id) $ throwError (SupportRefundNotFound req.idempotencyKey)
        -- A retry of the same submit gets its request back; another submit reusing the key is refused.
        unless (existing.raisedById == fst me && existing.subjectId == req.form.subjectId && existing.reason == req.form.reason && existing.amount == req.form.amount) $
          throwError (SupportRefundNotAllowed "this idempotency key was already used for a different refund")
        submitRes existing
      -- A draft is also locked by id, so a proof upload to it can't land between this read and the write.
      Nothing -> withDraftLock req.draftId $ do
        mbDraft <- forM req.draftId $ \draftId -> do
          draft <- getRequestInCity moc draftId
          unless (draft.status == DRAFT) $ throwError (SupportRefundWrongStatus $ show draft.status)
          ensureRaiser me draft
          -- Its proof is about its own ride or booking, and only that one is locked here.
          ensureSameSubject subject draft
          pure draft
        let proofCount = maybe 0 (length . (.proofFileIds)) mbDraft
        ev <- evaluate hasCap subject ((.id) <$> mbDraft) req.form
        let checks =
              ev.checks
                <> [API.PROOF_REQUIRED | ev.proofRequired, proofCount == 0]
                <> [API.PAID_SAME_REASON_NOTE_REQUIRED | ev.paidSameReason, isNothing (nonBlank req.paidSameReasonNote)]
        unless (null checks) $ throwError (SupportRefundFormInvalid $ T.intercalate ", " (show <$> checks))
        band <- ev.band & fromMaybeM (InternalError "Support refund: no band after checks passed")
        base <- maybe (newRequest merchant moc me subject) pure mbDraft
        now <- getCurrentTime
        filled <- applyForm subject req.form base
        let submitted =
              filled
                { DSR.status = PENDING_APPROVAL,
                  DSR.band = Just band,
                  DSR.policyVersion = Just Policy.policyVersion,
                  DSR.cumulativeAtSubmit = Just ev.cumulative,
                  DSR.proofRequired = ev.proofRequired,
                  DSR.holdApplies = ev.holdApplies,
                  DSR.paidSameReasonNote = nonBlank req.paidSameReasonNote,
                  DSR.idempotencyKey = Just req.idempotencyKey,
                  DSR.updatedAt = now
                }
        started <- startApproval submitted band
        if isJust mbDraft then QSR.updateByPrimaryKey started else QSR.create started
        logEvent started DEvent.SUBMITTED (Just me) (Just $ show band <> ", cumulative " <> show ev.cumulative)
        submitRes started

-- | The raiser changes a draft or a request nobody has decided on yet. A submitted request goes
--   back to fresh approval with its band worked out again.
postSupportRefundEdit :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> API.RefundForm -> Flow API.StatusRes
postSupportRefundEdit merchantShortId city dashboardUser requestId form = do
  (_, moc) <- cityOf merchantShortId city
  hasCap <- requestorCapabilityCheck dashboardUser
  let me = actorOf dashboardUser
  req0 <- getRequestInCity moc requestId
  unless (form.subjectId == req0.subjectId) $ throwError (SupportRefundNotAllowed "moving a request to another ride or booking; cancel and raise a new one")
  withSubjectLock req0.subjectId $
    withRequestLock req0.id $ do
      -- Read inside the lock, so the refunds counted for the band are the ones there when it is set.
      subject <- loadSubject moc form.mode form.subjectId
      req <- getRequestInCity moc requestId
      ensureRaiser me req
      events <- QEvent.findAllByRequestId req.id
      ensureUndecided req events
      updated <- applyForm subject form req
      case req.status of
        DRAFT -> do
          QSR.updateByPrimaryKey updated
          pure $ statusRes updated
        _ -> do
          let proofCount = length req.proofFileIds
          ev <- evaluate hasCap subject (Just req.id) form
          let checks = ev.checks <> [API.PROOF_REQUIRED | ev.proofRequired, proofCount == 0]
          unless (null checks) $ throwError (SupportRefundFormInvalid $ T.intercalate ", " (show <$> checks))
          -- A refund for a reason already paid on this ride or booking needs the raiser's note, given
          -- on submit for the reason submitted. An edit has no note, so it can't move to such a reason.
          when (ev.paidSameReason && (form.reason /= req.reason || isNothing req.paidSameReasonNote)) $
            throwError (SupportRefundNotAllowed "a refund for this reason was already paid on this ride or booking; cancel this one and raise a new one, with a note")
          band <- ev.band & fromMaybeM (InternalError "Support refund: no band after checks passed")
          now <- getCurrentTime
          let edited =
                updated
                  { DSR.band = Just band,
                    DSR.cumulativeAtSubmit = Just ev.cumulative,
                    DSR.proofRequired = ev.proofRequired,
                    DSR.holdApplies = ev.holdApplies,
                    DSR.updatedAt = now
                  }
          -- Approval starts again from the first step of the (new) band.
          started <- startApproval edited band
          QSR.updateByPrimaryKey started
          logEvent started DEvent.EDITED (Just me) (Just $ show band <> ", cumulative " <> show ev.cumulative)
          pure $ statusRes started

-- | The raiser withdraws a draft or a request nobody has decided on yet.
postSupportRefundCancel :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> API.ReasonReq -> Flow API.StatusRes
postSupportRefundCancel merchantShortId city dashboardUser requestId body = do
  (_, moc) <- cityOf merchantShortId city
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
    QSR.updateByPrimaryKey cancelled
    -- The event keeps the step that was waiting, so the cancelled step still shows its deadline.
    logStepEvent cancelled DEvent.CANCELLED (Just me) (currentStepOf req) Nothing (Just reason)
    pure $ statusRes cancelled

-- | Copies a closed request (cancelled, rejected or failed payout) into a new linked draft, proof
--   included, for the caller to correct and submit. Any change gets fresh approval.
postSupportRefundReraise :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> Flow API.StatusRes
postSupportRefundReraise merchantShortId city dashboardUser requestId = do
  (_, moc) <- cityOf merchantShortId city
  let me = actorOf dashboardUser
  old <- getRequestInCity moc requestId
  unless (old.status `elem` [CANCELLED, REJECTED, PAYOUT_FAILED]) $ throwError (SupportRefundWrongStatus $ show old.status)
  newId <- generateGUID
  now <- getCurrentTime
  let draft =
        old{DSR.id = newId,
            DSR.status = DRAFT,
            DSR.band = Nothing,
            DSR.policyVersion = Nothing,
            DSR.cumulativeAtSubmit = Nothing,
            DSR.currentStepNo = Nothing,
            DSR.currentPool = Nothing,
            DSR.currentDeadline = Nothing,
            DSR.heldAt = Nothing,
            DSR.paidSameReasonNote = Nothing,
            DSR.raisedById = fst me,
            DSR.raisedByName = snd me,
            DSR.idempotencyKey = Nothing,
            DSR.payableEntryId = Nothing,
            DSR.paidUtr = Nothing,
            DSR.paidOn = Nothing,
            DSR.reraisedFromId = Just old.id,
            DSR.createdAt = now,
            DSR.updatedAt = now
           }
  -- The draft keeps the old request's proof files (proofFileIds is copied with the row).
  QSR.create draft
  logEvent old DEvent.RERAISED (Just me) (Just $ "New draft " <> draft.id.getId)
  logEvent draft DEvent.DRAFT_SAVED (Just me) (Just $ "Re-raised from " <> old.id.getId)
  pure $ statusRes draft

-- | Adds a proof file (base64, up to 10 MB) to a draft or a request nobody has decided on yet.
postSupportRefundProof :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> API.ProofUploadReq -> Flow APISuccess
postSupportRefundProof merchantShortId city dashboardUser requestId body = do
  (_, moc) <- cityOf merchantShortId city
  let me = actorOf dashboardUser
  extension <- case (body.fileType, body.reqContentType) of
    (S3.Image, "image/png") -> pure "png"
    (S3.Image, "image/jpeg") -> pure "jpg"
    (S3.PDF, "application/pdf") -> pure "pdf"
    (_, contentType) -> throwError $ FileFormatNotSupported contentType
  when (T.length body.content * 3 `div` 4 > maxProofBytes) $ throwError (SupportRefundFormInvalid "proof files are limited to 10 MB")
  req0 <- getRequestInCity moc requestId
  withRequestLock req0.id $ do
    req <- getRequestInCity moc requestId
    ensureRaiser me req
    events <- QEvent.findAllByRequestId req.id
    ensureUndecided req events
    when (length req.proofFileIds >= Policy.maxProofFiles) $ throwError (SupportRefundFormInvalid $ "at most " <> show Policy.maxProofFiles <> " proof files")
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
      -- Only onto the request as read above: if the lock ran out during the upload and the request
      -- changed (cancelled, submitted, edited), this writes nothing rather than an old copy of it.
      QSR.addProofFileIfUnchanged req (req.proofFileIds <> [fileId]) now
      maybe False (\r -> fileId `elem` r.proofFileIds) <$> QSR.findById req.id
    case attached of
      Right True -> pure ()
      failed -> do
        -- Nothing can reach the file; a retry uploads a new one.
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
getSupportRefundList merchantShortId city dashboardUser mbView mbStatus mbSubjectId mbCustomerId mbLimit mbOffset = do
  (_, moc) <- cityOf merchantShortId city
  now <- getCurrentTime
  let limit = min 100 . max 1 $ fromMaybe 20 mbLimit
      offset = max 0 $ fromMaybe 0 mbOffset
      me = actorOf dashboardUser
      inCity statuses mbRaisedBy = QSR.findAllInCity moc.id statuses mbSubjectId mbCustomerId mbRaisedBy limit offset
  items <- case fromMaybe API.ALL mbView of
    API.PENDING_FOR_ME -> do
      hasCap <- requestorCapabilityCheck dashboardUser
      let myPools = filter (any hasCap . Policy.poolCapabilities) allPools
      if null myPools
        then pure []
        else do
          pending <- QSR.findAllPendingApprovalInCity moc.id myPools
          -- One read of everything the caller decided, not one per waiting refund. A decision on the
          -- step waiting now is one whose request write failed: the caller can still finish it.
          myDecisions <- filter isDecision <$> QEvent.findAllByActorId (Just $ fst me)
          let decidedEarlier req = any (\e -> e.requestId == req.id && (e.stepNo, e.pool) /= (req.currentStepNo, req.currentPool)) myDecisions
              actionable =
                sortOn (.currentDeadline) $
                  filter
                    ( \req ->
                        req.raisedById /= fst me
                          && not (decidedEarlier req)
                          && maybe True (== req.subjectId) mbSubjectId
                          && maybe True (== req.customerId.getId) mbCustomerId
                    )
                    pending
          pure $ take limit (drop offset actionable)
    API.HELD -> inCity [HELD] Nothing
    API.TO_PAY -> inCity [PAYOUT_PENDING] Nothing
    API.FAILED -> inCity [PAYOUT_FAILED] Nothing
    API.MINE -> inCity (maybeToList mbStatus) (Just $ fst me)
    _ -> inCity (maybeToList mbStatus) Nothing
  pure API.SupportRefundListRes {items = toItem now <$> items}

getSupportRefundInfo :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> Flow API.SupportRefundDetailRes
getSupportRefundInfo merchantShortId city dashboardUser requestId = do
  (_, moc) <- cityOf merchantShortId city
  hasCap <- requestorCapabilityCheck dashboardUser
  let me = actorOf dashboardUser
  req <- getRequestInCity moc requestId
  now <- getCurrentTime
  events <- sortOn (.createdAt) <$> QEvent.findAllByRequestId req.id
  proofs <- proofFilesOf req
  history <- filter ((/= req.id) . (.id)) <$> QSR.findBySubjectId req.subjectId
  vpa <- mapM decrypt req.payeeVpa
  email <- mapM decrypt req.payeeEmail
  contacts <- subjectContactsOf moc req
  let lastOf eventType = find ((== eventType) . (.eventType)) (reverse events)
      reasonOf eventType = lastOf eventType >>= (.decisionReason)
  pure
    API.SupportRefundDetailRes
      { request = toItem now req,
        source = req.source,
        issueType = req.issueType,
        subjectInfo = contacts.info,
        rideId = if req.mode == RIDE_REFUND then Just req.subjectId else Nothing,
        frfsBookingId = if req.mode == TICKET_REFUND then Just req.subjectId else Nothing,
        customerId = req.customerId.getId,
        payeeVpaMasked = KText.maskText <$> vpa,
        payeeEmailMasked = KText.maskText <$> email,
        cumulativeAtSubmit = req.cumulativeAtSubmit,
        bandRange = bandRangeOf <$> req.band,
        policyVersion = req.policyVersion,
        proofRequired = req.proofRequired,
        holdApplies = req.holdApplies,
        holdOverrideReason = reasonOf DEvent.HOLD_OVERRIDDEN,
        holdReleaseReason = reasonOf DEvent.HOLD_RELEASED,
        noTicketReason = req.noTicketReason,
        notes = req.notes,
        customerMessage = req.customerMessage,
        paidSameReasonNote = req.paidSameReasonNote,
        paidUtr = req.paidUtr,
        paidOn = req.paidOn,
        paidByName = lastOf DEvent.PAID >>= (.actorName),
        failureReason = reasonOf DEvent.PAYOUT_FAILED,
        reraisedFromId = (.getId) <$> req.reraisedFromId,
        steps = stepsOf req events,
        events = toEventItem <$> events,
        proofs = (\p -> API.SupportRefundProofItem {id = p.id.getId, fileType = maybe "" proofContentType p.s3FilePath, createdAt = p.createdAt}) <$> proofs,
        subjectHistory = toItem now <$> sortOn (Down . (.createdAt)) history,
        canApprove = req.status == PENDING_APPROVAL && maybe False (isRight . canActOn hasCap me req events) (currentStepOf req),
        canReleaseHold = req.status == HELD && req.raisedById /= fst me && any hasCap Policy.holdReleaseCapabilities,
        canRecordPayout = req.status == PAYOUT_PENDING && hasCap Policy.capPayoutRecord,
        canEdit = req.raisedById == fst me && req.status `elem` [DRAFT, PENDING_APPROVAL] && not (anyDecided events)
      }

getSupportRefundProof :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> Text -> Flow API.ProofRes
getSupportRefundProof merchantShortId city _ requestId proofId = do
  (_, moc) <- cityOf merchantShortId city
  req <- getRequestInCity moc requestId
  unless (Id proofId `elem` req.proofFileIds) $ throwError (SupportRefundNotFound proofId)
  proof <- QMediaFile.findById (Id proofId) >>= fromMaybeM (SupportRefundNotFound proofId)
  path <- proof.s3FilePath & fromMaybeM (InternalError $ "Support refund proof " <> proofId <> " has no S3 path")
  content <- S3.get (T.unpack path)
  pure API.ProofRes {fileType = proofContentType path, content}

-- | The request's proof files, in upload order.
proofFilesOf :: DSR.SupportRefundRequest -> Flow [DMF.MediaFile]
proofFilesOf req = do
  files <- QMediaFile.findAllIn req.proofFileIds
  pure $ mapMaybe (\fid -> find ((== fid) . (.id)) files) req.proofFileIds

-- | The content type of a proof, from the extension its upload gave the S3 path.
proofContentType :: Text -> Text
proofContentType path
  | ".png" `T.isSuffixOf` path = "image/png"
  | ".jpg" `T.isSuffixOf` path = "image/jpeg"
  | otherwise = "application/pdf"

-- | The unmasked UPI id, email and the customer's and driver's phone numbers. Every reveal is
--   logged on the request.
postSupportRefundReveal :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> Flow API.RevealRes
postSupportRefundReveal merchantShortId city dashboardUser requestId = do
  (_, moc) <- cityOf merchantShortId city
  req <- getRequestInCity moc requestId
  vpa <- mapM decrypt req.payeeVpa
  email <- mapM decrypt req.payeeEmail
  contacts <- subjectContactsOf moc req
  logEvent req DEvent.PII_REVEALED (Just $ actorOf dashboardUser) Nothing
  pure API.RevealRes {payeeVpa = vpa, payeeEmail = email, customerPhone = contacts.customerPhone, driverPhone = contacts.driverPhone}

---------------------------------------------------------------------------------------------------
-- Approve

-- | Approves the active step. On the TL step the approver may turn the hold on or off (with a
--   reason). After the last step the refund is HELD (driver-caused above the threshold) or
--   PAYOUT_PENDING with its ledger entry.
postSupportRefundApprove :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> API.ApproveReq -> Flow API.StatusRes
postSupportRefundApprove merchantShortId city dashboardUser requestId body = do
  (_, moc) <- cityOf merchantShortId city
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
        let recordedHoldOn = fromMaybe req.holdApplies (recordedHold events)
        when (isMine me recorded && maybe False (/= recordedHoldOn) body.holdOverride) $
          throwError (SupportRefundNotAllowed $ "your approval of this step is on record with " <> holdDetail recordedHoldOn <> "; approve again without changing the hold")
        finishRecorded hasCap me req events step recorded DEvent.STEP_APPROVED
      Nothing -> approveStep hasCap me req events step body

approveStep :: (Text -> Bool) -> (Text, Text) -> DSR.SupportRefundRequest -> [DEvent.SupportRefundEvent] -> StepRef -> API.ApproveReq -> Flow API.StatusRes
approveStep hasCap me req events step body = do
  either (throwError . SupportRefundNotAllowed) pure $ canActOn hasCap me req events step
  (req', mbOverrideReason) <- case body.holdOverride of
    Nothing -> pure (req, Nothing)
    Just hold -> do
      unless (step.pool == TL) $ throwError (SupportRefundNotAllowed "only the TL step can change the hold")
      -- A hold waits for the driver to pay back; with the company bearing the cost nothing would ever end it.
      when (hold && req.costBearer /= Just DSR.DRIVER) $ throwError (SupportRefundNotAllowed "only a refund the driver bears can be held")
      overrideReason <- nonBlank body.holdOverrideReason & fromMaybeM (SupportRefundFormInvalid "a reason is needed to change the hold")
      pure $ if hold == req.holdApplies then (req, Nothing) else (req {DSR.holdApplies = hold}, Just overrideReason)
  now <- getCurrentTime
  band <- req.band & fromMaybeM (InternalError $ "Support refund " <> req.id.getId <> ": awaiting approval without a band")
  let nextPool = listToMaybe (drop step.stepNo (Policy.stepsFor band))
  -- The decision is on record before the request moves; if the request write fails, the next
  -- action on the step (anyone's, or the deadline job) finishes it ('finishRecorded').
  whenJust mbOverrideReason $ \overrideReason ->
    logStepEvent req' DEvent.HOLD_OVERRIDDEN (Just me) Nothing (Just overrideReason) (Just $ holdDetail req'.holdApplies)
  logStepEvent req' DEvent.STEP_APPROVED (Just me) (Just step) Nothing (Just $ "Step " <> show step.stepNo <> " (" <> show step.pool <> ")")
  final <- case nextPool of
    Just pool -> openStep req' (step.stepNo + 1) pool
    Nothing -> pure $ outcomeOnFinalApproval (clearStep req') now
  QSR.updateByPrimaryKey final
  when (isNothing nextPool) $ logOutcome final
  posted <- if final.status == PAYOUT_PENDING then postPayable final else pure final
  pure $ statusRes posted

postSupportRefundReject :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> API.ReasonReq -> Flow API.StatusRes
postSupportRefundReject merchantShortId city dashboardUser requestId body = do
  (_, moc) <- cityOf merchantShortId city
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
      Just recorded -> finishRecorded hasCap me req events step recorded DEvent.REJECTED
      Nothing -> do
        either (throwError . SupportRefundNotAllowed) pure $ canActOn hasCap me req events step
        now <- getCurrentTime
        -- On record before the request closes, as an approval is.
        logStepEvent req DEvent.REJECTED (Just me) (Just step) (Just reason) Nothing
        let rejected = clearStep req {DSR.status = REJECTED, DSR.updatedAt = now}
        QSR.updateByPrimaryKey rejected
        pure $ statusRes rejected

-- | A decision on the waiting step is on record but its request write failed. Whoever acts next
--   on the step finishes that decision instead of making another: its maker retrying the same
--   decision gets their result; anyone else is told the step was already decided.
finishRecorded :: (Text -> Bool) -> (Text, Text) -> DSR.SupportRefundRequest -> [DEvent.SupportRefundEvent] -> StepRef -> DEvent.SupportRefundEvent -> DEvent.SupportRefundEventType -> Flow API.StatusRes
finishRecorded hasCap me req events step recorded asked = do
  when (req.raisedById == fst me) $ throwError (SupportRefundNotAllowed "approving a refund you raised")
  unless (any hasCap (Policy.poolCapabilities step.pool)) $ throwError (SupportRefundNotAllowed $ "you are not in the " <> show step.pool <> " approver pool")
  final <- applyRecordedDecision req events recorded
  posted <- if final.status == PAYOUT_PENDING then postPayable final else pure final
  if isMine me recorded && recorded.eventType == asked
    then pure $ statusRes posted
    else
      throwError . SupportRefundNotAllowed $
        "this step was already " <> (if recorded.eventType == DEvent.REJECTED then "rejected" else "approved") <> " by " <> fromMaybe "another approver" recorded.actorName <> "; that decision is now complete"

isMine :: (Text, Text) -> DEvent.SupportRefundEvent -> Bool
isMine me e = e.actorId == Just (fst me)

-- | Releases a held refund early (a reason is required): it moves to PAYOUT_PENDING with its
--   ledger entry. In phase 1 this is the only way a hold ends.
postSupportRefundHoldRelease :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> API.ReasonReq -> Flow API.StatusRes
postSupportRefundHoldRelease merchantShortId city dashboardUser requestId body = do
  (_, moc) <- cityOf merchantShortId city
  hasCap <- requestorCapabilityCheck dashboardUser
  let me = actorOf dashboardUser
  reason <- requireReason body.reason
  unless (any hasCap Policy.holdReleaseCapabilities) $ throwError (SupportRefundNotAllowed "releasing holds needs a TL or Ops approver")
  req0 <- getRequestInCity moc requestId
  withRequestLock req0.id $ do
    req <- getRequestInCity moc requestId
    unless (req.status == HELD) $ throwError (SupportRefundWrongStatus $ show req.status)
    when (req.raisedById == fst me) $ throwError (SupportRefundNotAllowed "releasing a hold on a refund you raised")
    now <- getCurrentTime
    let released = req {DSR.status = PAYOUT_PENDING, DSR.updatedAt = now}
    QSR.updateByPrimaryKey released
    logStepEvent released DEvent.HOLD_RELEASED (Just me) Nothing (Just reason) Nothing
    logEvent released DEvent.PAYOUT_PENDING Nothing Nothing
    posted <- postPayable released
    pure $ statusRes posted

---------------------------------------------------------------------------------------------------
-- Payout, recorded by Finance after paying by hand on the payout dashboard

postSupportRefundMarkPaid :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> API.MarkPaidReq -> Flow API.StatusRes
postSupportRefundMarkPaid merchantShortId city dashboardUser requestId body = do
  (_, moc) <- cityOf merchantShortId city
  let me = actorOf dashboardUser
      utr = T.toUpper $ T.strip body.utr
  when (T.length utr < 6 || T.length utr > 40 || not (T.all isAlphaNumAscii utr)) $ throwError (SupportRefundFormInvalid "the UTR should be 6 to 40 letters and digits")
  now <- getCurrentTime
  when (body.paidOn > addUTCTime 300 now) $ throwError (SupportRefundFormInvalid "the payment date is in the future")
  req0 <- getRequestInCity moc requestId
  -- The UTR is locked too: two refunds marked paid with one UTR at the same moment hold different
  -- request locks, and both would pass the check below.
  withUtrLock utr . withRequestLock req0.id $ do
    req <- getRequestInCity moc requestId
    -- A retry after a failure below finds the request paid with this UTR: it only completes the ledger.
    let alreadyPaid = req.status == PAID && req.paidUtr == Just utr
    unless (req.status == PAYOUT_PENDING || alreadyPaid) $ throwError (SupportRefundWrongStatus $ show req.status)
    unless (body.amount == req.amount) $ throwError (SupportRefundFormInvalid $ "the amount paid should be the approved " <> show req.amount)
    QSR.findByPaidUtr utr >>= \case
      Just other | other.id /= req.id -> throwError SupportRefundUtrUsed
      _ -> pure ()
    -- The request is written before anything is posted, so the UTR's unique index refuses a reused
    -- UTR with nothing posted for it.
    paid <-
      if alreadyPaid
        then pure req
        else do
          let paid = req {DSR.status = PAID, DSR.paidUtr = Just utr, DSR.paidOn = Just body.paidOn, DSR.updatedAt = now}
          QSR.updateByPrimaryKey paid
          logEvent paid DEvent.PAID (Just me) (Just $ "UTR " <> utr)
          pure paid
    -- Both entries, idempotently: the approval entry too, in case posting it failed at approval. A
    -- failure here is returned, and marking paid again with the same UTR completes the ledger.
    isOnline <- paidOnline req
    void $ SRLedger.postApproved paid isOnline
    void $ SRLedger.postPaid paid isOnline
    pure $ statusRes paid
  where
    isAlphaNumAscii c = Char.isDigit c || Char.isAsciiUpper c

-- | The manual payout failed: the ledger entry is reversed and the request closes. A TL re-raises
--   it (e.g. with a corrected UPI id) for fresh approval.
postSupportRefundMarkFailed :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> API.ReasonReq -> Flow API.StatusRes
postSupportRefundMarkFailed merchantShortId city dashboardUser requestId body = do
  (_, moc) <- cityOf merchantShortId city
  let me = actorOf dashboardUser
  reason <- requireReason body.reason
  req0 <- getRequestInCity moc requestId
  withRequestLock req0.id $ do
    req <- getRequestInCity moc requestId
    unless (req.status == PAYOUT_PENDING) $ throwError (SupportRefundWrongStatus $ show req.status)
    -- The approval entry is on the request; if posting it failed at approval, it is posted now
    -- (idempotent) and reversed, which leaves the same balance.
    entryId <- maybe (paidOnline req >>= SRLedger.postApproved req) pure req.payableEntryId
    SRLedger.reverseApproved req entryId reason
    now <- getCurrentTime
    let failed = req {DSR.status = PAYOUT_FAILED, DSR.updatedAt = now}
    QSR.updateByPrimaryKey failed
    logStepEvent failed DEvent.PAYOUT_FAILED (Just me) Nothing (Just reason) Nothing
    pure $ statusRes failed

---------------------------------------------------------------------------------------------------
-- Subject: the ride or ticket booking a refund is for

data Subject = Subject
  { mode :: SupportRefundMode,
    subjectId :: Text,
    rideId :: Maybe (Id DRide.Ride),
    frfsBookingId :: Maybe (Id DFRFS.FRFSTicketBooking),
    bookingId :: Maybe Text,
    customerId :: Id DP.Person,
    estimatedFare :: Maybe HighPrecMoney,
    actualFare :: Maybe HighPrecMoney,
    amountCollected :: Maybe HighPrecMoney,
    currency :: Currency,
    -- | Refunds already made through the payment gateway (customer refund requests, ticket
    --   refunds). They count towards the band like support refunds do.
    gatewayRefunded :: HighPrecMoney
  }

loadSubject :: DMOC.MerchantOperatingCity -> SupportRefundMode -> Text -> Flow Subject
loadSubject moc mode subjectId = case mode of
  RIDE_REFUND -> do
    ride <- QRide.findById (Id subjectId) >>= fromMaybeM (SupportRefundSubjectNotFound subjectId)
    booking <- QBooking.findById ride.bookingId >>= fromMaybeM (SupportRefundSubjectNotFound subjectId)
    unless (booking.merchantOperatingCityId == moc.id) $ throwError (SupportRefundSubjectNotFound subjectId)
    orders <- SPayment.getAllOrdersForRide ride.id
    refundRequests <- concat <$> mapM (QRefundRequest.findAllByOrderId . (.id)) orders
    let gatewayRefunded =
          sum
            [ fromMaybe 0 (r.refundsAmount <|> r.requestedAmount)
              | r <- refundRequests,
                r.status `elem` [DRefundRequest.APPROVED, DRefundRequest.REFUNDED]
            ]
    pure
      Subject
        { mode,
          subjectId,
          rideId = Just ride.id,
          frfsBookingId = Nothing,
          bookingId = Just booking.id.getId,
          customerId = booking.riderId,
          estimatedFare = Just booking.estimatedFare.amount,
          actualFare = (.amount) <$> ride.totalFare,
          amountCollected = (.amount) <$> (ride.totalFare <|> ride.fare),
          currency = booking.estimatedFare.currency,
          gatewayRefunded
        }
  TICKET_REFUND -> do
    booking <- QFRFSTicketBooking.findById (Id subjectId) >>= fromMaybeM (SupportRefundSubjectNotFound subjectId)
    unless (booking.merchantOperatingCityId == moc.id) $ throwError (SupportRefundSubjectNotFound subjectId)
    mbPayment <- QFRFSTicketBookingPayment.findTicketBookingPayment booking
    -- A booking is made, with its price, before it is paid for: one whose payment never went
    -- through has nothing to refund.
    unless (ticketPaid booking mbPayment) $ throwError (SupportRefundSubjectNotPaid subjectId)
    mbOrder <- maybe (pure Nothing) (QPaymentOrder.findById . (.paymentOrderId)) mbPayment
    refunds <- maybe (pure []) (QRefunds.findAllByOrderId . (.shortId)) mbOrder
    let gatewayRefunded = sum [r.refundAmount | r <- refunds, r.status `notElem` [Payment.REFUND_FAILURE, Payment.REFUND_CANCELED]]
    pure
      Subject
        { mode,
          subjectId,
          rideId = Nothing,
          frfsBookingId = Just booking.id,
          bookingId = Just booking.id.getId,
          customerId = booking.riderId,
          estimatedFare = Nothing,
          actualFare = Nothing,
          amountCollected = Just booking.totalPrice.amount,
          currency = booking.totalPrice.currency,
          gatewayRefunded
        }

-- | Whether the customer paid for the booking. Paid online: the payment went through (it may
--   have been refunded since, which the cap counts); a payment still pending or failed took
--   nothing. With no online payment the booking was paid offline, unless it never got as far
--   as payment. A booking that failed or was cancelled after payment is paid: that is a refund.
ticketPaid :: DFRFS.FRFSTicketBooking -> Maybe DFRFSPayment.FRFSTicketBookingPayment -> Bool
ticketPaid _ (Just p) = ticketPaymentTaken p
ticketPaid booking Nothing = booking.status `notElem` [FRFSStatus.NEW, FRFSStatus.APPROVED, FRFSStatus.PAYMENT_PENDING]

ticketPaymentTaken :: DFRFSPayment.FRFSTicketBookingPayment -> Bool
ticketPaymentTaken p = p.status `elem` [DFRFSPayment.SUCCESS, DFRFSPayment.REFUND_PENDING, DFRFSPayment.REFUND_INITIATED, DFRFSPayment.REFUNDED, DFRFSPayment.REFUND_FAILED]

buildPrefill :: Subject -> Flow API.PrefillRes
buildPrefill subject = do
  person <- QPerson.findById subject.customerId
  phone <- maybe (pure Nothing) (mapM decrypt . (.mobileNumber)) person
  existing <- QSR.findBySubjectId subject.subjectId
  -- Money that has actually gone back to the customer; open requests are listed on their own
  -- (the band and the ticket cap still count them, in 'evaluate').
  let open = filter ((`elem` Policy.openStatuses) . (.status)) existing
      supportRefunded = sum [r.amount | r <- existing, r.status == PAID]
  now <- getCurrentTime
  pure
    API.PrefillRes
      { mode = subject.mode,
        subjectId = subject.subjectId,
        rideId = (.getId) <$> subject.rideId,
        bookingId = subject.bookingId,
        customerId = subject.customerId.getId,
        customerPhoneMasked = KText.maskText <$> phone,
        estimatedFare = subject.estimatedFare,
        actualFare = subject.actualFare,
        amountCollected = subject.amountCollected,
        currency = subject.currency,
        alreadyRefunded = subject.gatewayRefunded + supportRefunded,
        openRequests = toItem now <$> open
      }

-- | The ride or ticket and the people on it, read as they are now (nothing of it is copied onto
--   the request), and the two phone numbers in full for a reveal. Read best-effort: a row that
--   can't be found leaves its fields empty instead of failing the page.
data SubjectContacts = SubjectContacts
  { info :: API.SupportRefundSubjectInfo,
    customerPhone :: Maybe Text,
    driverPhone :: Maybe Text
  }

subjectContactsOf :: DMOC.MerchantOperatingCity -> DSR.SupportRefundRequest -> Flow SubjectContacts
subjectContactsOf moc req = do
  person <- QPerson.findById req.customerId
  customerPhone <- maybe (pure Nothing) (mapM decrypt . (.mobileNumber)) person
  let customerName = person >>= \p -> nonBlank (Just $ T.unwords (catMaybes [p.firstName, p.lastName]))
      contacts rideShortId travelDate vehicleVariant serviceTierName driverName driverPhone estimatedFare actualFare =
        SubjectContacts
          { info =
              API.SupportRefundSubjectInfo
                { rideShortId,
                  travelDate,
                  city = show moc.city,
                  vehicleVariant,
                  serviceTierName,
                  customerName,
                  customerPhoneMasked = KText.maskText <$> customerPhone,
                  driverName,
                  driverPhoneMasked = KText.maskText <$> driverPhone,
                  estimatedFare,
                  actualFare
                },
            customerPhone,
            driverPhone
          }
  case req.mode of
    RIDE_REFUND -> do
      mbRide <- QRide.findById (Id req.subjectId)
      mbBooking <- maybe (pure Nothing) (QBooking.findById . (.bookingId)) mbRide
      driverPhone <- case mbRide of
        Nothing -> pure Nothing
        Just ride -> (<|> ride.driverMobileNumber) <$> mapM decrypt ride.driverPhoneNumber
      pure $
        contacts
          ((.shortId.getShortId) <$> mbRide)
          ((mbRide >>= (.rideStartTime)) <|> ((.startTime) <$> mbBooking))
          (show . (.vehicleVariant) <$> mbRide)
          (mbBooking >>= (.serviceTierName))
          (mbRide >>= nonBlank . Just . (.driverName))
          driverPhone
          ((.estimatedFare.amount) <$> mbBooking)
          (mbRide >>= fmap (.amount) . (.totalFare))
    TICKET_REFUND -> do
      mbBooking <- QFRFSTicketBooking.findById (Id req.subjectId)
      pure $
        contacts
          Nothing
          ((mbBooking >>= (.startTime)) <|> ((.createdAt) <$> mbBooking))
          (show . (.vehicleType) <$> mbBooking)
          Nothing
          Nothing
          Nothing
          Nothing
          ((.totalPrice.amount) <$> mbBooking)

---------------------------------------------------------------------------------------------------
-- Checking a form

data Evaluation = Evaluation
  { band :: Maybe DSR.SupportRefundBand,
    cumulative :: HighPrecMoney,
    alreadyRefunded :: HighPrecMoney,
    proofRequired :: Bool,
    holdApplies :: Bool,
    costBearer :: Maybe SupportRefundCostBearer,
    checks :: [API.SupportRefundCheck],
    paidSameReason :: Bool,
    duplicateOf :: Maybe (Id DSR.SupportRefundRequest)
  }

-- | Everything about a form that doesn't depend on uploaded proof or the submit note. The request
--   being edited or submitted from a draft (@mbSelf@) is left out of the subject's totals.
evaluate :: (Text -> Bool) -> Subject -> Maybe (Id DSR.SupportRefundRequest) -> API.RefundForm -> Flow Evaluation
evaluate hasCap subject mbSelf form = do
  others <- filter (\r -> Just r.id /= mbSelf) <$> QSR.findBySubjectId subject.subjectId
  let supportRefunded = sum [r.amount | r <- others, Policy.countsTowardsCumulative r.status]
      alreadyRefunded = subject.gatewayRefunded + supportRefunded
      cumulative = alreadyRefunded + form.amount
      band = Policy.bandFor cumulative
      costBearer = costBearerFor form
      duplicate = find (\r -> r.reason == form.reason && r.status `elem` Policy.openStatuses) others
      paidSameReason = any (\r -> r.reason == form.reason && r.status == PAID) others
      vpa = nonBlank form.payeeVpa
      checks =
        concat
          [ [API.NOT_WHOLE_RUPEES | form.amount < 1 || not (Policy.isWholeRupees form.amount)],
            [API.OVER_CAP | cumulative > Policy.formCap],
            [API.NEEDS_OPS_MANAGER | band == Just DSR.B4, not (hasCap Policy.capOpsManager)],
            [API.REASON_NOT_ALLOWED_FOR_MODE | not (Policy.reasonAllowedForMode form.mode form.reason)],
            [API.DUPLICATE_OPEN | isJust duplicate],
            [ API.TICKET_AMOUNT_EXCEEDED
              | form.mode == TICKET_REFUND,
                maybe False (\collected -> form.amount > collected - alreadyRefunded) subject.amountCollected
            ],
            [API.VPA_REQUIRED | isNothing vpa],
            [API.INVALID_VPA | maybe False (not . Policy.isValidVpa) vpa],
            [API.BLOCKED_EMAIL | maybe False Policy.isBlockedEmail (nonBlank form.payeeEmail)],
            [API.TICKET_OR_REASON_REQUIRED | isNothing (nonBlank form.xyneTicketId), isNothing (nonBlank form.noTicketReason)],
            [API.SOURCE_REQUIRED | isNothing form.source],
            [API.ISSUE_TYPE_REQUIRED | isNothing (nonBlank form.issueType)],
            [API.COST_BEARER_REQUIRED | isNothing costBearer]
          ]
  pure
    Evaluation
      { band,
        cumulative,
        alreadyRefunded,
        proofRequired = maybe False Policy.proofRequiredFor band,
        holdApplies = maybe False (\bearer -> Policy.holdAppliesFor form.reason bearer form.amount) costBearer,
        costBearer,
        checks,
        paidSameReason,
        duplicateOf = (.id) <$> duplicate
      }

-- | A ticket refund is always the company's cost. For a ride the agent picks; there is no default
--   by reason, so an unpicked ride refund can be saved as a draft but not submitted.
costBearerFor :: API.RefundForm -> Maybe SupportRefundCostBearer
costBearerFor form
  | form.mode == TICKET_REFUND = Just COMPANY
  | otherwise = form.costBearer

---------------------------------------------------------------------------------------------------
-- State changes

-- | Opens the band's first approval step on the request. The caller writes the request.
startApproval :: DSR.SupportRefundRequest -> DSR.SupportRefundBand -> Flow DSR.SupportRefundRequest
startApproval req band = case Policy.stepsFor band of
  pool : _ -> openStep req 1 pool
  [] -> throwError $ InternalError $ "Support refund: band " <> show band <> " has no approval steps"

-- | Posts what the company now owes for a request already written as PAYOUT_PENDING, and keeps
--   the entry's id on it. The request stands without it: a failure is logged, and Mark paid or
--   Mark failed posts the entry (idempotently) before going on.
postPayable :: DSR.SupportRefundRequest -> Flow DSR.SupportRefundRequest
postPayable req =
  withTryCatch "supportRefund:postApproved" post >>= \case
    Right posted -> pure posted
    Left err -> do
      logError $ "Support refund " <> req.id.getId <> ": ledger entry not posted on approval, Mark paid or Mark failed will post it: " <> show err
      pure req
  where
    post = do
      isOnline <- paidOnline req
      entryId <- SRLedger.postApproved req isOnline
      let posted = req {DSR.payableEntryId = Just entryId}
      QSR.updateByPrimaryKey posted
      pure posted

-- | Whether the customer paid the ride or ticket online, for is_online on the ledger entries.
--   A ride: the rule its own ledger entries use ('SPayment.isOnlinePayment'). A ticket: whether it
--   has an online payment (a booth ticket may be sold for cash).
paidOnline :: DSR.SupportRefundRequest -> Flow Bool
paidOnline req = case req.mode of
  RIDE_REFUND -> do
    ride <- QRide.findById (Id req.subjectId) >>= fromMaybeM (SupportRefundSubjectNotFound req.subjectId)
    booking <- QBooking.findById ride.bookingId >>= fromMaybeM (SupportRefundSubjectNotFound req.subjectId)
    merchant <- CQM.findById booking.merchantId
    pure $ SPayment.isOnlinePayment merchant booking
  TICKET_REFUND -> do
    booking <- QFRFSTicketBooking.findById (Id req.subjectId) >>= fromMaybeM (SupportRefundSubjectNotFound req.subjectId)
    -- Online only when an online payment went through; no payment row means paid offline.
    maybe False ticketPaymentTaken <$> QFRFSTicketBookingPayment.findTicketBookingPayment booking

---------------------------------------------------------------------------------------------------
-- Rules on who may act

-- | Whether the caller may approve or reject the request's active step. A decision of theirs on
--   that step can only be one not applied yet, which 'finishRecorded' handles before this; any
--   other decision of theirs on the request refuses them (one step per person).
canActOn :: (Text -> Bool) -> (Text, Text) -> DSR.SupportRefundRequest -> [DEvent.SupportRefundEvent] -> StepRef -> Either Text ()
canActOn hasCap me req events step
  | req.raisedById == fst me = Left "approving a refund you raised"
  | any (\e -> isDecision e && isMine me e && not (onThisStep e)) events = Left "approving two steps of the same refund"
  | not (any hasCap (Policy.poolCapabilities step.pool)) = Left $ "you are not in the " <> show step.pool <> " approver pool"
  | otherwise = Right ()
  where
    onThisStep e = e.stepNo == Just step.stepNo && e.pool == Just step.pool

isDecision :: DEvent.SupportRefundEvent -> Bool
isDecision e = e.eventType `elem` [DEvent.STEP_APPROVED, DEvent.REJECTED]

anyDecided :: [DEvent.SupportRefundEvent] -> Bool
anyDecided = any isDecision

allPools :: [SupportRefundPool]
allPools = [TL, CITY_OPS, OPS_OR_FINANCE, FINANCE_MANAGER, OPS_MANAGER]

ensureRaiser :: (Text, Text) -> DSR.SupportRefundRequest -> Flow ()
ensureRaiser me req = unless (req.raisedById == fst me) $ throwError (SupportRefundNotAllowed "changing a refund someone else raised")

-- | Drafts, and submitted requests before any step is decided, can still change.
ensureUndecided :: DSR.SupportRefundRequest -> [DEvent.SupportRefundEvent] -> Flow ()
ensureUndecided req events = do
  unless (req.status `elem` [DRAFT, PENDING_APPROVAL]) $ throwError (SupportRefundWrongStatus $ show req.status)
  when (anyDecided events) $ throwError (SupportRefundNotAllowed "changing or cancelling a refund once an approver has decided; the next approver can reject it, then it can be re-raised")

---------------------------------------------------------------------------------------------------
-- Helpers

cityOf :: ShortId DM.Merchant -> Context.City -> Flow (DM.Merchant, DMOC.MerchantOperatingCity)
cityOf merchantShortId city = do
  merchant <- CQM.findByShortId merchantShortId >>= fromMaybeM (MerchantDoesNotExist merchantShortId.getShortId)
  moc <- CQMOC.findByMerchantIdAndCity merchant.id city >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantId: " <> merchant.id.getId <> ", city: " <> show city)
  pure (merchant, moc)

getRequestInCity :: DMOC.MerchantOperatingCity -> Text -> Flow DSR.SupportRefundRequest
getRequestInCity moc requestId = do
  req <- QSR.findById (Id requestId) >>= fromMaybeM (SupportRefundNotFound requestId)
  unless (req.merchantOperatingCityId == moc.id) $ throwError (SupportRefundNotFound requestId)
  pure req

withSubjectLock :: Text -> Flow a -> Flow a
withSubjectLock subjectId action =
  Redis.whenWithLockRedisAndReturnValue ("SupportRefund:Subject:" <> subjectId) 60 action
    >>= either (\() -> throwError SupportRefundInProgress) pure

-- | Submitting a draft holds its lock (the draft becomes the request); a new request has none yet.
withDraftLock :: Maybe Text -> Flow a -> Flow a
withDraftLock Nothing action = action
withDraftLock (Just draftId) action = withRequestLock (Id draftId) action

withIdempotencyKeyLock :: Text -> Flow a -> Flow a
withIdempotencyKeyLock key action =
  Redis.whenWithLockRedisAndReturnValue ("SupportRefund:Key:" <> key) 60 action
    >>= either (\() -> throwError SupportRefundInProgress) pure

-- | Held while a UTR is checked and recorded (see 'postSupportRefundMarkPaid').
withUtrLock :: Text -> Flow a -> Flow a
withUtrLock utr action =
  Redis.whenWithLockRedisAndReturnValue ("SupportRefund:Utr:" <> utr) 60 action
    >>= either (\() -> throwError SupportRefundInProgress) pure

-- | A draft stays on the ride or booking it was raised for: its proof is about that one.
ensureSameSubject :: Subject -> DSR.SupportRefundRequest -> Flow ()
ensureSameSubject subject req =
  unless (subject.subjectId == req.subjectId) $ throwError (SupportRefundNotAllowed "moving a request to another ride or booking; cancel and raise a new one")

actorOf :: DashboardUser -> (Text, Text)
actorOf dashboardUser = (dashboardRequestorId dashboardUser, dashboardRequestorName dashboardUser)

newRequest :: DM.Merchant -> DMOC.MerchantOperatingCity -> (Text, Text) -> Subject -> Flow DSR.SupportRefundRequest
newRequest merchant moc me subject = do
  requestId <- generateGUID
  now <- getCurrentTime
  pure
    DSR.SupportRefundRequest
      { id = requestId,
        mode = subject.mode,
        subjectId = subject.subjectId,
        customerId = subject.customerId,
        reason = DSR.OTHER,
        source = Nothing,
        issueType = Nothing,
        amount = 0,
        currency = subject.currency,
        payeeVpa = Nothing,
        payeeEmail = Nothing,
        costBearer = Nothing,
        status = DRAFT,
        band = Nothing,
        policyVersion = Nothing,
        cumulativeAtSubmit = Nothing,
        currentStepNo = Nothing,
        currentPool = Nothing,
        currentDeadline = Nothing,
        proofRequired = False,
        holdApplies = False,
        heldAt = Nothing,
        xyneTicketId = Nothing,
        noTicketReason = Nothing,
        notes = Nothing,
        customerMessage = Nothing,
        paidSameReasonNote = Nothing,
        raisedById = fst me,
        raisedByName = snd me,
        idempotencyKey = Nothing,
        payableEntryId = Nothing,
        paidUtr = Nothing,
        paidOn = Nothing,
        reraisedFromId = Nothing,
        proofFileIds = [],
        merchantId = merchant.id,
        merchantOperatingCityId = moc.id,
        createdAt = now,
        updatedAt = now
      }

-- | Copies the form onto a request; the UPI id and email are stored encrypted.
applyForm :: Subject -> API.RefundForm -> DSR.SupportRefundRequest -> Flow DSR.SupportRefundRequest
applyForm subject form req = do
  vpa <- mapM encrypt (T.toLower <$> nonBlank form.payeeVpa)
  email <- mapM encrypt (T.toLower <$> nonBlank form.payeeEmail)
  now <- getCurrentTime
  pure
    req{DSR.mode = subject.mode,
        DSR.subjectId = subject.subjectId,
        DSR.customerId = subject.customerId,
        DSR.reason = form.reason,
        DSR.source = form.source,
        DSR.issueType = nonBlank form.issueType,
        DSR.amount = form.amount,
        DSR.currency = subject.currency,
        DSR.payeeVpa = vpa,
        DSR.payeeEmail = email,
        DSR.costBearer = costBearerFor form,
        DSR.xyneTicketId = nonBlank form.xyneTicketId,
        DSR.noTicketReason = nonBlank form.noTicketReason,
        DSR.notes = nonBlank form.notes,
        DSR.customerMessage = nonBlank form.customerMessage,
        DSR.updatedAt = now
       }

requireReason :: Text -> Flow Text
requireReason = fromMaybeM (SupportRefundFormInvalid "a reason is required") . nonBlank . Just

nonBlank :: Maybe Text -> Maybe Text
nonBlank = (>>= \t -> let s = T.strip t in if T.null s then Nothing else Just s)

-- | A submitted request and its approver pools in order.
submitRes :: DSR.SupportRefundRequest -> Flow API.SubmitRes
submitRes req = do
  band <- req.band & fromMaybeM (InternalError $ "Support refund " <> req.id.getId <> ": submitted without a band")
  cumulative <- req.cumulativeAtSubmit & fromMaybeM (InternalError $ "Support refund " <> req.id.getId <> ": submitted without a cumulative amount")
  pure
    API.SubmitRes
      { requestId = req.id.getId,
        status = req.status,
        band,
        bandRange = bandRangeOf band,
        cumulativeAmount = cumulative,
        currency = req.currency,
        steps = Policy.stepsFor band,
        stepTimerHours = Policy.stepTimerHours,
        holdApplies = req.holdApplies
      }

statusRes :: DSR.SupportRefundRequest -> API.StatusRes
statusRes req = API.StatusRes {requestId = req.id.getId, status = req.status}

toItem :: UTCTime -> DSR.SupportRefundRequest -> API.SupportRefundItem
toItem now req =
  API.SupportRefundItem
    { id = req.id.getId,
      mode = req.mode,
      subjectId = req.subjectId,
      reason = req.reason,
      amount = req.amount,
      currency = req.currency,
      status = req.status,
      band = req.band,
      -- Who has to approve, in step order, as the policy the request was submitted under says.
      approvers = maybe [] Policy.stepsFor req.band,
      costBearer = req.costBearer,
      raisedByName = req.raisedByName,
      xyneTicketId = req.xyneTicketId,
      activePool = req.currentPool,
      activeDeadline = req.currentDeadline,
      -- Held this long, it is an Ops/Finance task. It stays held.
      heldPastMax = req.status == HELD && maybe False (\heldAt -> diffUTCTime now heldAt >= fromIntegral (Policy.heldMaxDays * 86400)) req.heldAt,
      createdAt = req.createdAt,
      updatedAt = req.updatedAt
    }

-- | The request's approval steps, in order, as its events and the step waiting now tell them.
--   Only the latest approval counts: an edit starts approval again from the first step. Each
--   escalation shows as an ESCALATED row for the pool the step moved away from; the step's last
--   pool shows as APPROVED or REJECTED (by whom, when, why), PENDING (the step waiting now),
--   WAITING (a later step) or CANCELLED (the request closed before it was decided).
stepsOf :: DSR.SupportRefundRequest -> [DEvent.SupportRefundEvent] -> [API.SupportRefundStepItem]
stepsOf req events = case req.band of
  Nothing -> []
  Just band -> concat (zipWith stepRows [1 ..] (Policy.stepsFor band))
  where
    latestApproval = currentRound events
    open = req.status == PENDING_APPROVAL
    stepRows stepNo plannedPool =
      let ofStep = filter ((== Just stepNo) . (.stepNo)) latestApproval
          escalations = filter ((== DEvent.ESCALATED) . (.eventType)) ofStep
          lastEscalation = listToMaybe (reverse escalations)
          escalatedRows =
            zipWith
              (\prevFrom e -> item (fromMaybe plannedPool e.escalatedFromPool) API.ESCALATED e.deadline prevFrom Nothing (Just e.createdAt) Nothing)
              (Nothing : ((.escalatedFromPool) <$> escalations))
              escalations
          pool = fromMaybe plannedPool (lastEscalation >>= (.pool))
          fromPool = lastEscalation >>= (.escalatedFromPool)
          -- The last decision: a decision logged before a failed request write can be followed
          -- by another approver's.
          lastRow = case find isDecision (reverse ofStep) of
            Just d ->
              item pool (if d.eventType == DEvent.REJECTED then API.REJECTED else API.APPROVED) d.deadline fromPool d.actorName (Just d.createdAt) d.decisionReason
            Nothing
              -- The request says where the step waits now, whatever the events got to record.
              | open && req.currentStepNo == Just stepNo -> item (fromMaybe pool req.currentPool) API.PENDING req.currentDeadline fromPool Nothing Nothing Nothing
              | open -> item pool API.WAITING Nothing fromPool Nothing Nothing Nothing
              | otherwise ->
                let cancelledAt = find (\e -> e.eventType == DEvent.CANCELLED && e.stepNo == Just stepNo) ofStep
                 in item pool API.CANCELLED (cancelledAt >>= (.deadline)) fromPool Nothing Nothing Nothing
       in escalatedRows <> [lastRow]
      where
        item pool status deadline escalatedFromPool decidedByName decidedAt decisionReason =
          API.SupportRefundStepItem {stepNo, pool, status, deadline, escalatedFromPool, decidedByName, decidedAt, decisionReason}

-- | The band with the amounts it covers. Policy v1 is the only version, so its bands describe
--   every stored request.
bandRangeOf :: DSR.SupportRefundBand -> API.SupportRefundBandRange
bandRangeOf b = let (lo, hi) = Policy.bandRange b in API.SupportRefundBandRange {band = b, minAmount = lo, maxAmount = hi}

toEventItem :: DEvent.SupportRefundEvent -> API.SupportRefundEventItem
toEventItem e = API.SupportRefundEventItem {eventType = e.eventType, actorName = e.actorName, details = eventDetails, createdAt = e.createdAt}
  where
    -- The timeline shows the reason given with the event's own text ("Hold on: <reason>").
    eventDetails = case (e.details, e.decisionReason) of
      (Just d, Just r) -> Just (d <> ": " <> r)
      (d, r) -> d <|> r
