{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

-- | What officials can do. The caller has already checked the dashboard capability
-- and the official's access to the merchant and city.
module SharedLogic.Permit.Review
  ( Official (..),
    Scope (..),
    scopeFor,
    listForReview,
    getForReview,
    getDocument,
    decide,
    decisionRefusal,
    verifyPass,
    rejectAtCheckpoint,
    checkpointRejectionRefusal,
  )
where

import qualified AWS.S3 as S3
import qualified Crypto.Random as Random
import Data.ByteArray.Encoding (Base (Base64URLUnpadded), convertToBase)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (Day)
import Domain.Types.ApplicationEvent (ActorType (..))
import qualified Domain.Types.ApplicationEvent as Fields
import Domain.Types.Merchant (Merchant)
import Domain.Types.MerchantOperatingCity (MerchantOperatingCity)
import Domain.Types.PermitApplication
import qualified Domain.Types.PermitConfig as Fields
import qualified Domain.Types.ReviewRequest as DRR
import Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Types.APISuccess
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import SharedLogic.Permit.Api.Types
import SharedLogic.Permit.Application (qrPrefix)
import SharedLogic.Permit.Config (PermitSettings, escalationEnabled, settingsFor)
import qualified SharedLogic.Permit.Config as Fields
import SharedLogic.Permit.Document (PermitDocument (..))
import qualified SharedLogic.Permit.History as History
import SharedLogic.Permit.Otp (PermitHost)
import qualified SharedLogic.Permit.Picnic.Rules as Picnic
import SharedLogic.Permit.Store
import SharedLogic.Permit.Types
import qualified SharedLogic.Permit.Verification as Verification
import qualified Storage.Queries.PermitApplication as QApplication
import qualified Storage.Queries.PermitApplicationExtra as QApplicationExtra

data Official = Official
  { officialId :: Text,
    officialName :: Text
  }

-- | The merchant and operating city named in the dashboard request path, and that city's settings.
data Scope = Scope
  { merchantId :: Id Merchant,
    merchantOperatingCityId :: Id MerchantOperatingCity,
    settings :: PermitSettings
  }

scopeFor :: PermitFlow m r => Id Merchant -> Id MerchantOperatingCity -> PermitType -> m Scope
scopeFor merchantId merchantOperatingCityId permitType = do
  settings <- settingsFor merchantOperatingCityId permitType
  pure Scope {merchantId, merchantOperatingCityId, settings}

maxPageSize, maxReasonLength :: Int
maxPageSize = 50
maxReasonLength = 500

inScope :: Scope -> PermitApplication -> Bool
inScope scope application =
  application.merchantId == scope.merchantId
    && application.merchantOperatingCityId == scope.merchantOperatingCityId
    && application.status /= DRAFT

-- | Drafts and other cities' applications look missing.
findReviewable :: PermitFlow m r => Scope -> Id PermitApplication -> m PermitApplication
findReviewable scope applicationId = do
  application <- findApplication applicationId
  unless (inScope scope application) $ throwError $ InvalidRequest "Application not found."
  pure application

listForReview ::
  (PermitFlow m r, EncFlow m r) =>
  Scope ->
  PermitType ->
  Maybe PermitStatus ->
  Maybe Day ->
  Maybe Int ->
  Maybe Int ->
  m PermitApplicationListRes
listForReview scope wantedType mbStatus mbDate mbLimit mbOffset = do
  when (mbStatus == Just DRAFT) $ throwError $ InvalidRequest "Drafts are visible only to the applicant."
  let pageSize = max 1 (min maxPageSize (fromMaybe 20 mbLimit))
      offset = max 0 (fromMaybe 0 mbOffset)
      statuses = maybe [SUBMITTED, AWAITING_DC, APPROVED, REJECTED, CHECKPOINT_REJECTED, WITHDRAWN] pure mbStatus
  found <- QApplicationExtra.findAllForReview scope.merchantOperatingCityId wantedType statuses mbDate pageSize offset
  items <- forM (filter (inScope scope) found) $ \application -> do
    (_, details) <- loadDetails application
    pure (listItem application details)
  pure PermitApplicationListRes {applications = items}

openForReview :: (PermitFlow m r, MonadMask m) => Scope -> Official -> PermitApplication -> m PermitApplication
openForReview scope official application
  | application.status /= SUBMITTED = pure application
  | otherwise = do
    opened <- wasOpenedForReview application.id
    if opened
      then pure application
      else withApplicationLock application.id $ do
        current <- findReviewable scope application.id
        openedMeanwhile <- wasOpenedForReview current.id
        when (current.status == SUBMITTED && not openedMeanwhile) $
          recordEventWith scope.settings current OFFICIAL official.officialId (Just official.officialName) History.reviewOpenedAction Nothing
        pure current

getForReview :: (PermitFlow m r, EncFlow m r, MonadMask m) => PermitHost m -> Scope -> Official -> Id PermitApplication -> m PermitApplicationDetailsRes
getForReview host scope official applicationId = do
  application <- findReviewable scope applicationId >>= openForReview scope official
  (_, details) <- loadDetails application
  when (application.status `elem` [SUBMITTED, AWAITING_DC]) $ do
    Verification.refreshForReview host applicationId
  documents <- findDocuments applicationId
  events <- findEvents applicationId
  now <- getCurrentTime
  let failures = case application.permitType of
        PICNIC
          | application.status `elem` [SUBMITTED, AWAITING_DC] -> Picnic.checkApproval scope.settings now details (documentFacts documents)
          | otherwise -> []
      decision = do
        reason <- application.decisionReason
        decidedByName <- application.decidedByName
        decidedAt <- application.decidedAt
        -- A withdrawn pass keeps its decision, and only approved passes have a QR token.
        pure PermitDecisionInfo {approved = isJust application.qrToken, reason, decidedByName, decidedAt}
  pure
    PermitApplicationDetailsRes
      { applicationId,
        referenceNo = application.referenceNo,
        permitType = application.permitType,
        status = application.status,
        approvalLevel = application.approvalLevel,
        permitDate = application.permitDate,
        validFrom = application.validFrom,
        validTill = application.validTill,
        submittedAt = application.submittedAt,
        details = PermitDetails {picnic = Just details},
        documents = map documentInfo documents,
        ruleFailures = failures,
        decision,
        history =
          map
            ( \event ->
                PermitHistoryItem
                  { action = event.eventType,
                    actorType = event.actorType,
                    actorName = event.actorName,
                    reason = event.reason,
                    createdAt = event.createdAt
                  }
            )
            events,
        rejectionReasons = scope.settings.config.rejectionReasons,
        resubmissionsLeft = History.resubmissionsLeft scope.settings.config.maxResubmissions events
      }

getDocument ::
  (PermitFlow m r, MonadMask m, MonadReader r m, HasField "s3Env" r (S3.S3Env m)) =>
  Scope ->
  Official ->
  Id PermitApplication ->
  PermitDocumentType ->
  m PermitDocumentRes
getDocument scope official applicationId wanted = do
  application <- findReviewable scope applicationId >>= openForReview scope official
  document <-
    findDocuments applicationId
      >>= fromMaybeM (InvalidRequest "No document of that type was uploaded.") . find (\d -> d.documentType == wanted)
  imageBase64 <- S3.get (T.unpack document.s3Path)
  recordEventWith scope.settings application OFFICIAL official.officialId (Just official.officialName) "DOCUMENT_VIEWED" (Just (show wanted))
  pure PermitDocumentRes {contentType = document.contentType, imageBase64}

-- | 'level' is the approval level the called endpoint decides; each decision endpoint has
-- its own capability. Every application is decided at the STANDARD level first. One that an
-- ESCALATE rule raised to the DC level goes on to the District Commissioner when approved
-- there, and the DC's decision is final.
decide ::
  (PermitFlow m r, EncFlow m r, MonadMask m) =>
  ApprovalLevel ->
  Scope ->
  Official ->
  Id PermitApplication ->
  PermitDecisionReq ->
  m APISuccess
decide level scope official applicationId req = do
  let reason = T.strip req.reason
  when (T.null reason) $ throwError $ InvalidRequest "Give a reason."
  when (T.length reason > maxReasonLength) $ throwError $ InvalidRequest "The reason is too long."
  withApplicationLock applicationId $ do
    application <- findReviewable scope applicationId
    whenJust (decisionRefusal level application.approvalLevel application.status) $ throwError . InvalidRequest
    now <- getCurrentTime
    when req.approve $ do
      (_, details) <- loadDetails application
      documents <- findDocuments applicationId
      let failures = case application.permitType of
            PICNIC -> Picnic.checkApproval scope.settings now details (documentFacts documents)
      unless (null failures) $
        throwError $ InvalidRequest $ "This cannot be approved. " <> T.intercalate " " (map (\failure -> fromMaybe failure.code failure.message) failures)
    let record action = recordEventWith scope.settings application OFFICIAL official.officialId (Just official.officialName) action (Just reason)
    if req.approve && level == STANDARD && needsDcDecision scope application
      then do
        QApplication.updateByPrimaryKey application {status = AWAITING_DC}
        closeReview application DRR.COMPLETED (Just official.officialId)
        openReview application DRR.PERMIT_DC_REVIEW
        record History.forwardedToDcAction
      else do
        qrToken <-
          if req.approve
            then do
              bytes <- liftIO (Random.getRandomBytes 32 :: IO BS.ByteString)
              Just <$> encrypt (TE.decodeUtf8 (convertToBase Base64URLUnpadded bytes))
            else pure Nothing
        QApplication.updateByPrimaryKey
          application
            { status = if req.approve then APPROVED else REJECTED,
              decisionReason = Just reason,
              decidedById = Just official.officialId,
              decidedByName = Just official.officialName,
              decidedAt = Just now,
              qrToken = qrToken
            }
        closeReview application (if req.approve then DRR.COMPLETED else DRR.REJECTED) (Just official.officialId)
        record (if req.approve then "APPROVED" else History.rejectedAction)
  pure Success

needsDcDecision :: Scope -> PermitApplication -> Bool
needsDcDecision scope application = escalationEnabled scope.settings && application.approvalLevel == DC

-- | Why the endpoint for 'level' cannot decide an application at 'applicationLevel' in
-- 'status' now, if it cannot.
decisionRefusal :: ApprovalLevel -> ApprovalLevel -> PermitStatus -> Maybe Text
decisionRefusal level applicationLevel status = case (level, status) of
  (STANDARD, SUBMITTED) -> Nothing
  (DC, AWAITING_DC) -> Nothing
  (STANDARD, AWAITING_DC) -> Just "This trip is already approved and is waiting for the District Commissioner's decision."
  (DC, _) | applicationLevel /= DC -> Just "This trip does not need the District Commissioner's decision."
  (DC, SUBMITTED) -> Just "The District Transport Officer decides this trip first."
  _ -> Just "Only a submitted application can be decided."

verifyPass :: (PermitFlow m r, EncFlow m r) => Scope -> Official -> PermitVerifyPassReq -> m PermitVerifyPassRes
verifyPass scope official req = do
  (found, scannedFromQr) <- case (nonBlank req.qrText, nonBlank req.referenceNo) of
    (Just qrText, Nothing) -> do
      match <- case T.stripPrefix qrPrefix qrText of
        Nothing -> pure Nothing
        Just token -> getDbHash token >>= QApplicationExtra.findByQrTokenHash
      pure (match, True)
    (Nothing, Just referenceNo) -> do
      match <- QApplication.findByReferenceNo (T.toUpper referenceNo)
      pure (match, False)
    _ -> throwError $ InvalidRequest "Send either the QR text or a reference number."
  now <- getCurrentTime
  case find (inScope scope) found of
    Nothing ->
      pure
        PermitVerifyPassRes
          { result = RED,
            reasons =
              [ RuleFinding
                  { code = "UNKNOWN_PASS",
                    outcome = BLOCK,
                    clause = Nothing,
                    conditions = Nothing,
                    message = Just "No permit matches. Travel is not permitted on this code or number."
                  }
              ],
            intensifiedCheck = False,
            pass = Nothing,
            checkpointRejection = Nothing
          }
    Just application -> do
      (_, details) <- loadDetails application
      cancelled <- History.checkpointRejection <$> findEvents application.id
      let (ruleColour, ruleReasons, intensifiedCheck) = case application.permitType of
            PICNIC -> Picnic.evaluateScan scope.settings now application.status details scannedFromQr
          rejectedHere = application.status == CHECKPOINT_REJECTED
          colour = if rejectedHere then RED else ruleColour
          reasons = [cancelledFinding | rejectedHere] <> ruleReasons
      recordEventWith scope.settings application OFFICIAL official.officialId (Just official.officialName) "PASS_CHECKED" (Just (show colour))
      pure
        PermitVerifyPassRes
          { result = colour,
            reasons,
            intensifiedCheck,
            pass = Just (passInfo scope.settings application details),
            checkpointRejection =
              (\event -> PermitCheckpointRejection {reason = fromMaybe "" event.reason, rejectedByName = event.actorName, rejectedAt = event.createdAt})
                <$> cancelled
          }
  where
    nonBlank = mfilter (not . T.null) . fmap T.strip
    cancelledFinding =
      RuleFinding
        { code = "CHECKPOINT_REJECTED",
          outcome = BLOCK,
          clause = Nothing,
          conditions = Nothing,
          message = Nothing
        }

-- | A checkpoint officer cancels an approved pass. Every later scan of it is red and shows the reason.
rejectAtCheckpoint :: (PermitFlow m r, MonadMask m) => Scope -> Official -> PermitRejectPassReq -> m APISuccess
rejectAtCheckpoint scope official req = do
  let reason = T.strip req.reason
  when (T.null reason) $ throwError $ InvalidRequest "Give a reason."
  when (T.length reason > maxReasonLength) $ throwError $ InvalidRequest "The reason is too long."
  found <- QApplication.findByReferenceNo (T.toUpper (T.strip req.referenceNo))
  application <- find (inScope scope) found & fromMaybeM (InvalidRequest "No permit matches this reference number.")
  withApplicationLock application.id $ do
    current <- findReviewable scope application.id
    whenJust (checkpointRejectionRefusal current.status) $ throwError . InvalidRequest
    QApplication.updateByPrimaryKey current {status = CHECKPOINT_REJECTED}
    recordEventWith scope.settings current OFFICIAL official.officialId (Just official.officialName) History.checkpointRejectedAction (Just reason)
  pure Success

checkpointRejectionRefusal :: PermitStatus -> Maybe Text
checkpointRejectionRefusal = \case
  APPROVED -> Nothing
  CHECKPOINT_REJECTED -> Just "This pass was already rejected at a checkpoint."
  _ -> Just "Only an approved pass can be rejected at a checkpoint."
