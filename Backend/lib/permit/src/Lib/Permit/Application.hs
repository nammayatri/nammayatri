-- | What a signed-in citizen can do with their own applications.
module Lib.Permit.Application
  ( getLimits,
    listMine,
    createDraft,
    updateDraft,
    getMine,
    uploadDocument,
    requestUndertakingOtps,
    submit,
    withdraw,
    getPass,
    qrPrefix,
  )
where

import qualified AWS.S3 as S3
import Data.ByteArray.Encoding (Base (Base64), convertFromBase)
import qualified Data.ByteString as BS
import Data.List (sort)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (Day)
import Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Types.APISuccess
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Permit.Api.Types
import Lib.Permit.Auth
import Lib.Permit.Config (PermitSettings, openSettings, settingsFor)
import qualified Lib.Permit.Config as Config
import qualified Lib.Permit.Domain.Types.PermitApplicant as Fields
import Lib.Permit.Domain.Types.PermitApplication
import Lib.Permit.Domain.Types.PermitApplicationDocument
import Lib.Permit.Domain.Types.PermitApplicationEvent
import qualified Lib.Permit.Domain.Types.PermitConfig as Fields
import qualified Lib.Permit.History as History
import Lib.Permit.Otp
import qualified Lib.Permit.Picnic.Rules as Picnic
import Lib.Permit.Picnic.Types
import Lib.Permit.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Permit.Storage.Queries.PermitApplicant as QApplicant
import qualified Lib.Permit.Storage.Queries.PermitApplication as QApplication
import qualified Lib.Permit.Storage.Queries.PermitApplicationDocument as QDocument
import qualified Lib.Permit.Storage.Queries.PermitApplicationDocumentExtra as QDocumentExtra
import qualified Lib.Permit.Storage.Queries.PermitApplicationExtra as QApplicationExtra
import Lib.Permit.Store
import Lib.Permit.Types
import qualified Lib.Permit.Verification as Verification

maxDrafts, maxDocumentBytes :: Int
maxDrafts = 10
maxDocumentBytes = 5 * 1024 * 1024

qrPrefix :: Text
qrPrefix = "PMT1:"

-- | Another person's application, or one for another city, looks exactly like a missing one.
findOwned :: BeamFlow m r => PermitSession -> Id PermitApplication -> m PermitApplication
findOwned session applicationId = do
  application <- findApplication applicationId
  unless (isMine session application) $
    throwError $ InvalidRequest "Application not found."
  pure application

isMine :: PermitSession -> PermitApplication -> Bool
isMine session application =
  application.applicantId == session.applicantId
    && application.merchantId == session.merchantId
    && application.merchantOperatingCityId == session.merchantOperatingCityId

requireDraft :: BeamFlow m r => PermitApplication -> m ()
requireDraft application =
  unless (application.status == DRAFT) $
    throwError $ InvalidRequest "A submitted application cannot be edited. Withdraw it and apply again."

-- | A draft, or a rejected application that may still be submitted again.
requireChangeable :: BeamFlow m r => PermitSettings -> PermitApplication -> m ()
requireChangeable settings application = case application.status of
  REJECTED -> do
    now <- getCurrentTime
    refusal <- History.resubmissionRefusal settings.config.maxResubmissions now application.validFrom <$> findEvents application.id
    whenJust refusal $ throwError . InvalidRequest
  _ -> requireDraft application

failWith :: BeamFlow m r => [RuleFinding] -> m ()
failWith failures =
  unless (null failures) $ throwError $ InvalidRequest $ T.intercalate " " (map (\failure -> fromMaybe failure.code failure.message) failures)

-- | Fields of an application that follow from its picnic details.
data Derived = Derived
  { permitDate :: Day,
    validFrom :: UTCTime,
    validTill :: UTCTime,
    approvalLevel :: ApprovalLevel,
    primaryConflictHash :: Text,
    secondaryConflictHash :: Text
  }

derive :: BeamFlow m r => PermitSettings -> PicnicDetails -> m Derived
derive settings details = do
  now <- getCurrentTime
  failWith (Picnic.checkForm now details)
  start <- Picnic.departureInstant details & fromMaybeM (InvalidRequest "Departure time must be in HH:MM.")
  end <- Picnic.returnInstant details & fromMaybeM (InvalidRequest "Return time must be in HH:MM.")
  pure
    Derived
      { permitDate = details.travelDate,
        validFrom = start,
        validTill = end,
        approvalLevel = Picnic.approvalLevelFor settings now details,
        primaryConflictHash = sha256Hex (Picnic.normaliseIdentifier details.vehicle.registrationNo),
        secondaryConflictHash = sha256Hex (Picnic.normaliseIdentifier details.driver.licenceNo)
      }

getLimits :: (BeamFlow m r) => PermitSession -> PermitType -> Maybe Day -> m PermitLimitsRes
getLimits session permitType mbDate = do
  settings <- openSettings session.merchantOperatingCityId permitType
  now <- getCurrentTime
  pure $ case permitType of
    PICNIC -> PermitLimitsRes {picnic = Just (Picnic.picnicLimits settings now mbDate)}

listMine :: (BeamFlow m r, EncFlow m r) => PermitSession -> PermitType -> m PermitApplicationListRes
listMine session wantedType = do
  mine <- QApplication.findAllByApplicantId Nothing Nothing session.applicantId
  items <- forM (filter (\a -> a.permitType == wantedType && isMine session a) mine) $ \application -> do
    (_, details) <- loadDetails application
    pure (listItem application details)
  pure PermitApplicationListRes {applications = items}

createDraft :: (BeamFlow m r, EncFlow m r) => PermitSession -> PermitCreateApplicationReq -> m PermitCreateApplicationRes
createDraft session req = do
  settings <- openSettings session.merchantOperatingCityId req.permitType
  details <- case req.permitType of
    PICNIC -> Picnic.normaliseDetails <$> requirePicnic req.details
  derived <- derive settings details
  mine <- QApplication.findAllByApplicantId Nothing Nothing session.applicantId
  when (length (filter (\a -> a.status == DRAFT && isMine session a) mine) >= maxDrafts) $
    throwError $ InvalidRequest "Too many drafts. Submit or reuse an existing one."
  applicationId <- generateGUID
  referenceSeed <- generateGUIDText
  now <- getCurrentTime
  encrypted <- encrypt (encodeDetails details)
  let referenceNo = T.toUpper settings.config.referencePrefix <> "-" <> T.toUpper (T.take 10 (T.filter (/= '-') referenceSeed))
  QApplication.create
    PermitApplication
      { id = applicationId,
        referenceNo,
        permitType = req.permitType,
        applicantId = session.applicantId,
        merchantId = session.merchantId,
        merchantOperatingCityId = session.merchantOperatingCityId,
        status = DRAFT,
        details = encrypted,
        validFrom = derived.validFrom,
        validTill = derived.validTill,
        permitDate = derived.permitDate,
        primaryConflictHash = Just derived.primaryConflictHash,
        secondaryConflictHash = Just derived.secondaryConflictHash,
        approvalLevel = derived.approvalLevel,
        consentAt = Nothing,
        submittedAt = Nothing,
        decisionReason = Nothing,
        decidedById = Nothing,
        decidedByName = Nothing,
        decidedAt = Nothing,
        qrToken = Nothing,
        createdAt = now,
        updatedAt = now
      }
  recordEvent applicationId APPLICANT session.applicantId.getId Nothing "DRAFT_CREATED" Nothing
  pure PermitCreateApplicationRes {applicationId, referenceNo}

updateDraft ::
  (BeamFlow m r, EncFlow m r, MonadMask m, MonadReader r m, HasField "s3Env" r (S3.S3Env m)) =>
  PermitHost m ->
  PermitSession ->
  Id PermitApplication ->
  PermitUpdateApplicationReq ->
  m APISuccess
updateDraft host session applicationId req = withApplicationLock applicationId $ do
  application <- findOwned session applicationId
  settings <- openSettings session.merchantOperatingCityId application.permitType
  reopening <- reopensSubmitted settings application
  details <- case application.permitType of
    PICNIC -> Picnic.normaliseDetails <$> requirePicnic req.details
  derived <- derive settings details
  let rejected = application.status == REJECTED
  when rejected $
    whenJust (History.dateRefusal application.permitDate derived.permitDate) $ throwError . InvalidRequest
  encrypted <- encrypt (encodeDetails details)
  -- Photos go first: if saving then fails, the citizen only has to upload them again.
  removePhotos session application $
    Picnic.documentsInvalidatedBy
      (application.primaryConflictHash /= Just derived.primaryConflictHash)
      (application.secondaryConflictHash /= Just derived.secondaryConflictHash)
  QApplication.updateByPrimaryKey
    application
      { details = encrypted,
        validFrom = derived.validFrom,
        validTill = derived.validTill,
        permitDate = derived.permitDate,
        primaryConflictHash = Just derived.primaryConflictHash,
        secondaryConflictHash = Just derived.secondaryConflictHash,
        approvalLevel = derived.approvalLevel,
        -- A rejected application stays rejected until it is submitted again.
        status = if rejected then REJECTED else DRAFT,
        consentAt = Nothing,
        submittedAt = if rejected then application.submittedAt else Nothing
      }
  Verification.refreshChecks host application details
  -- Once for each rejection, however often the form is saved.
  when rejected $ do
    events <- findEvents applicationId
    unless (History.editedSinceRejection events) $
      recordEvent applicationId APPLICANT session.applicantId.getId Nothing History.editedAfterRejectionAction Nothing
  when reopening $
    recordEvent applicationId APPLICANT session.applicantId.getId Nothing "REOPENED_BY_APPLICANT" Nothing
  pure Success

reopensSubmitted :: (BeamFlow m r, EncFlow m r) => PermitSettings -> PermitApplication -> m Bool
reopensSubmitted settings application = case application.status of
  DRAFT -> pure False
  SUBMITTED -> do
    (_, details) <- loadDetails application
    now <- getCurrentTime
    refusal <- Picnic.reopenRefusal settings now details . closedToApplicant <$> findEvents application.id
    whenJust refusal $ throwError . InvalidRequest
    pure True
  _ -> requireChangeable settings application >> pure False

-- | A submitted application can be taken back only before an official opens it, and never
-- once it has been rejected: as a draft it would lose the date it was first accepted on.
closedToApplicant :: [PermitApplicationEvent] -> Bool
closedToApplicant events = History.openedSinceSubmission events || not (null (History.rejections events))

removePhotos ::
  (BeamFlow m r, MonadReader r m, HasField "s3Env" r (S3.S3Env m)) =>
  PermitSession ->
  PermitApplication ->
  [PermitDocumentType] ->
  m ()
removePhotos session application kinds = do
  stale <- filter (\document -> document.documentType `elem` kinds) <$> findDocuments application.id
  unless (null stale) $ do
    let staleKinds = map (.documentType) stale
    QDocumentExtra.deleteByApplicationIdAndTypes application.id staleKinds
    forM_ stale $ \document -> S3.delete (T.unpack document.s3Path)
    recordEvent application.id APPLICANT session.applicantId.getId Nothing "DOCUMENTS_REMOVED" (Just (T.intercalate ", " (map show staleKinds)))

getMine :: (BeamFlow m r, EncFlow m r, MonadMask m) => PermitHost m -> PermitSession -> Id PermitApplication -> m PermitMyApplicationRes
getMine host session applicationId = do
  application <- findOwned session applicationId
  Verification.refreshPending host applicationId
  settings <- settingsFor session.merchantOperatingCityId application.permitType
  (_, details) <- loadDetails application
  documents <- findDocuments applicationId
  now <- getCurrentTime
  events <- findEvents applicationId
  let resubmittable =
        application.status == REJECTED
          && settings.config.enabled
          && isNothing (History.resubmissionRefusal settings.config.maxResubmissions now application.validFrom events)
  draftFailures <-
    if application.status == DRAFT || resubmittable
      then (\(_, failures, _) -> failures) <$> submissionState settings application
      else pure []
  let editable =
        application.status == DRAFT
          || resubmittable
          || (application.status == SUBMITTED && isNothing (Picnic.reopenRefusal settings now details (closedToApplicant events)))
  pure
    PermitMyApplicationRes
      { applicationId,
        referenceNo = application.referenceNo,
        permitType = application.permitType,
        status = application.status,
        approvalLevel = application.approvalLevel,
        details = PermitDetails {picnic = Just details},
        documents = map applicantDocumentInfo documents,
        requiredDocuments = Picnic.requiredDocuments settings now details,
        ruleFailures = draftFailures,
        decisionReason = application.decisionReason,
        decidedAt = application.decidedAt,
        editable,
        rejections = [PermitRejection {reason = fromMaybe "" event.reason, rejectedAt = event.createdAt} | event <- History.rejections events],
        resubmissionsLeft = History.resubmissionsLeft settings.config.maxResubmissions events,
        checkpointRejection = (\event -> PermitRejection {reason = fromMaybe "" event.reason, rejectedAt = event.createdAt}) <$> History.checkpointRejection events
      }

uploadDocument ::
  (BeamFlow m r, EncFlow m r, MonadMask m, MonadReader r m, HasField "s3Env" r (S3.S3Env m)) =>
  PermitHost m ->
  PermitSession ->
  Id PermitApplication ->
  PermitDocumentUploadReq ->
  m APISuccess
uploadDocument host session applicationId req = do
  limitHits ("upload:" <> session.applicantId.getId) 60 600
  -- Four base64 characters carry three bytes, so oversize input is refused before decoding.
  when (T.length req.imageBase64 > (maxDocumentBytes `div` 3 + 1) * 4) $
    throwError $ InvalidRequest "The file is larger than 5 MB."
  bytes <-
    (convertFromBase Base64 (TE.encodeUtf8 req.imageBase64) :: Either String BS.ByteString)
      & either (const $ throwError $ InvalidRequest "The file is not valid base64.") pure
  when (BS.length bytes > maxDocumentBytes) $ throwError $ InvalidRequest "The file is larger than 5 MB."
  (detectedType, extension) <- documentFileType bytes & fromMaybeM (InvalidRequest "Upload a JPG or PNG photo, or a PDF.")
  withApplicationLock applicationId $ do
    application <- findOwned session applicationId
    settings <- settingsFor session.merchantOperatingCityId application.permitType
    requireChangeable settings application
    when (maybe False (> Config.latestValidUntil application.permitDate) req.validUntil) $
      throwError $ InvalidRequest "Check the year: the date is too far ahead."
    fileId <- generateGUIDText
    let path =
          "permit/" <> application.merchantOperatingCityId.getId <> "/" <> applicationId.getId <> "/"
            <> show req.documentType
            <> "/"
            <> fileId
            <> "."
            <> extension
        fileHash = sha256Hex req.imageBase64
    S3.put (T.unpack path) req.imageBase64
    existing <- find (\d -> d.documentType == req.documentType) <$> findDocuments applicationId
    now <- getCurrentTime
    case existing of
      Just document -> do
        QDocument.updateFile path detectedType (BS.length bytes) fileHash req.validUntil req.lifetime (Just now) document.id
        S3.delete (T.unpack document.s3Path)
      Nothing -> do
        documentId <- generateGUID
        QDocument.create
          PermitApplicationDocument
            { id = documentId,
              applicationId,
              documentType = req.documentType,
              s3Path = path,
              contentType = detectedType,
              sizeBytes = BS.length bytes,
              fileHash,
              validUntil = req.validUntil,
              lifetime = req.lifetime,
              uploadedAt = Just now,
              verificationStatus = Nothing,
              verificationRequestId = Nothing,
              verificationKey = Nothing,
              verificationAttempts = Nothing,
              verificationResult = Nothing,
              verificationFacts = Nothing,
              verifiedAt = Nothing,
              createdAt = now,
              updatedAt = now
            }
    recordEvent applicationId APPLICANT session.applicantId.getId Nothing "DOCUMENT_UPLOADED" (Just (show req.documentType))
    when (req.documentType `elem` [RC, DRIVING_LICENCE]) $ do
      (_, details) <- loadDetails application
      saved <- find (\d -> d.documentType == req.documentType) <$> findDocuments applicationId
      whenJust saved $ Verification.refreshCheck host application details
  pure Success

-- | Everything that stops submission: SOP rules and an existing booking of the same
-- vehicle or driver on any day of the trip. Also returns the OTP context for this exact version.
submissionState :: (BeamFlow m r, EncFlow m r) => PermitSettings -> PermitApplication -> m (PicnicDetails, [RuleFinding], Text)
submissionState settings application = do
  (json, details) <- loadDetails application
  documents <- findDocuments application.id
  now <- getCurrentTime
  appliedAt <-
    if application.status == REJECTED
      then fromMaybe now . History.acceptedAt <$> findEvents application.id
      else pure now
  clashes <-
    QApplicationExtra.findActiveClashes
      application.merchantId
      application.permitType
      application.permitDate
      (lastDay details)
      application.primaryConflictHash
      application.secondaryConflictHash
  applicant <- QApplicant.findById application.applicantId >>= fromMaybeM (InternalError "Permit applicant missing")
  ownNumber <- forM details.emergencyContact $ \contact -> (== applicant.mobileNumber.hash) <$> getDbHash contact.mobileNumber
  let duplicates =
        [ codeFinding "DUPLICATE" "§2" "This vehicle or driver already has an application for one of these days."
          | any (\other -> other.id /= application.id) clashes
        ]
      ownContact =
        [ codeFinding "FORM_INVALID" "FORM" "Emergency contact: Choose someone who is not travelling. Your own number cannot be used."
          | ownNumber == Just True
        ]
      failures = case application.permitType of
        PICNIC -> Picnic.checkSubmission settings appliedAt now details (documentFacts documents) <> ownContact
      otpContext = sha256Hex (json <> T.concat (sort (map (\d -> show d.documentType <> d.fileHash <> show d.validUntil <> show d.lifetime) documents)))
  pure (details, failures <> duplicates, otpContext)

applicantSlot, ownerSlot :: Id PermitApplication -> OtpSlot
applicantSlot applicationId = OtpSlot ("undertaking:" <> applicationId.getId)
ownerSlot applicationId = OtpSlot ("owner:" <> applicationId.getId)

requestUndertakingOtps :: (BeamFlow m r, EncFlow m r, MonadMask m) => PermitHost m -> PermitSession -> Id PermitApplication -> m PermitUndertakingOtpRes
requestUndertakingOtps host session applicationId = do
  application <- findOwned session applicationId
  settings <- openSettings session.merchantOperatingCityId application.permitType
  requireChangeable settings application
  (details, failures, otpContext) <- submissionState settings application
  if not (null failures)
    then pure PermitUndertakingOtpRes {otpSent = False, ruleFailures = failures}
    else do
      limitHits ("undertakingOtp:" <> applicationId.getId) 3 600
      limitHits ("ownerOtp:" <> sha256Hex details.vehicle.ownerMobileNumber) 10 3600
      whenApplicationFree applicationId $ do
        current <- findOwned session applicationId
        (_, latest) <- loadDetails current
        Verification.refreshChecks host current latest
      applicant <- QApplicant.findById session.applicantId >>= fromMaybeM (InternalError "Permit applicant missing")
      applicantMobile <- decrypt applicant.mobileNumber
      issueOtp host (applicantSlot applicationId) otpContext applicant.mobileCountryCode applicantMobile
      issueOtp host (ownerSlot applicationId) otpContext applicant.mobileCountryCode details.vehicle.ownerMobileNumber
      pure PermitUndertakingOtpRes {otpSent = True, ruleFailures = []}

submit :: (BeamFlow m r, EncFlow m r, MonadMask m) => PermitSession -> Id PermitApplication -> PermitSubmitReq -> m APISuccess
submit session applicationId req = withApplicationLock applicationId $ do
  application <- findOwned session applicationId
  settings <- openSettings session.merchantOperatingCityId application.permitType
  requireChangeable settings application
  unless (req.acceptUndertaking && req.ownerCertified && req.dataConsent) $
    throwError $ InvalidRequest "Accept the undertaking, the owner self-certification and the data consent."
  withConflictLocks application $ do
    (details, failures, otpContext) <- submissionState settings application
    failWith failures
    checkOtp (applicantSlot applicationId) otpContext req.applicantOtp
    checkOtp (ownerSlot applicationId) otpContext req.ownerOtp
    now <- getCurrentTime
    QApplication.updateByPrimaryKey
      application
        { status = SUBMITTED,
          submittedAt = Just now,
          consentAt = Just now,
          approvalLevel = Picnic.approvalLevelFor settings now details,
          -- The history keeps the rejection; a pending application has no decision.
          decisionReason = Nothing,
          decidedById = Nothing,
          decidedByName = Nothing,
          decidedAt = Nothing
        }
    discardOtp (applicantSlot applicationId)
    discardOtp (ownerSlot applicationId)
    let action = if application.status == REJECTED then History.resubmittedAction else History.submittedAction
    recordEvent applicationId APPLICANT session.applicantId.getId Nothing action Nothing
  pure Success
  where
    -- Two applications for the same vehicle or driver cannot both pass the duplicate check.
    -- Unique indexes on the table back this up.
    withConflictLocks application action =
      lockOn application.primaryConflictHash $ lockOn application.secondaryConflictHash action
    lockOn mbHash action =
      maybe action (\conflict -> withPermitLock ("permit:conflictLock:" <> conflict) action) mbHash

withdraw :: (BeamFlow m r, MonadMask m) => PermitSession -> Id PermitApplication -> m APISuccess
withdraw session applicationId = withApplicationLock applicationId $ do
  application <- findOwned session applicationId
  unless (application.status `elem` [SUBMITTED, AWAITING_DC, APPROVED]) $ throwError $ InvalidRequest "There is nothing to withdraw."
  QApplication.updateByPrimaryKey application {status = WITHDRAWN}
  recordEvent applicationId APPLICANT session.applicantId.getId Nothing "WITHDRAWN" Nothing
  pure Success

getPass :: (BeamFlow m r, EncFlow m r) => PermitSession -> Id PermitApplication -> m PermitPassRes
getPass session applicationId = do
  application <- findOwned session applicationId
  settings <- settingsFor session.merchantOperatingCityId application.permitType
  unless (application.status == APPROVED) $ throwError $ InvalidRequest "A QR code is issued only after approval."
  token <- application.qrToken & fromMaybeM (InternalError "Approved permit has no QR token") >>= decrypt
  (_, details) <- loadDetails application
  pure PermitPassRes {qrText = qrPrefix <> token, pass = passInfo settings application details}
