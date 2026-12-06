-- | RC and licence checks with as few provider calls as possible: a check starts when the
-- photo is uploaded, at most twice per document, one call at a time per number, a result
-- reused for a week, and a daily cap per applicant.
module Lib.Permit.Verification
  ( RcFacts (..),
    DlFacts (..),
    CheckFacts (..),
    CheckOutcome (..),
    CheckFlag (..),
    CheckSummary (..),
    refreshCheck,
    refreshChecks,
    refreshPending,
    retryUnavailable,
    recordResult,
    evaluate,
    checkKey,
    nameHash,
    groupIdFor,
  )
where

import Control.Applicative ((<|>))
import qualified Data.Aeson as A
import qualified Data.Char as Char
import qualified Data.Text as T
import Data.Time (Day)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Permit.Domain.Types.PermitApplication (PermitApplication)
import qualified Lib.Permit.Domain.Types.PermitApplication as Fields
import Lib.Permit.Domain.Types.PermitApplicationDocument
import Lib.Permit.Otp (PermitHost (..), sha256Hex)
import qualified Lib.Permit.Picnic.Rules as Picnic
import Lib.Permit.Picnic.Types
import Lib.Permit.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Permit.Storage.Queries.PermitApplication as QApplication
import qualified Lib.Permit.Storage.Queries.PermitApplicationDocument as QDocument
import Lib.Permit.Store (loadDetails, whenApplicationFree)
import Lib.Permit.Verification.Types

data CheckSubject = RcSubject Text | DlSubject Text Day

maxChecksPerDocument, dailyChecksPerApplicant, cacheSeconds, inFlightSeconds :: Int
maxChecksPerDocument = 2
dailyChecksPerApplicant = 10
cacheSeconds = 7 * 24 * 3600
inFlightSeconds = 120

subjectFor :: PicnicDetails -> PermitDocumentType -> Maybe CheckSubject
subjectFor details = \case
  RC -> Just (RcSubject (Picnic.normaliseIdentifier details.vehicle.registrationNo))
  DRIVING_LICENCE -> DlSubject (Picnic.normaliseIdentifier details.driver.licenceNo) <$> details.driver.dateOfBirth
  _ -> Nothing

subjectKey :: CheckSubject -> Text
subjectKey =
  sha256Hex . \case
    RcSubject identifier -> "RC:" <> identifier
    DlSubject identifier born -> "DL:" <> identifier <> ":" <> show born

-- | The key for the number the form now gives for this document, if it is checked at all.
checkKey :: PicnicDetails -> PermitDocumentType -> Maybe Text
checkKey details kind = subjectKey <$> subjectFor details kind

-- | Sent to the provider and echoed in its result: the document, and which number was checked.
groupIdFor :: Id PermitApplicationDocument -> Text -> Text
groupIdFor documentId key = "permit:" <> documentId.getId <> ":" <> T.take 16 key

cacheKey, inFlightKey :: Text -> Text
cacheKey key = "permit:check:" <> key
inFlightKey key = "permit:checkInFlight:" <> key

nameHash :: Text -> Text
nameHash = sha256Hex . T.unwords . T.words . T.toUpper . T.map (\c -> if Char.isLetter c then c else ' ')

-- | Brings a document's check up to date with the form. A new number is checked, using a
-- recent result for it if there is one. A check that is running is left alone, one that
-- has finished elsewhere is taken up, and one that never answered is marked unavailable.
-- A known result is evaluated again for the current trip, with no provider call.
refreshCheck :: (BeamFlow m r) => PermitHost m -> PermitApplication -> PicnicDetails -> PermitApplicationDocument -> m ()
refreshCheck host application details document =
  whenJust (subjectFor details document.documentType) $ \subject -> do
    let key = subjectKey subject
        attempts = fromMaybe 0 document.verificationAttempts
        recordFacts requestId = record details document key requestId attempts
        keep fallback reason = maybe (notChecked document key attempts reason) (recordFacts Nothing) fallback
        callWithinLimits fallback
          | attempts >= maxChecksPerDocument = keep fallback CHECK_LIMIT
          | otherwise = startOrWait host (underDailyCap application) (keep fallback DAILY_LIMIT) document key subject attempts
    if document.verificationKey /= Just key
      then
        Redis.safeGet (cacheKey key) >>= \case
          Just facts | fst (evaluate details facts) /= FAILED -> recordFacts Nothing facts
          cached -> callWithinLimits cached
      else
        if document.verificationStatus == Just PENDING
          then
            Redis.safeGet (cacheKey key) >>= \case
              Just facts -> recordFacts document.verificationRequestId facts
              Nothing -> do
                nothingRunning <- Redis.tryLockRedis (inFlightKey key) inFlightSeconds
                when nothingRunning $ do
                  Redis.unlockRedis (inFlightKey key)
                  if isJust document.verificationRequestId
                    then notChecked document key attempts SOURCE_DOWN
                    else callWithinLimits Nothing
          else reevaluate details document key attempts

-- | Every RC and licence of the application: after an edit and at Send OTPs.
refreshChecks :: (BeamFlow m r) => PermitHost m -> PermitApplication -> PicnicDetails -> m ()
refreshChecks host application details =
  QDocument.findAllByApplicationId application.id >>= mapM_ (refreshCheck host application details)

-- | When the application is viewed: checks still waiting for a result are settled.
refreshPending :: (BeamFlow m r, EncFlow m r, MonadMask m) => PermitHost m -> Id PermitApplication -> m ()
refreshPending host = whenDocumentsFree (\document -> document.verificationStatus == Just PENDING) (refreshCheck host)

-- | When an officer opens the application: a check the government source could not answer,
-- or that could not be started, gets one more try after half an hour.
retryUnavailable :: (BeamFlow m r, EncFlow m r, MonadMask m) => PermitHost m -> Id PermitApplication -> m ()
retryUnavailable host = whenDocumentsFree (\document -> document.verificationStatus == Just UNAVAILABLE) (const (retryCheck host))

-- | A view neither waits for nor fails on an upload or edit in progress: the next view catches up.
-- The details are read under the lock, so a check is never refreshed for numbers already edited.
whenDocumentsFree ::
  (BeamFlow m r, EncFlow m r, MonadMask m) =>
  (PermitApplicationDocument -> Bool) ->
  (PermitApplication -> PicnicDetails -> PermitApplicationDocument -> m ()) ->
  Id PermitApplication ->
  m ()
whenDocumentsFree wanted act applicationId = do
  due <- any wanted <$> QDocument.findAllByApplicationId applicationId
  when due $
    whenApplicationFree applicationId $ do
      found <- QApplication.findById applicationId
      whenJust found $ \application -> do
        (_, details) <- loadDetails application
        documents <- filter wanted <$> QDocument.findAllByApplicationId applicationId
        mapM_ (act application details) documents

reevaluate :: (BeamFlow m r) => PicnicDetails -> PermitApplicationDocument -> Text -> Int -> m ()
reevaluate details document key attempts =
  whenJust (document.verificationFacts >>= decoded) $ \facts -> do
    let (status, summary) = evaluate details facts
    unless (document.verificationStatus == Just status && document.verificationResult == Just (A.toJSON summary)) $
      store document key document.verificationRequestId attempts status summary (Just facts) document.verifiedAt

underDailyCap :: (BeamFlow m r) => PermitApplication -> m Bool
underDailyCap application = do
  let counter = "permit:checksToday:" <> application.applicantId.getId
  hits <- Redis.incr counter
  when (hits == 1) $ Redis.expire counter (24 * 3600)
  pure (hits <= fromIntegral dailyChecksPerApplicant)

retryCheck :: (BeamFlow m r) => PermitHost m -> PicnicDetails -> PermitApplicationDocument -> m ()
retryCheck host details document =
  whenJust (subjectFor details document.documentType) $ \subject -> do
    now <- getCurrentTime
    let key = subjectKey subject
        attempts = fromMaybe 0 document.verificationAttempts
        outageOrNotStarted = case document.verificationResult >>= decoded of
          Just summary -> (summary :: CheckSummary).outcome `elem` [SOURCE_DOWN, NOT_STARTED]
          Nothing -> False
        longAgo = maybe False (\lastTried -> diffUTCTime now lastTried > 30 * 60) document.verifiedAt
    when (document.verificationKey == Just key && document.verificationStatus == Just UNAVAILABLE && outageOrNotStarted && longAgo && attempts < maxChecksPerDocument) $
      Redis.safeGet (cacheKey key) >>= \case
        Just facts -> record details document key Nothing attempts facts
        Nothing -> startOrWait host (pure True) (pure ()) document key subject attempts

-- | One call per number at a time: if another document's check for it is running, this one
-- waits for that result. Otherwise the call is made if it is admitted, so waiting costs nothing.
startOrWait :: (BeamFlow m r) => PermitHost m -> m Bool -> m () -> PermitApplicationDocument -> Text -> CheckSubject -> Int -> m ()
startOrWait host admitted refused document key subject attempts = do
  free <- Redis.tryLockRedis (inFlightKey key) inFlightSeconds
  allowed <- if free then admitted else pure False
  if
      | not free -> QDocument.updateVerification (Just PENDING) Nothing (Just key) (Just attempts) Nothing Nothing Nothing document.id
      | not allowed -> Redis.unlockRedis (inFlightKey key) >> refused
      | otherwise -> do
        let tried = attempts + 1
            groupId = groupIdFor document.id key
        Redis.del (cacheKey key)
        QDocument.updateVerification (Just PENDING) Nothing (Just key) (Just tried) Nothing Nothing Nothing document.id
        fork "permitCheck" $ do
          started <- case subject of
            RcSubject identifier -> host.verifyRc groupId identifier
            DlSubject identifier born -> host.verifyDl groupId identifier born
          case started of
            Just requestId -> QDocument.updateVerification (Just PENDING) (Just requestId) (Just key) (Just tried) Nothing Nothing Nothing document.id
            Nothing -> do
              Redis.unlockRedis (inFlightKey key)
              notChecked document key tried NOT_STARTED

store :: (BeamFlow m r) => PermitApplicationDocument -> Text -> Maybe Text -> Int -> PermitVerificationStatus -> CheckSummary -> Maybe CheckFacts -> Maybe UTCTime -> m ()
store document key requestId attempts status summary facts checkedAt =
  QDocument.updateVerification (Just status) requestId (Just key) (Just attempts) (Just (A.toJSON summary)) (A.toJSON <$> facts) checkedAt document.id

record :: (BeamFlow m r) => PicnicDetails -> PermitApplicationDocument -> Text -> Maybe Text -> Int -> CheckFacts -> m ()
record details document key requestId attempts facts = do
  now <- getCurrentTime
  let (status, summary) = evaluate details facts
  store document key requestId attempts status summary (Just facts) (Just now)

notChecked :: (BeamFlow m r) => PermitApplicationDocument -> Text -> Int -> CheckOutcome -> m ()
notChecked document key attempts reason = do
  now <- getCurrentTime
  store document key Nothing attempts UNAVAILABLE (emptySummary reason) Nothing (Just now)

decoded :: (FromJSON a) => A.Value -> Maybe a
decoded value = case A.fromJSON value of
  A.Success parsed -> Just parsed
  A.Error _ -> Nothing

-- | A provider's result, matched to its document by the group id. A result for a number the
-- document no longer has is dropped. Each result is kept for its number, so other
-- applications with the same vehicle or driver need no call of their own.
recordResult :: (BeamFlow m r, EncFlow m r) => Text -> Text -> CheckFacts -> m ()
recordResult groupId requestId facts = case T.splitOn ":" groupId of
  ["permit", documentId, keyPrefix] ->
    QDocument.findByPrimaryKey (Id documentId) >>= \case
      Just document
        | Just key <- document.verificationKey,
          T.take 16 key == keyPrefix -> do
          Redis.setExp (cacheKey key) facts keepFor
          Redis.unlockRedis (inFlightKey key)
          QApplication.findById document.applicationId >>= \case
            Just application -> do
              (_, details) <- loadDetails application
              now <- getCurrentTime
              let (status, summary) = evaluate details facts
              QDocument.updateResultForKey key status requestId (A.toJSON summary) (A.toJSON facts) now document.id
            Nothing -> logWarning ("Permit check result for a missing application, group " <> groupId)
      _ -> logInfo ("Permit check result no longer needed, group " <> groupId)
  _ -> logWarning ("Unrecognised permit check group " <> groupId)
  where
    keepFor = case facts of
      SourceDown -> 10 * 60
      NotFound -> 60 * 60
      _ -> cacheSeconds

-- | The status for this trip. "Not found", and a licence that runs out before the trip ends
-- or is not active, are FAILED; nothing here stops the applicant, the officer sees every result.
evaluate :: PicnicDetails -> CheckFacts -> (PermitVerificationStatus, CheckSummary)
evaluate details = \case
  SourceDown -> (UNAVAILABLE, emptySummary SOURCE_DOWN)
  NotFound -> (FAILED, emptySummary NOT_FOUND)
  RcFound rc ->
    ( VERIFIED,
      CheckSummary
        { outcome = FOUND,
          vehicleClass = rc.vehicleClass,
          vehicleCategory = rc.vehicleCategory,
          seatingCapacity = rc.seatingCapacity,
          insuranceUntil = rc.insuranceUntil,
          pucUntil = rc.pucUntil,
          taxUntil = rc.taxUntil,
          fitnessUntil = rc.fitnessUntil,
          permitUntil = rc.permitUntil,
          licenceValidUntil = Nothing,
          licenceClasses = [],
          hillDrivingUntil = Nothing,
          licenceStatus = Nothing,
          flags =
            catMaybes
              [ SEATING_DIFFERS <$ guard (maybe False (/= details.vehicle.seatingCapacity) rc.seatingCapacity),
                OWNER_NAME_DIFFERS <$ guard (maybe False (/= nameHash ownerName) rc.ownerNameHash),
                INSURANCE_EXPIRED <$ guard (endsBeforeTrip rc.insuranceUntil),
                PUC_EXPIRED <$ guard (endsBeforeTrip rc.pucUntil),
                TAX_EXPIRED <$ guard (endsBeforeTrip rc.taxUntil),
                FITNESS_EXPIRED <$ guard (hired && endsBeforeTrip rc.fitnessUntil),
                PERMIT_EXPIRED <$ guard (hired && endsBeforeTrip rc.permitUntil)
              ]
        }
    )
  DlFound dl ->
    let licenceUntil = if hired then dl.transportUntil <|> dl.nonTransportUntil else dl.nonTransportUntil <|> dl.transportUntil
        expired = endsBeforeTrip licenceUntil
        notActive = maybe False ((`notElem` ["", "ACTIVE", "VALID"]) . T.toUpper . T.strip) dl.licenceStatus
     in ( if expired || notActive then FAILED else VERIFIED,
          CheckSummary
            { outcome = FOUND,
              vehicleClass = Nothing,
              vehicleCategory = Nothing,
              seatingCapacity = Nothing,
              insuranceUntil = Nothing,
              pucUntil = Nothing,
              taxUntil = Nothing,
              fitnessUntil = Nothing,
              permitUntil = Nothing,
              licenceValidUntil = licenceUntil,
              licenceClasses = dl.classes,
              hillDrivingUntil = dl.hillUntil,
              licenceStatus = dl.licenceStatus,
              flags =
                catMaybes
                  [ LICENCE_EXPIRED <$ guard expired,
                    LICENCE_NOT_ACTIVE <$ guard notActive,
                    DRIVER_NAME_DIFFERS <$ guard (maybe False (/= nameHash driverName) dl.holderNameHash)
                  ]
            }
        )
  where
    hired = details.vehicle.usage == HIRED
    endsBeforeTrip = maybe False (< lastDay details)
    ownerName = details.vehicle.ownerFirstName <> maybe "" (" " <>) details.vehicle.ownerLastName
    driverName = details.driver.firstName <> maybe "" (" " <>) details.driver.lastName
