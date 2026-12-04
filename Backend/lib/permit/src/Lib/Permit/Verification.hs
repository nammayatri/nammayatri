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
    startCheck,
    ensureChecks,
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
import Lib.Permit.Store (loadDetails)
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

-- | Runs on upload and at Send OTPs. Calls the provider only for a number this document has
-- not been checked for, when no recent result for it exists.
startCheck :: (BeamFlow m r) => PermitHost m -> PermitApplication -> PicnicDetails -> PermitApplicationDocument -> m ()
startCheck host application details document =
  whenJust (subjectFor details document.documentType) $ \subject -> do
    let key = subjectKey subject
        attempts = fromMaybe 0 document.verificationAttempts
        sameNumber = document.verificationKey == Just key
        waitingOnAnother = sameNumber && document.verificationStatus == Just PENDING && isNothing document.verificationRequestId
    when (not sameNumber || waitingOnAnother) $ do
      cached <- Redis.safeGet (cacheKey key)
      let fromCache = evaluate details <$> cached
      case fromCache of
        Just (status, summary) | status /= FAILED || waitingOnAnother -> save document key Nothing attempts status summary
        _
          | waitingOnAnother -> pure ()
          | attempts >= maxChecksPerDocument -> maybe (notChecked document key attempts CHECK_LIMIT) (uncurry (save document key Nothing attempts)) fromCache
          | otherwise -> do
            allowed <- underDailyCap
            if allowed
              then launch host document key subject attempts
              else maybe (notChecked document key attempts DAILY_LIMIT) (uncurry (save document key Nothing attempts)) fromCache
  where
    underDailyCap = do
      let counter = "permit:checksToday:" <> application.applicantId.getId
      hits <- Redis.incr counter
      when (hits == 1) $ Redis.expire counter (24 * 3600)
      pure (hits <= fromIntegral dailyChecksPerApplicant)

-- | When an officer opens the application: a check the government source could not answer,
-- or that could not be started, gets one more try after half an hour.
retryUnavailable :: (BeamFlow m r) => PermitHost m -> PicnicDetails -> PermitApplicationDocument -> m ()
retryUnavailable host details document =
  whenJust (subjectFor details document.documentType) $ \subject -> do
    now <- getCurrentTime
    let key = subjectKey subject
        attempts = fromMaybe 0 document.verificationAttempts
        outageOrNotStarted = case A.fromJSON <$> document.verificationResult of
          Just (A.Success summary) -> (summary :: CheckSummary).outcome `elem` [SOURCE_DOWN, NOT_STARTED]
          _ -> False
        longAgo = maybe False (\lastTried -> diffUTCTime now lastTried > 30 * 60) document.verifiedAt
    when (document.verificationKey == Just key && document.verificationStatus == Just UNAVAILABLE && outageOrNotStarted && longAgo && attempts < maxChecksPerDocument) $
      launch host document key subject attempts

-- | One call per number at a time: if another document's check for it is running, this one
-- waits for that result.
launch :: (BeamFlow m r) => PermitHost m -> PermitApplicationDocument -> Text -> CheckSubject -> Int -> m ()
launch host document key subject attempts = do
  free <- Redis.tryLockRedis (inFlightKey key) inFlightSeconds
  if not free
    then QDocument.updateVerification (Just PENDING) Nothing (Just key) (Just attempts) Nothing Nothing document.id
    else do
      let tried = attempts + 1
          groupId = groupIdFor document.id key
      QDocument.updateVerification (Just PENDING) Nothing (Just key) (Just tried) Nothing Nothing document.id
      fork "permitCheck" $ do
        started <- case subject of
          RcSubject identifier -> host.verifyRc groupId identifier
          DlSubject identifier born -> host.verifyDl groupId identifier born
        case started of
          Just requestId -> QDocument.updateVerification (Just PENDING) (Just requestId) (Just key) (Just tried) Nothing Nothing document.id
          Nothing -> do
            Redis.unlockRedis (inFlightKey key)
            notChecked document key tried NOT_STARTED

save :: (BeamFlow m r) => PermitApplicationDocument -> Text -> Maybe Text -> Int -> PermitVerificationStatus -> CheckSummary -> m ()
save document key requestId attempts status summary = do
  now <- getCurrentTime
  QDocument.updateVerification (Just status) requestId (Just key) (Just attempts) (Just (A.toJSON summary)) (Just now) document.id

notChecked :: (BeamFlow m r) => PermitApplicationDocument -> Text -> Int -> CheckOutcome -> m ()
notChecked document key attempts reason = save document key Nothing attempts UNAVAILABLE (emptySummary reason)

-- | At Send OTPs: a number changed since its photo was uploaded is checked again, and a
-- document waiting on another application's check picks up its result.
ensureChecks :: (BeamFlow m r) => PermitHost m -> PermitApplication -> PicnicDetails -> m ()
ensureChecks host application details =
  QDocument.findAllByApplicationId application.id >>= mapM_ (startCheck host application details)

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
              let (status, summary) = evaluate details facts
              now <- getCurrentTime
              QDocument.updateVerification (Just status) (Just requestId) (Just key) document.verificationAttempts (Just (A.toJSON summary)) (Just now) document.id
            Nothing -> logWarning ("Permit check result for a missing application, group " <> groupId)
      _ -> logInfo ("Permit check result no longer needed, group " <> groupId)
  _ -> logWarning ("Unrecognised permit check group " <> groupId)
  where
    keepFor = case facts of
      SourceDown -> 10 * 60
      NotFound -> 60 * 60
      _ -> cacheSeconds

emptySummary :: CheckOutcome -> CheckSummary
emptySummary reason =
  CheckSummary
    { outcome = reason,
      vehicleClass = Nothing,
      vehicleCategory = Nothing,
      seatingCapacity = Nothing,
      insuranceUntil = Nothing,
      pucUntil = Nothing,
      taxUntil = Nothing,
      fitnessUntil = Nothing,
      permitUntil = Nothing,
      licenceValidUntil = Nothing,
      licenceClasses = [],
      hillDrivingUntil = Nothing,
      flags = []
    }

-- | The status for this trip. "Not found" and a licence that runs out before the trip ends
-- are FAILED; nothing here stops the applicant, the officer sees every result.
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
          flags =
            catMaybes
              [ BLACKLISTED <$ guard rc.blacklisted,
                SEATING_DIFFERS <$ guard (maybe False (/= details.vehicle.seatingCapacity) rc.seatingCapacity),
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
     in ( if expired then FAILED else VERIFIED,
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
              flags =
                catMaybes
                  [ LICENCE_EXPIRED <$ guard expired,
                    DRIVER_NAME_DIFFERS <$ guard (maybe False (/= nameHash driverName) dl.holderNameHash)
                  ]
            }
        )
  where
    hired = details.vehicle.usage == HIRED
    endsBeforeTrip = maybe False (< lastDay details)
    ownerName = details.vehicle.ownerFirstName <> maybe "" (" " <>) details.vehicle.ownerLastName
    driverName = details.driver.firstName <> maybe "" (" " <>) details.driver.lastName
