{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Driving license takeover. A driver proves a license is theirs with a fresh HyperVerge selfie and fresh DL
--   checks (the photo's number, the provider, a face match against the new selfie); the license then moves to
--   them. Only a license another driver holds can be taken over (one nobody else holds is uploaded the usual way);
--   that driver is unlinked and notified without being told who took it. Every check runs before anything is
--   written, so a refused takeover changes nothing.
module Domain.Action.UI.DriverOnboarding.DLTakeover (takeoverDL) where

import qualified API.Types.UI.DriverOnboardingV2 as API
import qualified Control.Monad.Catch as Catch
import Data.Char (isAlphaNum)
import Data.List (nub)
import qualified Data.Text as T
import qualified Domain.Action.UI.DriverOnboarding.DriverLicense as DL
import qualified Domain.Action.UI.DriverOnboarding.Image as Image
import qualified Domain.Types.DocumentVerificationConfig as DVC
import qualified Domain.Types.DriverInformation as DI
import qualified Domain.Types.DriverLicense as DDL
import qualified Domain.Types.Image as DImage
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as Person
import qualified Domain.Types.TransporterConfig as DTC
import Domain.Types.VehicleCategory (VehicleCategory (..))
import Environment
import Kernel.External.Encryption (EncryptedHashed (hash), decrypt, getDbHash)
import qualified Kernel.External.Verification.Interface as VI
import qualified Kernel.External.Verification.Types as VT
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess (APISuccess (Success))
import qualified Kernel.Types.Documents as Documents
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions)
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified SharedLogic.DLTransferNotice as Notice
import SharedLogic.DriverOnboarding (callFaceCompare, faceCompareMatched, groupRegisteredImages, parseDateTime, recordFaceCompareResult, runDeferredFaceMatchOnSelfie, unlinkDriverDocument, withDocumentOperationLock, withDocumentOperationLockFor)
import qualified SharedLogic.DriverOnboarding.OnboardingFlags.Guard as SGuard
import qualified SharedLogic.DriverOnboarding.Status as SStatus
import SharedLogic.DriverOnboardingDocumentVersion (saveDLVersionMetadata)
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.DriverInformation as DriverInfo
import qualified Storage.Queries.DriverLicense as QDL
import qualified Storage.Queries.Image as ImageQuery
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import qualified Tools.Verification as Verification

-- | What the checks found, before anything is written.
data TakeoverPlan = TakeoverPlan
  { selfieRow :: Maybe DImage.Image,
    selfieImageId :: Id DImage.Image,
    selfieExtension :: Text,
    -- | Recorded only once the selfie it was compared with is saved.
    faceMatch :: VI.FaceCompareResp,
    providerDL :: DL.ProviderDL,
    -- | The name read from the DL photo, saved with the license as the DL upload does.
    nameOnCard :: Maybe Text,
    -- | Every number the license was looked up by.
    dlNumbers :: [Text],
    previousHolders :: [Person.Person]
  }

takeoverDL ::
  (Id Person.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  API.DLTakeoverReq ->
  Flow APISuccess
takeoverDL (personId, merchantId, merchantOpCityId) req = do
  requestStarted <- getCurrentTime
  requestTimeout <- asks (.incomingAPIResponseTimeout)
  pollInterval <- asks (.idfyDLPollIntervalSeconds)
  -- Leave one poll interval for completing the takeover or returning pending.
  let pollDeadline = addUTCTime (fromIntegral requestTimeout - fromIntegral pollInterval) requestStarted
      dlNumber = T.strip req.driverLicenseNumber
  rateLimitOptions <- asks (.externalServiceRateLimitOptions)
  checkSlidingWindowLimitWithOptions (takeoverHitsKey personId dlNumber) rateLimitOptions
  dlConfig <- DL.findDLConfig personId merchantOpCityId (fromMaybe CAR req.vehicleCategory)
  transporterConfig <-
    getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
      >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  (personA, _) <- DL.findDriverWithInfo DriverBlockedForLicenseChange personId
  unless (personA.merchantId == merchantId) $ throwError (PersonNotFound personId.getId)
  unless (dlConfig.allowLicenseTransfer == Just True) $ throwUploadLinkError personA dlNumber
  -- Without strict verification a license is saved for manual review, never VALID: refuse before any paid check.
  unless dlConfig.doStrictVerifcation $ throwError DLInvalid
  DL.assertDlFailedAttemptsWithinLimit dlConfig personId
  -- A's lock and the license's are held for the checks too (OCR, HyperVerge, face compare, the provider): longer
  -- than an upload's. The previous holders' locks cover only the writes.
  withDocumentOperationLockFor takeoverLockTTLSeconds "DL" personId.getId $
    withTakeoverLock dlNumber $ do
      refuseIfOtherApprovedLicense personA dlNumber
      refuseIfNoOtherHolder personA dlNumber
      plan <- prepareTakeover pollDeadline personA merchantOpCityId dlConfig transporterConfig dlNumber req
      -- The previous holders' own DL uploads must not run at the same time: their locks too (refuse, never wait).
      foldr (\personB -> withDocumentOperationLock "DL" personB.id.getId) (applyTakeover personA dlConfig transporterConfig dlNumber req plan) plan.previousHolders
  pure Success

-- | With takeovers off in this city, answer as the DL upload does; a license no other driver holds is uploaded the
--   usual way.
throwUploadLinkError :: Person.Person -> Text -> Flow a
throwUploadLinkError personA dlNumber =
  QDL.findByDLNumber dlNumber personA.merchantId >>= \case
    Just license
      | license.driverId /= personA.id ->
        if license.verificationStatus == Documents.VALID then throwError (DLAlreadyLinkedWithTakeover False) else throwError DriverAlreadyLinked
    _ -> throwError DLTakeoverNoClash

-- | As the DL upload: an approved license with another number must be unlinked first, never replaced by a takeover.
--   Checked under A's lock, before any paid call.
refuseIfOtherApprovedLicense :: Person.Person -> Text -> Flow ()
refuseIfOtherApprovedLicense personA dlNumber = do
  mbLicense <- QDL.findByDriverId personA.id
  whenJust mbLicense $ \license ->
    when (license.verificationStatus == Documents.VALID) $ do
      ownNumber <- decrypt license.licenseNumber
      unless (keyNumber ownNumber == keyNumber dlNumber) $ throwError DriverAlreadyLinked

-- | Before any paid call: the DL upload found the clash by the number typed, so a license no other driver holds
--   approved under it is uploaded the usual way (the upload itself takes it from an unapproved holder). Checked
--   again after the provider answers, for the number it gives.
refuseIfNoOtherHolder :: Person.Person -> Text -> Flow ()
refuseIfNoOtherHolder personA dlNumber = do
  mbLicense <- QDL.findByDLNumber dlNumber personA.merchantId
  unless (any (heldApprovedByOther personA) mbLicense) $ throwError DLTakeoverNoClash

-- | What the DL upload answers DL_ALREADY_LINKED for.
heldApprovedByOther :: Person.Person -> DDL.DriverLicense -> Bool
heldApprovedByOther personA license = license.driverId /= personA.id && license.verificationStatus == Documents.VALID

-- | Per driver and license: one driver's retries can't block another's takeover of the same license.
takeoverHitsKey :: Id Person.Person -> Text -> Text
takeoverHitsKey personId dlNumber = "DLTakeover:hits:" <> personId.getId <> ":" <> keyNumber dlNumber

-- | One key per license however its number is typed (case, spaces, dashes).
keyNumber :: Text -> Text
keyNumber = T.toUpper . T.filter isAlphaNum

-- | Two drivers taking over the same license at once: the second is refused instead of waiting.
withTakeoverLock :: Text -> Flow a -> Flow a
withTakeoverLock dlNumber action =
  Redis.whenWithLockRedisAndReturnValue ("DLTakeover:lock:" <> keyNumber dlNumber) takeoverLockTTLSeconds action
    >>= either (\() -> throwError $ DocumentVerificationInProgress "DL") pure

-- | Covers the paid checks at their providers' timeouts, so a lock never expires while a takeover is running.
takeoverLockTTLSeconds :: Int
takeoverLockTTLSeconds = 180

-- | The checks and lookups. Writes nothing of the driver's documents: only failed-attempt counts and the
--   provider's and the face compare's own records.
prepareTakeover ::
  UTCTime ->
  Person.Person ->
  Id DMOC.MerchantOperatingCity ->
  DVC.DocumentVerificationConfig ->
  DTC.TransporterConfig ->
  Text ->
  API.DLTakeoverReq ->
  Flow TakeoverPlan
prepareTakeover pollDeadline personA merchantOpCityId dlConfig transporterConfig dlNumber req = do
  dlImage1 <- DL.getValidOwnDlImage personA.id req.dlImageId1
  dlImage2 <- mapM (DL.getValidOwnDlImage personA.id) req.dlImageId2
  selfieRow <- ImageQuery.findByPersonIdImageTypeAndValidationStatus personA.id DVC.ProfilePhoto DImage.APPROVED
  selfieImageId <- maybe (Id <$> generateGUID) (pure . (.id)) selfieRow
  selfieExtension <- Image.checkUploadedContent transporterConfig DVC.ProfilePhoto req.selfieImage req.selfieFileExtension
  extracted <- extractPhoto personA merchantOpCityId dlImage1 dlImage2
  faceMatch <- countingFailedAttempts dlConfig personA.id $ do
    assertPhotoMatchesNumber transporterConfig dlNumber req extracted
    assertGenuineSelfie personA merchantOpCityId req.selfieTransactionId
    compareFaces personA dlNumber req.dlImageId1 selfieImageId dlImage1 req.selfieImage
  -- The provider check counts its own failed attempts, as in the DL upload.
  providerDL <-
    DL.verifyDLNow pollDeadline personA merchantOpCityId dlConfig dlNumber req.driverDateOfBirth req.dateOfIssue req.vehicleCategory
      >>= fromMaybeM DLInvalid
  -- The provider must answer for the license that was typed (a format difference is fine): B is unlinked by
  -- the number the provider gives, so a different license must never get that far.
  unless (keyNumber providerDL.licenseNumber == keyNumber dlNumber) $ throwError DLInvalid
  now <- getCurrentTime
  unless (DL.licenseStatus dlConfig providerDL.expiry providerDL.covs now == Just Documents.VALID) $
    throwError DLInvalid
  nameOnCard <- DL.nameOnCardOrCached personA.id (extracted.extractedDL >>= (.nameOnCard))
  let dlNumbers = nub [dlNumber, providerDL.licenseNumber]
  previousHolders <- findPreviousHolders personA dlNumbers
  -- The unlink of each previous holder runs their onboarding guard: run it now, so a refusal comes before any write.
  forM_ previousHolders $ \personB -> do
    transporterConfigB <- holderTransporterConfig personA transporterConfig personB
    SGuard.guardOnboardingAction transporterConfigB SGuard.None SGuard.UnlinkDocument (SGuard.TargetDriver personB.id)
  pure TakeoverPlan {..}

assertGenuineSelfie :: Person.Person -> Id DMOC.MerchantOperatingCity -> Text -> Flow ()
assertGenuineSelfie personA merchantOpCityId txnId =
  Image.checkSelfieTransaction personA.merchantId merchantOpCityId txnId (`elem` [API.AUTO_APPROVED, API.APPROVED]) >>= \case
    Image.SelfieTransactionOk -> pure ()
    _ -> throwError DLTakeoverSelfieRejected

-- | Read the DL photo. InternalOCR gives no DL details (the DL upload skips its check), so the photo can't be
--   matched to the number: refused, without counting against the driver, before any other paid call.
extractPhoto :: Person.Person -> Id DMOC.MerchantOperatingCity -> Text -> Maybe Text -> Flow VI.ExtractDLImageResp
extractPhoto personA merchantOpCityId dlImage1 dlImage2 = do
  extracted <-
    Verification.extractDLImage
      personA.merchantId
      merchantOpCityId
      (Verification.ExtractImageReq {image1 = dlImage1, image2 = dlImage2, driverId = personA.id.getId})
      Nothing
  when (extracted.provider == Just VT.InternalOCR) $ throwError ImageExtractionFailed
  pure extracted

assertPhotoMatchesNumber :: DTC.TransporterConfig -> Text -> API.DLTakeoverReq -> VI.ExtractDLImageResp -> Flow ()
assertPhotoMatchesNumber transporterConfig dlNumber req extracted = do
  extractedDL <- extracted.extractedDL & fromMaybeM ImageExtractionFailed
  DL.assertExtractedDlMatches transporterConfig req.dlImageId1 dlNumber req.driverDateOfBirth extractedDL
  -- The check above passes a photo whose date of birth can't be read, and MoRTH only echoes the typed one. A takeover
  -- needs it to match, so such a photo is refused.
  when (isNothing (parseDateTime =<< extractedDL.dateOfBirth)) $ throwError ImageExtractionFailed

-- | The DL photo against the new selfie. The normal DL upload reuses a recorded "completed" result for the same
--   photo, so a result is recorded only once the selfie it was compared with is saved: a mismatch never is. A
--   failed call is recorded as failed (never reused) and answered with an InternalError: the provider is down,
--   which doesn't count against the driver.
compareFaces :: Person.Person -> Text -> Id DImage.Image -> Id DImage.Image -> Text -> Text -> Flow VI.FaceCompareResp
compareFaces personA dlNumber dlImageId selfieImageId dlImage selfieImage =
  callFaceCompare personA dlImage selfieImage >>= \case
    Right resp
      | faceCompareMatched resp -> pure resp
      | otherwise -> throwError FaceMatchFailed
    Left err -> do
      -- Records the failed call and throws its InternalError, so the rethrow below is only for the type.
      void $ recordFaceCompareResult personA DVC.DriverLicense dlImageId selfieImageId (Just dlNumber) (Left err)
      throwM err

-- | A failed check counts against the driver. A provider that is down is not the driver's fault and isn't counted.
countingFailedAttempts :: DVC.DocumentVerificationConfig -> Id Person.Person -> Flow a -> Flow a
countingFailedAttempts dlConfig personId action =
  try @_ @SomeException action >>= \case
    Right result -> pure result
    Left err -> do
      unless (isProviderFailure err) $ DL.recordDlFailedAttempt dlConfig personId
      throwM err
  where
    isProviderFailure err =
      isJust (fromException @ExternalAPICallError err) || case fromException err of
        Just (InternalError _) -> True
        _ -> False

-- | Every other driver holding this license under any of its numbers (as typed, as the provider gives it). Refused
--   when none of them holds it approved: the DL upload, with its own checks (age, format, name, background check), is
--   the way. Unapproved holders still count once one is approved: saving the license fails while anyone else has it.
--   Refused while any of them is on a ride or has one coming: the same check their unlink makes, made here
--   before anything is written. Also refused while any of them is blocked, so a blocked driver can't move their
--   license to a new account; a timed block past its end time no longer counts, as going online lifts it.
findPreviousHolders :: Person.Person -> [Text] -> Flow [Person.Person]
findPreviousHolders personA dlNumbers = do
  licenses <- catMaybes <$> mapM (`QDL.findByDLNumber` personA.merchantId) dlNumbers
  unless (any (heldApprovedByOther personA) licenses) $ throwError DLTakeoverNoClash
  let holderIds = nub $ filter (/= personA.id) (map (.driverId) licenses)
  forM holderIds $ \holderId -> do
    info <- holderInfoUnlessBlocked holderId
    liveRide <- QRide.getUpcomingOrActiveByDriverId holderId
    when (info.onRide || isJust liveRide) $ throwError DLHolderOnRide
    QPerson.findById holderId >>= fromMaybeM (PersonNotFound holderId.getId)

-- | The holder's driver information; refused while they are blocked (a block that has expired doesn't count).
holderInfoUnlessBlocked :: Id Person.Person -> Flow DI.DriverInformation
holderInfoUnlessBlocked holderId = do
  info <- DriverInfo.findById (cast holderId) >>= fromMaybeM (PersonNotFound holderId.getId)
  now <- getCurrentTime
  when (info.blocked && not (maybe False (now >) info.blockExpiryTime)) $ throwError DLHolderBlocked
  pure info

-- | The writes. The previous holders are unlinked first: their unlink can still be refused (a ride or a block that
--   came after the checks), and a refusal must leave A's documents as they were. A's selfie and its face match come
--   next, before the license is saved, because saving it face-matches it against the account's selfie and reuses
--   that result. A's own license with another number is removed right before the new one is saved, so A never ends
--   up without a license because of a refusal. The previous holders are told once A holds the license, or, when a
--   later write fails, before the error goes back: they have lost the license either way, and A's retry finds no
--   holder (A then uploads it the usual way), so nothing would tell them later.
applyTakeover :: Person.Person -> DVC.DocumentVerificationConfig -> DTC.TransporterConfig -> Text -> API.DLTakeoverReq -> TakeoverPlan -> Flow ()
applyTakeover personA dlConfig transporterConfig dlNumber req plan = do
  unlinked <- unlinkAll [] plan.previousHolders
  -- Every holder replaced it while the checks ran: nothing is written yet, and the DL upload is the way.
  when (null unlinked) $ throwError DLTakeoverNoClash
  writeA `Catch.onException` notify unlinked
  notify unlinked
  where
    notify = mapM_ (notifyPreviousHolder personA dlNumber)
    -- When an unlink fails, the holders unlinked before it are told here.
    unlinkAll unlinked [] = pure (reverse unlinked)
    unlinkAll unlinked (personB : rest) = do
      mbUnlinked <- unlinkPreviousHolder personA transporterConfig dlNumber plan.dlNumbers personB `Catch.onException` notify unlinked
      unlinkAll (maybe unlinked (: unlinked) mbUnlinked) rest
    dlImageIds = req.dlImageId1 : maybeToList req.dlImageId2
    writeA = do
      Image.overwriteSelfie personA plan.selfieRow plan.selfieImageId req.selfieImage req.selfieTransactionId plan.selfieExtension
      void $ recordFaceCompareResult personA DVC.DriverLicense req.dlImageId1 plan.selfieImageId (Just dlNumber) (Right plan.faceMatch)
      DL.replaceLicenseWithOtherNumber personA.id personA.merchantId plan.providerDL.licenseNumber dlImageIds
      DL.saveProviderDL personA dlConfig plan.providerDL req.dlImageId1 req.dlImageId2 plan.nameOnCard req.dateOfIssue req.vehicleCategory
      groupRegisteredImages dlImageIds
      QDL.findByImageId req.dlImageId1 >>= mapM_ saveDLVersionMetadata
      -- A's first selfie: documents waiting for one (e.g. a PAN uploaded before any selfie) are matched now, as the
      -- selfie upload does; after the save, so the new license's recorded match is found and A's old one is gone. Not
      -- when a selfie is replaced: documents matched to it stay as they are.
      when (isNothing plan.selfieRow) $ do
        selfieAt <- getCurrentTime
        fork "DL takeover: deferred face match on first selfie" $ do
          runDeferredFaceMatchOnSelfie personA selfieAt
          void $ SStatus.runRefreshOnboardingFlagsDriver (Just personA) (Just transporterConfig) personA.id

-- | Remove the license and the stored DL number from the previous holder, as an onboarding action on them (their
--   lock, a last live-ride and block check, and the recompute of their enabled and verified flags). Run under their
--   DL lock, and only if their license still has this number: an upload of theirs that finished while the checks
--   ran may have replaced it, and that license must not be removed. Gives back the holder when unlinked, to be told;
--   when the unlink fails after their license is already gone, they are told here.
unlinkPreviousHolder :: Person.Person -> DTC.TransporterConfig -> Text -> [Text] -> Person.Person -> Flow (Maybe Person.Person)
unlinkPreviousHolder personA transporterConfigA dlNumber dlNumbers personB = do
  stillHolds <- holdsLicense
  if stillHolds
    then (unlink `Catch.onException` notifyIfLicenseGone) >> pure (Just personB)
    else do
      logTagInfo "DL_TAKEOVER" $ "driver " <> personB.id.getId <> " no longer holds license " <> maskText dlNumber <> "; not unlinked"
      pure Nothing
  where
    holdsLicense = do
      numberHashes <- mapM getDbHash dlNumbers
      maybe False (\license -> (license.licenseNumber & hash) `elem` numberHashes) <$> QDL.findByDriverId personB.id
    notifyIfLicenseGone = do
      stillHolds <- holdsLicense
      unless stillHolds $ notifyPreviousHolder personA dlNumber personB
    unlink = do
      transporterConfig <- holderTransporterConfig personA transporterConfigA personB
      SGuard.withOnboardingAction transporterConfig SGuard.None SGuard.UnlinkDocument (SGuard.TargetDriver personB.id) $ do
        -- Again under their lock: a block that came after the checks still refuses the unlink.
        void $ holderInfoUnlessBlocked personB.id
        -- The stored number goes before the license, so a failure after the license is gone doesn't leave the
        -- number behind.
        DriverInfo.updateDlNumber Nothing personB.id
        void $ unlinkDriverDocument personB.merchantOperatingCityId DVC.DriverLicense personB
      logTagInfo "DL_TAKEOVER" $ "license " <> maskText dlNumber <> " moved from driver " <> personB.id.getId <> " to " <> personA.id.getId

notifyPreviousHolder :: Person.Person -> Text -> Person.Person -> Flow ()
notifyPreviousHolder personA dlNumber personB =
  fork "DL takeover: notify previous holder" $ Notice.notifyDLTransfer personB personA.id dlNumber

-- | The previous holder's city config: A's when they are in the same city.
holderTransporterConfig :: Person.Person -> DTC.TransporterConfig -> Person.Person -> Flow DTC.TransporterConfig
holderTransporterConfig personA transporterConfigA personB
  | personB.merchantOperatingCityId == personA.merchantOperatingCityId = pure transporterConfigA
  | otherwise =
    getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = personB.merchantOperatingCityId.getId}) Nothing
      >>= fromMaybeM (TransporterConfigNotFound personB.merchantOperatingCityId.getId)
