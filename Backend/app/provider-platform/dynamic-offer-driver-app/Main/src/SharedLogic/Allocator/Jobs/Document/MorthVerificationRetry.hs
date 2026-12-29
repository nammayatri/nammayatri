{-
Copyright 2022-23, Juspay India Pvt Ltd

This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.Allocator.Jobs.Document.MorthVerificationRetry
  ( retryMorthVerificationJob,
  )
where

import qualified Domain.Action.UI.DriverOnboarding.DriverLicense as DL
import qualified Domain.Action.UI.DriverOnboarding.VehicleRegistrationCertificate as RC
import qualified Domain.Types.DocumentVerificationConfig as DVC
import qualified Domain.Types.DriverLicense as Fields
import Domain.Types.Extra.IdfyVerification (docTypeToText)
import qualified Domain.Types.HyperVergeVerification as Fields
import qualified Domain.Types.IdfyVerification as Fields
import qualified Domain.Types.MorthVerification as DMorth
import qualified Domain.Types.Person as DP
import qualified Domain.Types.VehicleCategory as DVehicleCategory
import qualified Domain.Types.VehicleRegistrationCertificate as Fields
import Kernel.Beam.Lib.UtilsTH (HasSchemaName)
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Types.Documents as Documents
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Scheduler
import Lib.Scheduler.JobStorageType.DB.Table (SchedulerJobT)
import SharedLogic.Allocator (AllocatorJobType (..), RetryMorthVerificationJobData (..))
import qualified SharedLogic.DriverOnboarding as SDO
import qualified SharedLogic.DriverOnboarding.DocConfigs as DocConfigs
import qualified SharedLogic.DriverOnboarding.MorthRetry as MorthRetry
import SharedLogic.DriverOnboarding.OnboardingFlags.Types (OnboardingFlow)
import qualified SharedLogic.DriverOnboarding.Status as SStatus
import Storage.Beam.SchedulerJob ()
import qualified Storage.Queries.DriverLicense as QDL
import qualified Storage.Queries.DriverRCAssociation as QRCAssociation
import qualified Storage.Queries.HyperVergeVerification as QHyperVerge
import qualified Storage.Queries.IdfyVerification as QIdfy
import qualified Storage.Queries.MorthVerification as QMorth
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.VehicleRegistrationCertificate as QRC
import Tools.Error
import qualified Tools.Verification as Verification

type RetryJobFlow m r =
  ( OnboardingFlow m r,
    HasField "ttenTokenCacheExpiry" r Seconds,
    HasSchemaName SchedulerJobT,
    CH.HasClickhouseEnv CH.ATLAS_KAFKA m
  )

-- | Ask MoRTH again about a licence or RC that was submitted while it was down. An answer is saved as the submit
--   would have saved it; while MoRTH stays down, the next retry is scheduled until the document's maxRetryCount.
retryMorthVerificationJob :: RetryJobFlow m r => Job 'RetryMorthVerification -> m ExecutionResult
retryMorthVerificationJob Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) $ do
  let rowId = jobInfo.jobData.morthVerificationId
  QMorth.findById rowId >>= \case
    Nothing -> Complete <$ logWarning ("Nothing to retry, the morth_verification row is gone: " <> rowId.getId)
    Just row
      | row.status /= SDO.morthRetryingStatus -> Complete <$ logInfo ("Already handled, morth_verification: " <> rowId.getId <> ", status: " <> row.status)
      | otherwise -> do
        result <- withTryCatch "retryMorthVerificationJob" $ SDO.withDocumentOperationLock (lockName row.docType) row.driverId.getId (retryRow row)
        case result of
          Right () -> pure Complete
          Left err
            -- The driver is submitting this kind of document right now: look again once that is done.
            | Just (DocumentVerificationInProgress _) <- fromException err -> ReSchedule . addUTCTime 300 <$> getCurrentTime
            | otherwise -> do
              logError $ "Retry failed for morth_verification " <> rowId.getId <> ": " <> show err
              QMorth.updateStatusById SDO.morthRetryFailedStatus rowId
              pure Complete
  where
    -- The names the submit APIs lock with.
    lockName = \case
      DVC.DriverLicense -> "DL"
      _ -> "RC"

retryRow :: RetryJobFlow m r => DMorth.MorthVerification -> m ()
retryRow row = do
  person <- QPerson.findById row.driverId >>= fromMaybeM (PersonDoesNotExist row.driverId.getId)
  submission <- MorthRetry.submissionFromRow person row & fromMaybeM (InternalError $ "Not a retryable morth_verification row: " <> row.id.getId)
  documentNumber <- decrypt row.documentNumber
  outdated <- (||) <$> hasNewerSubmit row <*> isDecidedSinceSubmit person documentNumber row
  if outdated
    then do
      logInfo $ "Skipping retry, the document was submitted again or decided since. morth_verification: " <> row.id.getId
      QMorth.updateStatusById "source_down_cancelled" row.id
    else do
      config <- findConfig person row
      answered <- askMorth person config submission documentNumber
      if answered
        then do
          QMorth.updateStatusById "source_down_retried" row.id
          void $ SStatus.runRefreshOnboardingFlagsDriver (Just person) Nothing person.id
        else do
          let nextRetry = fromMaybe 0 row.retryCount + 1
          if nextRetry > config.maxRetryCount
            then do
              logWarning $ "MoRTH is still down and no retries are left, morth_verification: " <> row.id.getId
              QMorth.updateStatusById SDO.morthRetryFailedStatus row.id
            else do
              QMorth.updateRetryCountById (Just nextRetry) row.id
              MorthRetry.scheduleMorthRetry row nextRetry

-- | Ask MoRTH again, and only MoRTH: the other providers already failed when the driver submitted. False when
--   MoRTH is still down; any other failure (not found, a wrong number, an expired key) is thrown.
askMorth :: RetryJobFlow m r => DP.Person -> DVC.DocumentVerificationConfig -> MorthRetry.DocSubmission -> Text -> m Bool
askMorth person config submission documentNumber = case submission.docType of
  DVC.DriverLicense -> do
    dob <- submission.driverDateOfBirth & fromMaybeM (InternalError "The date of birth is missing on the DL to retry")
    Verification.verifyDLWithMorthOnly person.merchantOperatingCityId (DL.mkVerifyDLReq person documentNumber dob) >>= \case
      Verification.MorthDown -> pure False
      Verification.ProviderAnswered res -> True <$ DL.saveDLProviderAnswer config submission dob res.verifyDLResp
  DVC.VehicleRegistrationCertificate -> do
    let req = Verification.VerifyRCReq {rcNumber = documentNumber, driverId = person.id.getId, token = Nothing, udinNo = Nothing, engineNumber = Nothing, chassisNumber = Nothing, applicantMobile = Nothing}
    Verification.verifyRCWithMorthOnly person.merchantOperatingCityId req >>= \case
      Verification.MorthDown -> pure False
      Verification.ProviderAnswered res -> True <$ RC.saveRCProviderAnswer submission res
  docType -> throwError $ InternalError $ "MoRTH doesn't verify this document: " <> show docType

findConfig :: RetryJobFlow m r => DP.Person -> DMorth.MorthVerification -> m DVC.DocumentVerificationConfig
findConfig person row =
  DocConfigs.findDocConfigs
    DocConfigs.DocConfigContext
      { merchantOperatingCityId = person.merchantOperatingCityId,
        requestorId = person.id,
        docsRequired = DocConfigs.All,
        documentType = Just row.docType,
        vehicleCategory = Just (fromMaybe DVehicleCategory.CAR row.vehicleCategory)
      }
    >>= fromMaybeM (DocumentVerificationConfigNotFound person.merchantOperatingCityId.getId (show row.docType)) . listToMaybe

-- | Submitted again since, through any provider. A driver has one licence but may submit several vehicles, so
--   another RC doesn't replace this one.
hasNewerSubmit :: RetryJobFlow m r => DMorth.MorthVerification -> m Bool
hasNewerSubmit row = do
  morthRows <- QMorth.findAllByDriverIdAndDocType row.driverId row.docType
  idfyRows <- QIdfy.findLatestByDriverIdAndDocType (Just 10) Nothing row.driverId (docTypeToText row.docType)
  hvRows <- QHyperVerge.findLatestByDriverIdAndDocType (Just 10) Nothing row.driverId row.docType
  let submits =
        [(morthRow.createdAt, morthRow.documentNumber.hash) | morthRow <- morthRows, morthRow.id /= row.id]
          <> [(idfyRow.createdAt, idfyRow.documentNumber.hash) | idfyRow <- idfyRows]
          <> [(hvRow.createdAt, hvRow.documentNumber.hash) | hvRow <- hvRows]
  pure $ any (\(submittedAt, numberHash) -> submittedAt > row.createdAt && replacesRow numberHash) submits
  where
    replacesRow numberHash = row.docType /= DVC.VehicleRegistrationCertificate || numberHash == row.documentNumber.hash

-- | Approved or rejected after this submit, by an admin or another provider. A decision from before it is what the
--   driver submitted again to change, so it doesn't stop the retry.
isDecidedSinceSubmit :: RetryJobFlow m r => DP.Person -> Text -> DMorth.MorthVerification -> m Bool
isDecidedSinceSubmit person documentNumber row = case row.docType of
  DVC.DriverLicense -> maybe False (\dl -> isDecided dl.verificationStatus dl.updatedAt) <$> QDL.findByDriverId person.id
  DVC.VehicleRegistrationCertificate ->
    QRC.findLastVehicleRCWrapper documentNumber >>= \case
      Just rc | isDecided rc.verificationStatus rc.updatedAt -> do
        now <- getCurrentTime
        isJust <$> QRCAssociation.findLinkedByRCIdAndDriverId person.id rc.id now
      _ -> pure False
  _ -> pure False
  where
    isDecided verificationStatus decidedAt = verificationStatus `elem` [Documents.VALID, Documents.INVALID] && decidedAt > row.createdAt
