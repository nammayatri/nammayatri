{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.Allocator.Jobs.Document.VerificationRetry
  ( retryDocumentVerificationJob,
  )
where

import qualified Data.Text as T
import qualified Domain.Action.UI.DriverOnboarding.VehicleRegistrationCertificate as VehicleRegistrationCert
import qualified Domain.Types.DocumentVerificationConfig as DTO
import qualified Domain.Types.HyperVergeVerification as DHVVerification
import Domain.Types.IdfyVerification
import qualified Domain.Types.IdfyVerification as DIdfyVerification
import qualified Domain.Types.Person as DP
import qualified Domain.Types.VehicleCategory as DVC
import qualified Environment
import Kernel.Beam.Functions as B
import Kernel.Beam.Lib.UtilsTH (HasSchemaName)
import Kernel.External.Encryption
import Kernel.External.Types (SchedulerFlow, ServiceFlow, VerificationFlow)
import qualified Kernel.External.Verification.Interface.Types as VerificationIntTypes
import qualified Kernel.External.Verification.Types as VT
import Kernel.Prelude
import qualified Kernel.Storage.ClickhouseV2 as CH
import Kernel.Storage.Esqueleto.Config
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import qualified Kernel.Tools.Metrics.CoreMetrics as Metrics
import qualified Kernel.Types.Documents as Documents
import Kernel.Types.Error
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.IncentiveJourney.Storage.Beam.BeamFlow (BeamFlow)
import Lib.Scheduler
import Lib.Scheduler.JobStorageType.DB.Table (SchedulerJobT)
import SharedLogic.Allocator (AllocatorJobType (..))
import qualified SharedLogic.Allocator as Fields
import qualified SharedLogic.DriverOnboarding.DocConfigs as DocConfigs
import SharedLogic.GoogleTranslate (TranslateFlow)
import Storage.Beam.IncentiveJourney ()
import qualified Storage.CachedQueries.Driver.OnBoarding as CQO
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import Storage.DocumentVault (DocumentVault)
import qualified Storage.Queries.DriverLicense as DLQuery
import qualified Storage.Queries.DriverRCAssociation as DAQuery
import qualified Storage.Queries.HyperVergeVerification as HVQuery
import qualified Storage.Queries.IdfyVerification as IVQuery
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.VehicleRegistrationCertificate as VRCQuery
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Verification as Verification

retryDocumentVerificationJob ::
  ( TranslateFlow m r,
    EsqDBReplicaFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    MonadReader r m,
    HasKafkaProducer r,
    HasField "ttenTokenCacheExpiry" r Seconds,
    SchedulerFlow r,
    ServiceFlow m r,
    HasField "blackListedJobs" r [Text],
    HasSchemaName SchedulerJobT,
    Redis.HedisLTSFlowEnv r,
    BeamFlow m r,
    Metrics.CoreMetrics m,
    CH.HasClickhouseEnv CH.ATLAS_KAFKA m,
    HasField "ijBehaviorTickPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg),
    HasField "documentVault" r (Maybe DocumentVault)
  ) =>
  Job 'RetryDocumentVerification ->
  m ExecutionResult
retryDocumentVerificationJob jobDetails = withLogTag ("JobId-" <> jobDetails.id.getId) do
  let jobData = jobDetails.jobInfo.jobData
  verificationReq <- IVQuery.findByRequestId jobData.requestId >>= fromMaybeM (InternalError $ "Verification request not found in retryDocumentVerificationJob for requestId : " <> jobData.requestId)
  person <- runInReplica $ QP.findById verificationReq.driverId >>= fromMaybeM (PersonDoesNotExist verificationReq.driverId.getId)
  case parseDocType verificationReq.docType of
    Nothing -> logWarning $ "Skipping retry for non-document idfy_verification row, requestId: " <> jobData.requestId <> ", docType: " <> verificationReq.docType
    Just parsedDocType -> do
      alreadyTerminal <- isDocAlreadyTerminal parsedDocType person verificationReq
      if alreadyTerminal
        then do
          logInfo $ "Skipping retry — doc already in terminal state for driver " <> verificationReq.driverId.getId <> ", docType: " <> show parsedDocType <> ", requestId: " <> jobData.requestId
          IVQuery.updateStatus "source_down_cancelled" verificationReq.requestId
        else do
          documentVerificationConfig <-
            listToMaybe
              <$> DocConfigs.findDocConfigs
                DocConfigs.DocConfigContext
                  { merchantOperatingCityId = person.merchantOperatingCityId,
                    requestorId = person.id,
                    docsRequired = DocConfigs.All,
                    documentType = Just parsedDocType,
                    vehicleCategory = Just (fromMaybe DVC.CAR verificationReq.vehicleCategory)
                  }
              >>= fromMaybeM (DocumentVerificationConfigNotFound person.merchantOperatingCityId.getId (show parsedDocType))
          let maxRetryCount = documentVerificationConfig.maxRetryCount
          if (fromMaybe 0 verificationReq.retryCount) <= maxRetryCount
            then do
              documentNum <- decrypt verificationReq.documentNumber
              IVQuery.updateStatus "source_down_retried" verificationReq.requestId
              case parsedDocType of
                DTO.VehicleRegistrationCertificate -> callVerifyRC documentNum person verificationReq
                DTO.DriverLicense -> callVerifyDL documentNum person verificationReq
                _ -> pure ()
            else do
              IVQuery.updateStatus "source_down_failed" verificationReq.requestId
  return Complete
  where
    callVerifyRC :: (VerificationFlow m r, HasField "ttenTokenCacheExpiry" r Seconds, SchedulerFlow r, ServiceFlow m r, HasField "blackListedJobs" r [Text], HasSchemaName SchedulerJobT, EsqDBReplicaFlow m r, Redis.HedisLTSFlowEnv r, BeamFlow m r, Metrics.CoreMetrics m, CH.HasClickhouseEnv CH.ATLAS_KAFKA m, HasField "ijBehaviorTickPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg), HasField "documentVault" r (Maybe DocumentVault)) => Text -> DP.Person -> DIdfyVerification.IdfyVerification -> m ()
    callVerifyRC documentNum person verificationReq = do
      transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound person.merchantOperatingCityId.getId)
      verifyRes <-
        Verification.verifyRC person.merchantId person.merchantOperatingCityId (fromMaybe True transporterConfig.useCategoryBasedVerificationPriorityList) Nothing verificationReq.vehicleCategory (Verification.VerifyRCReq {rcNumber = documentNum, driverId = person.id.getId, token = Nothing, udinNo = Nothing, engineNumber = Nothing, chassisNumber = Nothing, applicantMobile = Nothing})
      case verifyRes.verifyRCResp of
        Verification.AsyncResp res -> do
          case res.requestor of
            VT.Idfy -> IVQuery.create =<< mkIdfyNewVerificationEntity verificationReq res.requestId
            VT.HyperVergeRCDL -> HVQuery.create =<< mkHyperNewVergeVerificationEntity res.requestId verificationReq res.transactionId DTO.VehicleRegistrationCertificate
            _ -> throwError $ InternalError ("Service provider not configured to return async responses. Provider Name : " <> T.pack (show res.requestor))
          CQO.setVerificationPriorityList person.id verifyRes.remPriorityList
        Verification.SyncResp res -> void $ VehicleRegistrationCert.onVerifyRC person Nothing res.response (Just verifyRes.remPriorityList) (Just verificationReq.imageExtractionValidation) (Just verificationReq.documentNumber) verificationReq.documentImageId1 verificationReq.documentImageId2 (verificationReq.retryCount <&> (+ 1)) (Just "source_down_retrying") Nothing verificationReq.vehicleCategory
    callVerifyDL :: VerificationFlow m r => Text -> DP.Person -> DIdfyVerification.IdfyVerification -> m ()
    callVerifyDL documentNum person verificationReq = do
      whenJust verificationReq.driverDateOfBirth $ \dob -> do
        verifyDLResult <-
          Verification.verifyDL person.merchantId person.merchantOperatingCityId $
            Verification.VerifyDLReq {dlNumber = documentNum, dateOfBirth = dob, driverId = person.id.getId, returnState = Just True, applicantMobile = Nothing}
        case verifyDLResult.verifyDLResp of
          VerificationIntTypes.AsyncDLResp res -> case res.requestor of
            VT.Idfy -> IVQuery.create =<< mkIdfyNewVerificationEntity verificationReq res.requestId
            VT.HyperVergeRCDL -> HVQuery.create =<< mkHyperNewVergeVerificationEntity res.requestId verificationReq res.transactionId DTO.DriverLicense
            _ -> throwError $ InternalError ("Service provider not configured to return async responses. Provider Name : " <> show res.requestor)
          VerificationIntTypes.SyncDLResp _ -> throwError $ InternalError "Service provider not configured to return DL verification sync responses in retry flow"

mkHyperNewVergeVerificationEntity :: MonadFlow m => Text -> DIdfyVerification.IdfyVerification -> Maybe Text -> DTO.DocumentType -> m DHVVerification.HyperVergeVerification
mkHyperNewVergeVerificationEntity reqId DIdfyVerification.IdfyVerification {..} transactionId parsedDocType = do
  now <- getCurrentTime
  newId <- generateGUID
  return $
    DHVVerification.HyperVergeVerification
      { id = newId,
        retryCount = Just $ maybe 1 (1 +) retryCount,
        status = "source_down_retrying",
        hypervergeResponse = idfyResponse,
        requestId = reqId,
        docType = parsedDocType,
        createdAt = now,
        updatedAt = now,
        ..
      }

isDocAlreadyTerminal ::
  (EsqDBReplicaFlow m r, CacheFlow m r, EsqDBFlow m r, EncFlow m r) =>
  DTO.DocumentType ->
  DP.Person ->
  DIdfyVerification.IdfyVerification ->
  m Bool
isDocAlreadyTerminal docType person verificationReq =
  case docType of
    DTO.DriverLicense -> do
      (mbDL :: Maybe Fields.DriverLicense) <- B.runInReplica $ DLQuery.findByDriverId person.id
      pure $ maybe False (\dl -> dl.verificationStatus `elem` [Documents.VALID, Documents.INVALID]) mbDL
    DTO.VehicleRegistrationCertificate -> do
      documentNum <- decrypt verificationReq.documentNumber
      (mbVRC :: Maybe Fields.VehicleRegistrationCertificate) <- B.runInReplica $ VRCQuery.findLastVehicleRCWrapper documentNum
      case mbVRC of
        Just vrc | vrc.verificationStatus `elem` [Documents.VALID, Documents.INVALID] -> do
          now <- getCurrentTime
          mbLinked <- B.runInReplica $ DAQuery.findLinkedByRCIdAndDriverId person.id vrc.id now
          pure $ isJust mbLinked
        _ -> pure False
    _ -> pure False

mkIdfyNewVerificationEntity :: MonadFlow m => DIdfyVerification.IdfyVerification -> Text -> m DIdfyVerification.IdfyVerification
mkIdfyNewVerificationEntity verificationReq requestId = do
  now <- getCurrentTime
  newId <- generateGUID
  return $
    verificationReq
      { id = newId,
        retryCount = Just $ maybe 1 (1 +) verificationReq.retryCount,
        status = "source_down_retrying",
        requestId,
        createdAt = now,
        updatedAt = now
      }
