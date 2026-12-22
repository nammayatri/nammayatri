{-
Copyright 2022-23, Juspay India Pvt Ltd

This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Asking about a licence or RC again after MoRTH was down when the driver submitted it. The submit is kept as a
--   'MorthVerification' row, and the @RetryMorthVerification@ job asks again with growing gaps.
module SharedLogic.DriverOnboarding.MorthRetry
  ( DocSubmission (..),
    startMorthRetry,
    scheduleMorthRetry,
    submissionFromRow,
  )
where

import qualified Domain.Types.DocumentVerificationConfig as DVC
import qualified Domain.Types.IdfyVerification as DIdfy
import qualified Domain.Types.Image as DImage
import qualified Domain.Types.MorthVerification as DMorth
import qualified Domain.Types.Person as DP
import qualified Domain.Types.VehicleCategory as DVehicleCategory
import Kernel.Beam.Lib.UtilsTH (HasSchemaName)
import Kernel.External.Encryption
import Kernel.External.Types (SchedulerFlow, ServiceFlow)
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Scheduler.JobStorageType.DB.Table (SchedulerJobT)
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import SharedLogic.Allocator (AllocatorJobType (..), RetryMorthVerificationJobData (..))
import qualified SharedLogic.DriverOnboarding as SDO
import Storage.Beam.SchedulerJob ()
import qualified Storage.Queries.MorthVerification as QMorth

-- | What a driver submitted: enough to ask a provider about it and to save the provider's answer.
data DocSubmission = DocSubmission
  { person :: DP.Person,
    docType :: DVC.DocumentType,
    documentNumber :: EncryptedHashedField 'AsEncrypted Text,
    imageId1 :: Id DImage.Image,
    imageId2 :: Maybe (Id DImage.Image),
    imageExtractionValidation :: DIdfy.ImageExtractionValidation,
    issueDateOnDoc :: Maybe UTCTime,
    driverDateOfBirth :: Maybe UTCTime,
    vehicleCategory :: Maybe DVehicleCategory.VehicleCategory,
    nameOnCard :: Maybe Text,
    airConditioned :: Maybe Bool,
    oxygen :: Maybe Bool,
    ventilator :: Maybe Bool
  }

type RetryFlow m r =
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    SchedulerFlow r,
    ServiceFlow m r,
    CoreMetrics m,
    HasField "blackListedJobs" r [Text],
    HasSchemaName SchedulerJobT
  )

-- | Keep the submit and schedule its first retry.
startMorthRetry :: RetryFlow m r => DocSubmission -> m ()
startMorthRetry submission = do
  now <- getCurrentTime
  rowId <- generateGUID
  let row =
        DMorth.MorthVerification
          { id = rowId,
            driverId = submission.person.id,
            requestId = Nothing,
            docType = submission.docType,
            documentNumber = submission.documentNumber,
            status = SDO.morthRetryingStatus,
            issueDateOnDoc = submission.issueDateOnDoc,
            driverDateOfBirth = submission.driverDateOfBirth,
            vehicleCategory = submission.vehicleCategory,
            message = Nothing,
            statusCode = Nothing,
            morthResponse = Nothing,
            documentImageId1 = Just submission.imageId1,
            documentImageId2 = submission.imageId2,
            imageExtractionValidation = Just submission.imageExtractionValidation,
            retryCount = Just 0,
            airConditioned = submission.airConditioned,
            oxygen = submission.oxygen,
            ventilator = submission.ventilator,
            nameOnCard = submission.nameOnCard,
            merchantId = Just submission.person.merchantId,
            merchantOperatingCityId = Just submission.person.merchantOperatingCityId,
            createdAt = now,
            updatedAt = now
          }
  QMorth.create row
  scheduleMorthRetry row 0

-- | The same gaps as the Idfy retry: 1h, 3h, 9h, ...
scheduleMorthRetry :: RetryFlow m r => DMorth.MorthVerification -> Int -> m ()
scheduleMorthRetry row retryCount = do
  logInfo $ "MoRTH is down, scheduling retry " <> show retryCount <> " for morth_verification " <> row.id.getId
  createJobIn @_ @'RetryMorthVerification row.merchantId row.merchantOperatingCityId (60 * 60 * 3 ^ retryCount) $
    RetryMorthVerificationJobData {morthVerificationId = row.id}

-- | The submit kept by 'startMorthRetry'; Nothing for a row that only logs an answer.
submissionFromRow :: DP.Person -> DMorth.MorthVerification -> Maybe DocSubmission
submissionFromRow person row = do
  imageId1 <- row.documentImageId1
  imageExtractionValidation <- row.imageExtractionValidation
  Just $
    DocSubmission
      { person,
        docType = row.docType,
        documentNumber = row.documentNumber,
        imageId1,
        imageId2 = row.documentImageId2,
        imageExtractionValidation,
        issueDateOnDoc = row.issueDateOnDoc,
        driverDateOfBirth = row.driverDateOfBirth,
        vehicleCategory = row.vehicleCategory,
        nameOnCard = row.nameOnCard,
        airConditioned = row.airConditioned,
        oxygen = row.oxygen,
        ventilator = row.ventilator
      }
