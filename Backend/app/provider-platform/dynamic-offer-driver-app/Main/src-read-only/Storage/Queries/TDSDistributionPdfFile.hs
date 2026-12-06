{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.TDSDistributionPdfFile where

import qualified Domain.Types.Person
import qualified Domain.Types.TDSDistributionBatch
import qualified Domain.Types.TDSDistributionPdfFile
import qualified Domain.Types.TDSDistributionRecord
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.TDSDistributionPdfFile as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.TDSDistributionPdfFile.TDSDistributionPdfFile -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.TDSDistributionPdfFile.TDSDistributionPdfFile] -> m ()
createMany = traverse_ create

findAllByBatchId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.TDSDistributionBatch.TDSDistributionBatch) ->
  m [Domain.Types.TDSDistributionPdfFile.TDSDistributionPdfFile]
findAllByBatchId batchId = do findAllWithKV [Se.Is Beam.batchId $ Se.Eq (Kernel.Types.Id.getId <$> batchId)]

findAllByTdsDistributionRecordId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.TDSDistributionRecord.TDSDistributionRecord) ->
  m [Domain.Types.TDSDistributionPdfFile.TDSDistributionPdfFile]
findAllByTdsDistributionRecordId tdsDistributionRecordId = do findAllWithKV [Se.Is Beam.tdsDistributionRecordId $ Se.Eq (Kernel.Types.Id.getId <$> tdsDistributionRecordId)]

findById ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.TDSDistributionPdfFile.TDSDistributionPdfFile ->
  m (Maybe Domain.Types.TDSDistributionPdfFile.TDSDistributionPdfFile)
findById id = do findOneWithKV [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateTdsDistributionRecordId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.TDSDistributionRecord.TDSDistributionRecord) ->
  (Kernel.Types.Id.Id Domain.Types.TDSDistributionPdfFile.TDSDistributionPdfFile -> m ())
updateTdsDistributionRecordId tdsDistributionRecordId id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.tdsDistributionRecordId (Kernel.Types.Id.getId <$> tdsDistributionRecordId), Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateValidationResult ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Domain.Types.TDSDistributionPdfFile.TDSFileValidationStatus ->
  (Kernel.Prelude.Maybe Domain.Types.TDSDistributionPdfFile.TDSFileIssue -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person) -> (Kernel.Prelude.Maybe Domain.Types.TDSDistributionPdfFile.TDSRecipientType -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Types.Id.Id Domain.Types.TDSDistributionPdfFile.TDSDistributionPdfFile -> m ())))))
updateValidationResult validationStatus issue matchedPersonId recipientType sizeBytes id = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.validationStatus validationStatus,
      Se.Set Beam.issue issue,
      Se.Set Beam.matchedPersonId (Kernel.Types.Id.getId <$> matchedPersonId),
      Se.Set Beam.recipientType recipientType,
      Se.Set Beam.sizeBytes sizeBytes,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findByPrimaryKey ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.TDSDistributionPdfFile.TDSDistributionPdfFile ->
  m (Maybe Domain.Types.TDSDistributionPdfFile.TDSDistributionPdfFile)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.TDSDistributionPdfFile.TDSDistributionPdfFile -> m ()
updateByPrimaryKey (Domain.Types.TDSDistributionPdfFile.TDSDistributionPdfFile {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.batchId (Kernel.Types.Id.getId <$> batchId),
      Se.Set Beam.fileName fileName,
      Se.Set Beam.issue issue,
      Se.Set Beam.matchedPersonId (Kernel.Types.Id.getId <$> matchedPersonId),
      Se.Set Beam.recipientType recipientType,
      Se.Set Beam.s3FilePath s3FilePath,
      Se.Set Beam.sizeBytes sizeBytes,
      Se.Set Beam.tdsDistributionRecordId (Kernel.Types.Id.getId <$> tdsDistributionRecordId),
      Se.Set Beam.updatedAt _now,
      Se.Set Beam.validationStatus validationStatus
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.TDSDistributionPdfFile Domain.Types.TDSDistributionPdfFile.TDSDistributionPdfFile where
  fromTType' (Beam.TDSDistributionPdfFileT {..}) = do
    pure $
      Just
        Domain.Types.TDSDistributionPdfFile.TDSDistributionPdfFile
          { batchId = Kernel.Types.Id.Id <$> batchId,
            createdAt = createdAt,
            fileName = fileName,
            id = Kernel.Types.Id.Id id,
            issue = issue,
            matchedPersonId = Kernel.Types.Id.Id <$> matchedPersonId,
            recipientType = recipientType,
            s3FilePath = s3FilePath,
            sizeBytes = sizeBytes,
            tdsDistributionRecordId = Kernel.Types.Id.Id <$> tdsDistributionRecordId,
            updatedAt = updatedAt,
            validationStatus = validationStatus
          }

instance ToTType' Beam.TDSDistributionPdfFile Domain.Types.TDSDistributionPdfFile.TDSDistributionPdfFile where
  toTType' (Domain.Types.TDSDistributionPdfFile.TDSDistributionPdfFile {..}) = do
    Beam.TDSDistributionPdfFileT
      { Beam.batchId = Kernel.Types.Id.getId <$> batchId,
        Beam.createdAt = createdAt,
        Beam.fileName = fileName,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.issue = issue,
        Beam.matchedPersonId = Kernel.Types.Id.getId <$> matchedPersonId,
        Beam.recipientType = recipientType,
        Beam.s3FilePath = s3FilePath,
        Beam.sizeBytes = sizeBytes,
        Beam.tdsDistributionRecordId = Kernel.Types.Id.getId <$> tdsDistributionRecordId,
        Beam.updatedAt = updatedAt,
        Beam.validationStatus = validationStatus
      }
