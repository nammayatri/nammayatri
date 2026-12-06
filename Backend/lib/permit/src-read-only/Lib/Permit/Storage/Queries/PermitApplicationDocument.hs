{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Lib.Permit.Storage.Queries.PermitApplicationDocument (module Lib.Permit.Storage.Queries.PermitApplicationDocument, module ReExport) where

import qualified Data.Aeson
import qualified Data.Time
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Lib.Permit.Domain.Types.PermitApplication
import qualified Lib.Permit.Domain.Types.PermitApplicationDocument
import qualified Lib.Permit.Storage.Beam.BeamFlow
import qualified Lib.Permit.Storage.Beam.PermitApplicationDocument as Beam
import Lib.Permit.Storage.Queries.PermitApplicationDocumentExtra as ReExport
import qualified Sequelize as Se

create :: (Lib.Permit.Storage.Beam.BeamFlow.BeamFlow m r) => Lib.Permit.Domain.Types.PermitApplicationDocument.PermitApplicationDocument -> m ()
create = createWithKV

createMany :: (Lib.Permit.Storage.Beam.BeamFlow.BeamFlow m r) => [Lib.Permit.Domain.Types.PermitApplicationDocument.PermitApplicationDocument] -> m ()
createMany = traverse_ create

findAllByApplicationId ::
  (Lib.Permit.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Kernel.Types.Id.Id Lib.Permit.Domain.Types.PermitApplication.PermitApplication ->
  m [Lib.Permit.Domain.Types.PermitApplicationDocument.PermitApplicationDocument]
findAllByApplicationId applicationId = do findAllWithKV [Se.Is Beam.applicationId $ Se.Eq (Kernel.Types.Id.getId applicationId)]

updateFile ::
  (Lib.Permit.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Kernel.Prelude.Text ->
  (Kernel.Prelude.Text -> (Kernel.Prelude.Int -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Data.Time.Day -> (Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Types.Id.Id Lib.Permit.Domain.Types.PermitApplicationDocument.PermitApplicationDocument -> m ())))))))
updateFile s3Path contentType sizeBytes fileHash validUntil lifetime uploadedAt id = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.s3Path s3Path,
      Se.Set Beam.contentType contentType,
      Se.Set Beam.sizeBytes sizeBytes,
      Se.Set Beam.fileHash fileHash,
      Se.Set Beam.validUntil validUntil,
      Se.Set Beam.lifetime lifetime,
      Se.Set Beam.uploadedAt uploadedAt,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateVerification ::
  (Lib.Permit.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Kernel.Prelude.Maybe Lib.Permit.Domain.Types.PermitApplicationDocument.PermitVerificationStatus ->
  (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Data.Aeson.Value -> (Kernel.Prelude.Maybe Data.Aeson.Value -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Types.Id.Id Lib.Permit.Domain.Types.PermitApplicationDocument.PermitApplicationDocument -> m ())))))))
updateVerification verificationStatus verificationRequestId verificationKey verificationAttempts verificationResult verificationFacts verifiedAt id = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.verificationStatus verificationStatus,
      Se.Set Beam.verificationRequestId verificationRequestId,
      Se.Set Beam.verificationKey verificationKey,
      Se.Set Beam.verificationAttempts verificationAttempts,
      Se.Set Beam.verificationResult verificationResult,
      Se.Set Beam.verificationFacts verificationFacts,
      Se.Set Beam.verifiedAt verifiedAt,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findByPrimaryKey ::
  (Lib.Permit.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Kernel.Types.Id.Id Lib.Permit.Domain.Types.PermitApplicationDocument.PermitApplicationDocument ->
  m (Maybe Lib.Permit.Domain.Types.PermitApplicationDocument.PermitApplicationDocument)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (Lib.Permit.Storage.Beam.BeamFlow.BeamFlow m r) => Lib.Permit.Domain.Types.PermitApplicationDocument.PermitApplicationDocument -> m ()
updateByPrimaryKey (Lib.Permit.Domain.Types.PermitApplicationDocument.PermitApplicationDocument {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.applicationId (Kernel.Types.Id.getId applicationId),
      Se.Set Beam.contentType contentType,
      Se.Set Beam.documentType documentType,
      Se.Set Beam.fileHash fileHash,
      Se.Set Beam.lifetime lifetime,
      Se.Set Beam.s3Path s3Path,
      Se.Set Beam.sizeBytes sizeBytes,
      Se.Set Beam.updatedAt _now,
      Se.Set Beam.uploadedAt uploadedAt,
      Se.Set Beam.validUntil validUntil,
      Se.Set Beam.verificationAttempts verificationAttempts,
      Se.Set Beam.verificationFacts verificationFacts,
      Se.Set Beam.verificationKey verificationKey,
      Se.Set Beam.verificationRequestId verificationRequestId,
      Se.Set Beam.verificationResult verificationResult,
      Se.Set Beam.verificationStatus verificationStatus,
      Se.Set Beam.verifiedAt verifiedAt
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]
