{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.SupportRefundRequest (module Storage.Queries.SupportRefundRequest, module ReExport) where

import qualified Domain.Types.Person
import qualified Domain.Types.SupportRefundRequest
import Kernel.Beam.Functions
import Kernel.External.Encryption
import qualified Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.SupportRefundRequest as Beam
import Storage.Queries.SupportRefundRequestExtra as ReExport

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.SupportRefundRequest.SupportRefundRequest -> m ()
create = createWithKV

findByCustomerId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.Person.Person -> m [Domain.Types.SupportRefundRequest.SupportRefundRequest]
findByCustomerId customerId = do findAllWithKV [Se.Is Beam.customerId $ Se.Eq (Kernel.Types.Id.getId customerId)]

findById :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.SupportRefundRequest.SupportRefundRequest -> m (Maybe Domain.Types.SupportRefundRequest.SupportRefundRequest)
findById id = do findOneWithKV [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findByIdempotencyKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Text -> m (Maybe Domain.Types.SupportRefundRequest.SupportRefundRequest)
findByIdempotencyKey idempotencyKey = do findOneWithKV [Se.Is Beam.idempotencyKey $ Se.Eq idempotencyKey]

findBySubjectId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Text -> m [Domain.Types.SupportRefundRequest.SupportRefundRequest]
findBySubjectId subjectId = do findAllWithKV [Se.Is Beam.subjectId $ Se.Eq subjectId]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.SupportRefundRequest.SupportRefundRequest -> m ()
updateByPrimaryKey (Domain.Types.SupportRefundRequest.SupportRefundRequest {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.amount amount,
      Se.Set Beam.band band,
      Se.Set Beam.costBearer costBearer,
      Se.Set Beam.cumulativeAtSubmit cumulativeAtSubmit,
      Se.Set Beam.currency currency,
      Se.Set Beam.currentDeadline currentDeadline,
      Se.Set Beam.currentPool currentPool,
      Se.Set Beam.currentStepNo currentStepNo,
      Se.Set Beam.customerId (Kernel.Types.Id.getId customerId),
      Se.Set Beam.customerMessage customerMessage,
      Se.Set Beam.heldAt heldAt,
      Se.Set Beam.holdApplies holdApplies,
      Se.Set Beam.idempotencyKey idempotencyKey,
      Se.Set Beam.issueType issueType,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.mode mode,
      Se.Set Beam.noTicketReason noTicketReason,
      Se.Set Beam.notes notes,
      Se.Set Beam.paidOn paidOn,
      Se.Set Beam.paidSameReasonNote paidSameReasonNote,
      Se.Set Beam.paidUtr paidUtr,
      Se.Set Beam.payableEntryId (Kernel.Types.Id.getId <$> payableEntryId),
      Se.Set Beam.payeeEmailEncrypted (((payeeEmail <&> unEncrypted . Kernel.External.Encryption.encrypted))),
      Se.Set Beam.payeeEmailHash ((payeeEmail <&> Kernel.External.Encryption.hash)),
      Se.Set Beam.payeeVpaEncrypted (((payeeVpa <&> unEncrypted . Kernel.External.Encryption.encrypted))),
      Se.Set Beam.payeeVpaHash ((payeeVpa <&> Kernel.External.Encryption.hash)),
      Se.Set Beam.policyVersion policyVersion,
      Se.Set Beam.proofFileIds (Kernel.Types.Id.getId <$> proofFileIds),
      Se.Set Beam.proofRequired proofRequired,
      Se.Set Beam.raisedById raisedById,
      Se.Set Beam.raisedByName raisedByName,
      Se.Set Beam.reason reason,
      Se.Set Beam.reraisedFromId (Kernel.Types.Id.getId <$> reraisedFromId),
      Se.Set Beam.source source,
      Se.Set Beam.status status,
      Se.Set Beam.subjectId subjectId,
      Se.Set Beam.xyneTicketId xyneTicketId,
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]
