{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.OrphanInstances.SupportRefundRequest where

import qualified Domain.Types.SupportRefundRequest
import Kernel.Beam.Functions
import Kernel.External.Encryption
import qualified Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Storage.Beam.SupportRefundRequest as Beam

instance FromTType' Beam.SupportRefundRequest Domain.Types.SupportRefundRequest.SupportRefundRequest where
  fromTType' (Beam.SupportRefundRequestT {..}) = do
    pure $
      Just
        Domain.Types.SupportRefundRequest.SupportRefundRequest
          { amount = amount,
            band = band,
            costBearer = costBearer,
            cumulativeAtSubmit = cumulativeAtSubmit,
            currency = currency,
            currentDeadline = currentDeadline,
            currentPool = currentPool,
            currentStepNo = currentStepNo,
            customerId = Kernel.Types.Id.Id customerId,
            customerMessage = customerMessage,
            heldAt = heldAt,
            holdApplies = holdApplies,
            id = Kernel.Types.Id.Id id,
            idempotencyKey = idempotencyKey,
            issueType = issueType,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            mode = mode,
            noTicketReason = noTicketReason,
            notes = notes,
            paidOn = paidOn,
            paidSameReasonNote = paidSameReasonNote,
            paidUtr = paidUtr,
            payableEntryId = Kernel.Types.Id.Id <$> payableEntryId,
            payeeEmail = EncryptedHashed <$> (Encrypted <$> payeeEmailEncrypted) <*> payeeEmailHash,
            payeeVpa = EncryptedHashed <$> (Encrypted <$> payeeVpaEncrypted) <*> payeeVpaHash,
            policyVersion = policyVersion,
            proofFileIds = Kernel.Types.Id.Id <$> proofFileIds,
            proofRequired = proofRequired,
            raisedById = raisedById,
            raisedByName = raisedByName,
            reason = reason,
            reraisedFromId = Kernel.Types.Id.Id <$> reraisedFromId,
            source = source,
            status = status,
            subjectId = subjectId,
            xyneTicketId = xyneTicketId,
            createdAt = createdAt,
            updatedAt = updatedAt
          }

instance ToTType' Beam.SupportRefundRequest Domain.Types.SupportRefundRequest.SupportRefundRequest where
  toTType' (Domain.Types.SupportRefundRequest.SupportRefundRequest {..}) = do
    Beam.SupportRefundRequestT
      { Beam.amount = amount,
        Beam.band = band,
        Beam.costBearer = costBearer,
        Beam.cumulativeAtSubmit = cumulativeAtSubmit,
        Beam.currency = currency,
        Beam.currentDeadline = currentDeadline,
        Beam.currentPool = currentPool,
        Beam.currentStepNo = currentStepNo,
        Beam.customerId = Kernel.Types.Id.getId customerId,
        Beam.customerMessage = customerMessage,
        Beam.heldAt = heldAt,
        Beam.holdApplies = holdApplies,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.idempotencyKey = idempotencyKey,
        Beam.issueType = issueType,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.mode = mode,
        Beam.noTicketReason = noTicketReason,
        Beam.notes = notes,
        Beam.paidOn = paidOn,
        Beam.paidSameReasonNote = paidSameReasonNote,
        Beam.paidUtr = paidUtr,
        Beam.payableEntryId = Kernel.Types.Id.getId <$> payableEntryId,
        Beam.payeeEmailEncrypted = ((payeeEmail <&> unEncrypted . Kernel.External.Encryption.encrypted)),
        Beam.payeeEmailHash = (payeeEmail <&> Kernel.External.Encryption.hash),
        Beam.payeeVpaEncrypted = ((payeeVpa <&> unEncrypted . Kernel.External.Encryption.encrypted)),
        Beam.payeeVpaHash = (payeeVpa <&> Kernel.External.Encryption.hash),
        Beam.policyVersion = policyVersion,
        Beam.proofFileIds = Kernel.Types.Id.getId <$> proofFileIds,
        Beam.proofRequired = proofRequired,
        Beam.raisedById = raisedById,
        Beam.raisedByName = raisedByName,
        Beam.reason = reason,
        Beam.reraisedFromId = Kernel.Types.Id.getId <$> reraisedFromId,
        Beam.source = source,
        Beam.status = status,
        Beam.subjectId = subjectId,
        Beam.xyneTicketId = xyneTicketId,
        Beam.createdAt = createdAt,
        Beam.updatedAt = updatedAt
      }
