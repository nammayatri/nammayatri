{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.OrphanInstances.RefundRequest where

import qualified Data.Aeson
import qualified Domain.Types.RefundRequest
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Kernel.Utils.JSON
import qualified Storage.Beam.RefundRequest as Beam

instance FromTType' Beam.RefundRequest Domain.Types.RefundRequest.RefundRequest where
  fromTType' (Beam.RefundRequestT {..}) = do
    pure $
      Just
        Domain.Types.RefundRequest.RefundRequest
          { approvedRefundedComponents = approvedRefundedComponents >>= Kernel.Utils.JSON.valueToMaybe,
            code = code,
            currency = currency,
            currentDeadline = currentDeadline,
            currentPool = currentPool,
            deductFromDriver = deductFromDriver,
            description = description,
            evidenceS3Path = evidenceS3Path,
            id = Kernel.Types.Id.Id id,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            orderId = Kernel.Types.Id.Id <$> orderId,
            personId = Kernel.Types.Id.Id personId,
            raisedById = raisedById,
            refundPurpose = refundPurpose,
            refundsAmount = refundsAmount,
            refundsId = Kernel.Types.Id.Id <$> refundsId,
            refundsTries = refundsTries,
            requestType = requestType,
            requestedAmount = requestedAmount,
            requestedRefundComponents = requestedRefundComponents >>= Kernel.Utils.JSON.valueToMaybe,
            responseDescription = responseDescription,
            stage = stage,
            status = status,
            subjectId = subjectId,
            supportDetails = supportDetails >>= Kernel.Utils.JSON.valueToMaybe,
            transactionAmount = transactionAmount,
            transactionId = Kernel.Types.Id.Id <$> transactionId,
            createdAt = createdAt,
            updatedAt = updatedAt
          }

instance ToTType' Beam.RefundRequest Domain.Types.RefundRequest.RefundRequest where
  toTType' (Domain.Types.RefundRequest.RefundRequest {..}) = do
    Beam.RefundRequestT
      { Beam.approvedRefundedComponents = approvedRefundedComponents >>= Just . Data.Aeson.toJSON,
        Beam.code = code,
        Beam.currency = currency,
        Beam.currentDeadline = currentDeadline,
        Beam.currentPool = currentPool,
        Beam.deductFromDriver = deductFromDriver,
        Beam.description = description,
        Beam.evidenceS3Path = evidenceS3Path,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.orderId = Kernel.Types.Id.getId <$> orderId,
        Beam.personId = Kernel.Types.Id.getId personId,
        Beam.raisedById = raisedById,
        Beam.refundPurpose = refundPurpose,
        Beam.refundsAmount = refundsAmount,
        Beam.refundsId = Kernel.Types.Id.getId <$> refundsId,
        Beam.refundsTries = refundsTries,
        Beam.requestType = requestType,
        Beam.requestedAmount = requestedAmount,
        Beam.requestedRefundComponents = requestedRefundComponents >>= Just . Data.Aeson.toJSON,
        Beam.responseDescription = responseDescription,
        Beam.stage = stage,
        Beam.status = status,
        Beam.subjectId = subjectId,
        Beam.supportDetails = Data.Aeson.toJSON <$> supportDetails,
        Beam.transactionAmount = transactionAmount,
        Beam.transactionId = Kernel.Types.Id.getId <$> transactionId,
        Beam.createdAt = createdAt,
        Beam.updatedAt = updatedAt
      }
