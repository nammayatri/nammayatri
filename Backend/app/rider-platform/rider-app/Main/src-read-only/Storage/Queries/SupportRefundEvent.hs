{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.SupportRefundEvent where

import qualified Domain.Types.RefundRequest
import qualified Domain.Types.SupportRefundEvent
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.SupportRefundEvent as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.SupportRefundEvent.SupportRefundEvent -> m ()
create = createWithKV

findAllByActorIdAndRequestIds ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  [Kernel.Types.Id.Id Domain.Types.RefundRequest.RefundRequest] ->
  m [Domain.Types.SupportRefundEvent.SupportRefundEvent]
findAllByActorIdAndRequestIds actorId requestId = do findAllWithKV [Se.And [Se.Is Beam.actorId $ Se.Eq actorId, Se.Is Beam.requestId $ Se.In (Kernel.Types.Id.getId <$> requestId)]]

findAllByRequestId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.RefundRequest.RefundRequest -> m [Domain.Types.SupportRefundEvent.SupportRefundEvent]
findAllByRequestId requestId = do findAllWithKV [Se.Is Beam.requestId $ Se.Eq (Kernel.Types.Id.getId requestId)]

instance FromTType' Beam.SupportRefundEvent Domain.Types.SupportRefundEvent.SupportRefundEvent where
  fromTType' (Beam.SupportRefundEventT {..}) = do
    pure $
      Just
        Domain.Types.SupportRefundEvent.SupportRefundEvent
          { actorId = actorId,
            actorName = actorName,
            band = band,
            cumulativeAmount = cumulativeAmount,
            deadline = deadline,
            decisionReason = decisionReason,
            eventType = eventType,
            holdOn = holdOn,
            id = Kernel.Types.Id.Id id,
            linkedRequestId = Kernel.Types.Id.Id <$> linkedRequestId,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            pool = pool,
            requestId = Kernel.Types.Id.Id requestId,
            stepNo = stepNo,
            utr = utr,
            createdAt = createdAt,
            updatedAt = updatedAt
          }

instance ToTType' Beam.SupportRefundEvent Domain.Types.SupportRefundEvent.SupportRefundEvent where
  toTType' (Domain.Types.SupportRefundEvent.SupportRefundEvent {..}) = do
    Beam.SupportRefundEventT
      { Beam.actorId = actorId,
        Beam.actorName = actorName,
        Beam.band = band,
        Beam.cumulativeAmount = cumulativeAmount,
        Beam.deadline = deadline,
        Beam.decisionReason = decisionReason,
        Beam.eventType = eventType,
        Beam.holdOn = holdOn,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.linkedRequestId = Kernel.Types.Id.getId <$> linkedRequestId,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.pool = pool,
        Beam.requestId = Kernel.Types.Id.getId requestId,
        Beam.stepNo = stepNo,
        Beam.utr = utr,
        Beam.createdAt = createdAt,
        Beam.updatedAt = updatedAt
      }
