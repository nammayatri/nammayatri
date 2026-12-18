{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.SupportRefundEvent where

import qualified Domain.Types.SupportRefundEvent
import qualified Domain.Types.SupportRefundRequest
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

findAllByActorId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Text -> m [Domain.Types.SupportRefundEvent.SupportRefundEvent]
findAllByActorId actorId = do findAllWithKV [Se.Is Beam.actorId $ Se.Eq actorId]

findAllByRequestId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.SupportRefundRequest.SupportRefundRequest -> m [Domain.Types.SupportRefundEvent.SupportRefundEvent]
findAllByRequestId requestId = do findAllWithKV [Se.Is Beam.requestId $ Se.Eq (Kernel.Types.Id.getId requestId)]

instance FromTType' Beam.SupportRefundEvent Domain.Types.SupportRefundEvent.SupportRefundEvent where
  fromTType' (Beam.SupportRefundEventT {..}) = do
    pure $
      Just
        Domain.Types.SupportRefundEvent.SupportRefundEvent
          { actorId = actorId,
            actorName = actorName,
            deadline = deadline,
            decisionReason = decisionReason,
            details = details,
            escalatedFromPool = escalatedFromPool,
            eventType = eventType,
            id = Kernel.Types.Id.Id id,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            pool = pool,
            requestId = Kernel.Types.Id.Id requestId,
            stepNo = stepNo,
            createdAt = createdAt,
            updatedAt = updatedAt
          }

instance ToTType' Beam.SupportRefundEvent Domain.Types.SupportRefundEvent.SupportRefundEvent where
  toTType' (Domain.Types.SupportRefundEvent.SupportRefundEvent {..}) = do
    Beam.SupportRefundEventT
      { Beam.actorId = actorId,
        Beam.actorName = actorName,
        Beam.deadline = deadline,
        Beam.decisionReason = decisionReason,
        Beam.details = details,
        Beam.escalatedFromPool = escalatedFromPool,
        Beam.eventType = eventType,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.pool = pool,
        Beam.requestId = Kernel.Types.Id.getId requestId,
        Beam.stepNo = stepNo,
        Beam.createdAt = createdAt,
        Beam.updatedAt = updatedAt
      }
