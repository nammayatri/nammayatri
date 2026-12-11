{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.ApplicationEvent where

import qualified Domain.Types.ApplicationEvent
import qualified Domain.Types.ReviewRequest
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.ApplicationEvent as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.ApplicationEvent.ApplicationEvent -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.ApplicationEvent.ApplicationEvent] -> m ()
createMany = traverse_ create

findAllByEntityTypeAndEntityId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe Int ->
  (Maybe Int -> (Domain.Types.ReviewRequest.EntityType -> (Kernel.Prelude.Text -> m [Domain.Types.ApplicationEvent.ApplicationEvent])))
findAllByEntityTypeAndEntityId limit offset entityType entityId = do
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is Beam.entityType $ Se.Eq entityType,
          Se.Is Beam.entityId $ Se.Eq entityId
        ]
    ]
    (Se.Asc Beam.createdAt)
    limit
    offset

findByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.ApplicationEvent.ApplicationEvent -> m (Maybe Domain.Types.ApplicationEvent.ApplicationEvent)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.ApplicationEvent.ApplicationEvent -> m ()
updateByPrimaryKey (Domain.Types.ApplicationEvent.ApplicationEvent {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.actorId actorId,
      Se.Set Beam.actorName actorName,
      Se.Set Beam.actorType actorType,
      Se.Set Beam.entityId entityId,
      Se.Set Beam.entityType entityType,
      Se.Set Beam.eventType eventType,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.reason reason,
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.ApplicationEvent Domain.Types.ApplicationEvent.ApplicationEvent where
  fromTType' (Beam.ApplicationEventT {..}) = do
    pure $
      Just
        Domain.Types.ApplicationEvent.ApplicationEvent
          { actorId = actorId,
            actorName = actorName,
            actorType = actorType,
            createdAt = createdAt,
            entityId = entityId,
            entityType = entityType,
            eventType = eventType,
            id = Kernel.Types.Id.Id id,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            reason = reason,
            updatedAt = updatedAt
          }

instance ToTType' Beam.ApplicationEvent Domain.Types.ApplicationEvent.ApplicationEvent where
  toTType' (Domain.Types.ApplicationEvent.ApplicationEvent {..}) = do
    Beam.ApplicationEventT
      { Beam.actorId = actorId,
        Beam.actorName = actorName,
        Beam.actorType = actorType,
        Beam.createdAt = createdAt,
        Beam.entityId = entityId,
        Beam.entityType = entityType,
        Beam.eventType = eventType,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.reason = reason,
        Beam.updatedAt = updatedAt
      }
