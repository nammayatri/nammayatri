{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Safety.Storage.Queries.Sos where

import qualified IssueManagement.Domain.Types.MediaFile
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Safety.Domain.Types.Common
import qualified Safety.Domain.Types.Sos
import qualified Safety.Storage.Beam.Sos as Beam
import qualified Safety.Storage.BeamFlow
import qualified Sequelize as Se

create :: (Safety.Storage.BeamFlow.BeamFlow m r) => Safety.Domain.Types.Sos.Sos -> m ()
create = createWithKV

createMany :: (Safety.Storage.BeamFlow.BeamFlow m r) => [Safety.Domain.Types.Sos.Sos] -> m ()
createMany = traverse_ create

findActiveByPersonId ::
  (Safety.Storage.BeamFlow.BeamFlow m r) =>
  Maybe Int ->
  Maybe Int ->
  Kernel.Types.Id.Id Safety.Domain.Types.Common.Person ->
  [Safety.Domain.Types.Sos.SosStatus] ->
  m [Safety.Domain.Types.Sos.Sos]
findActiveByPersonId limit offset personId status = do
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is Beam.personId $ Se.Eq (Kernel.Types.Id.getId personId),
          Se.Is Beam.status $ Se.In status
        ]
    ]
    (Se.Desc Beam.createdAt)
    limit
    offset

findAllByIds :: (Safety.Storage.BeamFlow.BeamFlow m r) => [Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos] -> m [Safety.Domain.Types.Sos.Sos]
findAllByIds id = do findAllWithKV [Se.Is Beam.id $ Se.In (Kernel.Types.Id.getId <$> id)]

findByAdditionalTicketId :: (Safety.Storage.BeamFlow.BeamFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Text -> m (Maybe Safety.Domain.Types.Sos.Sos)
findByAdditionalTicketId additionalTicketId = do findOneWithKV [Se.Is Beam.additionalTicketId $ Se.Eq additionalTicketId]

findByExternalReferenceId :: (Safety.Storage.BeamFlow.BeamFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Text -> m (Maybe Safety.Domain.Types.Sos.Sos)
findByExternalReferenceId externalReferenceId = do findOneWithKV [Se.Is Beam.externalReferenceId $ Se.Eq externalReferenceId]

findById :: (Safety.Storage.BeamFlow.BeamFlow m r) => Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos -> m (Maybe Safety.Domain.Types.Sos.Sos)
findById id = do findOneWithKV [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findByPersonId :: (Safety.Storage.BeamFlow.BeamFlow m r) => Kernel.Types.Id.Id Safety.Domain.Types.Common.Person -> m [Safety.Domain.Types.Sos.Sos]
findByPersonId personId = do findAllWithKV [Se.Is Beam.personId $ Se.Eq (Kernel.Types.Id.getId personId)]

findByPersonIdAndStatus ::
  (Safety.Storage.BeamFlow.BeamFlow m r) =>
  Kernel.Types.Id.Id Safety.Domain.Types.Common.Person ->
  Safety.Domain.Types.Sos.SosStatus ->
  m (Maybe Safety.Domain.Types.Sos.Sos)
findByPersonIdAndStatus personId status = do findOneWithKV [Se.And [Se.Is Beam.personId $ Se.Eq (Kernel.Types.Id.getId personId), Se.Is Beam.status $ Se.Eq status]]

findByRideId :: (Safety.Storage.BeamFlow.BeamFlow m r) => Kernel.Prelude.Maybe (Kernel.Types.Id.Id Safety.Domain.Types.Common.Ride) -> m (Maybe Safety.Domain.Types.Sos.Sos)
findByRideId rideId = do findOneWithKV [Se.Is Beam.rideId $ Se.Eq (Kernel.Types.Id.getId <$> rideId)]

findByTicketId :: (Safety.Storage.BeamFlow.BeamFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Text -> m (Maybe Safety.Domain.Types.Sos.Sos)
findByTicketId ticketId = do findOneWithKV [Se.Is Beam.ticketId $ Se.Eq ticketId]

findPendingNonRideSosByPersonId ::
  (Safety.Storage.BeamFlow.BeamFlow m r) =>
  Kernel.Types.Id.Id Safety.Domain.Types.Common.Person ->
  Safety.Domain.Types.Sos.SosStatus ->
  Kernel.Prelude.Maybe Safety.Domain.Types.Sos.SosEntityType ->
  m (Maybe Safety.Domain.Types.Sos.Sos)
findPendingNonRideSosByPersonId personId status entityType = do
  findOneWithKV
    [ Se.And
        [ Se.Is Beam.personId $ Se.Eq (Kernel.Types.Id.getId personId),
          Se.Is Beam.status $ Se.Eq status,
          Se.Is Beam.entityType $ Se.Eq entityType
        ]
    ]

updateAdditionalTicketId :: (Safety.Storage.BeamFlow.BeamFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos -> m ()
updateAdditionalTicketId additionalTicketId id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.additionalTicketId additionalTicketId, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateEntityType :: (Safety.Storage.BeamFlow.BeamFlow m r) => Kernel.Prelude.Maybe Safety.Domain.Types.Sos.SosEntityType -> Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos -> m ()
updateEntityType entityType id = do _now <- getCurrentTime; updateOneWithKV [Se.Set Beam.entityType entityType, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateExternalReferenceId :: (Safety.Storage.BeamFlow.BeamFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos -> m ()
updateExternalReferenceId externalReferenceId id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.externalReferenceId externalReferenceId, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateExternalReferenceStatus ::
  (Safety.Storage.BeamFlow.BeamFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos ->
  m ()
updateExternalReferenceStatus externalReferenceStatus externalStatusHistory id = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.externalReferenceStatus externalReferenceStatus,
      Se.Set Beam.externalStatusHistory externalStatusHistory,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateMediaFiles :: (Safety.Storage.BeamFlow.BeamFlow m r) => [Kernel.Types.Id.Id IssueManagement.Domain.Types.MediaFile.MediaFile] -> Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos -> m ()
updateMediaFiles mediaFiles id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.mediaFiles (Kernel.Prelude.Just (Kernel.Types.Id.getId <$> mediaFiles)), Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateRequesterId :: (Safety.Storage.BeamFlow.BeamFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos -> m ()
updateRequesterId requesterId id = do _now <- getCurrentTime; updateOneWithKV [Se.Set Beam.requesterId requesterId, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateRideAndState ::
  (Safety.Storage.BeamFlow.BeamFlow m r) =>
  Kernel.Prelude.Maybe Safety.Domain.Types.Sos.SosEntityType ->
  Kernel.Prelude.Maybe (Kernel.Types.Id.Id Safety.Domain.Types.Common.Ride) ->
  Kernel.Prelude.Maybe Safety.Domain.Types.Sos.SosState ->
  Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos ->
  m ()
updateRideAndState entityType rideId sosState id = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.entityType entityType,
      Se.Set Beam.rideId (Kernel.Types.Id.getId <$> rideId),
      Se.Set Beam.sosState sosState,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateState :: (Safety.Storage.BeamFlow.BeamFlow m r) => Kernel.Prelude.Maybe Safety.Domain.Types.Sos.SosState -> Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos -> m ()
updateState sosState id = do _now <- getCurrentTime; updateOneWithKV [Se.Set Beam.sosState sosState, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateStatus :: (Safety.Storage.BeamFlow.BeamFlow m r) => Safety.Domain.Types.Sos.SosStatus -> Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos -> m ()
updateStatus status id = do _now <- getCurrentTime; updateOneWithKV [Se.Set Beam.status status, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateStatusAndState ::
  (Safety.Storage.BeamFlow.BeamFlow m r) =>
  Safety.Domain.Types.Sos.SosStatus ->
  Kernel.Prelude.Maybe Safety.Domain.Types.Sos.SosState ->
  Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos ->
  m ()
updateStatusAndState status sosState id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.status status, Se.Set Beam.sosState sosState, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateTicketId :: (Safety.Storage.BeamFlow.BeamFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos -> m ()
updateTicketId ticketId id = do _now <- getCurrentTime; updateOneWithKV [Se.Set Beam.ticketId ticketId, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateTracking ::
  (Safety.Storage.BeamFlow.BeamFlow m r) =>
  Kernel.Prelude.Maybe Safety.Domain.Types.Sos.SosState ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos ->
  m ()
updateTracking sosState trackingExpiresAt ticketId id = do
  _now <- getCurrentTime
  updateOneWithKV
    [ Se.Set Beam.sosState sosState,
      Se.Set Beam.trackingExpiresAt trackingExpiresAt,
      Se.Set Beam.ticketId ticketId,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateTrackingExpiresAt :: (Safety.Storage.BeamFlow.BeamFlow m r) => Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos -> m ()
updateTrackingExpiresAt trackingExpiresAt id = do
  _now <- getCurrentTime
  updateOneWithKV [Se.Set Beam.trackingExpiresAt trackingExpiresAt, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findByPrimaryKey :: (Safety.Storage.BeamFlow.BeamFlow m r) => Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos -> m (Maybe Safety.Domain.Types.Sos.Sos)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (Safety.Storage.BeamFlow.BeamFlow m r) => Safety.Domain.Types.Sos.Sos -> m ()
updateByPrimaryKey (Safety.Domain.Types.Sos.Sos {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.additionalTicketId additionalTicketId,
      Se.Set Beam.entityType entityType,
      Se.Set Beam.externalReferenceId externalReferenceId,
      Se.Set Beam.externalReferenceStatus externalReferenceStatus,
      Se.Set Beam.externalStatusHistory externalStatusHistory,
      Se.Set Beam.flow flow,
      Se.Set Beam.mediaFiles (Kernel.Prelude.Just (Kernel.Types.Id.getId <$> mediaFiles)),
      Se.Set Beam.merchantId (Kernel.Types.Id.getId <$> merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId <$> merchantOperatingCityId),
      Se.Set Beam.personId (Kernel.Types.Id.getId personId),
      Se.Set Beam.requesterId requesterId,
      Se.Set Beam.rideId (Kernel.Types.Id.getId <$> rideId),
      Se.Set Beam.sosState sosState,
      Se.Set Beam.status status,
      Se.Set Beam.ticketId ticketId,
      Se.Set Beam.trackingExpiresAt trackingExpiresAt,
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.Sos Safety.Domain.Types.Sos.Sos where
  fromTType' (Beam.SosT {..}) = do
    pure $
      Just
        Safety.Domain.Types.Sos.Sos
          { additionalTicketId = additionalTicketId,
            createdAt = createdAt,
            entityType = entityType,
            externalReferenceId = externalReferenceId,
            externalReferenceStatus = externalReferenceStatus,
            externalStatusHistory = externalStatusHistory,
            flow = flow,
            id = Kernel.Types.Id.Id id,
            mediaFiles = Kernel.Types.Id.Id <$> Kernel.Prelude.fromMaybe [] mediaFiles,
            merchantId = Kernel.Types.Id.Id <$> merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id <$> merchantOperatingCityId,
            personId = Kernel.Types.Id.Id personId,
            requesterId = requesterId,
            rideId = Kernel.Types.Id.Id <$> rideId,
            sosState = sosState,
            status = status,
            ticketId = ticketId,
            trackingExpiresAt = trackingExpiresAt,
            updatedAt = updatedAt
          }

instance ToTType' Beam.Sos Safety.Domain.Types.Sos.Sos where
  toTType' (Safety.Domain.Types.Sos.Sos {..}) = do
    Beam.SosT
      { Beam.additionalTicketId = additionalTicketId,
        Beam.createdAt = createdAt,
        Beam.entityType = entityType,
        Beam.externalReferenceId = externalReferenceId,
        Beam.externalReferenceStatus = externalReferenceStatus,
        Beam.externalStatusHistory = externalStatusHistory,
        Beam.flow = flow,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.mediaFiles = Kernel.Prelude.Just (Kernel.Types.Id.getId <$> mediaFiles),
        Beam.merchantId = Kernel.Types.Id.getId <$> merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId <$> merchantOperatingCityId,
        Beam.personId = Kernel.Types.Id.getId personId,
        Beam.requesterId = requesterId,
        Beam.rideId = Kernel.Types.Id.getId <$> rideId,
        Beam.sosState = sosState,
        Beam.status = status,
        Beam.ticketId = ticketId,
        Beam.trackingExpiresAt = trackingExpiresAt,
        Beam.updatedAt = updatedAt
      }
