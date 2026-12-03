{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.ShuttleSessionEvent where

import qualified Data.Time
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.ShuttleSessionEvent
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.ShuttleSessionEvent as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.ShuttleSessionEvent.ShuttleSessionEvent -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.ShuttleSessionEvent.ShuttleSessionEvent] -> m ()
createMany = traverse_ create

findAllByMerchantOperatingCityIdAndServiceDate ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  (Data.Time.Day -> m [Domain.Types.ShuttleSessionEvent.ShuttleSessionEvent])
findAllByMerchantOperatingCityIdAndServiceDate merchantOperatingCityId serviceDate = do
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId),
          Se.Is Beam.serviceDate $ Se.Eq serviceDate
        ]
    ]

findByPrimaryKey ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.ShuttleSessionEvent.ShuttleSessionEvent ->
  m (Maybe Domain.Types.ShuttleSessionEvent.ShuttleSessionEvent)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.ShuttleSessionEvent.ShuttleSessionEvent -> m ()
updateByPrimaryKey (Domain.Types.ShuttleSessionEvent.ShuttleSessionEvent {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.details details,
      Se.Set Beam.event event,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.plan plan,
      Se.Set Beam.serviceDate serviceDate,
      Se.Set Beam.session session,
      Se.Set Beam.summary summary,
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.ShuttleSessionEvent Domain.Types.ShuttleSessionEvent.ShuttleSessionEvent where
  fromTType' (Beam.ShuttleSessionEventT {..}) = do
    pure $
      Just
        Domain.Types.ShuttleSessionEvent.ShuttleSessionEvent
          { createdAt = createdAt,
            details = details,
            event = event,
            id = Kernel.Types.Id.Id id,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            plan = plan,
            serviceDate = serviceDate,
            session = session,
            summary = summary,
            updatedAt = updatedAt
          }

instance ToTType' Beam.ShuttleSessionEvent Domain.Types.ShuttleSessionEvent.ShuttleSessionEvent where
  toTType' (Domain.Types.ShuttleSessionEvent.ShuttleSessionEvent {..}) = do
    Beam.ShuttleSessionEventT
      { Beam.createdAt = createdAt,
        Beam.details = details,
        Beam.event = event,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.plan = plan,
        Beam.serviceDate = serviceDate,
        Beam.session = session,
        Beam.summary = summary,
        Beam.updatedAt = updatedAt
      }
