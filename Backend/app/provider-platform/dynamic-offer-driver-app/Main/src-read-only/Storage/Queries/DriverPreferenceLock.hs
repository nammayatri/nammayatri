{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.DriverPreferenceLock where

import qualified Data.Aeson
import qualified Domain.Types.DriverPreferenceLock
import qualified Domain.Types.DriverPreferencePolicy
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.DriverPreferenceLock as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.DriverPreferenceLock.DriverPreferenceLock -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.DriverPreferenceLock.DriverPreferenceLock] -> m ()
createMany = traverse_ create

findAllByLockerIds :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Kernel.Prelude.Text] -> m [Domain.Types.DriverPreferenceLock.DriverPreferenceLock]
findAllByLockerIds lockerId = do findAllWithKV [Se.Is Beam.lockerId $ Se.In lockerId]

findByLockerTypeAndLockerId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Domain.Types.DriverPreferenceLock.LockerType ->
  Kernel.Prelude.Text ->
  m (Maybe Domain.Types.DriverPreferenceLock.DriverPreferenceLock)
findByLockerTypeAndLockerId lockerType lockerId = do findOneWithKV [Se.And [Se.Is Beam.lockerType $ Se.Eq lockerType, Se.Is Beam.lockerId $ Se.Eq lockerId]]

findByPrimaryKey ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.DriverPreferenceLock.DriverPreferenceLock ->
  m (Maybe Domain.Types.DriverPreferenceLock.DriverPreferenceLock)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.DriverPreferenceLock.DriverPreferenceLock -> m ()
updateByPrimaryKey (Domain.Types.DriverPreferenceLock.DriverPreferenceLock {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.lockerId lockerId,
      Se.Set Beam.lockerType lockerType,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.policy (Data.Aeson.toJSON policy),
      Se.Set Beam.priority priority,
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.DriverPreferenceLock Domain.Types.DriverPreferenceLock.DriverPreferenceLock where
  fromTType' (Beam.DriverPreferenceLockT {..}) = do
    pure $
      Just
        Domain.Types.DriverPreferenceLock.DriverPreferenceLock
          { id = Kernel.Types.Id.Id id,
            lockerId = lockerId,
            lockerType = lockerType,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            policy = Kernel.Prelude.fromMaybe (Domain.Types.DriverPreferencePolicy.PreferencePolicy [] []) (Domain.Types.DriverPreferencePolicy.decodeStoredPolicy policy),
            priority = priority,
            createdAt = createdAt,
            updatedAt = updatedAt
          }

instance ToTType' Beam.DriverPreferenceLock Domain.Types.DriverPreferenceLock.DriverPreferenceLock where
  toTType' (Domain.Types.DriverPreferenceLock.DriverPreferenceLock {..}) = do
    Beam.DriverPreferenceLockT
      { Beam.id = Kernel.Types.Id.getId id,
        Beam.lockerId = lockerId,
        Beam.lockerType = lockerType,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.policy = Data.Aeson.toJSON policy,
        Beam.priority = priority,
        Beam.createdAt = createdAt,
        Beam.updatedAt = updatedAt
      }
