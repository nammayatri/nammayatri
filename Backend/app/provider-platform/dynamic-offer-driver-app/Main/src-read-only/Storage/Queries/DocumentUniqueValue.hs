{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.DocumentUniqueValue where

import qualified Domain.Types.DocumentUniqueValue
import Kernel.Beam.Functions
import Kernel.External.Encryption
import qualified Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.DocumentUniqueValue as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.DocumentUniqueValue.DocumentUniqueValue -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.DocumentUniqueValue.DocumentUniqueValue] -> m ()
createMany = traverse_ create

deleteById :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.DocumentUniqueValue.DocumentUniqueValue -> m ()
deleteById id = do deleteWithKV [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findAllByOwnerId :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Prelude.Text -> m [Domain.Types.DocumentUniqueValue.DocumentUniqueValue]
findAllByOwnerId ownerId = do findAllWithKV [Se.Is Beam.ownerId $ Se.Eq ownerId]

findAllByValueHash :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.External.Encryption.DbHash -> m [Domain.Types.DocumentUniqueValue.DocumentUniqueValue]
findAllByValueHash valueHash = do findAllWithKV [Se.Is Beam.valueHash $ Se.Eq valueHash]

findByPrimaryKey ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.DocumentUniqueValue.DocumentUniqueValue ->
  m (Maybe Domain.Types.DocumentUniqueValue.DocumentUniqueValue)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.DocumentUniqueValue.DocumentUniqueValue -> m ()
updateByPrimaryKey (Domain.Types.DocumentUniqueValue.DocumentUniqueValue {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.documentType documentType,
      Se.Set Beam.fieldKey fieldKey,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.ownerId ownerId,
      Se.Set Beam.valueHash valueHash,
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.DocumentUniqueValue Domain.Types.DocumentUniqueValue.DocumentUniqueValue where
  fromTType' (Beam.DocumentUniqueValueT {..}) = do
    pure $
      Just
        Domain.Types.DocumentUniqueValue.DocumentUniqueValue
          { documentType = documentType,
            fieldKey = fieldKey,
            id = Kernel.Types.Id.Id id,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            ownerId = ownerId,
            valueHash = valueHash,
            createdAt = createdAt,
            updatedAt = updatedAt
          }

instance ToTType' Beam.DocumentUniqueValue Domain.Types.DocumentUniqueValue.DocumentUniqueValue where
  toTType' (Domain.Types.DocumentUniqueValue.DocumentUniqueValue {..}) = do
    Beam.DocumentUniqueValueT
      { Beam.documentType = documentType,
        Beam.fieldKey = fieldKey,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.ownerId = ownerId,
        Beam.valueHash = valueHash,
        Beam.createdAt = createdAt,
        Beam.updatedAt = updatedAt
      }
