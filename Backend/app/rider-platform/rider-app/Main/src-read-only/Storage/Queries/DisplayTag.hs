{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.DisplayTag where

import qualified Data.Aeson
import qualified Domain.Types.DisplayTag
import qualified Domain.Types.MerchantOperatingCity
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Kernel.Utils.JSON
import qualified Sequelize as Se
import qualified Storage.Beam.DisplayTag as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.DisplayTag.DisplayTag -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.DisplayTag.DisplayTag] -> m ()
createMany = traverse_ create

deleteById :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.DisplayTag.DisplayTag -> m ()
deleteById id = do deleteWithKV [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findAllByMerchantOperatingCityIdAndEntityType ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  (Domain.Types.DisplayTag.DisplayTagEntityType -> m [Domain.Types.DisplayTag.DisplayTag])
findAllByMerchantOperatingCityIdAndEntityType merchantOperatingCityId entityType = do
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId),
          Se.Is Beam.entityType $ Se.Eq entityType
        ]
    ]

findByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.DisplayTag.DisplayTag -> m (Maybe Domain.Types.DisplayTag.DisplayTag)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.DisplayTag.DisplayTag -> m ()
updateByPrimaryKey (Domain.Types.DisplayTag.DisplayTag {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.entityType entityType,
      Se.Set Beam.labels ((Data.Aeson.toJSON <$> labels)),
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.properties ((Data.Aeson.toJSON <$> properties)),
      Se.Set Beam.tag tag,
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.DisplayTag Domain.Types.DisplayTag.DisplayTag where
  fromTType' (Beam.DisplayTagT {..}) = do
    pure $
      Just
        Domain.Types.DisplayTag.DisplayTag
          { entityType = entityType,
            id = Kernel.Types.Id.Id id,
            labels = (labels >>= Kernel.Utils.JSON.valueToMaybe),
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            properties = (properties >>= Kernel.Utils.JSON.valueToMaybe),
            tag = tag,
            createdAt = createdAt,
            updatedAt = updatedAt
          }

instance ToTType' Beam.DisplayTag Domain.Types.DisplayTag.DisplayTag where
  toTType' (Domain.Types.DisplayTag.DisplayTag {..}) = do
    Beam.DisplayTagT
      { Beam.entityType = entityType,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.labels = (Data.Aeson.toJSON <$> labels),
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.properties = (Data.Aeson.toJSON <$> properties),
        Beam.tag = tag,
        Beam.createdAt = createdAt,
        Beam.updatedAt = updatedAt
      }
