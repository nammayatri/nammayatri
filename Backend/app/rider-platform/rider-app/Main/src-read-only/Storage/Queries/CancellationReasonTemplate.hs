{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.CancellationReasonTemplate where

import qualified Data.Aeson
import qualified Domain.Types.CancellationReasonTemplate
import qualified Domain.Types.MerchantOperatingCity
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Kernel.Utils.JSON
import qualified Sequelize as Se
import qualified Storage.Beam.CancellationReasonTemplate as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.CancellationReasonTemplate.CancellationReasonTemplate -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.CancellationReasonTemplate.CancellationReasonTemplate] -> m ()
createMany = traverse_ create

findAllByMerchantOperatingCityId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  m [Domain.Types.CancellationReasonTemplate.CancellationReasonTemplate]
findAllByMerchantOperatingCityId merchantOperatingCityId = do findAllWithKV [Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId)]

findByPrimaryKey ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.CancellationReasonTemplate.CancellationReasonTemplate ->
  m (Maybe Domain.Types.CancellationReasonTemplate.CancellationReasonTemplate)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.CancellationReasonTemplate.CancellationReasonTemplate -> m ()
updateByPrimaryKey (Domain.Types.CancellationReasonTemplate.CancellationReasonTemplate {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.reasons (Data.Aeson.toJSON reasons),
      Se.Set Beam.vehicleServiceTier vehicleServiceTier,
      Se.Set Beam.createdAt createdAt,
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.CancellationReasonTemplate Domain.Types.CancellationReasonTemplate.CancellationReasonTemplate where
  fromTType' (Beam.CancellationReasonTemplateT {..}) = do
    pure $
      Just
        Domain.Types.CancellationReasonTemplate.CancellationReasonTemplate
          { id = Kernel.Types.Id.Id id,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            reasons = Kernel.Prelude.fromMaybe [] (Kernel.Utils.JSON.valueToMaybe reasons),
            vehicleServiceTier = vehicleServiceTier,
            createdAt = createdAt,
            updatedAt = updatedAt
          }

instance ToTType' Beam.CancellationReasonTemplate Domain.Types.CancellationReasonTemplate.CancellationReasonTemplate where
  toTType' (Domain.Types.CancellationReasonTemplate.CancellationReasonTemplate {..}) = do
    Beam.CancellationReasonTemplateT
      { Beam.id = Kernel.Types.Id.getId id,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.reasons = Data.Aeson.toJSON reasons,
        Beam.vehicleServiceTier = vehicleServiceTier,
        Beam.createdAt = createdAt,
        Beam.updatedAt = updatedAt
      }
