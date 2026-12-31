{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.RideEditChargeConfig where

import qualified Data.Aeson
import qualified Domain.Types.BookingUpdateRequest
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.RideEditChargeConfig
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Kernel.Utils.JSON
import qualified Sequelize as Se
import qualified Storage.Beam.RideEditChargeConfig as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.RideEditChargeConfig.RideEditChargeConfig -> m ()
create = createWithKV

findAllByMerchantOperatingCityId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  m [Domain.Types.RideEditChargeConfig.RideEditChargeConfig]
findAllByMerchantOperatingCityId merchantOperatingCityId = do findAllWithDb [Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId)]

findByPrimaryKey ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.RideEditChargeConfig.RideEditChargeConfig ->
  m (Maybe Domain.Types.RideEditChargeConfig.RideEditChargeConfig)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.RideEditChargeConfig.RideEditChargeConfig -> m ()
updateByPrimaryKey (Domain.Types.RideEditChargeConfig.RideEditChargeConfig {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.acUpgradeCharge (Data.Aeson.toJSON <$> acUpgradeCharge),
      Se.Set Beam.changeTypes (Just $ Data.Aeson.toJSON changeTypes),
      Se.Set Beam.enabled enabled,
      Se.Set Beam.maxCharge maxCharge,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.slabs (Just $ Data.Aeson.toJSON slabs),
      Se.Set Beam.updatedAt _now,
      Se.Set Beam.vehicleServiceTier vehicleServiceTier
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.RideEditChargeConfig Domain.Types.RideEditChargeConfig.RideEditChargeConfig where
  fromTType' (Beam.RideEditChargeConfigT {..}) = do
    pure $
      Just
        Domain.Types.RideEditChargeConfig.RideEditChargeConfig
          { acUpgradeCharge = Kernel.Utils.JSON.valueToMaybe =<< acUpgradeCharge,
            changeTypes = fromMaybe [Domain.Types.BookingUpdateRequest.STOPS] (Kernel.Utils.JSON.valueToMaybe =<< changeTypes),
            createdAt = createdAt,
            enabled = enabled,
            id = Kernel.Types.Id.Id id,
            maxCharge = maxCharge,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            slabs = fromMaybe [] (Kernel.Utils.JSON.valueToMaybe =<< slabs),
            updatedAt = updatedAt,
            vehicleServiceTier = vehicleServiceTier
          }

instance ToTType' Beam.RideEditChargeConfig Domain.Types.RideEditChargeConfig.RideEditChargeConfig where
  toTType' (Domain.Types.RideEditChargeConfig.RideEditChargeConfig {..}) = do
    Beam.RideEditChargeConfigT
      { Beam.acUpgradeCharge = Data.Aeson.toJSON <$> acUpgradeCharge,
        Beam.changeTypes = Just $ Data.Aeson.toJSON changeTypes,
        Beam.createdAt = createdAt,
        Beam.enabled = enabled,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.maxCharge = maxCharge,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.slabs = Just $ Data.Aeson.toJSON slabs,
        Beam.updatedAt = updatedAt,
        Beam.vehicleServiceTier = vehicleServiceTier
      }
