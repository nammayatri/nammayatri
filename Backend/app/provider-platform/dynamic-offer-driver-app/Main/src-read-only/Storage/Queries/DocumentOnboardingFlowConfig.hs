{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.DocumentOnboardingFlowConfig where

import qualified Domain.Types.DocumentOnboardingFlowConfig
import qualified Domain.Types.FleetOwnership
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.VehicleCategory
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.DocumentOnboardingFlowConfig as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.DocumentOnboardingFlowConfig.DocumentOnboardingFlowConfig -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.DocumentOnboardingFlowConfig.DocumentOnboardingFlowConfig] -> m ()
createMany = traverse_ create

findAllByMerchantOpCityId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe Int ->
  (Maybe Int -> (Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity -> m [Domain.Types.DocumentOnboardingFlowConfig.DocumentOnboardingFlowConfig]))
findAllByMerchantOpCityId limit offset merchantOperatingCityId = do findAllWithOptionsKV [Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId)] (Se.Asc Beam.order) limit offset

findByPrimaryKey ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  (Domain.Types.FleetOwnership.OnboardingType -> (Domain.Types.VehicleCategory.VehicleCategory -> m (Maybe Domain.Types.DocumentOnboardingFlowConfig.DocumentOnboardingFlowConfig)))
findByPrimaryKey merchantOperatingCityId onboardingType vehicleCategory = do
  findOneWithKV
    [ Se.And
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId),
          Se.Is Beam.onboardingType $ Se.Eq onboardingType,
          Se.Is Beam.vehicleCategory $ Se.Eq vehicleCategory
        ]
    ]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.DocumentOnboardingFlowConfig.DocumentOnboardingFlowConfig -> m ()
updateByPrimaryKey (Domain.Types.DocumentOnboardingFlowConfig.DocumentOnboardingFlowConfig {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.content content,
      Se.Set Beam.iconUrl iconUrl,
      Se.Set Beam.isHidden isHidden,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.order order,
      Se.Set Beam.title title,
      Se.Set Beam.updatedAt _now
    ]
    [ Se.And
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId),
          Se.Is Beam.onboardingType $ Se.Eq onboardingType,
          Se.Is Beam.vehicleCategory $ Se.Eq vehicleCategory
        ]
    ]

instance FromTType' Beam.DocumentOnboardingFlowConfig Domain.Types.DocumentOnboardingFlowConfig.DocumentOnboardingFlowConfig where
  fromTType' (Beam.DocumentOnboardingFlowConfigT {..}) = do
    pure $
      Just
        Domain.Types.DocumentOnboardingFlowConfig.DocumentOnboardingFlowConfig
          { content = content,
            iconUrl = iconUrl,
            isHidden = isHidden,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            onboardingType = onboardingType,
            order = order,
            title = title,
            vehicleCategory = vehicleCategory,
            createdAt = createdAt,
            updatedAt = updatedAt
          }

instance ToTType' Beam.DocumentOnboardingFlowConfig Domain.Types.DocumentOnboardingFlowConfig.DocumentOnboardingFlowConfig where
  toTType' (Domain.Types.DocumentOnboardingFlowConfig.DocumentOnboardingFlowConfig {..}) = do
    Beam.DocumentOnboardingFlowConfigT
      { Beam.content = content,
        Beam.iconUrl = iconUrl,
        Beam.isHidden = isHidden,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.onboardingType = onboardingType,
        Beam.order = order,
        Beam.title = title,
        Beam.vehicleCategory = vehicleCategory,
        Beam.createdAt = createdAt,
        Beam.updatedAt = updatedAt
      }
