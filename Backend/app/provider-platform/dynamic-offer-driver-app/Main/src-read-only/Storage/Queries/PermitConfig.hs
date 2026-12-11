{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.PermitConfig where

import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.PermitConfig
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Kernel.Utils.JSON
import qualified Sequelize as Se
import qualified SharedLogic.Permit.Types
import qualified Storage.Beam.PermitConfig as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.PermitConfig.PermitConfig -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.PermitConfig.PermitConfig] -> m ()
createMany = traverse_ create

findByMerchantOpCityIdAndPermitType ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  (SharedLogic.Permit.Types.PermitType -> m (Maybe Domain.Types.PermitConfig.PermitConfig))
findByMerchantOpCityIdAndPermitType merchantOperatingCityId permitType = do
  findOneWithKV
    [ Se.And
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId),
          Se.Is Beam.permitType $ Se.Eq permitType
        ]
    ]

findByPrimaryKey ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  (SharedLogic.Permit.Types.PermitType -> m (Maybe Domain.Types.PermitConfig.PermitConfig))
findByPrimaryKey merchantOperatingCityId permitType = do
  findOneWithKV
    [ Se.And
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId),
          Se.Is Beam.permitType $ Se.Eq permitType
        ]
    ]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.PermitConfig.PermitConfig -> m ()
updateByPrimaryKey (Domain.Types.PermitConfig.PermitConfig {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.emergencyContacts (Kernel.Prelude.toJSON emergencyContacts),
      Se.Set Beam.enabled enabled,
      Se.Set Beam.maxResubmissions maxResubmissions,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.recordEvents recordEvents,
      Se.Set Beam.referencePrefix referencePrefix,
      Se.Set Beam.rejectionReasons rejectionReasons,
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId), Se.Is Beam.permitType $ Se.Eq permitType]]

instance FromTType' Beam.PermitConfig Domain.Types.PermitConfig.PermitConfig where
  fromTType' (Beam.PermitConfigT {..}) = do
    pure $
      Just
        Domain.Types.PermitConfig.PermitConfig
          { createdAt = createdAt,
            emergencyContacts = fromMaybe [] (Kernel.Utils.JSON.valueToMaybe emergencyContacts),
            enabled = enabled,
            maxResubmissions = maxResubmissions,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            permitType = permitType,
            recordEvents = recordEvents,
            referencePrefix = referencePrefix,
            rejectionReasons = rejectionReasons,
            updatedAt = updatedAt
          }

instance ToTType' Beam.PermitConfig Domain.Types.PermitConfig.PermitConfig where
  toTType' (Domain.Types.PermitConfig.PermitConfig {..}) = do
    Beam.PermitConfigT
      { Beam.createdAt = createdAt,
        Beam.emergencyContacts = Kernel.Prelude.toJSON emergencyContacts,
        Beam.enabled = enabled,
        Beam.maxResubmissions = maxResubmissions,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.permitType = permitType,
        Beam.recordEvents = recordEvents,
        Beam.referencePrefix = referencePrefix,
        Beam.rejectionReasons = rejectionReasons,
        Beam.updatedAt = updatedAt
      }
