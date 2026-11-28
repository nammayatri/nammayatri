{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Lib.Permit.Storage.Queries.PermitConfig where

import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Kernel.Utils.JSON
import qualified Lib.Permit.Domain.Types.Common
import qualified Lib.Permit.Domain.Types.PermitConfig
import qualified Lib.Permit.Storage.Beam.BeamFlow
import qualified Lib.Permit.Storage.Beam.PermitConfig as Beam
import qualified Lib.Permit.Types
import qualified Sequelize as Se

create :: (Lib.Permit.Storage.Beam.BeamFlow.BeamFlow m r) => Lib.Permit.Domain.Types.PermitConfig.PermitConfig -> m ()
create = createWithKV

createMany :: (Lib.Permit.Storage.Beam.BeamFlow.BeamFlow m r) => [Lib.Permit.Domain.Types.PermitConfig.PermitConfig] -> m ()
createMany = traverse_ create

findAllByMerchantOpCityId ::
  (Lib.Permit.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Kernel.Types.Id.Id Lib.Permit.Domain.Types.Common.MerchantOperatingCity ->
  m [Lib.Permit.Domain.Types.PermitConfig.PermitConfig]
findAllByMerchantOpCityId merchantOperatingCityId = do findAllWithKV [Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId)]

findByMerchantOpCityIdAndPermitType ::
  (Lib.Permit.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Kernel.Types.Id.Id Lib.Permit.Domain.Types.Common.MerchantOperatingCity ->
  (Lib.Permit.Types.PermitType -> m (Maybe Lib.Permit.Domain.Types.PermitConfig.PermitConfig))
findByMerchantOpCityIdAndPermitType merchantOperatingCityId permitType = do
  findOneWithKV
    [ Se.And
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId),
          Se.Is Beam.permitType $ Se.Eq permitType
        ]
    ]

findByPrimaryKey ::
  (Lib.Permit.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Kernel.Types.Id.Id Lib.Permit.Domain.Types.Common.MerchantOperatingCity ->
  (Lib.Permit.Types.PermitType -> m (Maybe Lib.Permit.Domain.Types.PermitConfig.PermitConfig))
findByPrimaryKey merchantOperatingCityId permitType = do
  findOneWithKV
    [ Se.And
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId),
          Se.Is Beam.permitType $ Se.Eq permitType
        ]
    ]

updateByPrimaryKey :: (Lib.Permit.Storage.Beam.BeamFlow.BeamFlow m r) => Lib.Permit.Domain.Types.PermitConfig.PermitConfig -> m ()
updateByPrimaryKey (Lib.Permit.Domain.Types.PermitConfig.PermitConfig {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.emergencyContacts (Kernel.Prelude.toJSON emergencyContacts),
      Se.Set Beam.enabled enabled,
      Se.Set Beam.maxResubmissions maxResubmissions,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.referencePrefix referencePrefix,
      Se.Set Beam.rejectionReasons rejectionReasons,
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId), Se.Is Beam.permitType $ Se.Eq permitType]]

instance FromTType' Beam.PermitConfig Lib.Permit.Domain.Types.PermitConfig.PermitConfig where
  fromTType' (Beam.PermitConfigT {..}) = do
    pure $
      Just
        Lib.Permit.Domain.Types.PermitConfig.PermitConfig
          { createdAt = createdAt,
            emergencyContacts = fromMaybe [] (Kernel.Utils.JSON.valueToMaybe emergencyContacts),
            enabled = enabled,
            maxResubmissions = maxResubmissions,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            permitType = permitType,
            referencePrefix = referencePrefix,
            rejectionReasons = rejectionReasons,
            updatedAt = updatedAt
          }

instance ToTType' Beam.PermitConfig Lib.Permit.Domain.Types.PermitConfig.PermitConfig where
  toTType' (Lib.Permit.Domain.Types.PermitConfig.PermitConfig {..}) = do
    Beam.PermitConfigT
      { Beam.createdAt = createdAt,
        Beam.emergencyContacts = Kernel.Prelude.toJSON emergencyContacts,
        Beam.enabled = enabled,
        Beam.maxResubmissions = maxResubmissions,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.permitType = permitType,
        Beam.referencePrefix = referencePrefix,
        Beam.rejectionReasons = rejectionReasons,
        Beam.updatedAt = updatedAt
      }
