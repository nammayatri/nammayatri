{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.PermitRule where

import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.PermitRule
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified SharedLogic.Permit.Types
import qualified Storage.Beam.PermitRule as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.PermitRule.PermitRule -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.PermitRule.PermitRule] -> m ()
createMany = traverse_ create

findAllByMerchantOpCityIdAndPermitType ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  (SharedLogic.Permit.Types.PermitType -> m [Domain.Types.PermitRule.PermitRule])
findAllByMerchantOpCityIdAndPermitType merchantOperatingCityId permitType = do
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId),
          Se.Is Beam.permitType $ Se.Eq permitType
        ]
    ]

findByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.PermitRule.PermitRule -> m (Maybe Domain.Types.PermitRule.PermitRule)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.PermitRule.PermitRule -> m ()
updateByPrimaryKey (Domain.Types.PermitRule.PermitRule {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.clause clause,
      Se.Set Beam.code code,
      Se.Set Beam.conditions conditions,
      Se.Set Beam.enabled enabled,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.outcome outcome,
      Se.Set Beam.outcomeValue outcomeValue,
      Se.Set Beam.permitType permitType,
      Se.Set Beam.priority priority,
      Se.Set Beam.stages stages,
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.PermitRule Domain.Types.PermitRule.PermitRule where
  fromTType' (Beam.PermitRuleT {..}) = do
    pure $
      Just
        Domain.Types.PermitRule.PermitRule
          { clause = clause,
            code = code,
            conditions = conditions,
            createdAt = createdAt,
            enabled = enabled,
            id = Kernel.Types.Id.Id id,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            outcome = outcome,
            outcomeValue = outcomeValue,
            permitType = permitType,
            priority = priority,
            stages = stages,
            updatedAt = updatedAt
          }

instance ToTType' Beam.PermitRule Domain.Types.PermitRule.PermitRule where
  toTType' (Domain.Types.PermitRule.PermitRule {..}) = do
    Beam.PermitRuleT
      { Beam.clause = clause,
        Beam.code = code,
        Beam.conditions = conditions,
        Beam.createdAt = createdAt,
        Beam.enabled = enabled,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.outcome = outcome,
        Beam.outcomeValue = outcomeValue,
        Beam.permitType = permitType,
        Beam.priority = priority,
        Beam.stages = stages,
        Beam.updatedAt = updatedAt
      }
