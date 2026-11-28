{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Lib.Permit.Storage.Queries.PermitRule where

import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Lib.Permit.Domain.Types.Common
import qualified Lib.Permit.Domain.Types.PermitRule
import qualified Lib.Permit.Storage.Beam.BeamFlow
import qualified Lib.Permit.Storage.Beam.PermitRule as Beam
import qualified Lib.Permit.Types
import qualified Sequelize as Se

create :: (Lib.Permit.Storage.Beam.BeamFlow.BeamFlow m r) => Lib.Permit.Domain.Types.PermitRule.PermitRule -> m ()
create = createWithKV

createMany :: (Lib.Permit.Storage.Beam.BeamFlow.BeamFlow m r) => [Lib.Permit.Domain.Types.PermitRule.PermitRule] -> m ()
createMany = traverse_ create

findAllByMerchantOpCityId ::
  (Lib.Permit.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Kernel.Types.Id.Id Lib.Permit.Domain.Types.Common.MerchantOperatingCity ->
  m [Lib.Permit.Domain.Types.PermitRule.PermitRule]
findAllByMerchantOpCityId merchantOperatingCityId = do findAllWithKV [Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId)]

findAllByMerchantOpCityIdAndPermitType ::
  (Lib.Permit.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Kernel.Types.Id.Id Lib.Permit.Domain.Types.Common.MerchantOperatingCity ->
  (Lib.Permit.Types.PermitType -> m [Lib.Permit.Domain.Types.PermitRule.PermitRule])
findAllByMerchantOpCityIdAndPermitType merchantOperatingCityId permitType = do
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId),
          Se.Is Beam.permitType $ Se.Eq permitType
        ]
    ]

findByPrimaryKey :: (Lib.Permit.Storage.Beam.BeamFlow.BeamFlow m r) => Kernel.Types.Id.Id Lib.Permit.Domain.Types.PermitRule.PermitRule -> m (Maybe Lib.Permit.Domain.Types.PermitRule.PermitRule)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (Lib.Permit.Storage.Beam.BeamFlow.BeamFlow m r) => Lib.Permit.Domain.Types.PermitRule.PermitRule -> m ()
updateByPrimaryKey (Lib.Permit.Domain.Types.PermitRule.PermitRule {..}) = do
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

instance FromTType' Beam.PermitRule Lib.Permit.Domain.Types.PermitRule.PermitRule where
  fromTType' (Beam.PermitRuleT {..}) = do
    pure $
      Just
        Lib.Permit.Domain.Types.PermitRule.PermitRule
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

instance ToTType' Beam.PermitRule Lib.Permit.Domain.Types.PermitRule.PermitRule where
  toTType' (Lib.Permit.Domain.Types.PermitRule.PermitRule {..}) = do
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
