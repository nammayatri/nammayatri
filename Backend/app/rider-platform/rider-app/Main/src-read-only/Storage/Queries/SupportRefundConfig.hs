{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.SupportRefundConfig where

import qualified Data.Aeson
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.SupportRefundConfig
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Kernel.Utils.JSON
import qualified Sequelize as Se
import qualified Storage.Beam.SupportRefundConfig as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.SupportRefundConfig.SupportRefundConfig -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.SupportRefundConfig.SupportRefundConfig] -> m ()
createMany = traverse_ create

findAllByMerchantOperatingCityId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  m [Domain.Types.SupportRefundConfig.SupportRefundConfig]
findAllByMerchantOperatingCityId merchantOperatingCityId = do findAllWithKV [Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId)]

findByPrimaryKey ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.SupportRefundConfig.SupportRefundConfig ->
  m (Maybe Domain.Types.SupportRefundConfig.SupportRefundConfig)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.SupportRefundConfig.SupportRefundConfig -> m ()
updateByPrimaryKey (Domain.Types.SupportRefundConfig.SupportRefundConfig {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.bands (Data.Aeson.toJSON bands),
      Se.Set Beam.enabled enabled,
      Se.Set Beam.heldMaxDays heldMaxDays,
      Se.Set Beam.holdThreshold holdThreshold,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.stepTimerHours stepTimerHours,
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.SupportRefundConfig Domain.Types.SupportRefundConfig.SupportRefundConfig where
  fromTType' (Beam.SupportRefundConfigT {..}) = do
    pure $
      Just
        Domain.Types.SupportRefundConfig.SupportRefundConfig
          { bands = fromMaybe [] (Kernel.Utils.JSON.valueToMaybe bands),
            createdAt = createdAt,
            enabled = enabled,
            heldMaxDays = heldMaxDays,
            holdThreshold = holdThreshold,
            id = Kernel.Types.Id.Id id,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            stepTimerHours = stepTimerHours,
            updatedAt = updatedAt
          }

instance ToTType' Beam.SupportRefundConfig Domain.Types.SupportRefundConfig.SupportRefundConfig where
  toTType' (Domain.Types.SupportRefundConfig.SupportRefundConfig {..}) = do
    Beam.SupportRefundConfigT
      { Beam.bands = Data.Aeson.toJSON bands,
        Beam.createdAt = createdAt,
        Beam.enabled = enabled,
        Beam.heldMaxDays = heldMaxDays,
        Beam.holdThreshold = holdThreshold,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.stepTimerHours = stepTimerHours,
        Beam.updatedAt = updatedAt
      }
