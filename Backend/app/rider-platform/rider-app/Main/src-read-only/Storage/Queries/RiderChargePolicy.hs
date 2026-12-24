{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.RiderChargePolicy where

import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.RiderChargePolicy
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.RiderChargePolicy as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.RiderChargePolicy.RiderChargePolicy -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.RiderChargePolicy.RiderChargePolicy] -> m ()
createMany = traverse_ create

findAllByMerchantOperatingCityId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  m [Domain.Types.RiderChargePolicy.RiderChargePolicy]
findAllByMerchantOperatingCityId merchantOperatingCityId = do findAllWithKV [Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId)]

findByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Kernel.Types.Id.Id Domain.Types.RiderChargePolicy.RiderChargePolicy -> m (Maybe Domain.Types.RiderChargePolicy.RiderChargePolicy)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.RiderChargePolicy.RiderChargePolicy -> m ()
updateByPrimaryKey (Domain.Types.RiderChargePolicy.RiderChargePolicy {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.autoRefundUnspentTopUp autoRefundUnspentTopUp,
      Se.Set Beam.driverCancelShortfall driverCancelShortfall,
      Se.Set Beam.enabled enabled,
      Se.Set Beam.fundingMode fundingMode,
      Se.Set Beam.graceSeconds graceSeconds,
      Se.Set Beam.holdGraceSeconds holdGraceSeconds,
      Se.Set Beam.isScheduled isScheduled,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.orderExpiryMinutes orderExpiryMinutes,
      Se.Set Beam.paymentInstrument paymentInstrument,
      Se.Set Beam.purpose purpose,
      Se.Set Beam.refundsEnabled refundsEnabled,
      Se.Set Beam.settleDelaySec settleDelaySec,
      Se.Set Beam.shortfall shortfall,
      Se.Set Beam.timing timing,
      Se.Set Beam.topUpShape topUpShape,
      Se.Set Beam.updatedAt _now,
      Se.Set Beam.vehicleCategory vehicleCategory
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.RiderChargePolicy Domain.Types.RiderChargePolicy.RiderChargePolicy where
  fromTType' (Beam.RiderChargePolicyT {..}) = do
    pure $
      Just
        Domain.Types.RiderChargePolicy.RiderChargePolicy
          { autoRefundUnspentTopUp = autoRefundUnspentTopUp,
            createdAt = createdAt,
            driverCancelShortfall = driverCancelShortfall,
            enabled = enabled,
            fundingMode = fundingMode,
            graceSeconds = graceSeconds,
            holdGraceSeconds = holdGraceSeconds,
            id = Kernel.Types.Id.Id id,
            isScheduled = isScheduled,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            orderExpiryMinutes = orderExpiryMinutes,
            paymentInstrument = paymentInstrument,
            purpose = purpose,
            refundsEnabled = refundsEnabled,
            settleDelaySec = settleDelaySec,
            shortfall = shortfall,
            timing = timing,
            topUpShape = topUpShape,
            updatedAt = updatedAt,
            vehicleCategory = vehicleCategory
          }

instance ToTType' Beam.RiderChargePolicy Domain.Types.RiderChargePolicy.RiderChargePolicy where
  toTType' (Domain.Types.RiderChargePolicy.RiderChargePolicy {..}) = do
    Beam.RiderChargePolicyT
      { Beam.autoRefundUnspentTopUp = autoRefundUnspentTopUp,
        Beam.createdAt = createdAt,
        Beam.driverCancelShortfall = driverCancelShortfall,
        Beam.enabled = enabled,
        Beam.fundingMode = fundingMode,
        Beam.graceSeconds = graceSeconds,
        Beam.holdGraceSeconds = holdGraceSeconds,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.isScheduled = isScheduled,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.orderExpiryMinutes = orderExpiryMinutes,
        Beam.paymentInstrument = paymentInstrument,
        Beam.purpose = purpose,
        Beam.refundsEnabled = refundsEnabled,
        Beam.settleDelaySec = settleDelaySec,
        Beam.shortfall = shortfall,
        Beam.timing = timing,
        Beam.topUpShape = topUpShape,
        Beam.updatedAt = updatedAt,
        Beam.vehicleCategory = vehicleCategory
      }
