{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.FRFSVehicleServiceTier where

import qualified BecknV2.FRFS.Enums
import qualified Domain.Types.FRFSVehicleServiceTier
import qualified Domain.Types.IntegratedBPPConfig
import qualified Domain.Types.MerchantOperatingCity
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.FRFSVehicleServiceTier as Beam

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.FRFSVehicleServiceTier.FRFSVehicleServiceTier -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.FRFSVehicleServiceTier.FRFSVehicleServiceTier] -> m ()
createMany = traverse_ create

findAllByMerchantOperatingCityIdAndIntegratedBPPConfigId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  Kernel.Types.Id.Id Domain.Types.IntegratedBPPConfig.IntegratedBPPConfig ->
  m [Domain.Types.FRFSVehicleServiceTier.FRFSVehicleServiceTier]
findAllByMerchantOperatingCityIdAndIntegratedBPPConfigId merchantOperatingCityId integratedBppConfigId = do
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId),
          Se.Is Beam.integratedBppConfigId $ Se.Eq (Kernel.Types.Id.getId integratedBppConfigId)
        ]
    ]

findById ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.FRFSVehicleServiceTier.FRFSVehicleServiceTier ->
  m (Maybe Domain.Types.FRFSVehicleServiceTier.FRFSVehicleServiceTier)
findById id = do findOneWithKV [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findByProviderCode ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Text ->
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  m [Domain.Types.FRFSVehicleServiceTier.FRFSVehicleServiceTier]
findByProviderCode providerCode merchantOperatingCityId = do
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.providerCode $ Se.Eq providerCode,
          Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId)
        ]
    ]

findByProviderCodeAndTrainType ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  m [Domain.Types.FRFSVehicleServiceTier.FRFSVehicleServiceTier]
findByProviderCodeAndTrainType providerCode trainType merchantOperatingCityId = do
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.providerCode $ Se.Eq providerCode,
          Se.Is Beam.trainType $ Se.Eq trainType,
          Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId)
        ]
    ]

findByServiceTierAndMerchantOperatingCityIdAndIntegratedBPPConfigId ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  BecknV2.FRFS.Enums.ServiceTierType ->
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  Kernel.Types.Id.Id Domain.Types.IntegratedBPPConfig.IntegratedBPPConfig ->
  m (Maybe Domain.Types.FRFSVehicleServiceTier.FRFSVehicleServiceTier)
findByServiceTierAndMerchantOperatingCityIdAndIntegratedBPPConfigId _type merchantOperatingCityId integratedBppConfigId = do
  findOneWithKV
    [ Se.And
        [ Se.Is Beam._type $ Se.Eq _type,
          Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId),
          Se.Is Beam.integratedBppConfigId $ Se.Eq (Kernel.Types.Id.getId integratedBppConfigId)
        ]
    ]

findByPrimaryKey ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Kernel.Types.Id.Id Domain.Types.FRFSVehicleServiceTier.FRFSVehicleServiceTier ->
  m (Maybe Domain.Types.FRFSVehicleServiceTier.FRFSVehicleServiceTier)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.FRFSVehicleServiceTier.FRFSVehicleServiceTier -> m ()
updateByPrimaryKey (Domain.Types.FRFSVehicleServiceTier.FRFSVehicleServiceTier {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam._type _type,
      Se.Set Beam.cancellationDelayThresholdSeconds cancellationDelayThresholdSeconds,
      Se.Set Beam.cancellationWindowSeconds cancellationWindowSeconds,
      Se.Set Beam.dashboardCancellationGraceDays dashboardCancellationGraceDays,
      Se.Set Beam.dashboardRescheduleGraceDays dashboardRescheduleGraceDays,
      Se.Set Beam.description description,
      Se.Set Beam.integratedBppConfigId (Kernel.Types.Id.getId integratedBppConfigId),
      Se.Set Beam.isAirConditioned isAirConditioned,
      Se.Set Beam.isCancellable isCancellable,
      Se.Set Beam.isRescheduleAllowed isRescheduleAllowed,
      Se.Set Beam.longName longName,
      Se.Set Beam.maxCancellationCount maxCancellationCount,
      Se.Set Beam.maxRescheduleCount maxRescheduleCount,
      Se.Set Beam.maxRescheduleDaysAhead maxRescheduleDaysAhead,
      Se.Set Beam.maxRescheduleTimeAfterStart maxRescheduleTimeAfterStart,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.merchantOperatingCityId (Kernel.Types.Id.getId merchantOperatingCityId),
      Se.Set Beam.payOnBoard (Kernel.Prelude.Just payOnBoard),
      Se.Set Beam.providerCode providerCode,
      Se.Set Beam.shortName shortName,
      Se.Set Beam.trainType trainType,
      Se.Set Beam.useLiveForCancellationAndRescheduling useLiveForCancellationAndRescheduling,
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.FRFSVehicleServiceTier Domain.Types.FRFSVehicleServiceTier.FRFSVehicleServiceTier where
  fromTType' (Beam.FRFSVehicleServiceTierT {..}) = do
    pure $
      Just
        Domain.Types.FRFSVehicleServiceTier.FRFSVehicleServiceTier
          { _type = _type,
            cancellationDelayThresholdSeconds = cancellationDelayThresholdSeconds,
            cancellationWindowSeconds = cancellationWindowSeconds,
            dashboardCancellationGraceDays = dashboardCancellationGraceDays,
            dashboardRescheduleGraceDays = dashboardRescheduleGraceDays,
            description = description,
            id = Kernel.Types.Id.Id id,
            integratedBppConfigId = Kernel.Types.Id.Id integratedBppConfigId,
            isAirConditioned = isAirConditioned,
            isCancellable = isCancellable,
            isRescheduleAllowed = isRescheduleAllowed,
            longName = longName,
            maxCancellationCount = maxCancellationCount,
            maxRescheduleCount = maxRescheduleCount,
            maxRescheduleDaysAhead = maxRescheduleDaysAhead,
            maxRescheduleTimeAfterStart = maxRescheduleTimeAfterStart,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            payOnBoard = fromMaybe False payOnBoard,
            providerCode = providerCode,
            shortName = shortName,
            trainType = trainType,
            useLiveForCancellationAndRescheduling = useLiveForCancellationAndRescheduling,
            createdAt = createdAt,
            updatedAt = updatedAt
          }

instance ToTType' Beam.FRFSVehicleServiceTier Domain.Types.FRFSVehicleServiceTier.FRFSVehicleServiceTier where
  toTType' (Domain.Types.FRFSVehicleServiceTier.FRFSVehicleServiceTier {..}) = do
    Beam.FRFSVehicleServiceTierT
      { Beam._type = _type,
        Beam.cancellationDelayThresholdSeconds = cancellationDelayThresholdSeconds,
        Beam.cancellationWindowSeconds = cancellationWindowSeconds,
        Beam.dashboardCancellationGraceDays = dashboardCancellationGraceDays,
        Beam.dashboardRescheduleGraceDays = dashboardRescheduleGraceDays,
        Beam.description = description,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.integratedBppConfigId = Kernel.Types.Id.getId integratedBppConfigId,
        Beam.isAirConditioned = isAirConditioned,
        Beam.isCancellable = isCancellable,
        Beam.isRescheduleAllowed = isRescheduleAllowed,
        Beam.longName = longName,
        Beam.maxCancellationCount = maxCancellationCount,
        Beam.maxRescheduleCount = maxRescheduleCount,
        Beam.maxRescheduleDaysAhead = maxRescheduleDaysAhead,
        Beam.maxRescheduleTimeAfterStart = maxRescheduleTimeAfterStart,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.payOnBoard = Kernel.Prelude.Just payOnBoard,
        Beam.providerCode = providerCode,
        Beam.shortName = shortName,
        Beam.trainType = trainType,
        Beam.useLiveForCancellationAndRescheduling = useLiveForCancellationAndRescheduling,
        Beam.createdAt = createdAt,
        Beam.updatedAt = updatedAt
      }
