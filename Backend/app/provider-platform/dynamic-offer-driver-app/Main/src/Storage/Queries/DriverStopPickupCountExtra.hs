{-# OPTIONS_GHC -Wno-orphans #-}

module Storage.Queries.DriverStopPickupCountExtra where

import qualified Domain.Types.DriverStopPickupCount as DDSPC
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.DriverStopPickupCount as Beam
import Storage.Queries.OrphanInstances.DriverStopPickupCount ()

-- | The counts of these drivers at these stops; a (driver, stop) pair with no pickups has no row.
findAllByDriverIdsAndStopCodes :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Id DP.Person] -> [Text] -> m [DDSPC.DriverStopPickupCount]
findAllByDriverIdsAndStopCodes [] _ = pure []
findAllByDriverIdsAndStopCodes _ [] = pure []
findAllByDriverIdsAndStopCodes driverIds stopCodes =
  findAllWithDb
    [ Se.And
        [ Se.Is Beam.driverId $ Se.In (getId <$> driverIds),
          Se.Is Beam.stopCode $ Se.In stopCodes
        ]
    ]

-- | Every driver's counts at these stops in a city (the control centre's ranking of a run).
findAllByCityAndStopCodes :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> [Text] -> m [DDSPC.DriverStopPickupCount]
findAllByCityAndStopCodes _ [] = pure []
findAllByCityAndStopCodes cityId stopCodes =
  findAllWithDb
    [ Se.And
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq cityId.getId,
          Se.Is Beam.stopCode $ Se.In stopCodes
        ]
    ]

-- | Adds a stop's pickups to the driver's count there, creating the row on the first pickup.
addPickups :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id DP.Person -> Id DMOC.MerchantOperatingCity -> Text -> Int -> m ()
addPickups driverId cityId stopCode count = when (count > 0) $ do
  now <- getCurrentTime
  existing <- findOneWithKV [Se.And [Se.Is Beam.driverId $ Se.Eq driverId.getId, Se.Is Beam.stopCode $ Se.Eq stopCode]]
  case existing of
    Just row ->
      updateWithKV
        [Se.Set Beam.pickupCount (row.pickupCount + count), Se.Set Beam.updatedAt now]
        [Se.And [Se.Is Beam.driverId $ Se.Eq driverId.getId, Se.Is Beam.stopCode $ Se.Eq stopCode]]
    Nothing ->
      createWithKV
        DDSPC.DriverStopPickupCount
          { driverId,
            stopCode,
            pickupCount = count,
            merchantOperatingCityId = cityId,
            merchantId = Nothing,
            createdAt = now,
            updatedAt = now
          }
