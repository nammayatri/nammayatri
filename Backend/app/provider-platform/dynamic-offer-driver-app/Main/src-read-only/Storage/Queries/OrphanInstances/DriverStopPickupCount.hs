{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.OrphanInstances.DriverStopPickupCount where

import qualified Domain.Types.DriverStopPickupCount
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Storage.Beam.DriverStopPickupCount as Beam

instance FromTType' Beam.DriverStopPickupCount Domain.Types.DriverStopPickupCount.DriverStopPickupCount where
  fromTType' (Beam.DriverStopPickupCountT {..}) = do
    pure $
      Just
        Domain.Types.DriverStopPickupCount.DriverStopPickupCount
          { createdAt = createdAt,
            driverId = Kernel.Types.Id.Id driverId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            pickupCount = pickupCount,
            stopCode = stopCode,
            updatedAt = updatedAt,
            merchantId = Kernel.Types.Id.Id <$> merchantId
          }

instance ToTType' Beam.DriverStopPickupCount Domain.Types.DriverStopPickupCount.DriverStopPickupCount where
  toTType' (Domain.Types.DriverStopPickupCount.DriverStopPickupCount {..}) = do
    Beam.DriverStopPickupCountT
      { Beam.createdAt = createdAt,
        Beam.driverId = Kernel.Types.Id.getId driverId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.pickupCount = pickupCount,
        Beam.stopCode = stopCode,
        Beam.updatedAt = updatedAt,
        Beam.merchantId = Kernel.Types.Id.getId <$> merchantId
      }
