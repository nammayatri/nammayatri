{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.OrphanInstances.RecurringTripLeg where

import qualified Domain.Types.RecurringTripLeg
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Storage.Beam.RecurringTripLeg as Beam

instance FromTType' Beam.RecurringTripLeg Domain.Types.RecurringTripLeg.RecurringTripLeg where
  fromTType' (Beam.RecurringTripLegT {..}) = do
    pure $
      Just
        Domain.Types.RecurringTripLeg.RecurringTripLeg
          { baseRouteCode = baseRouteCode,
            baseStopCode = baseStopCode,
            baseTripId = baseTripId,
            createdAt = createdAt,
            departAt = departAt,
            destinationLocationId = Kernel.Types.Id.Id destinationLocationId,
            direction = direction,
            id = Kernel.Types.Id.Id id,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            opsRouteCode = opsRouteCode,
            opsStopCode = opsStopCode,
            originLocationId = Kernel.Types.Id.Id originLocationId,
            placeAccuracyMeters = placeAccuracyMeters,
            placeSource = placeSource,
            recurringTripId = Kernel.Types.Id.Id recurringTripId,
            stopCode = stopCode,
            stopLat = stopLat,
            stopLon = stopLon,
            stopName = stopName,
            stopSource = stopSource,
            updatedAt = updatedAt
          }

instance ToTType' Beam.RecurringTripLeg Domain.Types.RecurringTripLeg.RecurringTripLeg where
  toTType' (Domain.Types.RecurringTripLeg.RecurringTripLeg {..}) = do
    Beam.RecurringTripLegT
      { Beam.baseRouteCode = baseRouteCode,
        Beam.baseStopCode = baseStopCode,
        Beam.baseTripId = baseTripId,
        Beam.createdAt = createdAt,
        Beam.departAt = departAt,
        Beam.destinationLocationId = Kernel.Types.Id.getId destinationLocationId,
        Beam.direction = direction,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.opsRouteCode = opsRouteCode,
        Beam.opsStopCode = opsStopCode,
        Beam.originLocationId = Kernel.Types.Id.getId originLocationId,
        Beam.placeAccuracyMeters = placeAccuracyMeters,
        Beam.placeSource = placeSource,
        Beam.recurringTripId = Kernel.Types.Id.getId recurringTripId,
        Beam.stopCode = stopCode,
        Beam.stopLat = stopLat,
        Beam.stopLon = stopLon,
        Beam.stopName = stopName,
        Beam.stopSource = stopSource,
        Beam.updatedAt = updatedAt
      }
