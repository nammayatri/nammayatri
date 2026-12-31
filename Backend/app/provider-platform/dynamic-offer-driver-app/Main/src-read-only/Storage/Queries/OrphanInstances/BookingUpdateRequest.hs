{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.OrphanInstances.BookingUpdateRequest where

import qualified Domain.Types.BookingUpdateRequest
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Storage.Beam.BookingUpdateRequest as Beam

instance FromTType' Beam.BookingUpdateRequest Domain.Types.BookingUpdateRequest.BookingUpdateRequest where
  fromTType' (Beam.BookingUpdateRequestT {..}) = do
    pure $
      Just
        Domain.Types.BookingUpdateRequest.BookingUpdateRequest
          { bapBookingUpdateRequestId = bapBookingUpdateRequestId,
            bookingId = Kernel.Types.Id.Id bookingId,
            changeType = changeType,
            createdAt = createdAt,
            currentPointLat = currentPointLat,
            currentPointLon = currentPointLon,
            discountAmount = discountAmount,
            distanceUnit = Kernel.Prelude.fromMaybe Kernel.Types.Common.Meter distanceUnit,
            estimatedDistance = estimatedDistance,
            estimatedDuration = estimatedDuration,
            estimatedFare = estimatedFare,
            estimatedStaticDuration = estimatedStaticDuration,
            fareParamsId = Kernel.Types.Id.Id fareParamsId,
            farePolicyId = Kernel.Types.Id.Id farePolicyId,
            getRouteReq = getRouteReq,
            id = Kernel.Types.Id.Id id,
            maxEstimatedDistance = maxEstimatedDistance,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            oldEstimatedDistance = oldEstimatedDistance,
            oldEstimatedFare = oldEstimatedFare,
            oldFareParamsId = Kernel.Types.Id.Id oldFareParamsId,
            oldMaxEstimatedDistance = oldMaxEstimatedDistance,
            routeInfoResp = routeInfoResp,
            snapToRoadFailed = snapToRoadFailed,
            status = status,
            totalDistance = totalDistance,
            travelledDistance = travelledDistance,
            updatedAt = updatedAt,
            validTill = validTill
          }

instance ToTType' Beam.BookingUpdateRequest Domain.Types.BookingUpdateRequest.BookingUpdateRequest where
  toTType' (Domain.Types.BookingUpdateRequest.BookingUpdateRequest {..}) = do
    Beam.BookingUpdateRequestT
      { Beam.bapBookingUpdateRequestId = bapBookingUpdateRequestId,
        Beam.bookingId = Kernel.Types.Id.getId bookingId,
        Beam.changeType = changeType,
        Beam.createdAt = createdAt,
        Beam.currentPointLat = currentPointLat,
        Beam.currentPointLon = currentPointLon,
        Beam.discountAmount = discountAmount,
        Beam.distanceUnit = Kernel.Prelude.Just distanceUnit,
        Beam.estimatedDistance = estimatedDistance,
        Beam.estimatedDuration = estimatedDuration,
        Beam.estimatedFare = estimatedFare,
        Beam.estimatedStaticDuration = estimatedStaticDuration,
        Beam.fareParamsId = Kernel.Types.Id.getId fareParamsId,
        Beam.farePolicyId = Kernel.Types.Id.getId farePolicyId,
        Beam.getRouteReq = getRouteReq,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.maxEstimatedDistance = maxEstimatedDistance,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.oldEstimatedDistance = oldEstimatedDistance,
        Beam.oldEstimatedFare = oldEstimatedFare,
        Beam.oldFareParamsId = Kernel.Types.Id.getId oldFareParamsId,
        Beam.oldMaxEstimatedDistance = oldMaxEstimatedDistance,
        Beam.routeInfoResp = routeInfoResp,
        Beam.snapToRoadFailed = snapToRoadFailed,
        Beam.status = status,
        Beam.totalDistance = totalDistance,
        Beam.travelledDistance = travelledDistance,
        Beam.updatedAt = updatedAt,
        Beam.validTill = validTill
      }
