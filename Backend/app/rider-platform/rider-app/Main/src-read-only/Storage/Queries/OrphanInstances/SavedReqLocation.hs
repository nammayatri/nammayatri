{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.OrphanInstances.SavedReqLocation where

import qualified Domain.Types.SavedReqLocation
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Storage.Beam.SavedReqLocation as Beam

instance FromTType' Beam.SavedReqLocation Domain.Types.SavedReqLocation.SavedReqLocation where
  fromTType' (Beam.SavedReqLocationT {..}) = do
    pure $
      Just
        Domain.Types.SavedReqLocation.SavedReqLocation
          { activityPushToken = activityPushToken,
            activityStartedAt = activityStartedAt,
            area = area,
            areaCode = areaCode,
            building = building,
            city = city,
            country = country,
            createdAt = createdAt,
            door = door,
            fromStopCode = fromStopCode,
            id = Kernel.Types.Id.Id id,
            isMoved = isMoved,
            kind = kind,
            lat = lat,
            liveShard = liveShard,
            locationName = locationName,
            lon = lon,
            merchantId = Kernel.Types.Id.Id <$> merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id <$> merchantOperatingCityId,
            notifyOnce = notifyOnce,
            notifyOnceDate = notifyOnceDate,
            placeId = placeId,
            preferredServiceTierType = preferredServiceTierType,
            recurrenceRuleDays = recurrenceRuleDays,
            reminderScheduleVersion = reminderScheduleVersion,
            reminderServiceTiers = reminderServiceTiers,
            reminderTime = reminderTime,
            reminderWindowMins = reminderWindowMins,
            riderGeoHash = riderGeoHash,
            riderId = Kernel.Types.Id.Id riderId,
            routeCode = routeCode,
            state = state,
            street = street,
            tag = tag,
            updatedAt = updatedAt,
            ward = ward
          }

instance ToTType' Beam.SavedReqLocation Domain.Types.SavedReqLocation.SavedReqLocation where
  toTType' (Domain.Types.SavedReqLocation.SavedReqLocation {..}) = do
    Beam.SavedReqLocationT
      { Beam.activityPushToken = activityPushToken,
        Beam.activityStartedAt = activityStartedAt,
        Beam.area = area,
        Beam.areaCode = areaCode,
        Beam.building = building,
        Beam.city = city,
        Beam.country = country,
        Beam.createdAt = createdAt,
        Beam.door = door,
        Beam.fromStopCode = fromStopCode,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.isMoved = isMoved,
        Beam.kind = kind,
        Beam.lat = lat,
        Beam.liveShard = liveShard,
        Beam.locationName = locationName,
        Beam.lon = lon,
        Beam.merchantId = Kernel.Types.Id.getId <$> merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId <$> merchantOperatingCityId,
        Beam.notifyOnce = notifyOnce,
        Beam.notifyOnceDate = notifyOnceDate,
        Beam.placeId = placeId,
        Beam.preferredServiceTierType = preferredServiceTierType,
        Beam.recurrenceRuleDays = recurrenceRuleDays,
        Beam.reminderScheduleVersion = reminderScheduleVersion,
        Beam.reminderServiceTiers = reminderServiceTiers,
        Beam.reminderTime = reminderTime,
        Beam.reminderWindowMins = reminderWindowMins,
        Beam.riderGeoHash = riderGeoHash,
        Beam.riderId = Kernel.Types.Id.getId riderId,
        Beam.routeCode = routeCode,
        Beam.state = state,
        Beam.street = street,
        Beam.tag = tag,
        Beam.updatedAt = updatedAt,
        Beam.ward = ward
      }
