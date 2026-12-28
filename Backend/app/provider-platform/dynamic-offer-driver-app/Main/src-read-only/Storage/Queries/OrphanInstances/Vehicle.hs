{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.OrphanInstances.Vehicle where

import qualified Data.Aeson
import qualified Domain.Types.Lockable
import qualified Domain.Types.Vehicle
import qualified Domain.Types.VehicleVariant
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Storage.Beam.Vehicle as Beam

instance FromTType' Beam.Vehicle Domain.Types.Vehicle.Vehicle where
  fromTType' (Beam.VehicleT {..}) = do
    pure $
      Just
        Domain.Types.Vehicle.Vehicle
          { airConditioned = Domain.Types.Lockable.lockable airConditioned,
            capacity = capacity,
            category = Domain.Types.VehicleVariant.getVehicleCategory category variant,
            color = color,
            downgradeReason = downgradeReason,
            driverId = Kernel.Types.Id.Id driverId,
            energyType = energyType,
            exemptParkingFee = exemptParkingFee,
            luggageCapacity = luggageCapacity,
            mYManufacturing = mYManufacturing,
            make = make,
            merchantId = Kernel.Types.Id.Id merchantId,
            model = model,
            oxygen = oxygen,
            registrationCategory = registrationCategory,
            registrationNo = registrationNo,
            ruleBasedUpgradeTiers = (\val -> case Data.Aeson.fromJSON val of Data.Aeson.Success x -> Just x; Data.Aeson.Error _ -> Nothing) =<< ruleBasedUpgradeTiers,
            selectedAutoAcceptTiers = Domain.Types.Lockable.lockable selectedAutoAcceptTiers,
            selectedServiceTiers = Domain.Types.Lockable.lockable selectedServiceTiers,
            size = size,
            variant = variant,
            vehicleClass = vehicleClass,
            vehicleImageId = Kernel.Types.Id.Id <$> vehicleImageId,
            vehicleName = vehicleName,
            vehicleRating = vehicleRating,
            vehicleRatingRemark = vehicleRatingRemark,
            vehicleTags = vehicleTags,
            ventilator = ventilator,
            merchantOperatingCityId = Kernel.Types.Id.Id <$> merchantOperatingCityId,
            createdAt = createdAt,
            updatedAt = updatedAt
          }

instance ToTType' Beam.Vehicle Domain.Types.Vehicle.Vehicle where
  toTType' (Domain.Types.Vehicle.Vehicle {..}) = do
    Beam.VehicleT
      { Beam.airConditioned = Domain.Types.Lockable.ownValue airConditioned,
        Beam.capacity = capacity,
        Beam.category = category,
        Beam.color = color,
        Beam.downgradeReason = downgradeReason,
        Beam.driverId = Kernel.Types.Id.getId driverId,
        Beam.energyType = energyType,
        Beam.exemptParkingFee = exemptParkingFee,
        Beam.luggageCapacity = luggageCapacity,
        Beam.mYManufacturing = mYManufacturing,
        Beam.make = make,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.model = model,
        Beam.oxygen = oxygen,
        Beam.registrationCategory = registrationCategory,
        Beam.registrationNo = registrationNo,
        Beam.ruleBasedUpgradeTiers = Kernel.Prelude.toJSON <$> ruleBasedUpgradeTiers,
        Beam.selectedAutoAcceptTiers = Domain.Types.Lockable.ownValue selectedAutoAcceptTiers,
        Beam.selectedServiceTiers = Domain.Types.Lockable.ownValue selectedServiceTiers,
        Beam.size = size,
        Beam.variant = variant,
        Beam.vehicleClass = vehicleClass,
        Beam.vehicleImageId = Kernel.Types.Id.getId <$> vehicleImageId,
        Beam.vehicleName = vehicleName,
        Beam.vehicleRating = vehicleRating,
        Beam.vehicleRatingRemark = vehicleRatingRemark,
        Beam.vehicleTags = vehicleTags,
        Beam.ventilator = ventilator,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId <$> merchantOperatingCityId,
        Beam.createdAt = createdAt,
        Beam.updatedAt = updatedAt
      }
