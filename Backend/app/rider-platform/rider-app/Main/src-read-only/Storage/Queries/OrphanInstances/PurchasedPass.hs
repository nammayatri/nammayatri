{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.OrphanInstances.PurchasedPass where

import qualified BecknV2.FRFS.Enums
import qualified Data.Aeson
import qualified Domain.Types.PurchasedPass
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Kernel.Utils.JSON
import qualified Storage.Beam.PurchasedPass as Beam

instance FromTType' Beam.PurchasedPass Domain.Types.PurchasedPass.PurchasedPass where
  fromTType' (Beam.PurchasedPassT {..}) = do
    pure $
      Just
        Domain.Types.PurchasedPass.PurchasedPass
          { activatedAt = activatedAt,
            applicableVehicleServiceTiers = applicableVehicleServiceTiers,
            benefitDescription = benefitDescription,
            benefitType = benefitType,
            benefitValue = benefitValue,
            currentPaymentOrderId = Kernel.Types.Id.Id <$> currentPaymentOrderId,
            deviceId = deviceId,
            deviceSwitchCount = fromMaybe 0 deviceSwitchCount,
            endDate = endDate,
            id = Kernel.Types.Id.Id id,
            maxValidDays = maxValidDays,
            maxValidTrips = maxValidTrips,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            passAmount = passAmount,
            passCode = passCode,
            passDescription = passDescription,
            passName = passName,
            passNumber = passNumber,
            passPhotoMediaId = Kernel.Types.Id.Id <$> passPhotoMediaId,
            passTypeId = Kernel.Types.Id.Id passTypeId,
            personId = Kernel.Types.Id.Id personId,
            preferredDestination = preferredDestination,
            preferredSource = preferredSource,
            profilePicture = profilePicture,
            savedJourneys = savedJourneys >>= Kernel.Utils.JSON.valueToMaybe,
            startDate = startDate,
            status = status,
            usedTripCount = usedTripCount,
            vehicleType = Kernel.Prelude.fromMaybe BecknV2.FRFS.Enums.BUS vehicleType,
            verificationValidity = Kernel.Prelude.fromMaybe 9000 verificationValidity,
            createdAt = createdAt,
            updatedAt = updatedAt
          }

instance ToTType' Beam.PurchasedPass Domain.Types.PurchasedPass.PurchasedPass where
  toTType' (Domain.Types.PurchasedPass.PurchasedPass {..}) = do
    Beam.PurchasedPassT
      { Beam.activatedAt = activatedAt,
        Beam.applicableVehicleServiceTiers = applicableVehicleServiceTiers,
        Beam.benefitDescription = benefitDescription,
        Beam.benefitType = benefitType,
        Beam.benefitValue = benefitValue,
        Beam.currentPaymentOrderId = Kernel.Types.Id.getId <$> currentPaymentOrderId,
        Beam.deviceId = deviceId,
        Beam.deviceSwitchCount = Just deviceSwitchCount,
        Beam.endDate = endDate,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.maxValidDays = maxValidDays,
        Beam.maxValidTrips = maxValidTrips,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.passAmount = passAmount,
        Beam.passCode = passCode,
        Beam.passDescription = passDescription,
        Beam.passName = passName,
        Beam.passNumber = passNumber,
        Beam.passPhotoMediaId = Kernel.Types.Id.getId <$> passPhotoMediaId,
        Beam.passTypeId = Kernel.Types.Id.getId passTypeId,
        Beam.personId = Kernel.Types.Id.getId personId,
        Beam.preferredDestination = preferredDestination,
        Beam.preferredSource = preferredSource,
        Beam.profilePicture = profilePicture,
        Beam.savedJourneys = Data.Aeson.toJSON <$> savedJourneys,
        Beam.startDate = startDate,
        Beam.status = status,
        Beam.usedTripCount = usedTripCount,
        Beam.vehicleType = Kernel.Prelude.Just vehicleType,
        Beam.verificationValidity = Just verificationValidity,
        Beam.createdAt = createdAt,
        Beam.updatedAt = updatedAt
      }
