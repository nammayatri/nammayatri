{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.OrphanInstances.PurchasedPassPayment where

import qualified Data.Aeson
import qualified Data.Text
import qualified Domain.Types.PurchasedPassPayment
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Kernel.Utils.JSON
import qualified Kernel.Utils.Version
import qualified Storage.Beam.PurchasedPassPayment as Beam

instance FromTType' Beam.PurchasedPassPayment Domain.Types.PurchasedPassPayment.PurchasedPassPayment where
  fromTType' (Beam.PurchasedPassPaymentT {..}) = do
    clientSdkVersion' <- mapM Kernel.Utils.Version.readVersion (Data.Text.strip <$> clientSdkVersion)
    pure $
      Just
        Domain.Types.PurchasedPassPayment.PurchasedPassPayment
          { activatedAt = activatedAt,
            amount = amount,
            availableTripCount = availableTripCount,
            benefitDescription = Kernel.Prelude.fromMaybe "" benefitDescription,
            benefitType = benefitType,
            benefitValue = benefitValue,
            clientSdkVersion = clientSdkVersion',
            destinationStopCode = destinationStopCode,
            endDate = endDate,
            id = Kernel.Types.Id.Id id,
            isDashboard = isDashboard,
            maximumOverrideableFarePerTicket = maximumOverrideableFarePerTicket,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            orderId = Kernel.Types.Id.Id orderId,
            overrideBenefitConfigJson = overrideBenefitConfigJson >>= Kernel.Utils.JSON.valueToMaybe,
            passCode = passCode,
            passEnum = passEnum,
            passId = Kernel.Types.Id.Id <$> passId,
            passName = passName,
            passPhotoChangeCount = passPhotoChangeCount,
            passPhotoMediaId = Kernel.Types.Id.Id <$> passPhotoMediaId,
            personId = Kernel.Types.Id.Id personId,
            profilePicture = profilePicture,
            purchasedPassId = Kernel.Types.Id.Id purchasedPassId,
            sourceStopCode = sourceStopCode,
            startDate = startDate,
            status = status,
            studentApplicableRouteIds = studentApplicableRouteIds,
            studentNumberOfStages = studentNumberOfStages,
            studentPassDetailsId = Kernel.Types.Id.Id <$> studentPassDetailsId,
            studentRoutePairs = studentRoutePairs >>= Kernel.Utils.JSON.valueToMaybe,
            validityDays = validityDays,
            createdAt = createdAt,
            updatedAt = updatedAt
          }

instance ToTType' Beam.PurchasedPassPayment Domain.Types.PurchasedPassPayment.PurchasedPassPayment where
  toTType' (Domain.Types.PurchasedPassPayment.PurchasedPassPayment {..}) = do
    Beam.PurchasedPassPaymentT
      { Beam.activatedAt = activatedAt,
        Beam.amount = amount,
        Beam.availableTripCount = availableTripCount,
        Beam.benefitDescription = Kernel.Prelude.Just benefitDescription,
        Beam.benefitType = benefitType,
        Beam.benefitValue = benefitValue,
        Beam.clientSdkVersion = Kernel.Utils.Version.versionToText <$> clientSdkVersion,
        Beam.destinationStopCode = destinationStopCode,
        Beam.endDate = endDate,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.isDashboard = isDashboard,
        Beam.maximumOverrideableFarePerTicket = maximumOverrideableFarePerTicket,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.orderId = Kernel.Types.Id.getId orderId,
        Beam.overrideBenefitConfigJson = Data.Aeson.toJSON <$> overrideBenefitConfigJson,
        Beam.passCode = passCode,
        Beam.passEnum = passEnum,
        Beam.passId = Kernel.Types.Id.getId <$> passId,
        Beam.passName = passName,
        Beam.passPhotoChangeCount = passPhotoChangeCount,
        Beam.passPhotoMediaId = Kernel.Types.Id.getId <$> passPhotoMediaId,
        Beam.personId = Kernel.Types.Id.getId personId,
        Beam.profilePicture = profilePicture,
        Beam.purchasedPassId = Kernel.Types.Id.getId purchasedPassId,
        Beam.sourceStopCode = sourceStopCode,
        Beam.startDate = startDate,
        Beam.status = status,
        Beam.studentApplicableRouteIds = studentApplicableRouteIds,
        Beam.studentNumberOfStages = studentNumberOfStages,
        Beam.studentPassDetailsId = Kernel.Types.Id.getId <$> studentPassDetailsId,
        Beam.studentRoutePairs = Data.Aeson.toJSON <$> studentRoutePairs,
        Beam.validityDays = validityDays,
        Beam.createdAt = createdAt,
        Beam.updatedAt = updatedAt
      }
