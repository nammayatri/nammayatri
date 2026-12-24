{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.OrphanInstances.FleetOwnerInformation where

import qualified Domain.Types.FleetOwnerInformation
import Kernel.Beam.Functions
import Kernel.External.Encryption
import qualified Kernel.External.Encryption
import qualified Kernel.External.Encryption.WithFallback
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Kernel.Utils.JSON
import qualified Storage.Beam.FleetOwnerInformation as Beam

instance FromTType' Beam.FleetOwnerInformation Domain.Types.FleetOwnerInformation.FleetOwnerInformation where
  fromTType' (Beam.FleetOwnerInformationT {..}) = do
    pure $
      Just
        Domain.Types.FleetOwnerInformation.FleetOwnerInformation
          { aadhaarBackImageId = aadhaarBackImageId,
            aadhaarFrontImageId = aadhaarFrontImageId,
            aadhaarNumber = Kernel.External.Encryption.WithFallback.fromTTypeMbEncryptedHashedWithFallback aadhaarNumberEncrypted aadhaarNumberHash aadhaarNumber,
            address = address,
            addressDocumentType = addressDocumentType,
            addressState = addressState,
            approved = approved,
            autoPayStatus = autoPayStatus,
            blockReasonFlag = blockReasonFlag,
            blocked = blocked,
            businessLicenseImageId = businessLicenseImageId,
            businessLicenseNumber = Kernel.External.Encryption.WithFallback.fromTTypeMbEncryptedHashedWithFallback businessLicenseNumberEncrypted businessLicenseNumberHash businessLicenseNumber,
            contactEmail = EncryptedHashed <$> (Encrypted <$> contactEmailEncrypted) <*> contactEmailHash,
            contactMobileCountryCode = contactMobileCountryCode,
            contactMobileNumber = EncryptedHashed <$> (Encrypted <$> contactMobileNumberEncrypted) <*> contactMobileNumberHash,
            dailyCancellationRateBlockingCooldown = dailyCancellationRateBlockingCooldown,
            disabledReasonFlag = disabledReasonFlag,
            docsVerificationStatusUpdatedAt = docsVerificationStatusUpdatedAt,
            enableCashRide = enableCashRide,
            enabled = enabled,
            enabledReasonFlag = enabledReasonFlag,
            fleetDob = fleetDob,
            fleetName = fleetName,
            fleetOwnerPersonId = Kernel.Types.Id.Id fleetOwnerPersonId,
            fleetType = fleetType,
            gstImageId = gstImageId,
            gstNumber = Kernel.External.Encryption.WithFallback.fromTTypeMbEncryptedHashedWithFallback gstNumberEncrypted gstNumberHash gstNumber,
            initiatedBy = initiatedBy,
            isBlockedForReferralPayout = isBlockedForReferralPayout,
            isBlockedForScheduledPayout = isBlockedForScheduledPayout,
            isEligibleForSubscription = fromMaybe True isEligibleForSubscription,
            isNew = isNew,
            latestScheduledCommissionAggregationPeriodEnd = latestScheduledCommissionAggregationPeriodEnd,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id <$> merchantOperatingCityId,
            panImageId = panImageId,
            panNumber = Kernel.External.Encryption.WithFallback.fromTTypeMbEncryptedHashedWithFallback panNumberEncrypted panNumberHash panNumber,
            paymentPending = paymentPending,
            payoutRegAmountRefunded = payoutRegAmountRefunded,
            payoutRegistrationOrderId = payoutRegistrationOrderId,
            payoutVpa = payoutVpa,
            payoutVpaBankAccount = payoutVpaBankAccount,
            payoutVpaStatus = payoutVpaStatus,
            referredByOperatorId = referredByOperatorId,
            registeredAt = registeredAt,
            stripeAddress = stripeAddress >>= Kernel.Utils.JSON.valueToMaybe,
            stripeIdNumber = EncryptedHashed <$> (Encrypted <$> stripeIdNumberEncrypted) <*> stripeIdNumberHash,
            subscribed = subscribed,
            tdsRate = tdsRate,
            ticketPlaceId = ticketPlaceId,
            tollRouteBlockedTill = tollRouteBlockedTill,
            vatNumber = vatNumber,
            verified = verified,
            weeklyCancellationRateBlockingCooldown = weeklyCancellationRateBlockingCooldown,
            createdAt = createdAt,
            updatedAt = updatedAt
          }

instance ToTType' Beam.FleetOwnerInformation Domain.Types.FleetOwnerInformation.FleetOwnerInformation where
  toTType' (Domain.Types.FleetOwnerInformation.FleetOwnerInformation {..}) = do
    let ( aadhaarNumberEncrypted,
          aadhaarNumberHash,
          aadhaarNumberPlain
          ) = Kernel.External.Encryption.WithFallback.toTTypeMbEncryptedHashedWithFallback aadhaarNumber
    let (businessLicenseNumberEncrypted, businessLicenseNumberHash, businessLicenseNumberPlain) = Kernel.External.Encryption.WithFallback.toTTypeMbEncryptedHashedWithFallback businessLicenseNumber
    let (gstNumberEncrypted, gstNumberHash, gstNumberPlain) = Kernel.External.Encryption.WithFallback.toTTypeMbEncryptedHashedWithFallback gstNumber
    let (panNumberEncrypted, panNumberHash, panNumberPlain) = Kernel.External.Encryption.WithFallback.toTTypeMbEncryptedHashedWithFallback panNumber
    Beam.FleetOwnerInformationT
      { Beam.aadhaarBackImageId = aadhaarBackImageId,
        Beam.aadhaarFrontImageId = aadhaarFrontImageId,
        Beam.aadhaarNumberEncrypted = aadhaarNumberEncrypted,
        Beam.aadhaarNumberHash = aadhaarNumberHash,
        Beam.aadhaarNumber = aadhaarNumberPlain,
        Beam.address = address,
        Beam.addressDocumentType = addressDocumentType,
        Beam.addressState = addressState,
        Beam.approved = approved,
        Beam.autoPayStatus = autoPayStatus,
        Beam.blockReasonFlag = blockReasonFlag,
        Beam.blocked = blocked,
        Beam.businessLicenseImageId = businessLicenseImageId,
        Beam.businessLicenseNumberEncrypted = businessLicenseNumberEncrypted,
        Beam.businessLicenseNumberHash = businessLicenseNumberHash,
        Beam.businessLicenseNumber = businessLicenseNumberPlain,
        Beam.contactEmailEncrypted = contactEmail <&> unEncrypted . encrypted,
        Beam.contactEmailHash = contactEmail <&> hash,
        Beam.contactMobileCountryCode = contactMobileCountryCode,
        Beam.contactMobileNumberEncrypted = contactMobileNumber <&> unEncrypted . encrypted,
        Beam.contactMobileNumberHash = contactMobileNumber <&> hash,
        Beam.dailyCancellationRateBlockingCooldown = dailyCancellationRateBlockingCooldown,
        Beam.disabledReasonFlag = disabledReasonFlag,
        Beam.docsVerificationStatusUpdatedAt = docsVerificationStatusUpdatedAt,
        Beam.enableCashRide = enableCashRide,
        Beam.enabled = enabled,
        Beam.enabledReasonFlag = enabledReasonFlag,
        Beam.fleetDob = fleetDob,
        Beam.fleetName = fleetName,
        Beam.fleetOwnerPersonId = Kernel.Types.Id.getId fleetOwnerPersonId,
        Beam.fleetType = fleetType,
        Beam.gstImageId = gstImageId,
        Beam.gstNumberEncrypted = gstNumberEncrypted,
        Beam.gstNumberHash = gstNumberHash,
        Beam.gstNumber = gstNumberPlain,
        Beam.initiatedBy = initiatedBy,
        Beam.isBlockedForReferralPayout = isBlockedForReferralPayout,
        Beam.isBlockedForScheduledPayout = isBlockedForScheduledPayout,
        Beam.isEligibleForSubscription = Just isEligibleForSubscription,
        Beam.isNew = isNew,
        Beam.latestScheduledCommissionAggregationPeriodEnd = latestScheduledCommissionAggregationPeriodEnd,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId <$> merchantOperatingCityId,
        Beam.panImageId = panImageId,
        Beam.panNumberEncrypted = panNumberEncrypted,
        Beam.panNumberHash = panNumberHash,
        Beam.panNumber = panNumberPlain,
        Beam.paymentPending = paymentPending,
        Beam.payoutRegAmountRefunded = payoutRegAmountRefunded,
        Beam.payoutRegistrationOrderId = payoutRegistrationOrderId,
        Beam.payoutVpa = payoutVpa,
        Beam.payoutVpaBankAccount = payoutVpaBankAccount,
        Beam.payoutVpaStatus = payoutVpaStatus,
        Beam.referredByOperatorId = referredByOperatorId,
        Beam.registeredAt = registeredAt,
        Beam.stripeAddress = Kernel.Prelude.fmap toJSON stripeAddress,
        Beam.stripeIdNumberEncrypted = stripeIdNumber <&> unEncrypted . encrypted,
        Beam.stripeIdNumberHash = stripeIdNumber <&> hash,
        Beam.subscribed = subscribed,
        Beam.tdsRate = tdsRate,
        Beam.ticketPlaceId = ticketPlaceId,
        Beam.tollRouteBlockedTill = tollRouteBlockedTill,
        Beam.vatNumber = vatNumber,
        Beam.verified = verified,
        Beam.weeklyCancellationRateBlockingCooldown = weeklyCancellationRateBlockingCooldown,
        Beam.createdAt = createdAt,
        Beam.updatedAt = updatedAt
      }
