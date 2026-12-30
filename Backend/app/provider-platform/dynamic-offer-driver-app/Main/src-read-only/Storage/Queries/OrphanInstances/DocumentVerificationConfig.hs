{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.OrphanInstances.DocumentVerificationConfig where

import qualified Data.Text
import qualified Domain.Types.DocumentVerificationConfig
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Storage.Beam.DocumentVerificationConfig as Beam
import Storage.Queries.Transformers.DocumentVerificationConfig

instance FromTType' Beam.DocumentVerificationConfig Domain.Types.DocumentVerificationConfig.DocumentVerificationConfig where
  fromTType' (Beam.DocumentVerificationConfigT {..}) = do
    documentFields' <- getDocumentFieldsFromJSON documentFieldsJSON
    supportedVehicleClasses' <- getConfigFromJSON documentType supportedVehicleClassesJSON
    pure $
      Just
        Domain.Types.DocumentVerificationConfig.DocumentVerificationConfig
          { aiImageVerificationEnabled = aiImageVerificationEnabled,
            allowLicenseTransfer = allowLicenseTransfer,
            allowNonTransportVehicle = allowNonTransportVehicle,
            applicableTo = fromMaybe Domain.Types.DocumentVerificationConfig.FLEET_AND_INDIVIDUAL applicableTo,
            checkExpiry = checkExpiry,
            checkExtraction = checkExtraction,
            dependencyDocumentType = dependencyDocumentType,
            description = description,
            disableWarning = disableWarning,
            doNotValidateDuringOnboarding = doNotValidateDuringOnboarding,
            doStrictVerifcation = doStrictVerifcation,
            documentCategory = documentCategory,
            documentFields = documentFields',
            documentFlowGrouping = documentFlowGrouping,
            documentOnboardingStage = documentOnboardingStage,
            documentType = documentType,
            faceMatchSourceDoc = faceMatchSourceDoc,
            failedAttemptLimit = failedAttemptLimit,
            failedAttemptWindowSeconds = failedAttemptWindowSeconds,
            filterForOldApks = filterForOldApks,
            forceImageVerification = forceImageVerification,
            isApprovalSupported = isApprovalSupported,
            isDefaultEnabledOnManualVerification = isDefaultEnabledOnManualVerification,
            isDefaultVerifiedOnManualVerification = isDefaultVerifiedOnManualVerification,
            isDisabled = isDisabled,
            isHidden = isHidden,
            isImageValidationRequired = isImageValidationRequired,
            isMandatory = isMandatory,
            isMandatoryForEnabling = isMandatoryForEnabling,
            isReminderSupported = isReminderSupported,
            markImageValidOnValidationSkip = markImageValidOnValidationSkip,
            maxRetryCount = maxRetryCount,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            onboardingType = onboardingType,
            onlyImageVerificationStatusLookupRequired = onlyImageVerificationStatusLookupRequired,
            order = order,
            permitType = permitType,
            rcNumberPrefixList = rcNumberPrefixList,
            role = role,
            rolesAllowedToUploadDocument = rolesAllowedToUploadDocumentText >>= traverse (readMaybe . Data.Text.unpack),
            supportedVehicleClasses = supportedVehicleClasses',
            title = title,
            useLatestImageForStatus = useLatestImageForStatus,
            vehicleCategory = vehicleCategory,
            vehicleClassCheckType = vehicleClassCheckType,
            createdAt = createdAt,
            updatedAt = updatedAt
          }

instance ToTType' Beam.DocumentVerificationConfig Domain.Types.DocumentVerificationConfig.DocumentVerificationConfig where
  toTType' (Domain.Types.DocumentVerificationConfig.DocumentVerificationConfig {..}) = do
    Beam.DocumentVerificationConfigT
      { Beam.aiImageVerificationEnabled = aiImageVerificationEnabled,
        Beam.allowLicenseTransfer = allowLicenseTransfer,
        Beam.allowNonTransportVehicle = allowNonTransportVehicle,
        Beam.applicableTo = Kernel.Prelude.Just applicableTo,
        Beam.checkExpiry = checkExpiry,
        Beam.checkExtraction = checkExtraction,
        Beam.dependencyDocumentType = dependencyDocumentType,
        Beam.description = description,
        Beam.disableWarning = disableWarning,
        Beam.doNotValidateDuringOnboarding = doNotValidateDuringOnboarding,
        Beam.doStrictVerifcation = doStrictVerifcation,
        Beam.documentCategory = documentCategory,
        Beam.documentFieldsJSON = mkDocumentFieldsJSON documentFields,
        Beam.documentFlowGrouping = documentFlowGrouping,
        Beam.documentOnboardingStage = documentOnboardingStage,
        Beam.documentType = documentType,
        Beam.faceMatchSourceDoc = faceMatchSourceDoc,
        Beam.failedAttemptLimit = failedAttemptLimit,
        Beam.failedAttemptWindowSeconds = failedAttemptWindowSeconds,
        Beam.filterForOldApks = filterForOldApks,
        Beam.forceImageVerification = forceImageVerification,
        Beam.isApprovalSupported = isApprovalSupported,
        Beam.isDefaultEnabledOnManualVerification = isDefaultEnabledOnManualVerification,
        Beam.isDefaultVerifiedOnManualVerification = isDefaultVerifiedOnManualVerification,
        Beam.isDisabled = isDisabled,
        Beam.isHidden = isHidden,
        Beam.isImageValidationRequired = isImageValidationRequired,
        Beam.isMandatory = isMandatory,
        Beam.isMandatoryForEnabling = isMandatoryForEnabling,
        Beam.isReminderSupported = isReminderSupported,
        Beam.markImageValidOnValidationSkip = markImageValidOnValidationSkip,
        Beam.maxRetryCount = maxRetryCount,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.onboardingType = onboardingType,
        Beam.onlyImageVerificationStatusLookupRequired = onlyImageVerificationStatusLookupRequired,
        Beam.order = order,
        Beam.permitType = permitType,
        Beam.rcNumberPrefixList = rcNumberPrefixList,
        Beam.role = role,
        Beam.rolesAllowedToUploadDocumentText = Kernel.Prelude.map (Data.Text.pack . Kernel.Prelude.show) Kernel.Prelude.<$> rolesAllowedToUploadDocument,
        Beam.supportedVehicleClassesJSON = getConfigJSON supportedVehicleClasses,
        Beam.title = title,
        Beam.useLatestImageForStatus = useLatestImageForStatus,
        Beam.vehicleCategory = vehicleCategory,
        Beam.vehicleClassCheckType = vehicleClassCheckType,
        Beam.createdAt = createdAt,
        Beam.updatedAt = updatedAt
      }
