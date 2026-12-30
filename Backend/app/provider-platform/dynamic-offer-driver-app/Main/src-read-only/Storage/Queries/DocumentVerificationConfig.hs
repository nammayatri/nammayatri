{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Queries.DocumentVerificationConfig (module Storage.Queries.DocumentVerificationConfig, module ReExport) where

import qualified Data.Text
import qualified Domain.Types.DocumentVerificationConfig
import qualified Domain.Types.FleetOwnership
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Domain.Types.VehicleCategory
import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Sequelize as Se
import qualified Storage.Beam.DocumentVerificationConfig as Beam
import Storage.Queries.DocumentVerificationConfigExtra as ReExport
import Storage.Queries.Transformers.DocumentVerificationConfig

create :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.DocumentVerificationConfig.DocumentVerificationConfig -> m ()
create = createWithKV

createMany :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [Domain.Types.DocumentVerificationConfig.DocumentVerificationConfig] -> m ()
createMany = traverse_ create

findAllByMerchantOpCityIdAndPermitType ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Maybe Int ->
  Maybe Int ->
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  Kernel.Prelude.Maybe Domain.Types.DocumentVerificationConfig.DocumentPermitType ->
  m [Domain.Types.DocumentVerificationConfig.DocumentVerificationConfig]
findAllByMerchantOpCityIdAndPermitType limit offset merchantOperatingCityId permitType = do
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId),
          Se.Is Beam.permitType $ Se.Eq permitType
        ]
    ]
    (Se.Asc Beam.order)
    limit
    offset

findByPrimaryKey ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Domain.Types.DocumentVerificationConfig.DocumentType ->
  Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  Domain.Types.FleetOwnership.OnboardingType ->
  Kernel.Prelude.Maybe Domain.Types.DocumentVerificationConfig.DocumentPermitType ->
  Domain.Types.Person.Role ->
  Domain.Types.VehicleCategory.VehicleCategory ->
  m (Maybe Domain.Types.DocumentVerificationConfig.DocumentVerificationConfig)
findByPrimaryKey documentType merchantOperatingCityId onboardingType permitType role vehicleCategory = do
  findOneWithKV
    [ Se.And
        [ Se.Is Beam.documentType $ Se.Eq documentType,
          Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId),
          Se.Is Beam.onboardingType $ Se.Eq onboardingType,
          Se.Is Beam.permitType $ Se.Eq permitType,
          Se.Is Beam.role $ Se.Eq role,
          Se.Is Beam.vehicleCategory $ Se.Eq vehicleCategory
        ]
    ]

updateByPrimaryKey :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Domain.Types.DocumentVerificationConfig.DocumentVerificationConfig -> m ()
updateByPrimaryKey (Domain.Types.DocumentVerificationConfig.DocumentVerificationConfig {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.aiImageVerificationEnabled aiImageVerificationEnabled,
      Se.Set Beam.allowLicenseTransfer allowLicenseTransfer,
      Se.Set Beam.allowNonTransportVehicle allowNonTransportVehicle,
      Se.Set Beam.applicableTo (Kernel.Prelude.Just applicableTo),
      Se.Set Beam.checkExpiry checkExpiry,
      Se.Set Beam.checkExtraction checkExtraction,
      Se.Set Beam.dependencyDocumentType dependencyDocumentType,
      Se.Set Beam.description description,
      Se.Set Beam.disableWarning disableWarning,
      Se.Set Beam.doNotValidateDuringOnboarding doNotValidateDuringOnboarding,
      Se.Set Beam.doStrictVerifcation doStrictVerifcation,
      Se.Set Beam.documentCategory documentCategory,
      Se.Set Beam.documentFieldsJSON (mkDocumentFieldsJSON documentFields),
      Se.Set Beam.documentFlowGrouping documentFlowGrouping,
      Se.Set Beam.documentOnboardingStage documentOnboardingStage,
      Se.Set Beam.faceMatchSourceDoc faceMatchSourceDoc,
      Se.Set Beam.failedAttemptLimit failedAttemptLimit,
      Se.Set Beam.failedAttemptWindowSeconds failedAttemptWindowSeconds,
      Se.Set Beam.filterForOldApks filterForOldApks,
      Se.Set Beam.forceImageVerification forceImageVerification,
      Se.Set Beam.isApprovalSupported isApprovalSupported,
      Se.Set Beam.isDefaultEnabledOnManualVerification isDefaultEnabledOnManualVerification,
      Se.Set Beam.isDefaultVerifiedOnManualVerification isDefaultVerifiedOnManualVerification,
      Se.Set Beam.isDisabled isDisabled,
      Se.Set Beam.isHidden isHidden,
      Se.Set Beam.isImageValidationRequired isImageValidationRequired,
      Se.Set Beam.isMandatory isMandatory,
      Se.Set Beam.isMandatoryForEnabling isMandatoryForEnabling,
      Se.Set Beam.isReminderSupported isReminderSupported,
      Se.Set Beam.markImageValidOnValidationSkip markImageValidOnValidationSkip,
      Se.Set Beam.maxRetryCount maxRetryCount,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.onlyImageVerificationStatusLookupRequired onlyImageVerificationStatusLookupRequired,
      Se.Set Beam.order order,
      Se.Set Beam.rcNumberPrefixList rcNumberPrefixList,
      Se.Set Beam.rolesAllowedToUploadDocumentText (Kernel.Prelude.map (Data.Text.pack . Kernel.Prelude.show) Kernel.Prelude.<$> rolesAllowedToUploadDocument),
      Se.Set Beam.supportedVehicleClassesJSON (getConfigJSON supportedVehicleClasses),
      Se.Set Beam.title title,
      Se.Set Beam.useLatestImageForStatus useLatestImageForStatus,
      Se.Set Beam.vehicleClassCheckType vehicleClassCheckType,
      Se.Set Beam.updatedAt _now
    ]
    [ Se.And
        [ Se.Is Beam.documentType $ Se.Eq documentType,
          Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId),
          Se.Is Beam.onboardingType $ Se.Eq onboardingType,
          Se.Is Beam.permitType $ Se.Eq permitType,
          Se.Is Beam.role $ Se.Eq role,
          Se.Is Beam.vehicleCategory $ Se.Eq vehicleCategory
        ]
    ]
