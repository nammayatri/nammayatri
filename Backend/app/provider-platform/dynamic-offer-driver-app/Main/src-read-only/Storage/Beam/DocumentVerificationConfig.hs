{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.DocumentVerificationConfig where

import qualified Data.Aeson
import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.DocumentOnboardingStage
import qualified Domain.Types.DocumentVerificationConfig
import qualified Domain.Types.FleetOwnership
import qualified Domain.Types.Person
import qualified Domain.Types.VehicleCategory
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Tools.Beam.UtilsTH

data DocumentVerificationConfigT f = DocumentVerificationConfigT
  { aiImageVerificationEnabled :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    allowLicenseTransfer :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    allowNonTransportVehicle :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    applicableTo :: B.C f (Kernel.Prelude.Maybe Domain.Types.DocumentVerificationConfig.DocumentApplicableType),
    checkExpiry :: B.C f Kernel.Prelude.Bool,
    checkExtraction :: B.C f Kernel.Prelude.Bool,
    dependencyDocumentType :: B.C f [Domain.Types.DocumentVerificationConfig.DocumentType],
    description :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    disableWarning :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    doNotValidateDuringOnboarding :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    doStrictVerifcation :: B.C f Kernel.Prelude.Bool,
    documentCategory :: B.C f (Kernel.Prelude.Maybe Domain.Types.DocumentVerificationConfig.DocumentCategory),
    documentFieldsJSON :: B.C f (Kernel.Prelude.Maybe Data.Aeson.Value),
    documentFlowGrouping :: B.C f (Kernel.Prelude.Maybe Domain.Types.DocumentVerificationConfig.DocumentFlowGrouping),
    documentOnboardingStage :: B.C f (Kernel.Prelude.Maybe Domain.Types.DocumentOnboardingStage.DocumentOnboardingStage),
    documentType :: B.C f Domain.Types.DocumentVerificationConfig.DocumentType,
    faceMatchSourceDoc :: B.C f (Kernel.Prelude.Maybe Domain.Types.DocumentVerificationConfig.DocumentType),
    failedAttemptLimit :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int),
    failedAttemptWindowSeconds :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int),
    filterForOldApks :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    forceImageVerification :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    isApprovalSupported :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    isDefaultEnabledOnManualVerification :: B.C f Kernel.Prelude.Bool,
    isDefaultVerifiedOnManualVerification :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    isDisabled :: B.C f Kernel.Prelude.Bool,
    isHidden :: B.C f Kernel.Prelude.Bool,
    isImageValidationRequired :: B.C f Kernel.Prelude.Bool,
    isMandatory :: B.C f Kernel.Prelude.Bool,
    isMandatoryForEnabling :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    isReminderSupported :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    markImageValidOnValidationSkip :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    maxRetryCount :: B.C f Kernel.Prelude.Int,
    merchantId :: B.C f Kernel.Prelude.Text,
    merchantOperatingCityId :: B.C f Kernel.Prelude.Text,
    onboardingType :: B.C f Domain.Types.FleetOwnership.OnboardingType,
    onlyImageVerificationStatusLookupRequired :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    order :: B.C f Kernel.Prelude.Int,
    permitType :: B.C f (Kernel.Prelude.Maybe Domain.Types.DocumentVerificationConfig.DocumentPermitType),
    rcNumberPrefixList :: B.C f [Kernel.Prelude.Text],
    role :: B.C f Domain.Types.Person.Role,
    rolesAllowedToUploadDocumentText :: B.C f (Kernel.Prelude.Maybe [Kernel.Prelude.Text]),
    supportedVehicleClassesJSON :: B.C f Data.Aeson.Value,
    title :: B.C f Kernel.Prelude.Text,
    useLatestImageForStatus :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    vehicleCategory :: B.C f Domain.Types.VehicleCategory.VehicleCategory,
    vehicleClassCheckType :: B.C f Domain.Types.DocumentVerificationConfig.VehicleClassCheckType,
    createdAt :: B.C f Kernel.Prelude.UTCTime,
    updatedAt :: B.C f Kernel.Prelude.UTCTime
  }
  deriving (Generic, B.Beamable)

instance B.Table DocumentVerificationConfigT where
  data PrimaryKey DocumentVerificationConfigT f
    = DocumentVerificationConfigId
        (B.C f Domain.Types.DocumentVerificationConfig.DocumentType)
        (B.C f Kernel.Prelude.Text)
        (B.C f Domain.Types.FleetOwnership.OnboardingType)
        (B.C f (Kernel.Prelude.Maybe Domain.Types.DocumentVerificationConfig.DocumentPermitType))
        (B.C f Domain.Types.Person.Role)
        (B.C f Domain.Types.VehicleCategory.VehicleCategory)
    deriving (Generic, B.Beamable)
  primaryKey = DocumentVerificationConfigId <$> documentType <*> merchantOperatingCityId <*> onboardingType <*> permitType <*> role <*> vehicleCategory

type DocumentVerificationConfig = DocumentVerificationConfigT Identity

$(enableKVPG ''DocumentVerificationConfigT ['documentType, 'merchantOperatingCityId, 'onboardingType, 'permitType, 'role, 'vehicleCategory] [])

$(mkTableInstances ''DocumentVerificationConfigT "document_verification_config")
