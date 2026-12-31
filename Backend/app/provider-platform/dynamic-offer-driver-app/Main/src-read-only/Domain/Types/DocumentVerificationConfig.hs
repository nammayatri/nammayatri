{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.DocumentVerificationConfig where

import Data.Aeson
import qualified Domain.Types.DocumentFieldConstraints
import qualified Domain.Types.DocumentOnboardingStage
import qualified Domain.Types.FleetOwnership
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Domain.Types.VehicleCategory
import qualified Domain.Types.VehicleVariant
import Kernel.Prelude
import qualified Kernel.Types.Id
import Kernel.Utils.TH
import qualified Tools.Beam.UtilsTH

data DocumentVerificationConfig = DocumentVerificationConfig
  { aiImageVerificationEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    allowLicenseTransfer :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    allowNonTransportVehicle :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    applicableTo :: Domain.Types.DocumentVerificationConfig.DocumentApplicableType,
    checkExpiry :: Kernel.Prelude.Bool,
    checkExtraction :: Kernel.Prelude.Bool,
    dependencyDocumentType :: [Domain.Types.DocumentVerificationConfig.DocumentType],
    description :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    disableWarning :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    doNotValidateDuringOnboarding :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    doStrictVerifcation :: Kernel.Prelude.Bool,
    documentCategory :: Kernel.Prelude.Maybe Domain.Types.DocumentVerificationConfig.DocumentCategory,
    documentFields :: Kernel.Prelude.Maybe [Domain.Types.DocumentVerificationConfig.FieldInfo],
    documentFlowGrouping :: Kernel.Prelude.Maybe Domain.Types.DocumentVerificationConfig.DocumentFlowGrouping,
    documentOnboardingStage :: Kernel.Prelude.Maybe Domain.Types.DocumentOnboardingStage.DocumentOnboardingStage,
    documentType :: Domain.Types.DocumentVerificationConfig.DocumentType,
    faceMatchSourceDoc :: Kernel.Prelude.Maybe Domain.Types.DocumentVerificationConfig.DocumentType,
    failedAttemptLimit :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    failedAttemptWindowSeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    filterForOldApks :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    forceImageVerification :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isApprovalSupported :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isDefaultEnabledOnManualVerification :: Kernel.Prelude.Bool,
    isDefaultVerifiedOnManualVerification :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isDisabled :: Kernel.Prelude.Bool,
    isHidden :: Kernel.Prelude.Bool,
    isImageValidationRequired :: Kernel.Prelude.Bool,
    isMandatory :: Kernel.Prelude.Bool,
    isMandatoryForEnabling :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isReminderSupported :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    markImageValidOnValidationSkip :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    maxRetryCount :: Kernel.Prelude.Int,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    onboardingType :: Domain.Types.FleetOwnership.OnboardingType,
    onlyImageVerificationStatusLookupRequired :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    order :: Kernel.Prelude.Int,
    permitType :: Kernel.Prelude.Maybe Domain.Types.DocumentVerificationConfig.DocumentPermitType,
    rcNumberPrefixList :: [Kernel.Prelude.Text],
    role :: Domain.Types.Person.Role,
    rolesAllowedToUploadDocument :: Kernel.Prelude.Maybe [Domain.Types.Person.Role],
    supportedVehicleClasses :: Domain.Types.DocumentVerificationConfig.SupportedVehicleClasses,
    title :: Kernel.Prelude.Text,
    useLatestImageForStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    vehicleCategory :: Domain.Types.VehicleCategory.VehicleCategory,
    vehicleClassCheckType :: Domain.Types.DocumentVerificationConfig.VehicleClassCheckType,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data DocumentApplicableType
  = FLEET
  | INDIVIDUAL
  | FLEET_AND_INDIVIDUAL
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

data DocumentCategory
  = Driver
  | Vehicle
  | Permission
  | Training
  | Fleet
  | SelfDeclaration
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data DocumentFlowGrouping
  = COMMON
  | STANDARD
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data DocumentPermitType
  = NONE
  | PICNIC
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data DocumentType
  = DriverLicense
  | VehicleRegistrationCertificate
  | Permissions
  | SubscriptionPlan
  | ProfilePhoto
  | AadhaarCard
  | PanCard
  | VehiclePermit
  | VehicleFitnessCertificate
  | VehicleInsurance
  | VehiclePUC
  | ProfileDetails
  | SocialSecurityNumber
  | VehicleInspectionForm
  | DriverInspectionForm
  | TrainingForm
  | UploadProfile
  | GSTCertificate
  | BackgroundVerification
  | VehicleFront
  | VehicleBack
  | VehicleRight
  | VehicleLeft
  | VehicleFrontInterior
  | VehicleBackInterior
  | VehicleNOC
  | BusinessLicense
  | Odometer
  | InspectionHub
  | DriverInspectionHub
  | KIWADriverCard
  | KIWATaxiPermit
  | KvKChamberOfCommerceRegistration
  | TAXDetails
  | BankingDetails
  | VehicleDetails
  | SchipolAirportAgreement
  | SchipolSmartcardProof
  | TXQualityMark
  | TaxiDriverPermit
  | TaxiTransportLicense
  | FinnishIDResidencePermit
  | BusinessRegistrationExtract
  | PersonalId
  | LDCCertificate
  | TDSCertificate
  | TANCertificate
  | UDYAMCertificate
  | LocalResidenceProof
  | PoliceVerificationCertificate
  | DrivingSchoolCertificate
  | PanAadhaarLinkage
  | VoterIdCard
  | OperatorPartnerCode
  | MedicalCertificate
  | Rating
  | BotApproval
  | NomineeDetails
  | DriverVehicleNOC
  | FleetRegistration
  | NationalID
  | WorkingHoursMeter
  | IndividualLegalEntityId
  | IndividualTAXDetails
  | IndividualCompanyDetails
  | LegalEntityLegalEntityId
  | LegalEntityTAXDetails
  | LegalEntityCompanyDetails
  | TermsAndConditions
  | LedgerAdjustmentProof
  | BusinessAgreement
  | RoadTax
  | SpeedLimiter
  | ChallanStatus
  | ApplicantAadhaar
  | DriverAadhaar
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema, Bounded, Enum)

data FieldInfo = FieldInfo
  { _type :: Domain.Types.DocumentVerificationConfig.FieldType,
    description :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    descriptionUrl :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    dropdownValues :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    fieldConstraints :: Kernel.Prelude.Maybe Domain.Types.DocumentFieldConstraints.FieldConstraints,
    fields :: Kernel.Prelude.Maybe [Domain.Types.DocumentVerificationConfig.FieldInfo],
    hint :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    images :: Kernel.Prelude.Maybe [Domain.Types.DocumentVerificationConfig.ImageInfo],
    isMandatory :: Kernel.Prelude.Bool,
    isUnique :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    name :: Kernel.Prelude.Text,
    placeholder :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    regexValidation :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    requestKey :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data FieldType
  = FieldText
  | FieldInt
  | FieldDouble
  | FieldDropdown
  | FieldImage
  | FieldObject
  | FieldArray
  | FieldDate
  | FieldYear
  | FieldBool
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data ImageInfo = ImageInfo {imageUrl :: Kernel.Prelude.Maybe Kernel.Prelude.Text, text :: Kernel.Prelude.Maybe Kernel.Prelude.Text, title :: Kernel.Prelude.Text}
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data SupportedVehicleClasses
  = DLValidClasses [Kernel.Prelude.Text]
  | RCValidClasses [Domain.Types.DocumentVerificationConfig.VehicleClassVariantMap]
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data VehicleClassCheckType
  = Infix
  | Prefix
  | Suffix
  | Exact
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data VehicleClassVariantMap = VehicleClassVariantMap
  { bodyType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    manufacturer :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    manufacturerModel :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    priority :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    reviewRequired :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    vehicleCapacity :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    vehicleClass :: Kernel.Prelude.Text,
    vehicleModel :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleVariant :: Domain.Types.VehicleVariant.VehicleVariant
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema, Eq, Ord, Read)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''DocumentApplicableType)

$(mkHttpInstancesForEnum ''DocumentApplicableType)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''DocumentCategory)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''DocumentFlowGrouping)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''DocumentPermitType)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''DocumentType)

$(mkHttpInstancesForEnum ''DocumentType)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''FieldType)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''SupportedVehicleClasses)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''VehicleClassCheckType)
