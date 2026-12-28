{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.DriverOnboardingV2 where

import qualified Dashboard.Common
import Data.OpenApi (ToSchema)
import qualified Domain.Action.UI.DriverOnboarding.VehicleRegistrationCertificate
import qualified Domain.Types.Common
import qualified Domain.Types.DocumentFieldConstraints
import qualified Domain.Types.DocumentOnboardingStage
import qualified Domain.Types.DocumentVerificationConfig
import qualified Domain.Types.DriverInformation
import qualified Domain.Types.DriverPanCard
import qualified Domain.Types.DriverPreferencePolicy
import qualified Domain.Types.Extra.MerchantPaymentMethod
import qualified Domain.Types.FareParameters
import qualified Domain.Types.FarePolicy
import qualified Domain.Types.FleetDriverAssociation
import qualified Domain.Types.FleetOwnership
import qualified Domain.Types.Image
import qualified Domain.Types.Person
import qualified Domain.Types.TranslationKey
import qualified Domain.Types.VehicleCategory
import EulerHS.Prelude hiding (id)
import qualified Kernel.External.Payment.Interface.Types
import qualified Kernel.External.Payment.Stripe.Types
import qualified Kernel.External.Verification.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import Servant
import qualified Servant.Client.Core
import qualified SharedLogic.DriverOnboarding.VehicleDocs
import Tools.Auth

data AadhaarCardReq = AadhaarCardReq
  { aadhaarBackImageId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Image.Image),
    aadhaarFrontImageId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Image.Image),
    address :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    consent :: Kernel.Prelude.Bool,
    consentTimestamp :: Kernel.Prelude.UTCTime,
    dateOfBirth :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    maskedAadhaarNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    nameOnCard :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    transactionId :: Kernel.Prelude.Text,
    validationStatus :: ValidationStatus
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data AirConditionedTier = AirConditionedTier
  { isWorking :: Kernel.Prelude.Bool,
    restrictionMessage :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    usageRestrictionType :: Domain.Types.DriverInformation.AirConditionedRestrictionType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data AutoAcceptanceInfo = AutoAcceptanceInfo
  { isSelected :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    minWalletBalanceRequired :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    mode :: Kernel.Prelude.Maybe Dashboard.Common.AutoAcceptanceMode
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data BankAccountLinkResp = BankAccountLinkResp
  { accountLink :: Servant.Client.Core.BaseUrl,
    accountUrlExpiry :: Kernel.Prelude.UTCTime,
    chargesEnabled :: Kernel.Prelude.Bool,
    detailsSubmitted :: Kernel.Prelude.Bool,
    paymentMode :: Domain.Types.Extra.MerchantPaymentMethod.PaymentMode,
    payoutsEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data BankAccountResp = BankAccountResp
  { bankAccountLast4 :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bankName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    chargesEnabled :: Kernel.Prelude.Bool,
    detailsSubmitted :: Kernel.Prelude.Bool,
    futureRequirements :: Kernel.Prelude.Maybe Kernel.External.Payment.Interface.Types.RequirementsInfo,
    paymentMode :: Domain.Types.Extra.MerchantPaymentMethod.PaymentMode,
    payoutsEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    requirements :: Kernel.Prelude.Maybe Kernel.External.Payment.Interface.Types.RequirementsInfo,
    stripeLegalEntityName :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CommonDocumentReq = CommonDocumentReq
  { documentData :: Kernel.Prelude.Text,
    documentType :: Domain.Types.DocumentVerificationConfig.DocumentType,
    imageId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Image.Image),
    registrationNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DLTakeoverReq = DLTakeoverReq
  { dateOfIssue :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    dlImageId1 :: Kernel.Types.Id.Id Domain.Types.Image.Image,
    dlImageId2 :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Image.Image),
    driverDateOfBirth :: Kernel.Prelude.UTCTime,
    driverLicenseNumber :: Kernel.Prelude.Text,
    selfieFileExtension :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    selfieImage :: Kernel.Prelude.Text,
    selfieTransactionId :: Kernel.Prelude.Text,
    vehicleCategory :: Kernel.Prelude.Maybe Domain.Types.VehicleCategory.VehicleCategory
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DigiLockerInitiateReq = DigiLockerInitiateReq {vehicleCategory :: Domain.Types.VehicleCategory.VehicleCategory}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DigiLockerInitiateResp = DigiLockerInitiateResp {authorizationUrl :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DocumentOnboardingStageAPIEntity = DocumentOnboardingStageAPIEntity
  { applicableTo :: Domain.Types.DocumentVerificationConfig.DocumentApplicableType,
    description :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    guidelines :: Kernel.Prelude.Maybe [ImageInfo],
    hint :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    media :: Kernel.Prelude.Maybe [MediaInfo],
    order :: Kernel.Prelude.Int,
    stage :: Domain.Types.DocumentOnboardingStage.DocumentOnboardingStage,
    stageDependency :: [Domain.Types.DocumentOnboardingStage.DocumentOnboardingStage],
    title :: Domain.Types.TranslationKey.TranslatedText,
    vehicleCategory :: Domain.Types.VehicleCategory.VehicleCategory
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DocumentVerificationConfigAPIEntity = DocumentVerificationConfigAPIEntity
  { applicableTo :: Domain.Types.DocumentVerificationConfig.DocumentApplicableType,
    checkExpiry :: Kernel.Prelude.Bool,
    checkExtraction :: Kernel.Prelude.Bool,
    dependencyDocumentType :: [Domain.Types.DocumentVerificationConfig.DocumentType],
    description :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    disableWarning :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    doNotValidateDuringOnboarding :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    doStrictVerification :: Kernel.Prelude.Bool,
    documentCategory :: Kernel.Prelude.Maybe Domain.Types.DocumentVerificationConfig.DocumentCategory,
    documentFields :: Kernel.Prelude.Maybe [FieldInfo],
    documentFlowGrouping :: Domain.Types.DocumentVerificationConfig.DocumentFlowGrouping,
    documentOnboardingStage :: Kernel.Prelude.Maybe Domain.Types.DocumentOnboardingStage.DocumentOnboardingStage,
    documentType :: Domain.Types.DocumentVerificationConfig.DocumentType,
    filterForOldApks :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isApprovalSupported :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isDisabled :: Kernel.Prelude.Bool,
    isHidden :: Kernel.Prelude.Bool,
    isMandatory :: Kernel.Prelude.Bool,
    isMandatoryForEnabling :: Kernel.Prelude.Bool,
    isReminderSupported :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    onboardingStage :: Kernel.Prelude.Maybe DocumentOnboardingStageAPIEntity,
    onboardingType :: Domain.Types.FleetOwnership.OnboardingType,
    rcNumberPrefixList :: [Kernel.Prelude.Text],
    rolesAllowedToUploadDocument :: Kernel.Prelude.Maybe [Domain.Types.Person.Role],
    title :: Domain.Types.TranslationKey.TranslatedText,
    verificationProvidersPriorityList :: Kernel.Prelude.Maybe [Kernel.External.Verification.Types.VerificationService]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DocumentVerificationConfigList = DocumentVerificationConfigList
  { ambulances :: Kernel.Prelude.Maybe [DocumentVerificationConfigAPIEntity],
    autos :: Kernel.Prelude.Maybe [DocumentVerificationConfigAPIEntity],
    bikes :: Kernel.Prelude.Maybe [DocumentVerificationConfigAPIEntity],
    boat :: Kernel.Prelude.Maybe [DocumentVerificationConfigAPIEntity],
    bus :: Kernel.Prelude.Maybe [DocumentVerificationConfigAPIEntity],
    cabs :: Kernel.Prelude.Maybe [DocumentVerificationConfigAPIEntity],
    toto :: Kernel.Prelude.Maybe [DocumentVerificationConfigAPIEntity],
    trucks :: Kernel.Prelude.Maybe [DocumentVerificationConfigAPIEntity]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DriverGstinReq = DriverGstinReq
  { gstNumber :: Kernel.Prelude.Text,
    imageId1 :: Kernel.Types.Id.Id Domain.Types.Image.Image,
    imageId2 :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Image.Image),
    transactionId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    validationStatus :: Kernel.Prelude.Maybe ValidationStatus,
    verifiedBy :: Kernel.Prelude.Maybe Domain.Types.DriverPanCard.VerifiedBy
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DriverPanReq = DriverPanReq
  { consent :: Kernel.Prelude.Bool,
    consentTimestamp :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    dateOfBirth :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    docType :: Kernel.Prelude.Maybe Domain.Types.DriverPanCard.PanType,
    imageId1 :: Kernel.Types.Id.Id Domain.Types.Image.Image,
    imageId2 :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Image.Image),
    nameOnCard :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    nameOnGovtDB :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    panNumber :: Kernel.Prelude.Text,
    transactionId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    validationStatus :: Kernel.Prelude.Maybe ValidationStatus,
    verifiedBy :: Kernel.Prelude.Maybe Domain.Types.DriverPanCard.VerifiedBy
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DriverVehicleServiceTier = DriverVehicleServiceTier
  { airConditioned :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    autoAcceptance :: Kernel.Prelude.Maybe AutoAcceptanceInfo,
    driverRating :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    isDefault :: Kernel.Prelude.Bool,
    isSelected :: Kernel.Prelude.Bool,
    isUsageRestricted :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    longDescription :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    luggageCapacity :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    name :: Domain.Types.TranslationKey.TranslatedText,
    priority :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    seatingCapacity :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    serviceTierType :: Domain.Types.Common.ServiceTierType,
    shortDescription :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    vehicleRating :: Kernel.Prelude.Maybe Kernel.Prelude.Double
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DriverVehicleServiceTiers = DriverVehicleServiceTiers
  { airConditioned :: Kernel.Prelude.Maybe AirConditionedTier,
    autoAcceptLockedByFleet :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    canSwitchToInterCity :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    canSwitchToIntraCity :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    canSwitchToRental :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enableForAirport :: Domain.Types.DriverInformation.AirportRestrictionType,
    preferenceControls :: Kernel.Prelude.Maybe [Domain.Types.DriverPreferencePolicy.PreferenceControl],
    tiers :: [DriverVehicleServiceTier]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FarePolicyHour
  = Peak
  | NonPeak
  | Night
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FieldInfo = FieldInfo
  { _type :: Domain.Types.DocumentVerificationConfig.FieldType,
    description :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    descriptionUrl :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    dropdownValues :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    fieldConstraints :: Kernel.Prelude.Maybe Domain.Types.DocumentFieldConstraints.FieldConstraints,
    fields :: Kernel.Prelude.Maybe [FieldInfo],
    hint :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    images :: Kernel.Prelude.Maybe [ImageInfo],
    isMandatory :: Kernel.Prelude.Bool,
    name :: Domain.Types.TranslationKey.TranslatedText,
    placeholder :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    regexValidation :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    requestKey :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FleetInfo = FleetInfo
  { address :: Kernel.Prelude.Maybe Kernel.External.Payment.Stripe.Types.Address,
    associatedTill :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    chargesEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    consentGiven :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    createdAt :: Kernel.Prelude.UTCTime,
    fleetName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    id :: Kernel.Prelude.Text,
    isActive :: Kernel.Prelude.Bool,
    isAssociated :: Kernel.Prelude.Bool,
    ownerName :: Kernel.Prelude.Text,
    phoneNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    requestReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    requestedBy :: Kernel.Prelude.Maybe Domain.Types.FleetDriverAssociation.RequestedBy,
    responseReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

newtype FleetRCListRes = FleetRCListRes {rcs :: [Domain.Action.UI.DriverOnboarding.VehicleRegistrationCertificate.LinkedRC]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

newtype GetLiveSelfieResp = GetLiveSelfieResp {image :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data HVSdkCallLogReq = HVSdkCallLogReq
  { callbackResponse :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    docType :: Kernel.Prelude.Maybe Domain.Types.DocumentVerificationConfig.DocumentType,
    failureReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    hvFlowId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    status :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    txnId :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ImageInfo = ImageInfo {imageUrl :: Kernel.Prelude.Maybe Kernel.Prelude.Text, text :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText, title :: Domain.Types.TranslationKey.TranslatedText}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data LinkToFleetReq = LinkToFleetReq
  { fleetOwnerId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    isRevoke :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    onboardingVehicleCategory :: Kernel.Prelude.Maybe Domain.Types.VehicleCategory.VehicleCategory,
    requestReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data MediaInfo = MediaInfo
  { description :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    thumbnailUrl :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    title :: Domain.Types.TranslationKey.TranslatedText,
    url :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnboardingFlowAPIEntity = OnboardingFlowAPIEntity
  { content :: Domain.Types.TranslationKey.TranslatedText,
    iconUrl :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    onboardingType :: Domain.Types.FleetOwnership.OnboardingType,
    order :: Kernel.Prelude.Int,
    title :: Domain.Types.TranslationKey.TranslatedText,
    vehicleCategory :: Domain.Types.VehicleCategory.VehicleCategory,
    vehicleType :: Domain.Types.FleetOwnership.VehicleType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PullDocumentReq = PullDocumentReq {docType :: Domain.Types.DocumentVerificationConfig.DocumentType, drivingLicenseNumber :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RCTakeoverPhotoReq = RCTakeoverPhotoReq {image :: Kernel.Prelude.Text, rcNo :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RCTakeoverPhotoResp = RCTakeoverPhotoResp
  { inputs :: Kernel.Prelude.Maybe RCTakeoverPhotoScores,
    reason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    result :: RCTakeoverPhotoResult,
    takeoverScore :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    vehicleType :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RCTakeoverPhotoResult
  = VALID
  | INVALID
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RCTakeoverPhotoScores = RCTakeoverPhotoScores {isRealPhoto :: Kernel.Prelude.Double, photoQuality :: Kernel.Prelude.Double, plateMatchesRc :: Kernel.Prelude.Double, plateVisible :: Kernel.Prelude.Double}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RateCardItem = RateCardItem {price :: Kernel.Types.Common.Money, priceWithCurrency :: Kernel.Types.Common.PriceItemAPIEntity, title :: Kernel.Prelude.Text}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RateCardResp = RateCardResp
  { fareParams :: Domain.Types.FareParameters.FareParameters,
    farePolicyHour :: FarePolicyHour,
    farePolicyId :: Kernel.Types.Id.Id Domain.Types.FarePolicy.FarePolicy,
    perKmRate :: Kernel.Types.Common.PriceAPIEntity,
    perMinuteRate :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    rateCardItems :: [RateCardItem],
    serviceTierType :: Domain.Types.Common.ServiceTierType,
    totalFare :: Kernel.Types.Common.PriceAPIEntity,
    tripCategory :: Domain.Types.Common.TripCategory
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RcVerifyStatusResp = RcVerifyStatusResp
  { approved :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    documents :: [SharedLogic.DriverOnboarding.VehicleDocs.DocumentStatusItem],
    registrationNo :: Kernel.Prelude.Text,
    verified :: Kernel.Prelude.Bool
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SSNReq = SSNReq {ssn :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ShareLinkRes = ShareLinkRes {expiresAt :: Kernel.Prelude.UTCTime, link :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TDSCertificateData = TDSCertificateData {overallTdsAmount :: Kernel.Types.Common.HighPrecMoney, tdsCertificates :: [TDSInvoiceEntry]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TDSCertificateValidationError = TDSCertificateValidationError {errorMessage :: Kernel.Prelude.Text, field :: Kernel.Prelude.Text, invoiceId :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TDSInvoiceEntry = TDSInvoiceEntry
  { assessmentYear :: Kernel.Prelude.Text,
    baseValue :: Kernel.Types.Common.HighPrecMoney,
    gst :: Kernel.Types.Common.HighPrecMoney,
    invoiceDate :: Kernel.Prelude.UTCTime,
    invoiceId :: Kernel.Prelude.Text,
    invoiceNumber :: Kernel.Prelude.Text,
    invoiceValue :: Kernel.Types.Common.HighPrecMoney,
    quarter :: Kernel.Prelude.Text,
    tanNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tdsAmountAgainstInvoice :: Kernel.Types.Common.HighPrecMoney,
    tdsCertificateNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

newtype UpdateAirConditionUpdateRequest = UpdateAirConditionUpdateRequest {isAirConditioned :: Kernel.Prelude.Bool}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data UpdateAirConditionedTierReq = UpdateAirConditionedTierReq
  { isWorking :: Kernel.Prelude.Bool,
    restrictionMessage :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    usageRestrictionType :: Domain.Types.DriverInformation.AirConditionedRestrictionType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data UpdateServiceTierReq = UpdateServiceTierReq
  { airConditioned :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    autoAcceptance :: Kernel.Prelude.Maybe AutoAcceptanceInfo,
    driverRating :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    isDefault :: Kernel.Prelude.Bool,
    isSelected :: Kernel.Prelude.Bool,
    isUsageRestricted :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    longDescription :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    luggageCapacity :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    name :: Kernel.Prelude.Text,
    priority :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    seatingCapacity :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    serviceTierType :: Domain.Types.Common.ServiceTierType,
    shortDescription :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleRating :: Kernel.Prelude.Maybe Kernel.Prelude.Double
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data UpdateServiceTiersReq = UpdateServiceTiersReq
  { airConditioned :: Kernel.Prelude.Maybe UpdateAirConditionedTierReq,
    autoAcceptLockedByFleet :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    canSwitchToInterCity :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    canSwitchToIntraCity :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    canSwitchToRental :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enableForAirport :: Domain.Types.DriverInformation.AirportRestrictionType,
    tiers :: [UpdateServiceTierReq]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ValidationStatus
  = APPROVED
  | DECLINED
  | AUTO_APPROVED
  | AUTO_DECLINED
  | NEEDS_REVIEW
  deriving stock (Eq, Show, Generic, Read)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data VehiclePhotosResp = VehiclePhotosResp
  { back :: [Kernel.Prelude.Text],
    backInterior :: [Kernel.Prelude.Text],
    front :: [Kernel.Prelude.Text],
    frontInterior :: [Kernel.Prelude.Text],
    left :: [Kernel.Prelude.Text],
    odometer :: [Kernel.Prelude.Text],
    right :: [Kernel.Prelude.Text]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data VerifyBankAccReq = VerifyBankAccReq {bankAccountNo :: Kernel.Prelude.Text, bankIfscCode :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
