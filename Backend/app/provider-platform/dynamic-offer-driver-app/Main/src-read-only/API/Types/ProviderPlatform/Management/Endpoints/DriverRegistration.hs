{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Management.Endpoints.DriverRegistration where

import qualified API.Types.ProviderPlatform.Management.Endpoints.Account
import qualified Dashboard.Common
import qualified Dashboard.Common.Driver
import qualified Dashboard.Common.Merchant
import Data.Aeson
import qualified Data.Aeson
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Domain.Types.TranslationKey
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.External.Payment.Interface.Types
import qualified Kernel.External.Payout.Interface.Types
import qualified Kernel.External.Verification.Interface.Types
import qualified Kernel.External.Verification.Types
import qualified Kernel.Prelude
import qualified Kernel.ServantMultipart
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import Kernel.Types.Common
import Kernel.Types.HideSecrets
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import Kernel.Utils.TH
import Servant

data AadhaarApproveDetails = AadhaarApproveDetails
  { documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image,
    documentImageId2 :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Image),
    aadhaarNumber :: Kernel.Prelude.Text,
    nameOnCard :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    dateOfBirth :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    address :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data AadhaarApproveDetailsT = AadhaarApproveDetailsT {documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image, documentImageId2 :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Image)}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets AadhaarApproveDetails where
  type ReqWithoutSecrets AadhaarApproveDetails = AadhaarApproveDetailsT
  hideSecrets (AadhaarApproveDetails {..}) = (AadhaarApproveDetailsT {..})

data AadhaarCardReq = AadhaarCardReq
  { aadhaarBackImageId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Image),
    aadhaarFrontImageId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Image),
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

data AadhaarCardTReq = AadhaarCardTReq
  { aadhaarBackImageId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Image),
    aadhaarFrontImageId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Image),
    consent :: Kernel.Prelude.Bool,
    consentTimestamp :: Kernel.Prelude.UTCTime,
    dateOfBirth :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    nameOnCard :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    transactionId :: Kernel.Prelude.Text,
    validationStatus :: ValidationStatus
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets AadhaarCardReq where
  type ReqWithoutSecrets AadhaarCardReq = AadhaarCardTReq
  hideSecrets (AadhaarCardReq {..}) = (AadhaarCardTReq {validationStatus = hideSecrets validationStatus, ..})

data AddDriversReq = AddDriversReq {file :: Kernel.Prelude.FilePath}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets AddDriversReq where
  hideSecrets = Kernel.Prelude.identity

data AddDriversResp = AddDriversResp {processedDrivers :: [ProcessedDriverInfo], unprocessedEntities :: [Kernel.Prelude.Text]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data AddVehiclesReq = AddVehiclesReq {file :: Kernel.Prelude.FilePath}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets AddVehiclesReq where
  hideSecrets = Kernel.Prelude.identity

data ApproveDetails
  = RC RCApproveDetails
  | DL DLApproveDetails
  | UploadProfile (Kernel.Types.Id.Id Dashboard.Common.Image)
  | SSNApprove Kernel.Prelude.Text
  | ProfilePhoto (Kernel.Types.Id.Id Dashboard.Common.Image)
  | VehiclePermit VPermitApproveDetails
  | VehiclePUC VPUCApproveDetails
  | VehicleInsurance VInsuranceApproveDetails
  | VehicleFitnessCertificate FitnessApproveDetails
  | VehicleInspectionForm VInspectionApproveDetails
  | Pan PanApproveDetails
  | NOC NOCApproveDetails
  | BusinessLicenseImg BusinessLicenseApproveDetails
  | CommonDocument CommonDocumentApproveDetails
  | Aadhaar AadhaarApproveDetails
  | VehicleFrontImg (Kernel.Types.Id.Id Dashboard.Common.Image)
  | VehicleBackImg (Kernel.Types.Id.Id Dashboard.Common.Image)
  | VehicleRightImg (Kernel.Types.Id.Id Dashboard.Common.Image)
  | VehicleLeftImg (Kernel.Types.Id.Id Dashboard.Common.Image)
  | VehicleFrontInteriorImg (Kernel.Types.Id.Id Dashboard.Common.Image)
  | VehicleBackInteriorImg (Kernel.Types.Id.Id Dashboard.Common.Image)
  | OdometerImg (Kernel.Types.Id.Id Dashboard.Common.Image)
  | LocalResidenceProofApprove LocalResidenceProofApproveDetails
  | PoliceVerificationCertificateImg (Kernel.Types.Id.Id Dashboard.Common.Image)
  | UDYAMApprove UDYAMApproveDetails
  | LDCApprove LDCApproveDetails
  | GSTApprove GSTApproveDetails
  | DriverVehicleNOCImg (Kernel.Types.Id.Id Dashboard.Common.Image)
  | TANApprove TANApproveDetails
  | BusinessAgreementImg (Kernel.Types.Id.Id Dashboard.Common.Image)
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ApproveDetailsT
  = RCT RCApproveDetails
  | DLT DLApproveDetailsT
  | UploadProfileT (Kernel.Types.Id.Id Dashboard.Common.Image)
  | SSNApproveT Kernel.Prelude.Text
  | ProfilePhotoT (Kernel.Types.Id.Id Dashboard.Common.Image)
  | VehiclePermitT VPermitApproveDetailsT
  | VehiclePUCT VPUCApproveDetailsT
  | VehicleInsuranceT VInsuranceApproveDetailsT
  | VehicleFitnessCertificateT FitnessApproveDetailsT
  | VehicleInspectionFormT VInspectionApproveDetails
  | PanT PanApproveDetailsT
  | NOCT NOCApproveDetailsT
  | BusinessLicenseImgT BusinessLicenseApproveDetailsT
  | CommonDocumentT CommonDocumentApproveDetails
  | AadhaarT AadhaarApproveDetailsT
  | VehicleFrontImgT (Kernel.Types.Id.Id Dashboard.Common.Image)
  | VehicleBackImgT (Kernel.Types.Id.Id Dashboard.Common.Image)
  | VehicleRightImgT (Kernel.Types.Id.Id Dashboard.Common.Image)
  | VehicleLeftImgT (Kernel.Types.Id.Id Dashboard.Common.Image)
  | VehicleFrontInteriorImgT (Kernel.Types.Id.Id Dashboard.Common.Image)
  | VehicleBackInteriorImgT (Kernel.Types.Id.Id Dashboard.Common.Image)
  | OdometerImgT (Kernel.Types.Id.Id Dashboard.Common.Image)
  | LocalResidenceProofApproveT LocalResidenceProofApproveDetailsT
  | PoliceVerificationCertificateImgT (Kernel.Types.Id.Id Dashboard.Common.Image)
  | UDYAMApproveT UDYAMApproveDetailsT
  | LDCApproveT LDCApproveDetails
  | GSTApproveT GSTApproveDetailsT
  | DriverVehicleNOCImgT (Kernel.Types.Id.Id Dashboard.Common.Image)
  | TANApproveT TANApproveDetails
  | BusinessAgreementImgT (Kernel.Types.Id.Id Dashboard.Common.Image)
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets ApproveDetails where
  type ReqWithoutSecrets ApproveDetails = ApproveDetailsT
  hideSecrets req = case req of
    RC inner -> RCT (hideSecrets inner)
    DL inner -> DLT (hideSecrets inner)
    UploadProfile inner -> UploadProfileT inner
    SSNApprove inner -> SSNApproveT inner
    ProfilePhoto inner -> ProfilePhotoT inner
    VehiclePermit inner -> VehiclePermitT (hideSecrets inner)
    VehiclePUC inner -> VehiclePUCT (hideSecrets inner)
    VehicleInsurance inner -> VehicleInsuranceT (hideSecrets inner)
    VehicleFitnessCertificate inner -> VehicleFitnessCertificateT (hideSecrets inner)
    VehicleInspectionForm inner -> VehicleInspectionFormT (hideSecrets inner)
    Pan inner -> PanT (hideSecrets inner)
    NOC inner -> NOCT (hideSecrets inner)
    BusinessLicenseImg inner -> BusinessLicenseImgT (hideSecrets inner)
    CommonDocument inner -> CommonDocumentT (hideSecrets inner)
    Aadhaar inner -> AadhaarT (hideSecrets inner)
    VehicleFrontImg inner -> VehicleFrontImgT inner
    VehicleBackImg inner -> VehicleBackImgT inner
    VehicleRightImg inner -> VehicleRightImgT inner
    VehicleLeftImg inner -> VehicleLeftImgT inner
    VehicleFrontInteriorImg inner -> VehicleFrontInteriorImgT inner
    VehicleBackInteriorImg inner -> VehicleBackInteriorImgT inner
    OdometerImg inner -> OdometerImgT inner
    LocalResidenceProofApprove inner -> LocalResidenceProofApproveT (hideSecrets inner)
    PoliceVerificationCertificateImg inner -> PoliceVerificationCertificateImgT inner
    UDYAMApprove inner -> UDYAMApproveT (hideSecrets inner)
    LDCApprove inner -> LDCApproveT (hideSecrets inner)
    GSTApprove inner -> GSTApproveT (hideSecrets inner)
    DriverVehicleNOCImg inner -> DriverVehicleNOCImgT inner
    TANApprove inner -> TANApproveT (hideSecrets inner)
    BusinessAgreementImg inner -> BusinessAgreementImgT inner

data BusinessLicenseApproveDetails = BusinessLicenseApproveDetails {documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image, businessLicenseNumber :: Kernel.Prelude.Text, licenseExpiry :: Kernel.Prelude.UTCTime}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data BusinessLicenseApproveDetailsT = BusinessLicenseApproveDetailsT {documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image, licenseExpiry :: Kernel.Prelude.UTCTime}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets BusinessLicenseApproveDetails where
  type ReqWithoutSecrets BusinessLicenseApproveDetails = BusinessLicenseApproveDetailsT
  hideSecrets (BusinessLicenseApproveDetails {..}) = (BusinessLicenseApproveDetailsT {..})

data CommonDocumentApproveDetails = CommonDocumentApproveDetails {documentId :: Kernel.Types.Id.Id Dashboard.Common.CommonDriverOnboardingDocuments, updatedDocumentData :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets CommonDocumentApproveDetails where
  hideSecrets = Kernel.Prelude.identity

data CommonDocumentCreateReq = CommonDocumentCreateReq
  { documentType :: DocumentType,
    documentData :: Kernel.Prelude.Text,
    imageId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Image),
    registrationNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleCategory :: Kernel.Prelude.Maybe Dashboard.Common.VehicleCategory
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CommonDocumentCreateTReq = CommonDocumentCreateTReq
  { documentType :: DocumentType,
    documentData :: Kernel.Prelude.Text,
    imageId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Image),
    registrationNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleCategory :: Kernel.Prelude.Maybe Dashboard.Common.VehicleCategory
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets CommonDocumentCreateReq where
  type ReqWithoutSecrets CommonDocumentCreateReq = CommonDocumentCreateTReq
  hideSecrets (CommonDocumentCreateReq {..}) = (CommonDocumentCreateTReq {documentType = hideSecrets documentType, ..})

data CommonDocumentCreateRes = CommonDocumentCreateRes {result :: Kernel.Prelude.Text, documentId :: Kernel.Types.Id.Id Dashboard.Common.CommonDriverOnboardingDocuments}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CommonDocumentItem = CommonDocumentItem
  { documentId :: Kernel.Types.Id.Id Dashboard.Common.CommonDriverOnboardingDocuments,
    documentType :: DocumentType,
    documentData :: Kernel.Prelude.Text,
    verificationStatus :: Dashboard.Common.VerificationStatus,
    rejectReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    documentImageId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CommonDocumentListItem = CommonDocumentListItem
  { documentId :: Kernel.Types.Id.Id Dashboard.Common.CommonDriverOnboardingDocuments,
    driverId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    documentType :: DocumentType,
    documentData :: Kernel.Prelude.Text,
    verificationStatus :: Dashboard.Common.VerificationStatus,
    rejectReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    documentImageId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CommonDocumentRejectDetails = CommonDocumentRejectDetails {reason :: Kernel.Prelude.Text, documentId :: Kernel.Types.Id.Id Dashboard.Common.CommonDriverOnboardingDocuments}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets CommonDocumentRejectDetails where
  hideSecrets = Kernel.Prelude.identity

data CommonDocumentsListRes = CommonDocumentsListRes {summary :: Dashboard.Common.Summary, documents :: [CommonDocumentListItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DLApproveDetails = DLApproveDetails
  { documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image,
    driverLicenseNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverDateOfBirth :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    dateOfExpiry :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DLApproveDetailsT = DLApproveDetailsT
  { documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image,
    driverDateOfBirth :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    dateOfExpiry :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets DLApproveDetails where
  type ReqWithoutSecrets DLApproveDetails = DLApproveDetailsT
  hideSecrets (DLApproveDetails {..}) = (DLApproveDetailsT {..})

data DLDetails = DLDetails
  { driverName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverLicenseNumber :: Kernel.Prelude.Text,
    operatingCity :: Kernel.Prelude.Text,
    driverDateOfBirth :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    classOfVehicles :: [Kernel.Prelude.Text],
    vehicleCategory :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    imageId1 :: Kernel.Prelude.Text,
    imageId2 :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    dateOfIssue :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    createdAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

newtype DocumentInfo = DocumentInfo {documentNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DocumentRegisterMetadata
  = DLData RegisterDLReq
  | RCData RegisterRCReq
  | AadhaarData AadhaarCardReq
  | PanData RegisterPanReq
  | GSTData RegisterGstReq
  | UDYAMData RegisterUdyamReq
  | CommonData CommonDocumentCreateReq
  | VehiclePermitData VPermitApproveDetails
  | VehiclePUCData VPUCApproveDetails
  | VehicleFitnessData FitnessApproveDetails
  | VehicleInsuranceData VInsuranceRegisterReq
  | VehicleNOCData NOCApproveDetails
  | GSTCertificateData GSTApproveDetails
  | BusinessLicenseData BusinessLicenseApproveDetails
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DocumentRegisterMetadataT
  = DLDataT RegisterDLTReq
  | RCDataT RegisterRCReq
  | AadhaarDataT AadhaarCardTReq
  | PanDataT RegisterPanTReq
  | GSTDataT RegisterGstTReq
  | UDYAMDataT RegisterUdyamReq
  | CommonDataT CommonDocumentCreateTReq
  | VehiclePermitDataT VPermitApproveDetailsT
  | VehiclePUCDataT VPUCApproveDetailsT
  | VehicleFitnessDataT FitnessApproveDetailsT
  | VehicleInsuranceDataT VInsuranceRegisterTReq
  | VehicleNOCDataT NOCApproveDetailsT
  | GSTCertificateDataT GSTApproveDetailsT
  | BusinessLicenseDataT BusinessLicenseApproveDetailsT
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets DocumentRegisterMetadata where
  type ReqWithoutSecrets DocumentRegisterMetadata = DocumentRegisterMetadataT
  hideSecrets req = case req of
    DLData inner -> DLDataT (hideSecrets inner)
    RCData inner -> RCDataT (hideSecrets inner)
    AadhaarData inner -> AadhaarDataT (hideSecrets inner)
    PanData inner -> PanDataT (hideSecrets inner)
    GSTData inner -> GSTDataT (hideSecrets inner)
    UDYAMData inner -> UDYAMDataT (hideSecrets inner)
    CommonData inner -> CommonDataT (hideSecrets inner)
    VehiclePermitData inner -> VehiclePermitDataT (hideSecrets inner)
    VehiclePUCData inner -> VehiclePUCDataT (hideSecrets inner)
    VehicleFitnessData inner -> VehicleFitnessDataT (hideSecrets inner)
    VehicleInsuranceData inner -> VehicleInsuranceDataT (hideSecrets inner)
    VehicleNOCData inner -> VehicleNOCDataT (hideSecrets inner)
    GSTCertificateData inner -> GSTCertificateDataT (hideSecrets inner)
    BusinessLicenseData inner -> BusinessLicenseDataT (hideSecrets inner)

data DocumentRegisterReq = DocumentRegisterReq {metadata :: DocumentRegisterMetadata}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DocumentRegisterTReq = DocumentRegisterTReq {metadata :: DocumentRegisterMetadataT}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets DocumentRegisterReq where
  type ReqWithoutSecrets DocumentRegisterReq = DocumentRegisterTReq
  hideSecrets (DocumentRegisterReq {..}) = DocumentRegisterTReq {metadata = hideSecrets metadata}

data DocumentStatusItem = DocumentStatusItem
  { documentType :: DocumentType,
    documentId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    verificationStatus :: Dashboard.Common.VerificationStatus,
    verificationMessage :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    s3Path :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    expiryDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    commonDocumentData :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DocumentType
  = DriverLicense
  | VehicleRegistrationCertificate
  | PanCard
  | VehiclePermitImage
  | VehiclePUCImage
  | VehicleInsuranceImage
  | VehicleFitnessCertificateImage
  | VehicleInspectionImage
  | DriverInspectionFormImage
  | TrainingFormImage
  | ProfilePhotoImage
  | VehicleNOC
  | Permissions
  | SubscriptionPlan
  | AadhaarCard
  | ProfileDetails
  | SocialSecurityNumber
  | GSTCertificate
  | BackgroundVerification
  | UploadProfileImage
  | BusinessLicense
  | VehicleFront
  | VehicleBack
  | VehicleRight
  | VehicleLeft
  | VehicleFrontInterior
  | VehicleBackInterior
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
  | BankAccount
  | PanAadhaarLink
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
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

instance Kernel.Types.HideSecrets.HideSecrets DocumentType where
  hideSecrets = Kernel.Prelude.identity

data DocumentsListResponse = DocumentsListResponse
  { driverLicense :: [[Kernel.Prelude.Text]],
    vehicleRegistrationCertificate :: [Kernel.Prelude.Text],
    driverLicenseDetails :: [DLDetails],
    vehicleRegistrationCertificateDetails :: [RCDetails],
    vehicleInsurance :: [Kernel.Prelude.Text],
    uploadProfile :: [Kernel.Prelude.Text],
    ssn :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleFitnessCertificate :: [Kernel.Prelude.Text],
    profilePhoto :: [Kernel.Prelude.Text],
    vehicleInspectionForm :: [Kernel.Prelude.Text],
    vehiclePermit :: [Kernel.Prelude.Text],
    vehiclePUC :: [Kernel.Prelude.Text],
    vehicleFront :: [Kernel.Prelude.Text],
    vehicleBack :: [Kernel.Prelude.Text],
    vehicleRight :: [Kernel.Prelude.Text],
    vehicleLeft :: [Kernel.Prelude.Text],
    vehicleFrontInterior :: [Kernel.Prelude.Text],
    vehicleBackInterior :: [Kernel.Prelude.Text],
    pan :: [Kernel.Prelude.Text],
    vehicleNOC :: [Kernel.Prelude.Text],
    driverVehicleNOC :: [Kernel.Prelude.Text],
    businessLicense :: [Kernel.Prelude.Text],
    odometer :: [Kernel.Prelude.Text],
    aadhaar :: [Kernel.Prelude.Text],
    gstCertificate :: [Kernel.Prelude.Text],
    localResidenceProof :: [Kernel.Prelude.Text],
    policeVerificationCertificate :: [Kernel.Prelude.Text],
    drivingSchoolCertificate :: [Kernel.Prelude.Text],
    udyamCertificate :: [Kernel.Prelude.Text],
    medicalCertificate :: [Kernel.Prelude.Text],
    commonDocuments :: [CommonDocumentItem],
    imageDetails :: [ImageDetails]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DriverDocument = DriverDocument
  { documentType :: DocumentType,
    documentStatus :: Dashboard.Common.VerificationStatus,
    documentImageId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Image),
    documentImages :: [Kernel.Types.Id.Id Dashboard.Common.Image],
    documentId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Document),
    documentInfo :: Kernel.Prelude.Maybe DocumentInfo
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data EntityType
  = ImageEntity
  | DocumentEntity
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data FitnessApproveDetails = FitnessApproveDetails
  { applicationNumber :: Kernel.Prelude.Text,
    categoryOfVehicle :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image,
    fitnessExpiry :: Kernel.Prelude.UTCTime,
    inspectingAuthority :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    inspectingOn :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    nextInspectionDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    rcNumber :: Kernel.Prelude.Text,
    receiptDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FitnessApproveDetailsT = FitnessApproveDetailsT
  { categoryOfVehicle :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image,
    fitnessExpiry :: Kernel.Prelude.UTCTime,
    inspectingAuthority :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    inspectingOn :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    nextInspectionDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    rcNumber :: Kernel.Prelude.Text,
    receiptDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets FitnessApproveDetails where
  type ReqWithoutSecrets FitnessApproveDetails = FitnessApproveDetailsT
  hideSecrets (FitnessApproveDetails {..}) = (FitnessApproveDetailsT {..})

data GSTApproveDetails = GSTApproveDetails {fleetOwnerId :: Kernel.Types.Id.Id Dashboard.Common.Person, documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image, gstNumber :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data GSTApproveDetailsT = GSTApproveDetailsT {fleetOwnerId :: Kernel.Types.Id.Id Dashboard.Common.Person, documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets GSTApproveDetails where
  type ReqWithoutSecrets GSTApproveDetails = GSTApproveDetailsT
  hideSecrets (GSTApproveDetails {..}) = (GSTApproveDetailsT {..})

data GenerateAadhaarOtpReq = GenerateAadhaarOtpReq {aadhaarNumber :: Kernel.Prelude.Text, consent :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data GenerateAadhaarOtpTReq = GenerateAadhaarOtpTReq {consent :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets GenerateAadhaarOtpReq where
  type ReqWithoutSecrets GenerateAadhaarOtpReq = GenerateAadhaarOtpTReq
  hideSecrets (GenerateAadhaarOtpReq {..}) = (GenerateAadhaarOtpTReq {..})

data GenerateAadhaarOtpRes = GenerateAadhaarOtpRes {message :: Kernel.Prelude.Text, transactionId :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data GetDocumentResponse = GetDocumentResponse
  { imageBase64 :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    status :: Kernel.Prelude.Maybe Dashboard.Common.VerificationStatus,
    createdAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    commonDocumentData :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    rejectReason :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    metadata :: Kernel.Prelude.Maybe Data.Aeson.Value
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ImageDetails = ImageDetails
  { imageId :: Kernel.Prelude.Text,
    documentVersionId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    verificationStatus :: Kernel.Prelude.Maybe Dashboard.Common.VerificationStatus,
    failureReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ImageDocumentsRejectDetails = ImageDocumentsRejectDetails {reason :: Kernel.Prelude.Text, documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image, tdsRate :: Kernel.Prelude.Maybe Kernel.Prelude.Double}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ImageDocumentsRejectDetails where
  hideSecrets = Kernel.Prelude.identity

data InspectionHubRejectDetails = InspectionHubRejectDetails {reason :: Kernel.Prelude.Text, requestId :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets InspectionHubRejectDetails where
  hideSecrets = Kernel.Prelude.identity

data LDCApproveDetails = LDCApproveDetails {documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image, tdsRate :: Kernel.Prelude.Maybe Kernel.Prelude.Double, ldcNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets LDCApproveDetails where
  hideSecrets = Kernel.Prelude.identity

data LocalResidenceProofApproveDetails = LocalResidenceProofApproveDetails
  { documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image,
    state :: Kernel.Types.Beckn.Context.IndianState,
    proofDocumentType :: Dashboard.Common.Driver.AddressDocumentType,
    address :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data LocalResidenceProofApproveDetailsT = LocalResidenceProofApproveDetailsT
  { documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image,
    state :: Kernel.Types.Beckn.Context.IndianState,
    proofDocumentType :: Dashboard.Common.Driver.AddressDocumentType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets LocalResidenceProofApproveDetails where
  type ReqWithoutSecrets LocalResidenceProofApproveDetails = LocalResidenceProofApproveDetailsT
  hideSecrets (LocalResidenceProofApproveDetails {..}) = (LocalResidenceProofApproveDetailsT {..})

data NOCApproveDetails = NOCApproveDetails {documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image, nocNumber :: Kernel.Prelude.Text, nocExpiry :: Kernel.Prelude.UTCTime, rcNumber :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data NOCApproveDetailsT = NOCApproveDetailsT {documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image, nocExpiry :: Kernel.Prelude.UTCTime, rcNumber :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets NOCApproveDetails where
  type ReqWithoutSecrets NOCApproveDetails = NOCApproveDetailsT
  hideSecrets (NOCApproveDetails {..}) = (NOCApproveDetailsT {..})

data OnboardingLinkRes = OnboardingLinkRes {link :: Kernel.Prelude.Text, expiresAt :: Kernel.Prelude.UTCTime}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PanApproveDetails = PanApproveDetails
  { documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image,
    panNumber :: Kernel.Prelude.Text,
    docType :: Kernel.Prelude.Maybe PanType,
    driverDob :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    driverNameOnGovtDB :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PanApproveDetailsT = PanApproveDetailsT
  { documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image,
    docType :: Kernel.Prelude.Maybe PanType,
    driverDob :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    driverNameOnGovtDB :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets PanApproveDetails where
  type ReqWithoutSecrets PanApproveDetails = PanApproveDetailsT
  hideSecrets (PanApproveDetails {..}) = (PanApproveDetailsT {docType = hideSecrets <$> docType, ..})

data PanType
  = INDIVIDUAL
  | BUSINESS
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets PanType where
  hideSecrets = Kernel.Prelude.identity

data PayoutRegistrationRes = PayoutRegistrationRes {orderId :: Kernel.Prelude.Text, orderResp :: Kernel.External.Payment.Interface.Types.CreateOrderResp}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ProcessedDriverInfo = ProcessedDriverInfo {driverId :: Kernel.Types.Id.Id Dashboard.Common.Driver, phoneNo :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RCApproveDetails = RCApproveDetails
  { documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image,
    vehicleVariant :: Kernel.Prelude.Maybe Dashboard.Common.VehicleVariant,
    vehicleNumberPlate :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleManufacturer :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleModel :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleModelYear :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    vehicleColor :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleDoors :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    vehicleSeatBelts :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    fitnessExpiry :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    permitExpiry :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets RCApproveDetails where
  hideSecrets = Kernel.Prelude.identity

data RCDetails = RCDetails
  { vehicleRegistrationCertNumber :: Kernel.Prelude.Text,
    imageId :: Kernel.Prelude.Text,
    imageId2 :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    operatingCity :: Kernel.Prelude.Text,
    dateOfRegistration :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    vehicleCategory :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    airConditioned :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    vehicleManufacturer :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleModel :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleColor :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleDoors :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    vehicleSeatBelts :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    vehicleModelYear :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    oxygen :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    ventilator :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    createdAt :: Kernel.Prelude.UTCTime,
    failedRules :: [Kernel.Prelude.Text],
    verificationStatus :: Kernel.Prelude.Maybe Dashboard.Common.VerificationStatus,
    permitExpiry :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RegisterDLReq = RegisterDLReq
  { driverLicenseNumber :: Kernel.Prelude.Text,
    operatingCity :: Kernel.Prelude.Text,
    driverDateOfBirth :: Kernel.Prelude.UTCTime,
    vehicleCategory :: Kernel.Prelude.Maybe Dashboard.Common.VehicleCategory,
    imageId1 :: Kernel.Types.Id.Id Dashboard.Common.Image,
    imageId2 :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Image),
    dateOfIssue :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    dateOfExpiry :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    accessType :: Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.Endpoints.Account.DashboardAccessType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RegisterDLTReq = RegisterDLTReq
  { operatingCity :: Kernel.Prelude.Text,
    driverDateOfBirth :: Kernel.Prelude.UTCTime,
    vehicleCategory :: Kernel.Prelude.Maybe Dashboard.Common.VehicleCategory,
    imageId1 :: Kernel.Types.Id.Id Dashboard.Common.Image,
    imageId2 :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Image),
    dateOfIssue :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    dateOfExpiry :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    accessType :: Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.Endpoints.Account.DashboardAccessType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets RegisterDLReq where
  type ReqWithoutSecrets RegisterDLReq = RegisterDLTReq
  hideSecrets (RegisterDLReq {..}) = (RegisterDLTReq {..})

data RegisterGstReq = RegisterGstReq {gstin :: Kernel.Prelude.Text, imageId :: Kernel.Types.Id.Id Dashboard.Common.Image}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RegisterGstTReq = RegisterGstTReq {imageId :: Kernel.Types.Id.Id Dashboard.Common.Image}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets RegisterGstReq where
  type ReqWithoutSecrets RegisterGstReq = RegisterGstTReq
  hideSecrets (RegisterGstReq {..}) = (RegisterGstTReq {..})

data RegisterPanReq = RegisterPanReq
  { panNumber :: Kernel.Prelude.Text,
    imageId1 :: Kernel.Types.Id.Id Dashboard.Common.Image,
    imageId2 :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Image),
    consent :: Kernel.Prelude.Bool,
    nameOnCard :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    dateOfBirth :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    consentTimestamp :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    validationStatus :: Kernel.Prelude.Maybe ValidationStatus,
    transactionId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    nameOnGovtDB :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    docType :: Kernel.Prelude.Maybe PanType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RegisterPanTReq = RegisterPanTReq
  { imageId1 :: Kernel.Types.Id.Id Dashboard.Common.Image,
    imageId2 :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Image),
    consent :: Kernel.Prelude.Bool,
    nameOnCard :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    dateOfBirth :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    consentTimestamp :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    validationStatus :: Kernel.Prelude.Maybe ValidationStatus,
    transactionId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    nameOnGovtDB :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    docType :: Kernel.Prelude.Maybe PanType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets RegisterPanReq where
  type ReqWithoutSecrets RegisterPanReq = RegisterPanTReq
  hideSecrets (RegisterPanReq {..}) = (RegisterPanTReq {validationStatus = hideSecrets <$> validationStatus, docType = hideSecrets <$> docType, ..})

data RegisterRCReq = RegisterRCReq
  { vehicleRegistrationCertNumber :: Kernel.Prelude.Text,
    imageId :: Kernel.Types.Id.Id Dashboard.Common.Image,
    imageId2 :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Image),
    operatingCity :: Kernel.Prelude.Text,
    dateOfRegistration :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    airConditioned :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    oxygen :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    ventilator :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    vehicleCategory :: Kernel.Prelude.Maybe Dashboard.Common.VehicleCategory,
    vehicleClass :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleDetails :: Kernel.Prelude.Maybe Dashboard.Common.DriverVehicleDetails,
    udinNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    engineNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    chassisNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    previousRcNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets RegisterRCReq where
  hideSecrets = Kernel.Prelude.identity

data RegisterUdyamReq = RegisterUdyamReq {uamNumber :: Kernel.Prelude.Text, imageId1 :: Kernel.Types.Id.Id Dashboard.Common.Image}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets RegisterUdyamReq where
  hideSecrets = Kernel.Prelude.identity

data RejectDetails
  = SSNReject SSNRejectDetails
  | ImageDocuments ImageDocumentsRejectDetails
  | CommonDocumentReject CommonDocumentRejectDetails
  | InspectionHubReject InspectionHubRejectDetails
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RejectDetailsT
  = SSNRejectT SSNRejectDetailsT
  | ImageDocumentsT ImageDocumentsRejectDetails
  | CommonDocumentRejectT CommonDocumentRejectDetails
  | InspectionHubRejectT InspectionHubRejectDetails
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets RejectDetails where
  type ReqWithoutSecrets RejectDetails = RejectDetailsT
  hideSecrets req = case req of
    SSNReject inner -> SSNRejectT (hideSecrets inner)
    ImageDocuments inner -> ImageDocumentsT (hideSecrets inner)
    CommonDocumentReject inner -> CommonDocumentRejectT (hideSecrets inner)
    InspectionHubReject inner -> InspectionHubRejectT (hideSecrets inner)

data SSNRejectDetails = SSNRejectDetails {reason :: Kernel.Prelude.Text, ssn :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SSNRejectDetailsT = SSNRejectDetailsT {reason :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets SSNRejectDetails where
  type ReqWithoutSecrets SSNRejectDetails = SSNRejectDetailsT
  hideSecrets (SSNRejectDetails {..}) = (SSNRejectDetailsT {..})

data ServiceType
  = HyperVerge
  | Idfy
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data StatusRes = StatusRes
  { driverDocuments :: [DocumentStatusItem],
    vehicleDocuments :: [VehicleDocumentItem],
    enabled :: Kernel.Prelude.Bool,
    verified :: Kernel.Prelude.Bool,
    approved :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    blocked :: Kernel.Prelude.Bool,
    blockedReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    onboardingAs :: Kernel.Prelude.Maybe Dashboard.Common.Driver.OnboardingAs,
    disabledReasonFlag :: Kernel.Prelude.Maybe Dashboard.Common.Driver.DisabledReasonFlag,
    recentFleetInfo :: Kernel.Prelude.Maybe Dashboard.Common.Driver.DriverAssociationInfo,
    manualVerificationRequired :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    driverLicenseDetails :: Kernel.Prelude.Maybe [DLDetails],
    vehicleRegistrationCertificateDetails :: Kernel.Prelude.Maybe [RCDetails]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TANApproveDetails = TANApproveDetails {documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image, tdsRate :: Kernel.Prelude.Maybe Kernel.Prelude.Double}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets TANApproveDetails where
  hideSecrets = Kernel.Prelude.identity

data TempAppCodeRes = TempAppCodeRes {code :: Kernel.Prelude.Text, expiresAt :: Kernel.Prelude.UTCTime}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TriggerReminderReq = TriggerReminderReq {documentType :: DocumentType, dueDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime, intervals :: Kernel.Prelude.Maybe [Kernel.Prelude.Int]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TriggerReminderTReq = TriggerReminderTReq {documentType :: DocumentType, dueDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime, intervals :: Kernel.Prelude.Maybe [Kernel.Prelude.Int]}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets TriggerReminderReq where
  type ReqWithoutSecrets TriggerReminderReq = TriggerReminderTReq
  hideSecrets (TriggerReminderReq {..}) = (TriggerReminderTReq {documentType = hideSecrets documentType, ..})

data UDYAMApproveDetails = UDYAMApproveDetails {documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image, tdsRate :: Kernel.Prelude.Maybe Kernel.Prelude.Double, udyamNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data UDYAMApproveDetailsT = UDYAMApproveDetailsT {documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image, tdsRate :: Kernel.Prelude.Maybe Kernel.Prelude.Double}
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets UDYAMApproveDetails where
  type ReqWithoutSecrets UDYAMApproveDetails = UDYAMApproveDetailsT
  hideSecrets (UDYAMApproveDetails {..}) = (UDYAMApproveDetailsT {..})

data UnderReviewDriver = UnderReviewDriver
  { driverId :: Kernel.Types.Id.Id Dashboard.Common.Driver,
    driverName :: Kernel.Prelude.Text,
    driverMobileNumber :: Kernel.Prelude.Text,
    driverMobileCountryCode :: Kernel.Prelude.Text,
    reviewedBy :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data UnderReviewDriversListResponse = UnderReviewDriversListResponse {drivers :: [UnderReviewDriver], summary :: Dashboard.Common.Summary}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

newtype UnlinkDocumentResp = UnlinkDocumentResp {mandatoryDocumentRemoved :: Kernel.Prelude.Bool}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data UpdateDocumentRequest
  = Approve ApproveDetails
  | Reject RejectDetails
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data UpdateDocumentRequestT
  = ApproveT ApproveDetailsT
  | RejectT RejectDetailsT
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets UpdateDocumentRequest where
  type ReqWithoutSecrets UpdateDocumentRequest = UpdateDocumentRequestT
  hideSecrets req = case req of
    Approve inner -> ApproveT (hideSecrets inner)
    Reject inner -> RejectT (hideSecrets inner)

data UpdateDocumentResp = UpdateDocumentResp {result :: Kernel.Prelude.Text, personId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Driver), enabled :: Kernel.Prelude.Bool}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data UploadDocumentReq = UploadDocumentReq
  { imageBase64 :: Kernel.Prelude.Text,
    imageType :: DocumentType,
    rcNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    requestorId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    fileExtension :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

newtype UploadDocumentResp = UploadDocumentResp {imageId :: Kernel.Types.Id.Id Dashboard.Common.Image}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data UploadDocumentTReq = UploadDocumentTReq {imageType :: DocumentType, rcNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data VInspectionApproveDetails = VInspectionApproveDetails {documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image, dateOfExpiry :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets VInspectionApproveDetails where
  hideSecrets = Kernel.Prelude.identity

data VInsuranceApproveDetails = VInsuranceApproveDetails
  { documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image,
    insuredName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    issueDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    limitsOfLiability :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    policyExpiry :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    policyNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    policyProvider :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    rcNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data VInsuranceApproveDetailsT = VInsuranceApproveDetailsT
  { documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image,
    insuredName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    issueDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    limitsOfLiability :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    policyExpiry :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    policyProvider :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    rcNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets VInsuranceApproveDetails where
  type ReqWithoutSecrets VInsuranceApproveDetails = VInsuranceApproveDetailsT
  hideSecrets (VInsuranceApproveDetails {..}) = (VInsuranceApproveDetailsT {..})

data VInsuranceRegisterReq = VInsuranceRegisterReq
  { documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image,
    policyNumber :: Kernel.Prelude.Text,
    policyExpiry :: Kernel.Prelude.UTCTime,
    policyProvider :: Kernel.Prelude.Text,
    rcNumber :: Kernel.Prelude.Text,
    insuredName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    issueDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    limitsOfLiability :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data VInsuranceRegisterTReq = VInsuranceRegisterTReq
  { documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image,
    policyExpiry :: Kernel.Prelude.UTCTime,
    policyProvider :: Kernel.Prelude.Text,
    rcNumber :: Kernel.Prelude.Text,
    insuredName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    issueDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    limitsOfLiability :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets VInsuranceRegisterReq where
  type ReqWithoutSecrets VInsuranceRegisterReq = VInsuranceRegisterTReq
  hideSecrets (VInsuranceRegisterReq {..}) = (VInsuranceRegisterTReq {..})

data VPUCApproveDetails = VPUCApproveDetails
  { documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image,
    pucNumber :: Kernel.Prelude.Text,
    pucExpiry :: Kernel.Prelude.UTCTime,
    rcNumber :: Kernel.Prelude.Text,
    testDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data VPUCApproveDetailsT = VPUCApproveDetailsT
  { documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image,
    pucExpiry :: Kernel.Prelude.UTCTime,
    rcNumber :: Kernel.Prelude.Text,
    testDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets VPUCApproveDetails where
  type ReqWithoutSecrets VPUCApproveDetails = VPUCApproveDetailsT
  hideSecrets (VPUCApproveDetails {..}) = (VPUCApproveDetailsT {..})

data VPermitApproveDetails = VPermitApproveDetails
  { documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image,
    issueDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    nameOfPermitHolder :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    permitExpiry :: Kernel.Prelude.UTCTime,
    permitNumber :: Kernel.Prelude.Text,
    purposeOfJourney :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    rcNumber :: Kernel.Prelude.Text,
    regionCovered :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data VPermitApproveDetailsT = VPermitApproveDetailsT
  { documentImageId :: Kernel.Types.Id.Id Dashboard.Common.Image,
    issueDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    nameOfPermitHolder :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    permitExpiry :: Kernel.Prelude.UTCTime,
    purposeOfJourney :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    rcNumber :: Kernel.Prelude.Text,
    regionCovered :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON)

instance Kernel.Types.HideSecrets.HideSecrets VPermitApproveDetails where
  type ReqWithoutSecrets VPermitApproveDetails = VPermitApproveDetailsT
  hideSecrets (VPermitApproveDetails {..}) = (VPermitApproveDetailsT {..})

data ValidationStatus
  = APPROVED
  | DECLINED
  | AUTO_APPROVED
  | AUTO_DECLINED
  | NEEDS_REVIEW
  deriving stock (Eq, Show, Generic, Read)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ValidationStatus where
  hideSecrets = Kernel.Prelude.identity

data VehicleDocumentItem = VehicleDocumentItem
  { registrationNo :: Kernel.Prelude.Text,
    userSelectedVehicleCategory :: Dashboard.Common.VehicleCategory,
    verifiedVehicleCategory :: Kernel.Prelude.Maybe Dashboard.Common.VehicleCategory,
    isVerified :: Kernel.Prelude.Bool,
    isActive :: Kernel.Prelude.Bool,
    isApproved :: Kernel.Prelude.Bool,
    isApprovedV2 :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    vehicleModel :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    documents :: [DocumentStatusItem],
    dateOfUpload :: Kernel.Prelude.UTCTime,
    s3Path :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    expiryDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data VerificationStatusItem = VerificationStatusItem
  { documentType :: DocumentType,
    status :: Kernel.Prelude.Text,
    verificationMessage :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    retryCount :: Kernel.Prelude.Int,
    requestId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data VerificationStatusListResponse = VerificationStatusListResponse {verificationStatuses :: [VerificationStatusItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data VerifyAadhaarOtpReq = VerifyAadhaarOtpReq {otp :: Kernel.Prelude.Int, shareCode :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets VerifyAadhaarOtpReq where
  hideSecrets = Kernel.Prelude.identity

data VerifyAadhaarOtpRes = VerifyAadhaarOtpRes
  { message :: Kernel.Prelude.Text,
    code :: Kernel.Prelude.Text,
    name :: Kernel.Prelude.Text,
    gender :: Kernel.Prelude.Text,
    date_of_birth :: Kernel.Prelude.Text,
    share_code :: Kernel.Prelude.Text,
    image :: Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data VerifyBankAccountReq = VerifyBankAccountReq {bankAccountNo :: Kernel.Prelude.Text, bankIfscCode :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type GetDriverRegistrationDocumentsList =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> "documents" :> "list" :> QueryParam "docType" DocumentType
    :> QueryParam
         "rcId"
         Kernel.Prelude.Text
    :> Get '[JSON] DocumentsListResponse

type GetDriverRegistrationGetDocument =
  "getDocument" :> Capture "entityId" Kernel.Prelude.Text :> QueryParam "docType" DocumentType :> QueryParam "entityType" EntityType
    :> Get
         '[JSON]
         GetDocumentResponse

type PostDriverRegistrationGenerateTempAppCode = Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> "generateTempAppCode" :> Post '[JSON] TempAppCodeRes

type PostDriverRegistrationOnboardingLink = Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> "onboardingLink" :> Post '[JSON] OnboardingLinkRes

type PostDriverRegistrationAddDrivers =
  "addDrivers" :> MandatoryQueryParam "onboardingAs" Dashboard.Common.Driver.OnboardingAs
    :> Kernel.ServantMultipart.MultipartForm
         Kernel.ServantMultipart.Tmp
         AddDriversReq
    :> Post '[JSON] AddDriversResp

type PostDriverRegistrationAddVehicles =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> "addVehicles"
    :> Kernel.ServantMultipart.MultipartForm
         Kernel.ServantMultipart.Tmp
         AddVehiclesReq
    :> Post '[JSON] Dashboard.Common.Merchant.APISuccessWithUnprocessedEntities

type PostDriverRegistrationDocumentUpload =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> "document" :> "upload" :> ReqBody '[JSON] UploadDocumentReq
    :> Post
         '[JSON]
         UploadDocumentResp

type PostDriverRegistrationRegisterDl =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> "register" :> "dl" :> ReqBody '[JSON] RegisterDLReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

type PostDriverRegistrationVerifyBankAccount =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> "verify" :> "bankAccount"
    :> ReqBody
         '[JSON]
         VerifyBankAccountReq
    :> Post '[JSON] Kernel.External.Verification.Interface.Types.VerifyAsyncResp

type GetDriverRegistrationInfoBankAccount =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> "info" :> Capture "requestId" Kernel.Prelude.Text :> "bankAccount"
    :> Get
         '[JSON]
         Kernel.External.Verification.Types.BankAccountVerificationResponse

type GetDriverRegistrationPayoutRegistration = Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> "payout" :> "registration" :> Get '[JSON] PayoutRegistrationRes

type PostDriverRegistrationDeleteBankAccount = Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> "delete" :> "bankAccount" :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type GetDriverRegistrationPayoutOrderStatus =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> "payout" :> "order" :> "status"
    :> MandatoryQueryParam
         "orderId"
         Kernel.Prelude.Text
    :> Get '[JSON] Kernel.External.Payout.Interface.Types.PayoutOrderStatusResp

type PostDriverRegistrationRegisterRc =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> "register" :> "rc" :> ReqBody '[JSON] RegisterRCReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

type PostDriverRegistrationRegisterAadhaar =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> "register" :> "aadhaar" :> ReqBody '[JSON] AadhaarCardReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

type PostDriverRegistrationRegisterGenerateAadhaarOtp =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> "register" :> "generateAadhaarOtp"
    :> ReqBody
         '[JSON]
         GenerateAadhaarOtpReq
    :> Post '[JSON] GenerateAadhaarOtpRes

type PostDriverRegistrationRegisterVerifyAadhaarOtp =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> "register" :> "verifyAadhaarOtp"
    :> ReqBody
         '[JSON]
         VerifyAadhaarOtpReq
    :> Post '[JSON] VerifyAadhaarOtpRes

type GetDriverRegistrationUnderReviewDrivers =
  "underReviewDrivers" :> QueryParam "limit" Kernel.Prelude.Int :> QueryParam "offset" Kernel.Prelude.Int
    :> Get
         '[JSON]
         UnderReviewDriversListResponse

type GetDriverRegistrationDocumentsInfo = Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> "documents" :> "info" :> Get '[JSON] StatusRes

type GetDriverRegistrationVerificationStatus =
  "verificationStatus" :> MandatoryQueryParam "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
    :> MandatoryQueryParam
         "fromDate"
         Kernel.Prelude.UTCTime
    :> MandatoryQueryParam "toDate" Kernel.Prelude.UTCTime
    :> MandatoryQueryParam
         "limit"
         Kernel.Prelude.Int
    :> MandatoryQueryParam
         "offset"
         Kernel.Prelude.Int
    :> MandatoryQueryParam
         "documentType"
         DocumentType
    :> MandatoryQueryParam
         "serviceType"
         ServiceType
    :> Get
         '[JSON]
         VerificationStatusListResponse

type GetDriverRegistrationDocumentsCommonList =
  "documents" :> "common" :> "list" :> QueryParam "limit" Kernel.Prelude.Int :> QueryParam "offset" Kernel.Prelude.Int
    :> QueryParam
         "from"
         Kernel.Prelude.UTCTime
    :> QueryParam "to" Kernel.Prelude.UTCTime
    :> QueryParam
         "documentType"
         [DocumentType]
    :> QueryParam
         "verificationStatus"
         [Dashboard.Common.VerificationStatus]
    :> QueryParam
         "driverId"
         [Kernel.Types.Id.Id Dashboard.Common.Driver]
    :> QueryParam
         "sortByField"
         Kernel.Prelude.Text
    :> QueryParam
         "sortOrder"
         Kernel.Prelude.Text
    :> Get
         '[JSON]
         CommonDocumentsListRes

type PostDriverRegistrationDocumentsUpdate = "documents" :> "update" :> ReqBody '[JSON] UpdateDocumentRequest :> Post '[JSON] UpdateDocumentResp

type PostDriverRegistrationDocumentsCommon =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> "documents" :> "common"
    :> ReqBody
         '[JSON]
         CommonDocumentCreateReq
    :> Post '[JSON] CommonDocumentCreateRes

type PostDriverRegistrationDocumentRegister =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> "document" :> "register"
    :> QueryParam
         "autoApprove"
         Kernel.Prelude.Bool
    :> ReqBody '[JSON] DocumentRegisterReq
    :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

type PostDriverRegistrationUnlinkDocument =
  Capture "personId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> "unlink" :> "document" :> Capture "documentType" DocumentType
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

type PostDriverRegistrationTriggerReminder =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> "trigger" :> "reminder" :> ReqBody '[JSON] TriggerReminderReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

data DriverRegistrationUserActionType
  = GET_DRIVER_REGISTRATION_DOCUMENTS_LIST
  | GET_DRIVER_REGISTRATION_GET_DOCUMENT
  | POST_DRIVER_REGISTRATION_GENERATE_TEMP_APP_CODE
  | POST_DRIVER_REGISTRATION_ONBOARDING_LINK
  | POST_DRIVER_REGISTRATION_ADD_DRIVERS
  | POST_DRIVER_REGISTRATION_ADD_VEHICLES
  | POST_DRIVER_REGISTRATION_DOCUMENT_UPLOAD
  | POST_DRIVER_REGISTRATION_REGISTER_DL
  | POST_DRIVER_REGISTRATION_VERIFY_BANK_ACCOUNT
  | GET_DRIVER_REGISTRATION_INFO_BANK_ACCOUNT
  | GET_DRIVER_REGISTRATION_PAYOUT_REGISTRATION
  | POST_DRIVER_REGISTRATION_DELETE_BANK_ACCOUNT
  | GET_DRIVER_REGISTRATION_PAYOUT_ORDER_STATUS
  | POST_DRIVER_REGISTRATION_REGISTER_RC
  | POST_DRIVER_REGISTRATION_REGISTER_AADHAAR
  | POST_DRIVER_REGISTRATION_REGISTER_GENERATE_AADHAAR_OTP
  | POST_DRIVER_REGISTRATION_REGISTER_VERIFY_AADHAAR_OTP
  | GET_DRIVER_REGISTRATION_UNDER_REVIEW_DRIVERS
  | GET_DRIVER_REGISTRATION_DOCUMENTS_INFO
  | GET_DRIVER_REGISTRATION_VERIFICATION_STATUS
  | GET_DRIVER_REGISTRATION_DOCUMENTS_COMMON_LIST
  | POST_DRIVER_REGISTRATION_DOCUMENTS_UPDATE
  | POST_DRIVER_REGISTRATION_DOCUMENTS_COMMON
  | POST_DRIVER_REGISTRATION_DOCUMENT_REGISTER
  | POST_DRIVER_REGISTRATION_UNLINK_DOCUMENT
  | POST_DRIVER_REGISTRATION_TRIGGER_REMINDER
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(mkHttpInstancesForEnum ''DocumentType)

$(mkHttpInstancesForEnum ''EntityType)

$(mkHttpInstancesForEnum ''ServiceType)

$(Data.Singletons.TH.genSingletons [''DriverRegistrationUserActionType])
