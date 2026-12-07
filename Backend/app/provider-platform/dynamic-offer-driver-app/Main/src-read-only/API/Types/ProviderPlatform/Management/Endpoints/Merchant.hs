{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Management.Endpoints.Merchant where

import qualified API.Types.ProviderPlatform.Fleet.Endpoints.Onboarding
import qualified API.Types.ProviderPlatform.Fleet.Endpoints.OnboardingExtra
import qualified Dashboard.Common
import qualified Dashboard.Common.Merchant
import Data.Aeson
import qualified Data.Aeson
import qualified Data.ByteString.Lazy
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Data.Vector
import EulerHS.Prelude hiding (id, state)
import qualified EulerHS.Types
import qualified Kernel.External.Types
import qualified Kernel.Prelude
import qualified Kernel.ServantMultipart
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import Kernel.Types.Common
import qualified Kernel.Types.Common
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import qualified Kernel.Types.SlidingWindowCounters
import qualified Kernel.Types.Time
import qualified Kernel.Types.TimeBound
import qualified Kernel.Types.Value
import Kernel.Utils.TH
import qualified Lib.Queries.SpecialLocation
import qualified Lib.Types.SpecialLocation
import qualified Lib.Yudhishthira.Tools.DebugLog
import Servant
import Servant.Client
import qualified Toll.Domain.Types.Toll

data Action
  = UPDATE_CONFIG
  | CREATE_CONFIG
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data AllowedTripDistanceBoundsAPIEntity = AllowedTripDistanceBoundsAPIEntity
  { maxAllowedTripDistance :: Kernel.Types.Common.Meters,
    minAllowedTripDistance :: Kernel.Types.Common.Meters,
    maxAllowedTripDistanceWithUnit :: Kernel.Prelude.Maybe Kernel.Types.Common.Distance,
    minAllowedTripDistanceWithUnit :: Kernel.Prelude.Maybe Kernel.Types.Common.Distance
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data BatchSplitByPickupDistance = BatchSplitByPickupDistance {batchSplitSize :: Kernel.Prelude.Int, batchSplitDelay :: Kernel.Types.Common.Seconds}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data BatchSplitByPickupDistanceOnRide = BatchSplitByPickupDistanceOnRide {batchSplitSize :: Kernel.Prelude.Int, batchSplitDelay :: Kernel.Types.Common.Seconds}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CallingConfigRes = CallingConfigRes {mode :: CallingMode, callingMode :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CallingMode
  = CLOUD_CALLING
  | DIRECT_CALLING_WITH_CONSENT
  | FORCED_DIRECT_CALLING
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CityListResp = CityListResp {supportedCities :: [Kernel.Types.Beckn.Context.City]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ClearCacheSubscriptionReq = ClearCacheSubscriptionReq
  { serviceName :: Kernel.Prelude.Maybe Dashboard.Common.Merchant.ServiceNames,
    planId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tableName :: Kernel.Prelude.Maybe TableName
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ClearCacheSubscriptionReq where
  hideSecrets = Kernel.Prelude.identity

data Command
  = COMMIT
  | VIEW_DIFF
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CongestionChargeMultiplierAPIEntity
  = BaseFareAndExtraDistanceFare Kernel.Types.Common.Centesimal
  | ExtraDistanceFare Kernel.Types.Common.Centesimal
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data CreateFPDriverExtraFeeReq = CreateFPDriverExtraFeeReq
  { minFee :: Kernel.Types.Common.Money,
    maxFee :: Kernel.Types.Common.Money,
    stepFee :: Kernel.Types.Common.Money,
    defaultStepFee :: Kernel.Types.Common.Money,
    minFeeWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    maxFeeWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    stepFeeWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    defaultStepFeeWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets CreateFPDriverExtraFeeReq where
  hideSecrets = Kernel.Prelude.identity

data CreateMerchantDocumentReq = CreateMerchantDocumentReq
  { documentType :: Kernel.Prelude.Text,
    role :: MerchantDocumentRoleT,
    language :: Kernel.External.Types.Language,
    url :: Kernel.Prelude.Text,
    title :: Kernel.Prelude.Text,
    city :: Kernel.Prelude.Maybe Kernel.Types.Beckn.Context.City,
    platformType :: Kernel.Prelude.Maybe MerchantDocumentPlatformTypeT
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets CreateMerchantDocumentReq where
  hideSecrets = Kernel.Prelude.identity

data DeleteMerchantDocumentReq = DeleteMerchantDocumentReq {id :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets DeleteMerchantDocumentReq where
  hideSecrets = Kernel.Prelude.identity

data DocumentFlowGrouping
  = COMMON
  | STANDARD
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DocumentType
  = RC
  | DL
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
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data DocumentVerificationConfigCreateReq = DocumentVerificationConfigCreateReq
  { checkExtraction :: Kernel.Prelude.Bool,
    checkExpiry :: Kernel.Prelude.Bool,
    supportedVehicleClasses :: Dashboard.Common.Merchant.SupportedVehicleClasses,
    rcNumberPrefix :: Kernel.Prelude.Text,
    rcNumberPrefixList :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    maxRetryCount :: Kernel.Prelude.Int,
    vehicleClassCheckType :: VehicleClassCheckType,
    isDefaultEnabledOnManualVerification :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isImageValidationRequired :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    doStrictVerifcation :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    minFee :: Kernel.Types.Common.Money,
    maxFee :: Kernel.Types.Common.Money,
    stepFee :: Kernel.Types.Common.Money,
    defaultStepFee :: Kernel.Types.Common.Money,
    minFeeWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    maxFeeWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    stepFeeWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    defaultStepFeeWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    filterForOldApks :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    documentCategory :: Kernel.Prelude.Maybe API.Types.ProviderPlatform.Fleet.Endpoints.Onboarding.DocumentCategory,
    documentFlowGrouping :: Kernel.Prelude.Maybe DocumentFlowGrouping,
    documentOnboardingStage :: Kernel.Prelude.Maybe API.Types.ProviderPlatform.Fleet.Endpoints.OnboardingExtra.DocumentOnboardingStage
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets DocumentVerificationConfigCreateReq where
  hideSecrets = Kernel.Prelude.identity

data DocumentVerificationConfigItem = DocumentVerificationConfigItem
  { documentType :: DocumentType,
    checkExtraction :: Kernel.Prelude.Bool,
    checkExpiry :: Kernel.Prelude.Bool,
    supportedVehicleClasses :: Dashboard.Common.Merchant.SupportedVehicleClasses,
    vehicleClassCheckType :: VehicleClassCheckType,
    documentFlowGrouping :: DocumentFlowGrouping,
    rcNumberPrefixList :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    maxRetryCount :: Kernel.Prelude.Int,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type DocumentVerificationConfigRes = [DocumentVerificationConfigItem]

data DocumentVerificationConfigUpdateReq = DocumentVerificationConfigUpdateReq
  { checkExtraction :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Bool),
    checkExpiry :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Bool),
    supportedVehicleClasses :: Kernel.Prelude.Maybe Dashboard.Common.Merchant.SupportedVehicleClasses,
    rcNumberPrefix :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Text),
    rcNumberPrefixList :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue [Kernel.Prelude.Text]),
    maxRetryCount :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Int),
    vehicleClassCheckType :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue VehicleClassCheckType),
    documentFlowGrouping :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue DocumentFlowGrouping)
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets DocumentVerificationConfigUpdateReq where
  hideSecrets = Kernel.Prelude.identity

data DriverIntelligentPoolConfigRes = DriverIntelligentPoolConfigRes
  { availabilityTimeWeightage :: Kernel.Prelude.Int,
    availabilityTimeWindowOption :: Kernel.Types.SlidingWindowCounters.SlidingWindowOptions,
    acceptanceRatioWeightage :: Kernel.Prelude.Int,
    acceptanceRatioWindowOption :: Kernel.Types.SlidingWindowCounters.SlidingWindowOptions,
    cancellationRatioWeightage :: Kernel.Prelude.Int,
    cancellationAndRideFrequencyRatioWindowOption :: Kernel.Types.SlidingWindowCounters.SlidingWindowOptions,
    minQuotesToQualifyForIntelligentPool :: Kernel.Prelude.Int,
    minQuotesToQualifyForIntelligentPoolWindowOption :: Kernel.Types.SlidingWindowCounters.SlidingWindowOptions,
    intelligentPoolPercentage :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    speedNormalizer :: Kernel.Prelude.Double,
    driverSpeedWeightage :: Kernel.Prelude.Int,
    minLocationUpdates :: Kernel.Prelude.Int,
    locationUpdateSampleTime :: Kernel.Types.Common.Minutes,
    defaultDriverSpeed :: Kernel.Prelude.Double,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DriverIntelligentPoolConfigUpdateReq = DriverIntelligentPoolConfigUpdateReq
  { availabilityTimeWeightage :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Int),
    availabilityTimeWindowOption :: Kernel.Prelude.Maybe Kernel.Types.SlidingWindowCounters.SlidingWindowOptions,
    acceptanceRatioWeightage :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Int),
    acceptanceRatioWindowOption :: Kernel.Prelude.Maybe Kernel.Types.SlidingWindowCounters.SlidingWindowOptions,
    cancellationRatioWeightage :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Int),
    cancellationAndRideFrequencyRatioWindowOption :: Kernel.Prelude.Maybe Kernel.Types.SlidingWindowCounters.SlidingWindowOptions,
    minQuotesToQualifyForIntelligentPool :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Int),
    minQuotesToQualifyForIntelligentPoolWindowOption :: Kernel.Prelude.Maybe Kernel.Types.SlidingWindowCounters.SlidingWindowOptions,
    intelligentPoolPercentage :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue Kernel.Prelude.Int),
    speedNormalizer :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Double),
    driverSpeedWeightage :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Int),
    minLocationUpdates :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Int),
    locationUpdateSampleTime :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Types.Common.Minutes),
    defaultDriverSpeed :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Double)
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets DriverIntelligentPoolConfigUpdateReq where
  hideSecrets = Kernel.Prelude.identity

data DriverPoolConfigCreateReq = DriverPoolConfigCreateReq
  { minRadiusOfSearch :: Kernel.Types.Common.Meters,
    maxRadiusOfSearch :: Kernel.Types.Common.Meters,
    minRadiusOfSearchWithUnit :: Kernel.Prelude.Maybe Kernel.Types.Common.Distance,
    maxRadiusOfSearchWithUnit :: Kernel.Prelude.Maybe Kernel.Types.Common.Distance,
    driverPositionInfoExpiry :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    actualDistanceThreshold :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    actualDistanceThresholdOnRide :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    onRideBatchSplitConfig :: [BatchSplitByPickupDistanceOnRide],
    onRideRadiusConfig :: [OnRideRadiusConfig],
    enableForwardBatching :: Kernel.Prelude.Bool,
    currentRideTripCategoryValidForForwardBatching :: [Kernel.Prelude.Text],
    batchSizeOnRide :: Kernel.Prelude.Int,
    batchSizeOnRideWithStraightLineDistance :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    useOneToOneOsrmMapping :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    actualDistanceThresholdWithUnit :: Kernel.Prelude.Maybe Kernel.Types.Common.Distance,
    actualDistanceThresholdOnRideWithUnit :: Kernel.Prelude.Maybe Kernel.Types.Common.Distance,
    maxDriverQuotesRequired :: Kernel.Prelude.Int,
    driverQuoteLimit :: Kernel.Prelude.Int,
    driverRequestCountLimit :: Kernel.Prelude.Int,
    driverBatchSize :: Kernel.Prelude.Int,
    maxNumberOfBatches :: Kernel.Prelude.Int,
    maxParallelSearchRequests :: Kernel.Prelude.Int,
    maxParallelSearchRequestsOnRide :: Kernel.Prelude.Int,
    poolSortingType :: PoolSortingType,
    distanceBasedBatchSplit :: [BatchSplitByPickupDistance],
    singleBatchProcessTime :: Kernel.Types.Common.Seconds,
    radiusShrinkValueForDriversOnRide :: Kernel.Types.Common.Meters,
    driverToDestinationDistanceThreshold :: Kernel.Types.Common.Meters,
    radiusShrinkValueForDriversOnRideWithUnit :: Kernel.Prelude.Maybe Kernel.Types.Common.Distance,
    driverToDestinationDistanceThresholdWithUnit :: Kernel.Prelude.Maybe Kernel.Types.Common.Distance,
    driverToDestinationDuration :: Kernel.Types.Common.Seconds,
    enableUnifiedPooling :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    dynamicBatchSize :: Data.Vector.Vector Kernel.Prelude.Int,
    enablePriorityTagSplit :: Kernel.Prelude.Maybe Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets DriverPoolConfigCreateReq where
  hideSecrets = Kernel.Prelude.identity

data DriverPoolConfigItem = DriverPoolConfigItem
  { minRadiusOfSearch :: Kernel.Types.Common.Meters,
    maxRadiusOfSearch :: Kernel.Types.Common.Meters,
    minRadiusOfSearchWithUnit :: Kernel.Types.Common.Distance,
    maxRadiusOfSearchWithUnit :: Kernel.Types.Common.Distance,
    driverPositionInfoExpiry :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    actualDistanceThreshold :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    actualDistanceThresholdOnRide :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    actualDistanceThresholdWithUnit :: Kernel.Prelude.Maybe Kernel.Types.Common.Distance,
    actualDistanceThresholdOnRideWithUnit :: Kernel.Prelude.Maybe Kernel.Types.Common.Distance,
    maxDriverQuotesRequired :: Kernel.Prelude.Int,
    driverQuoteLimit :: Kernel.Prelude.Int,
    driverRequestCountLimit :: Kernel.Prelude.Int,
    driverBatchSize :: Kernel.Prelude.Int,
    maxNumberOfBatches :: Kernel.Prelude.Int,
    maxParallelSearchRequests :: Kernel.Prelude.Int,
    maxParallelSearchRequestsOnRide :: Kernel.Prelude.Int,
    poolSortingType :: PoolSortingType,
    singleBatchProcessTime :: Kernel.Types.Common.Seconds,
    tripDistance :: Kernel.Types.Common.Meters,
    radiusShrinkValueForDriversOnRide :: Kernel.Types.Common.Meters,
    driverToDestinationDistanceThreshold :: Kernel.Types.Common.Meters,
    tripDistanceWithUnit :: Kernel.Types.Common.Distance,
    radiusShrinkValueForDriversOnRideWithUnit :: Kernel.Types.Common.Distance,
    driverToDestinationDistanceThresholdWithUnit :: Kernel.Types.Common.Distance,
    driverToDestinationDuration :: Kernel.Types.Common.Seconds,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DriverPoolConfigListItem = DriverPoolConfigListItem
  { minRadiusOfSearch :: Kernel.Types.Common.Meters,
    maxRadiusOfSearch :: Kernel.Types.Common.Meters,
    driverPositionInfoExpiry :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    actualDistanceThreshold :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    maxDriverQuotesRequired :: Kernel.Prelude.Int,
    driverQuoteLimit :: Kernel.Prelude.Int,
    driverRequestCountLimit :: Kernel.Prelude.Int,
    driverBatchSize :: Kernel.Prelude.Int,
    maxNumberOfBatches :: Kernel.Prelude.Int,
    maxParallelSearchRequests :: Kernel.Prelude.Int,
    poolSortingType :: PoolSortingType,
    singleBatchProcessTime :: Kernel.Types.Common.Seconds,
    tripDistance :: Kernel.Types.Common.Meters,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime,
    radiusShrinkValueForDriversOnRide :: Kernel.Types.Common.Meters,
    driverToDestinationDistanceThreshold :: Kernel.Types.Common.Meters,
    driverToDestinationDuration :: Kernel.Types.Common.Seconds,
    distanceBasedBatchSplit :: [BatchSplitByPickupDistance],
    vehicleVariant :: Kernel.Prelude.Maybe Dashboard.Common.ServiceTierType,
    scheduleTryTimes :: [Kernel.Prelude.Int],
    tripCategory :: Kernel.Prelude.Text,
    thresholdToIgnoreActualDistanceThreshold :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    area :: Lib.Types.SpecialLocation.Area,
    onRideBatchSplitConfig :: [BatchSplitByPickupDistanceOnRide],
    maxParallelSearchRequestsOnRide :: Kernel.Prelude.Int,
    enableForwardBatching :: Kernel.Prelude.Bool,
    currentRideTripCategoryValidForForwardBatching :: [Kernel.Prelude.Text],
    batchSizeOnRide :: Kernel.Prelude.Int,
    actualDistanceThresholdOnRide :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    onRideRadiusConfig :: [OnRideRadiusConfig],
    timeBounds :: Kernel.Prelude.Text,
    distanceUnit :: Kernel.Types.Common.DistanceUnit,
    useOneToOneOsrmMapping :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    batchSizeOnRideWithStraightLineDistance :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    enableUnifiedPooling :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    dynamicBatchSize :: Data.Vector.Vector Kernel.Prelude.Int,
    selfRequestIfRiderIsDriver :: Kernel.Prelude.Bool,
    enablePriorityTagSplit :: Kernel.Prelude.Maybe Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type DriverPoolConfigListRes = [DriverPoolConfigListItem]

type DriverPoolConfigRes = [DriverPoolConfigItem]

data DriverPoolConfigUpdateReq = DriverPoolConfigUpdateReq
  { minRadiusOfSearch :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Types.Common.Meters),
    maxRadiusOfSearch :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Types.Common.Meters),
    minRadiusOfSearchWithUnit :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Types.Common.Distance),
    maxRadiusOfSearchWithUnit :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Types.Common.Distance),
    driverPositionInfoExpiry :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue Kernel.Types.Common.Seconds),
    actualDistanceThreshold :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue Kernel.Types.Common.Meters),
    actualDistanceThresholdOnRide :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue Kernel.Types.Common.Meters),
    actualDistanceThresholdWithUnit :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue Kernel.Types.Common.Distance),
    actualDistanceThresholdOnRideWithUnit :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue Kernel.Types.Common.Distance),
    maxDriverQuotesRequired :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Int),
    driverQuoteLimit :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Int),
    driverRequestCountLimit :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Int),
    driverBatchSize :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Int),
    maxNumberOfBatches :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Int),
    maxParallelSearchRequests :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Int),
    maxParallelSearchRequestsOnRide :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Int),
    poolSortingType :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue PoolSortingType),
    singleBatchProcessTime :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Types.Common.Seconds),
    distanceBasedBatchSplit :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue [BatchSplitByPickupDistance])
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets DriverPoolConfigUpdateReq where
  hideSecrets = Kernel.Prelude.identity

data DriverWalletAccountClassUpdateReq = DriverWalletAccountClassUpdateReq
  { allowNegativeBalance :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    transferOutEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    instantTransferOutEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    minTransferOutAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    redeemableCutoffDays :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    redeemableCutoffTimeOfDay :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    redeemableCutoffTzOffsetSeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    clearRedeemableCutoff :: Kernel.Prelude.Maybe Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets DriverWalletAccountClassUpdateReq where
  hideSecrets = Kernel.Prelude.identity

data DriverWalletConfigRes = DriverWalletConfigRes
  { enableDriverWallet :: Kernel.Prelude.Bool,
    enableWalletTopup :: Kernel.Prelude.Bool,
    enableWalletPayout :: Kernel.Prelude.Bool,
    forceOnlineLedger :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    subscriptionFromWallet :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enforceMinWalletBalance :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    allowNegativeBalance :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    instantTransferOutEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    minTransferOutAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    redeemableCutoffDays :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    redeemableCutoffTimeOfDay :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    redeemableCutoffTzOffsetSeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    rideCgstPercentage :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    rideSgstPercentage :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    rideIgstPercentage :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FareBreakupConfigRes = FareBreakupConfigRes {config :: Kernel.Prelude.Maybe Data.Aeson.Value}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FareBreakupConfigUpdateReq = FareBreakupConfigUpdateReq {config :: Kernel.Prelude.Maybe Data.Aeson.Value}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets FareBreakupConfigUpdateReq where
  hideSecrets = Kernel.Prelude.identity

data FarePolicyDetailsResp = FarePolicyDetailsResp
  { id :: Kernel.Types.Id.Id Dashboard.Common.FarePolicy,
    serviceCharge :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    perMinuteRideExtraTimeCharge :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    tollCharges :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    petCharges :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    driverAllowance :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    airportConvenienceFee :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    priorityCharges :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    businessDiscountPercentage :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    personalDiscountPercentage :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    pickupBufferInSecsForNightShiftCal :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    nightShiftBounds :: Kernel.Prelude.Maybe NightShiftBounds,
    allowedTripDistanceBounds :: Kernel.Prelude.Maybe AllowedTripDistanceBoundsAPIEntity,
    congestionChargeMultiplier :: Kernel.Prelude.Maybe CongestionChargeMultiplierAPIEntity,
    description :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    farePolicyType :: Kernel.Prelude.Text,
    baseFare :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    baseDistance :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    deadKmFare :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    waitingChargeInfo :: Kernel.Prelude.Maybe WaitingChargeInfoAPIEntity,
    nightShiftCharge :: Kernel.Prelude.Maybe NightShiftChargeAPIEntity,
    perMinRateSections :: Kernel.Prelude.Maybe [PerMinRateSectionAPIEntity],
    perMinRateDurationBasis :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FareProductListItem = FareProductListItem {farePolicyId :: Kernel.Prelude.Text, timeBounds :: Kernel.Types.TimeBound.TimeBound, vehicleVariant :: Dashboard.Common.ServiceTierType, serviceTierName :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FareProductListRes = FareProductListRes {fareProducts :: [FareProductListItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data GeometryAPIEntity = GeometryAPIEntity {region :: Kernel.Prelude.Text, state :: Kernel.Types.Beckn.Context.IndianState, city :: Kernel.Types.Beckn.Context.City, geom :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type GeometryResp = [GeometryAPIEntity]

data JobName
  = BadDebtCalculationTrigger
  | DriverFeeCalculationTrigger
  | SendManualPaymentLinkTrigger
  | ReferralPayoutTrigger
  | SupplyDemandCalculation
  | CongestionChargeCalculation
  | ReconciliationTrigger
  | ScheduledBatchPayoutTrigger
  | IffcoTokioInsuranceTrigger
  | AggregatedCommissionInvoiceCreationTrigger
  | RetryAutopayCollectionTrigger
  | SendLegalPolicyNotificationTrigger
  | MaterialiseSharedRunsTrigger
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ManualTollChargeConfigItem = ManualTollChargeConfigItem
  { tripCategories :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    maxAmountWithoutEstimate :: Kernel.Types.Common.HighPrecMoney,
    approvalTimeoutSeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxApprovalAttempts :: Kernel.Prelude.Maybe Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data MerchantCommonConfigRes = MerchantCommonConfigRes
  { pickupLocThreshold :: Kernel.Types.Common.Meters,
    dropLocThreshold :: Kernel.Types.Common.Meters,
    pickupLocThresholdWithUnit :: Kernel.Types.Common.Distance,
    dropLocThresholdWithUnit :: Kernel.Types.Common.Distance,
    rideTimeEstimatedThreshold :: Kernel.Types.Common.Seconds,
    includeDriverCurrentlyOnRide :: Kernel.Prelude.Bool,
    defaultPopupDelay :: Kernel.Types.Common.Seconds,
    popupDelayToAddAsPenalty :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    thresholdCancellationScore :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    minRidesForCancellationScore :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    mediaFileUrlPattern :: Kernel.Prelude.Text,
    mediaFileSizeUpperLimit :: Kernel.Prelude.Int,
    onboardingTryLimit :: Kernel.Prelude.Int,
    onboardingRetryTimeInHours :: Kernel.Prelude.Int,
    checkImageExtractionForDashboard :: Kernel.Prelude.Bool,
    searchRepeatLimit :: Kernel.Prelude.Int,
    actualRideDistanceDiffThreshold :: Kernel.Types.Common.HighPrecMeters,
    upwardsRecomputeBuffer :: Kernel.Types.Common.HighPrecMeters,
    upwardsRecomputeBufferPercentage :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    actualRideDistanceDiffThresholdWithUnit :: Kernel.Types.Common.Distance,
    upwardsRecomputeBufferWithUnit :: Kernel.Types.Common.Distance,
    minLocationAccuracy :: Kernel.Prelude.Double,
    graceTimeForScheduledRidePickup :: Kernel.Prelude.NominalDiffTime,
    scheduleRideBufferTime :: Kernel.Prelude.NominalDiffTime,
    scheduledRideJobRescheduleTime :: Kernel.Prelude.NominalDiffTime,
    scheduledRideSearchRepeatLimit :: Kernel.Prelude.Int,
    enableScheduleReallocation :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    disableListScheduledBookingAPI :: Kernel.Prelude.Bool,
    maxScheduledHoldsPerDriver :: Kernel.Prelude.Int,
    scheduledRideAvgSpeedKmph :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    scheduledRideMinLeadTime :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    scheduledRideMaxLeadTime :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    scheduledRideVisibilityStages :: Kernel.Prelude.Maybe Data.Aeson.Value,
    negativeFareAdjustmentCongestionThreshold :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    negativeFareAdjustmentMinDistanceMeters :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    negativeFareAdjustmentMaxAmount :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    driverCoolOffPeriod :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    rideEvidenceConfig :: Kernel.Prelude.Maybe RideEvidenceConfigItem,
    manualTollChargeConfig :: Kernel.Prelude.Maybe ManualTollChargeConfigItem,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data MerchantCommonConfigUpdateReq = MerchantCommonConfigUpdateReq
  { pickupLocThreshold :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Types.Common.Meters),
    dropLocThreshold :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Types.Common.Meters),
    pickupLocThresholdWithUnit :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Types.Common.Distance),
    dropLocThresholdWithUnit :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Types.Common.Distance),
    rideTimeEstimatedThreshold :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Types.Common.Seconds),
    defaultPopupDelay :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Types.Common.Seconds),
    popupDelayToAddAsPenalty :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue Kernel.Types.Common.Seconds),
    thresholdCancellationScore :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue Kernel.Prelude.Int),
    minRidesForCancellationScore :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue Kernel.Prelude.Int),
    mediaFileUrlPattern :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Text),
    mediaFileSizeUpperLimit :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Int),
    onboardingTryLimit :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Int),
    onboardingRetryTimeInHours :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Int),
    checkImageExtractionForDashboard :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Bool),
    searchRepeatLimit :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Int),
    driverPaymentCycleBuffer :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.NominalDiffTime),
    driverPaymentCycleDuration :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.NominalDiffTime),
    driverPaymentCycleStartTime :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.NominalDiffTime),
    driverPaymentReminderInterval :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.NominalDiffTime),
    timeDiffFromUtc :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Types.Common.Seconds),
    driverAutoPayNotificationTime :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.NominalDiffTime),
    driverAutoPayExecutionTime :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.NominalDiffTime),
    driverFeeMandateNotificationBatchSize :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Int),
    driverFeeMandateExecutionBatchSize :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Int),
    mandateNotificationRescheduleInterval :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.NominalDiffTime),
    mandateExecutionRescheduleInterval :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.NominalDiffTime),
    driverFeeCalculationTime :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue Kernel.Prelude.NominalDiffTime),
    driverFeeCalculatorBatchSize :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue Kernel.Prelude.Int),
    driverFeeCalculatorBatchGap :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue Kernel.Prelude.NominalDiffTime),
    orderAndNotificationStatusCheckTime :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue Kernel.Prelude.NominalDiffTime),
    orderAndNotificationStatusCheckTimeLimit :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue Kernel.Prelude.NominalDiffTime),
    snapToRoadConfidenceThreshold :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Double),
    useWithSnapToRoadFallback :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Bool),
    graceTimeForScheduledRidePickup :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.NominalDiffTime),
    scheduleRideBufferTime :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.NominalDiffTime),
    scheduledRideJobRescheduleTime :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.NominalDiffTime),
    scheduledRideSearchRepeatLimit :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Int),
    enableScheduleReallocation :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue Kernel.Prelude.Bool),
    disableListScheduledBookingAPI :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Bool),
    maxScheduledHoldsPerDriver :: Kernel.Prelude.Maybe (Kernel.Types.Value.MandatoryValue Kernel.Prelude.Int),
    scheduledRideAvgSpeedKmph :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue Kernel.Prelude.Double),
    scheduledRideMinLeadTime :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue Kernel.Types.Common.Seconds),
    scheduledRideMaxLeadTime :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue Kernel.Types.Common.Seconds),
    scheduledRideVisibilityStages :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue Data.Aeson.Value),
    negativeFareAdjustmentCongestionThreshold :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue Kernel.Prelude.Double),
    negativeFareAdjustmentMinDistanceMeters :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue Kernel.Prelude.Int),
    negativeFareAdjustmentMaxAmount :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue Kernel.Prelude.Int),
    driverCoolOffPeriod :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue Kernel.Types.Common.Seconds),
    rideEvidenceConfig :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue RideEvidenceConfigItem),
    manualTollChargeConfig :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue ManualTollChargeConfigItem)
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets MerchantCommonConfigUpdateReq where
  hideSecrets = Kernel.Prelude.identity

data MerchantDocumentItem = MerchantDocumentItem
  { id :: Kernel.Prelude.Text,
    documentType :: Kernel.Prelude.Text,
    role :: MerchantDocumentRoleT,
    language :: Kernel.External.Types.Language,
    url :: Kernel.Prelude.Text,
    title :: Kernel.Prelude.Text,
    merchantId :: Kernel.Prelude.Text,
    merchantOperatingCityId :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data MerchantDocumentListResp = MerchantDocumentListResp {documents :: [MerchantDocumentItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data MerchantDocumentPlatformTypeT
  = WEB
  | ANDROID
  | IOS
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data MerchantDocumentRoleT
  = Driver
  | FleetOwner
  | Operator
  | Rider
  | Admin
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data MerchantMessageCatalogResp = MerchantMessageCatalogResp {values :: [Kernel.Prelude.Text]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data MerchantMessageCatalogType
  = KEY
  | CHANNEL
  | DOMAIN
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data MerchantUpdateReq = MerchantUpdateReq
  { name :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    description :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    enabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    exoPhones :: Kernel.Prelude.Maybe (Kernel.Prelude.NonEmpty Dashboard.Common.Merchant.ExophoneReq),
    fcmConfig :: Kernel.Prelude.Maybe Dashboard.Common.Merchant.FCMConfigUpdateReq
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data MerchantUpdateRes = MerchantUpdateRes
  { name :: Kernel.Prelude.Text,
    description :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    contactNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    status :: Status,
    enabled :: Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data NightShiftBounds = NightShiftBounds {nightShiftStart :: Kernel.Prelude.TimeOfDay, nightShiftEnd :: Kernel.Prelude.TimeOfDay}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data NightShiftChargeAPIEntity
  = ProgressiveNightShiftCharge Kernel.Prelude.Float
  | ConstantNightShiftCharge Kernel.Types.Common.Money
  | ConstantNightShiftChargeWithCurrency Kernel.Types.Common.PriceAPIEntity
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data OnRideRadiusConfig = OnRideRadiusConfig {onRideRadius :: Kernel.Types.Common.Meters, onRideRadiusWithUnit :: Kernel.Prelude.Maybe Kernel.Types.Common.Distance, batchNumber :: Kernel.Prelude.Int}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PayoutConfigReq = PayoutConfigReq
  { toEnable :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    referralRewardAmountPerRide :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    vehicleCategory :: Dashboard.Common.VehicleCategory,
    payoutRegistrationFee :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    payoutRegistrationCgst :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    payoutRegistrationSgst :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    thresholdPayoutAmountPerPerson :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    remark :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets PayoutConfigReq where
  hideSecrets = Kernel.Prelude.identity

data PerMinRateSectionAPIEntity = PerMinRateSectionAPIEntity {rideDurationInMin :: Kernel.Prelude.Int, perMinRate :: Kernel.Types.Common.HighPrecMoney}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PoolSortingType
  = Intelligent
  | Random
  | Tagged
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

newtype ReviveSchedulerJobsReq = ReviveSchedulerJobsReq {jobIds :: [Kernel.Prelude.Text]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ReviveSchedulerJobsReq where
  hideSecrets = Kernel.Prelude.identity

newtype ReviveSchedulerJobsRes = ReviveSchedulerJobsRes {list :: [Kernel.Prelude.Either Kernel.Prelude.Text Kernel.Prelude.Text]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ReviveSchedulerJobsRes where
  hideSecrets = Kernel.Prelude.identity

data RideEvidenceConfigItem = RideEvidenceConfigItem
  { enabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    maxFilesPerRide :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    completedRideWindowHours :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    linkExpirySeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SchedulerTriggerReq = SchedulerTriggerReq {scheduledAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime, jobName :: Kernel.Prelude.Maybe JobName, jobData :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets SchedulerTriggerReq where
  hideSecrets = Kernel.Prelude.identity

type SpecialLocationResp = [Lib.Queries.SpecialLocation.SpecialLocationFull]

data Status
  = PENDING_VERIFICATION
  | APPROVED
  | REJECTED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SubscriptionConfigAPIEntity = SubscriptionConfigAPIEntity
  { merchantOperatingCityId :: Kernel.Prelude.Text,
    serviceName :: Kernel.Prelude.Text,
    allowDriverFeeCalcSchedule :: Kernel.Prelude.Bool,
    allowDueAddition :: Kernel.Prelude.Bool,
    allowManualPaymentLinks :: Kernel.Prelude.Bool,
    enableCityBasedFeeSwitch :: Kernel.Prelude.Bool,
    enableOffersForMembers :: Kernel.Prelude.Bool,
    enableServiceUsageChargeDefault :: Kernel.Prelude.Bool,
    freeTrialRidesApplicable :: Kernel.Prelude.Bool,
    isFreeTrialDaysApplicable :: Kernel.Prelude.Bool,
    isSubscriptionEnabledAtCategoryLevel :: Kernel.Prelude.Bool,
    isTriggeredAtEndRide :: Kernel.Prelude.Bool,
    isUIEnabled :: Kernel.Prelude.Bool,
    sendDeepLink :: Kernel.Prelude.Bool,
    sendInAppFcmNotifications :: Kernel.Prelude.Bool,
    useOverlayService :: Kernel.Prelude.Bool,
    autopayEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enableDailyPlanVendorSplit :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isVendorSplitEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    showManualPlansInUI :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    subscriptionDown :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    genericBatchSizeForJobs :: Kernel.Prelude.Int,
    maxRetryCount :: Kernel.Prelude.Int,
    deepLinkExpiryTimeInMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    numberOfFreeTrialRides :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    waiveOffOfferTitle :: Kernel.Prelude.Text,
    waiveOffOfferDescription :: Kernel.Prelude.Text,
    defaultCityVehicleCategory :: Kernel.Prelude.Text,
    paymentLinkChannel :: Kernel.Prelude.Text,
    paymentServiceName :: Data.Aeson.Value,
    payoutServiceName :: Data.Aeson.Value,
    partialDueClearanceMessageKey :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    cgstPercentageOneTimeSecurityDeposit :: Data.Aeson.Value,
    sgstPercentageOneTimeSecurityDeposit :: Data.Aeson.Value,
    genericJobRescheduleTime :: Data.Aeson.Value,
    genericNextJobScheduleTimeThreshold :: Data.Aeson.Value,
    paymentLinkJobTime :: Data.Aeson.Value,
    manualPaymentLinkRateLimitExpirySeconds :: Data.Aeson.Value,
    sendManualPaymentLinkJobMaxDelay :: Data.Aeson.Value,
    dataEntityToSend :: Data.Aeson.Value,
    disabledVariantsForSubscription :: Data.Aeson.Value,
    eventsEnabledForWebhook :: Data.Aeson.Value,
    executionEnabledForVehicleCategories :: Data.Aeson.Value,
    extWebhookConfigs :: Data.Aeson.Value,
    subscriptionEnabledForVehicleCategories :: Data.Aeson.Value,
    vendorMigrationMappings :: Data.Aeson.Value,
    webhookConfig :: Data.Aeson.Value
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TableName
  = SUBSCRIPTION_CONFIG
  | PLAN
  | PLAN_TRANSLATION
  | VENDOR_SPLIT_DETAILS
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type TollListResp = [Dashboard.Common.Merchant.TollAPIEntity]

data UpdateCallingConfigReq = UpdateCallingConfigReq {mode :: CallingMode}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpdateCallingConfigReq where
  hideSecrets = Kernel.Prelude.identity

data UpdateFPPerExtraKmRateReq = UpdateFPPerExtraKmRateReq {perExtraKmRate :: Kernel.Types.Common.HighPrecMoney, perExtraKmRateWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpdateFPPerExtraKmRateReq where
  hideSecrets = Kernel.Prelude.identity

data UpdateFarePolicyReq = UpdateFarePolicyReq
  { serviceCharge :: Kernel.Prelude.Maybe Kernel.Types.Common.Money,
    serviceChargeWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    nightShiftBounds :: Kernel.Prelude.Maybe NightShiftBounds,
    allowedTripDistanceBounds :: Kernel.Prelude.Maybe AllowedTripDistanceBoundsAPIEntity,
    govtCharges :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    perMinuteRideExtraTimeCharge :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    tollCharges :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    priorityCharges :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    pickupBufferInSecsForNightShiftCal :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    perMinuteRideExtraTimeChargeWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    congestionChargeMultiplier :: Kernel.Prelude.Maybe CongestionChargeMultiplierAPIEntity,
    description :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    baseDistance :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    baseDistanceWithUnit :: Kernel.Prelude.Maybe Kernel.Types.Common.Distance,
    baseFare :: Kernel.Prelude.Maybe Kernel.Types.Common.Money,
    deadKmFare :: Kernel.Prelude.Maybe Kernel.Types.Common.Money,
    baseFareWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    deadKmFareWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    waitingCharge :: Kernel.Prelude.Maybe WaitingChargeAPIEntity,
    waitingChargeInfo :: Kernel.Prelude.Maybe WaitingChargeInfoAPIEntity,
    freeWaitingTime :: Kernel.Prelude.Maybe Kernel.Types.Common.Minutes,
    nightShiftCharge :: Kernel.Prelude.Maybe NightShiftChargeAPIEntity,
    petCharges :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    driverAllowance :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    airportConvenienceFee :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    businessDiscountPercentage :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    personalDiscountPercentage :: Kernel.Prelude.Maybe Kernel.Prelude.Double
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpdateFarePolicyReq where
  hideSecrets = Kernel.Prelude.identity

data UpdateMerchantDocumentReq = UpdateMerchantDocumentReq {id :: Kernel.Prelude.Text, url :: Kernel.Prelude.Text, title :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpdateMerchantDocumentReq where
  hideSecrets = Kernel.Prelude.identity

data UpdateOnboardingVehicleVariantMappingReq = UpdateOnboardingVehicleVariantMappingReq {file :: Kernel.Prelude.FilePath, vehicleCategory :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpdateOnboardingVehicleVariantMappingReq where
  hideSecrets = Kernel.Prelude.identity

newtype UpsertFarePolicyReq = UpsertFarePolicyReq {file :: Kernel.Prelude.FilePath}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpsertFarePolicyReq where
  hideSecrets = Kernel.Prelude.identity

data UpsertFarePolicyResp = UpsertFarePolicyResp {unprocessedFarePolicies :: [Kernel.Prelude.Text], success :: Kernel.Prelude.Text, warnings :: Kernel.Prelude.Maybe [Kernel.Prelude.Text]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data UpsertMerchantMessageReq = UpsertMerchantMessageReq
  { messageKey :: Kernel.Prelude.Text,
    message :: Kernel.Prelude.Text,
    templateId :: Kernel.Prelude.Text,
    containsUrlButton :: Kernel.Prelude.Bool,
    channel :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    domain :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    jsonData :: Kernel.Prelude.Maybe Data.Aeson.Value,
    messageType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    senderHeader :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    templateName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    mediaUrl :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleCategory :: Kernel.Prelude.Maybe Dashboard.Common.VehicleCategory,
    language :: Kernel.Prelude.Maybe Kernel.External.Types.Language
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpsertMerchantMessageReq where
  hideSecrets = Kernel.Prelude.identity

data UpsertPlanAndConfigReq = UpsertPlanAndConfigReq {action :: Action, command :: Command, config :: Data.Aeson.Value, tableName :: TableName}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpsertPlanAndConfigReq where
  hideSecrets = Kernel.Prelude.identity

data UpsertPlanAndConfigResp = UpsertPlanAndConfigResp
  { respCode :: Kernel.Types.APISuccess.APISuccess,
    executedAction :: Action,
    executedCommand :: Command,
    error_resp :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    diff :: Kernel.Prelude.Maybe Data.Aeson.Value
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data VehicleClassCheckType
  = Infix
  | Prefix
  | Suffix
  | Exact
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data VehicleServiceTierConfigCreateReq = VehicleServiceTierConfigCreateReq
  { serviceTierType :: Dashboard.Common.ServiceTierType,
    name :: Kernel.Prelude.Text,
    shortDescription :: Kernel.Prelude.Text,
    longDescription :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    seatingCapacity :: Kernel.Prelude.Int,
    airConditionedThreshold :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    isAirConditioned :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    driverCancellationNotAllowed :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isIntercityEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isRentalsEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isSpotRideEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    spotServiceTierName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    spotServiceTierShortDesc :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    spotRideAllowedVariants :: Kernel.Prelude.Maybe [Dashboard.Common.VehicleVariant],
    allowedVehicleVariant :: [Dashboard.Common.VehicleVariant],
    autoSelectedVehicleVariant :: [Dashboard.Common.VehicleVariant],
    defaultForVehicleVariant :: [Dashboard.Common.VehicleVariant],
    specialZoneQueueCalloutVariants :: [Dashboard.Common.VehicleVariant],
    vehicleIconUrl :: Kernel.Prelude.Text,
    driverRating :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    vehicleRating :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    priority :: Kernel.Prelude.Int,
    baseVehicleServiceTier :: Kernel.Prelude.Bool,
    fareAdditionPerKmOverBaseServiceTier :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    oxygen :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    ventilator :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    luggageCapacity :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    stopFcmThreshold :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    stopFcmSuppressCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    scheduleBookingListEligibilityTags :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    vehicleCategory :: Dashboard.Common.VehicleCategory,
    isEnabled :: Kernel.Prelude.Bool,
    allowedAreas :: Kernel.Prelude.Maybe [Lib.Types.SpecialLocation.Area],
    vehicleAgeThreshold :: Kernel.Prelude.Maybe Kernel.Types.Time.Months,
    specialZone :: Kernel.Prelude.Maybe Dashboard.Common.SpecialZone,
    cancellationRateConfig :: Kernel.Prelude.Maybe Dashboard.Common.CancellationRateConfig,
    availabilityCheckConfig :: Kernel.Prelude.Maybe Dashboard.Common.AvailabilityCheckConfig,
    autoAcceptanceConfig :: Kernel.Prelude.Maybe Dashboard.Common.AutoAcceptanceConfig,
    regionCondition :: Kernel.Prelude.Maybe Dashboard.Common.RegionCondition,
    minWalletBalanceToGoOnline :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    autopayTriggerBalance :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    allowNullVehicleRating :: Kernel.Prelude.Maybe Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets VehicleServiceTierConfigCreateReq where
  hideSecrets = Kernel.Prelude.identity

data VehicleServiceTierConfigUpdateReq = VehicleServiceTierConfigUpdateReq
  { name :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    shortDescription :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    longDescription :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    seatingCapacity :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    airConditionedThreshold :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    isAirConditioned :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    driverCancellationNotAllowed :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isIntercityEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isRentalsEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isSpotRideEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    spotServiceTierName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    spotServiceTierShortDesc :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    spotRideAllowedVariants :: Kernel.Prelude.Maybe [Dashboard.Common.VehicleVariant],
    allowedVehicleVariant :: Kernel.Prelude.Maybe [Dashboard.Common.VehicleVariant],
    autoSelectedVehicleVariant :: Kernel.Prelude.Maybe [Dashboard.Common.VehicleVariant],
    defaultForVehicleVariant :: Kernel.Prelude.Maybe [Dashboard.Common.VehicleVariant],
    specialZoneQueueCalloutVariants :: Kernel.Prelude.Maybe [Dashboard.Common.VehicleVariant],
    vehicleIconUrl :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverRating :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    vehicleRating :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    priority :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    baseVehicleServiceTier :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    vehicleCategory :: Kernel.Prelude.Maybe Dashboard.Common.VehicleCategory,
    fareAdditionPerKmOverBaseServiceTier :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    oxygen :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    ventilator :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    luggageCapacity :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    stopFcmThreshold :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    stopFcmSuppressCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    scheduleBookingListEligibilityTags :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    isEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    allowedAreas :: Kernel.Prelude.Maybe [Lib.Types.SpecialLocation.Area],
    specialZone :: Kernel.Prelude.Maybe Dashboard.Common.SpecialZone,
    cancellationRateConfig :: Kernel.Prelude.Maybe Dashboard.Common.CancellationRateConfig,
    availabilityCheckConfig :: Kernel.Prelude.Maybe Dashboard.Common.AvailabilityCheckConfig,
    autoAcceptanceConfig :: Kernel.Prelude.Maybe Dashboard.Common.AutoAcceptanceConfig,
    regionCondition :: Kernel.Prelude.Maybe Dashboard.Common.RegionCondition,
    minWalletBalanceToGoOnline :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue Kernel.Types.Common.HighPrecMoney),
    autopayTriggerBalance :: Kernel.Prelude.Maybe (Kernel.Types.Value.OptionalValue Kernel.Types.Common.HighPrecMoney),
    vehicleAgeThreshold :: Kernel.Prelude.Maybe Kernel.Types.Time.Months,
    allowNullVehicleRating :: Kernel.Prelude.Maybe Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets VehicleServiceTierConfigUpdateReq where
  hideSecrets = Kernel.Prelude.identity

data VehicleServiceTierItem = VehicleServiceTierItem
  { serviceTierType :: Dashboard.Common.ServiceTierType,
    name :: Kernel.Prelude.Text,
    shortDescription :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    longDescription :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    seatingCapacity :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    airConditionedThreshold :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    isAirConditioned :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    driverCancellationNotAllowed :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isIntercityEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isRentalsEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isSpotRideEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    spotServiceTierName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    spotServiceTierShortDesc :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    spotRideAllowedVariants :: Kernel.Prelude.Maybe [Dashboard.Common.VehicleVariant],
    allowedVehicleVariant :: [Dashboard.Common.VehicleVariant],
    autoSelectedVehicleVariant :: [Dashboard.Common.VehicleVariant],
    defaultForVehicleVariant :: [Dashboard.Common.VehicleVariant],
    specialZoneQueueCalloutVariants :: [Dashboard.Common.VehicleVariant],
    vehicleCategory :: Kernel.Prelude.Maybe Dashboard.Common.VehicleCategory,
    vehicleIconUrl :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverRating :: Kernel.Prelude.Maybe Kernel.Types.Common.Centesimal,
    vehicleRating :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    priority :: Kernel.Prelude.Int,
    baseVehicleServiceTier :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    fareAdditionPerKmOverBaseServiceTier :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    oxygen :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    ventilator :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    luggageCapacity :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    stopFcmThreshold :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    stopFcmSuppressCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    scheduleBookingListEligibilityTags :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    isEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    allowedAreas :: Kernel.Prelude.Maybe [Lib.Types.SpecialLocation.Area],
    vehicleAgeThreshold :: Kernel.Prelude.Maybe Kernel.Types.Time.Months,
    specialZone :: Kernel.Prelude.Maybe Dashboard.Common.SpecialZone,
    cancellationRateConfig :: Kernel.Prelude.Maybe Dashboard.Common.CancellationRateConfig,
    availabilityCheckConfig :: Kernel.Prelude.Maybe Dashboard.Common.AvailabilityCheckConfig,
    autoAcceptanceConfig :: Kernel.Prelude.Maybe Dashboard.Common.AutoAcceptanceConfig,
    regionCondition :: Kernel.Prelude.Maybe Dashboard.Common.RegionCondition,
    minWalletBalanceToGoOnline :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    autopayTriggerBalance :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    allowNullVehicleRating :: Kernel.Prelude.Maybe Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

type VehicleServiceTierListRes = [VehicleServiceTierItem]

type VehicleServiceTierRes = [VehicleServiceTierItem]

data VendorSplitDetailsAPIEntity = VendorSplitDetailsAPIEntity
  { merchantOperatingCityId :: Kernel.Prelude.Text,
    area :: Kernel.Prelude.Text,
    vendorId :: Kernel.Prelude.Text,
    vehicleVariant :: Kernel.Prelude.Text,
    splitType :: Kernel.Prelude.Text,
    splitValue :: Kernel.Prelude.Double,
    maxVendorFeeAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    dailyPlanId :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WaitingChargeAPIEntity
  = PerMinuteWaitingCharge Kernel.Types.Common.HighPrecMoney
  | ConstantWaitingCharge Kernel.Types.Common.Money
  | PerMinuteWaitingChargeWithCurrency Kernel.Types.Common.PriceAPIEntity
  | ConstantWaitingChargeWithCurrency Kernel.Types.Common.PriceAPIEntity
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WaitingChargeInfoAPIEntity = WaitingChargeInfoAPIEntity {freeWaitingTime :: Kernel.Types.Common.Minutes, waitingCharge :: WaitingChargeAPIEntity}
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletItemGroupsConfigRes = WalletItemGroupsConfigRes {config :: Kernel.Prelude.Maybe Data.Aeson.Value, dashboardConfig :: Kernel.Prelude.Maybe Data.Aeson.Value}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data WalletItemGroupsConfigUpdateReq = WalletItemGroupsConfigUpdateReq {config :: Kernel.Prelude.Maybe Data.Aeson.Value, dashboardConfig :: Kernel.Prelude.Maybe Data.Aeson.Value}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets WalletItemGroupsConfigUpdateReq where
  hideSecrets = Kernel.Prelude.identity

type API = "merchant" :> (PostMerchantUpdate :<|> (GetMerchantConfigCommon :<|> (PostMerchantConfigCommonUpdate :<|> (GetMerchantConfigCalling :<|> (PostMerchantConfigCallingUpdate :<|> (GetMerchantConfigDriverPool :<|> (PostMerchantConfigDriverPoolUpdate :<|> (PostMerchantConfigDriverPoolCreate :<|> (PostMerchantConfigDriverPoolUpsert :<|> (GetMerchantConfigDriverPoolList :<|> (GetMerchantConfigDriverIntelligentPool :<|> (PostMerchantConfigDriverIntelligentPoolUpdate :<|> (GetMerchantConfigOnboardingDocument :<|> (PostMerchantConfigOnboardingDocumentUpdate :<|> (PostMerchantConfigOnboardingDocumentCreate :<|> (GetMerchantServiceUsageConfig :<|> (PostMerchantServiceConfigMapsUpdate :<|> (PostMerchantServiceUsageConfigMapsUpdate :<|> (PostMerchantServiceConfigSmsUpdate :<|> (PostMerchantServiceUsageConfigSmsUpdate :<|> (PostMerchantServiceConfigVerificationUpdate :<|> (PostMerchantConfigFarePolicyDriverExtraFeeBoundsCreate :<|> (PostMerchantConfigFarePolicyDriverExtraFeeBoundsUpdate :<|> (PostMerchantConfigFarePolicyPerExtraKmRateUpdate :<|> (PostMerchantConfigFarePolicyUpdate :<|> (PostMerchantConfigFarePolicyUpsert :<|> (GetMerchantConfigFarePolicyExport :<|> (GetMerchantConfigFarePolicyDetails :<|> (GetMerchantConfigFareProductList :<|> (PostMerchantConfigFareProductSetEnabled :<|> (PostMerchantConfigOperatingCityCreateHelper :<|> (PostMerchantSchedulerTrigger :<|> (PostMerchantSchedulerRevive :<|> (PostMerchantUpdateOnboardingVehicleVariantMapping :<|> (PostMerchantConfigSpecialLocationUpsert :<|> (GetMerchantConfigSpecialLocationList :<|> (GetMerchantConfigGeometryList :<|> (PutMerchantConfigGeometryUpdate :<|> (PostMerchantSpecialLocationUpsertHelper :<|> (DeleteMerchantSpecialLocationDelete :<|> (PostMerchantSpecialLocationGatesUpsertHelper :<|> (DeleteMerchantSpecialLocationGatesDelete :<|> (PostMerchantConfigTollUpsert :<|> (GetMerchantConfigTollList :<|> (PostMerchantTollUpsert :<|> (DeleteMerchantTollDelete :<|> (GetMerchantToll :<|> (PostMerchantConfigClearCacheSubscription :<|> (PostMerchantConfigUpsertPlanAndConfigSubscription :<|> (GetMerchantConfigVendorSplitDetailsList :<|> (GetMerchantConfigSubscriptionConfigList :<|> (PostMerchantConfigFailover :<|> (PostMerchantPayoutConfigUpdate :<|> (PostMerchantConfigOperatingCityWhiteList :<|> (GetMerchantConfigOperatingCityWhiteListList :<|> (PostMerchantConfigAllowedDestinationStates :<|> (GetMerchantConfigAllowedDestinationStates :<|> (PostMerchantConfigMerchantCreateHelper :<|> (GetMerchantConfigVehicleServiceTier :<|> (GetMerchantConfigVehicleServiceTierList :<|> (PostMerchantConfigVehicleServiceTierUpdate :<|> (PostMerchantConfigVehicleServiceTierCreate :<|> (PostMerchantConfigDebugLogUpdate :<|> (GetMerchantMerchantDocumentList :<|> (GetMerchantMerchantDocument :<|> (PostMerchantMerchantDocumentCreate :<|> (PostMerchantMerchantDocumentUpdate :<|> (PostMerchantMerchantDocumentDelete :<|> (GetMerchantMerchantMessageCatalog :<|> (PostMerchantMerchantMessageUpsert :<|> (DeleteMerchantMerchantMessage :<|> (GetMerchantCityList :<|> (PostMerchantCloudUpdate :<|> (PostMerchantCloudCityUpdate :<|> (GetMerchantConfigDriverWallet :<|> (PostMerchantConfigDriverWalletMigratePendingDues :<|> (PostMerchantConfigDriverWalletAccountClassUpdate :<|> (GetMerchantConfigFareBreakup :<|> (PostMerchantConfigFareBreakupUpdate :<|> (GetMerchantConfigWalletItemGroups :<|> PostMerchantConfigWalletItemGroupsUpdate))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))

type PostMerchantUpdate = "update" :> (ReqBody '[JSON] MerchantUpdateReq :> Post '[JSON] MerchantUpdateRes)

type GetMerchantConfigCommon = "config" :> ("common" :> Get '[JSON] MerchantCommonConfigRes)

type PostMerchantConfigCommonUpdate = "config" :> ("common" :> ("update" :> (ReqBody '[JSON] MerchantCommonConfigUpdateReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess)))

type GetMerchantConfigCalling = "config" :> ("calling" :> Get '[JSON] CallingConfigRes)

type PostMerchantConfigCallingUpdate = "config" :> ("calling" :> ("update" :> (ReqBody '[JSON] UpdateCallingConfigReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess)))

type GetMerchantConfigDriverPool =
  "config"
    :> ( "driverPool"
           :> ( QueryParam "tripDistance" Kernel.Types.Common.Meters
                  :> ( QueryParam
                         "tripDistanceValue"
                         Kernel.Types.Common.HighPrecDistance
                         :> (QueryParam "distanceUnit" Kernel.Types.Common.DistanceUnit :> Get '[JSON] DriverPoolConfigRes)
                     )
              )
       )

type PostMerchantConfigDriverPoolUpdate =
  "config"
    :> ( "driverPool"
           :> ( "update"
                  :> ( QueryParam "tripDistanceValue" Kernel.Types.Common.HighPrecDistance
                         :> ( QueryParam
                                "distanceUnit"
                                Kernel.Types.Common.DistanceUnit
                                :> ( QueryParam "vehicleVariant" Dashboard.Common.VehicleVariant
                                       :> ( QueryParam
                                              "tripCategory"
                                              Kernel.Prelude.Text
                                              :> ( MandatoryQueryParam
                                                     "tripDistance"
                                                     Kernel.Types.Common.Meters
                                                     :> ( MandatoryQueryParam
                                                            "area"
                                                            Lib.Types.SpecialLocation.Area
                                                            :> ( ReqBody
                                                                   '[JSON]
                                                                   DriverPoolConfigUpdateReq
                                                                   :> Post
                                                                        '[JSON]
                                                                        Kernel.Types.APISuccess.APISuccess
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type PostMerchantConfigDriverPoolCreate =
  "config"
    :> ( "driverPool"
           :> ( "create"
                  :> ( QueryParam "tripDistanceValue" Kernel.Types.Common.HighPrecDistance
                         :> ( QueryParam
                                "distanceUnit"
                                Kernel.Types.Common.DistanceUnit
                                :> ( QueryParam "vehiclevariant" Dashboard.Common.VehicleVariant
                                       :> ( QueryParam
                                              "tripCategory"
                                              Kernel.Prelude.Text
                                              :> ( MandatoryQueryParam
                                                     "tripDistance"
                                                     Kernel.Types.Common.Meters
                                                     :> ( MandatoryQueryParam
                                                            "area"
                                                            Lib.Types.SpecialLocation.Area
                                                            :> ( ReqBody
                                                                   '[JSON]
                                                                   DriverPoolConfigCreateReq
                                                                   :> Post
                                                                        '[JSON]
                                                                        Kernel.Types.APISuccess.APISuccess
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type PostMerchantConfigDriverPoolUpsert =
  "config"
    :> ( "driverPool"
           :> ( "upsert"
                  :> ( Kernel.ServantMultipart.MultipartForm
                         Kernel.ServantMultipart.Tmp
                         Dashboard.Common.Merchant.UpsertDriverPoolConfigCsvReq
                         :> Post '[JSON] Dashboard.Common.Merchant.APISuccessWithUnprocessedEntities
                     )
              )
       )

type GetMerchantConfigDriverPoolList = "config" :> ("driverPool" :> ("list" :> Get '[JSON] DriverPoolConfigListRes))

type GetMerchantConfigDriverIntelligentPool = "config" :> ("driverIntelligentPool" :> Get '[JSON] DriverIntelligentPoolConfigRes)

type PostMerchantConfigDriverIntelligentPoolUpdate =
  "config"
    :> ( "driverIntelligentPool"
           :> ( "update"
                  :> ( ReqBody '[JSON] DriverIntelligentPoolConfigUpdateReq
                         :> Post
                              '[JSON]
                              Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type GetMerchantConfigOnboardingDocument =
  "config"
    :> ( "onboardingDocument"
           :> ( QueryParam "documentType" DocumentType
                  :> ( QueryParam
                         "vehicleCategory"
                         Dashboard.Common.VehicleCategory
                         :> Get '[JSON] DocumentVerificationConfigRes
                     )
              )
       )

type PostMerchantConfigOnboardingDocumentUpdate =
  "config"
    :> ( "onboardingDocument"
           :> ( "update"
                  :> ( MandatoryQueryParam "documentType" DocumentType
                         :> ( MandatoryQueryParam
                                "category"
                                Dashboard.Common.VehicleCategory
                                :> ( ReqBody '[JSON] DocumentVerificationConfigUpdateReq
                                       :> Post
                                            '[JSON]
                                            Kernel.Types.APISuccess.APISuccess
                                   )
                            )
                     )
              )
       )

type PostMerchantConfigOnboardingDocumentCreate =
  "config"
    :> ( "onboardingDocument"
           :> ( "create"
                  :> ( MandatoryQueryParam "documentType" DocumentType
                         :> ( MandatoryQueryParam
                                "category"
                                Dashboard.Common.VehicleCategory
                                :> ( ReqBody '[JSON] DocumentVerificationConfigCreateReq
                                       :> Post
                                            '[JSON]
                                            Kernel.Types.APISuccess.APISuccess
                                   )
                            )
                     )
              )
       )

type GetMerchantServiceUsageConfig = "serviceUsageConfig" :> Get '[JSON] Dashboard.Common.Merchant.ServiceUsageConfigRes

type PostMerchantServiceConfigMapsUpdate =
  "serviceConfig"
    :> ( "maps"
           :> ( "update"
                  :> ( ReqBody '[JSON] Dashboard.Common.Merchant.MapsServiceConfigUpdateReq
                         :> Post
                              '[JSON]
                              Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostMerchantServiceUsageConfigMapsUpdate =
  "serviceUsageConfig"
    :> ( "maps"
           :> ( "update"
                  :> ( ReqBody '[JSON] Dashboard.Common.Merchant.MapsServiceUsageConfigUpdateReq
                         :> Post
                              '[JSON]
                              Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostMerchantServiceConfigSmsUpdate =
  "serviceConfig"
    :> ( "sms"
           :> ( "update"
                  :> ( ReqBody '[JSON] Dashboard.Common.Merchant.SmsServiceConfigUpdateReq
                         :> Post
                              '[JSON]
                              Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostMerchantServiceUsageConfigSmsUpdate =
  "serviceUsageConfig"
    :> ( "sms"
           :> ( "update"
                  :> ( ReqBody '[JSON] Dashboard.Common.Merchant.SmsServiceUsageConfigUpdateReq
                         :> Post
                              '[JSON]
                              Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostMerchantServiceConfigVerificationUpdate =
  "serviceConfig"
    :> ( "verification"
           :> ( "update"
                  :> ( ReqBody '[JSON] Dashboard.Common.Merchant.VerificationServiceConfigUpdateReq
                         :> Post
                              '[JSON]
                              Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostMerchantConfigFarePolicyDriverExtraFeeBoundsCreate =
  "config"
    :> ( "farePolicy"
           :> ( Capture
                  "farePolicyId"
                  (Kernel.Types.Id.Id Dashboard.Common.FarePolicy)
                  :> ( "driverExtraFeeBounds"
                         :> ( "create"
                                :> ( QueryParam "startDistanceValue" Kernel.Types.Common.HighPrecDistance
                                       :> ( QueryParam
                                              "distanceUnit"
                                              Kernel.Types.Common.DistanceUnit
                                              :> ( MandatoryQueryParam
                                                     "startDistance"
                                                     Kernel.Types.Common.Meters
                                                     :> ( ReqBody
                                                            '[JSON]
                                                            CreateFPDriverExtraFeeReq
                                                            :> Post
                                                                 '[JSON]
                                                                 Kernel.Types.APISuccess.APISuccess
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type PostMerchantConfigFarePolicyDriverExtraFeeBoundsUpdate =
  "config"
    :> ( "farePolicy"
           :> ( Capture
                  "farePolicyId"
                  (Kernel.Types.Id.Id Dashboard.Common.FarePolicy)
                  :> ( "driverExtraFeeBounds"
                         :> ( "update"
                                :> ( QueryParam "startDistanceValue" Kernel.Types.Common.HighPrecDistance
                                       :> ( QueryParam
                                              "distanceUnit"
                                              Kernel.Types.Common.DistanceUnit
                                              :> ( MandatoryQueryParam
                                                     "startDistance"
                                                     Kernel.Types.Common.Meters
                                                     :> ( ReqBody
                                                            '[JSON]
                                                            CreateFPDriverExtraFeeReq
                                                            :> Post
                                                                 '[JSON]
                                                                 Kernel.Types.APISuccess.APISuccess
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type PostMerchantConfigFarePolicyPerExtraKmRateUpdate =
  "config"
    :> ( "farePolicy"
           :> ( Capture "farePolicyId" (Kernel.Types.Id.Id Dashboard.Common.FarePolicy)
                  :> ( Capture
                         "startDistance"
                         Kernel.Types.Common.Meters
                         :> ( "perExtraKmRate"
                                :> ( "update"
                                       :> ( ReqBody '[JSON] UpdateFPPerExtraKmRateReq
                                              :> Post
                                                   '[JSON]
                                                   Kernel.Types.APISuccess.APISuccess
                                          )
                                   )
                            )
                     )
              )
       )

type PostMerchantConfigFarePolicyUpdate =
  "config"
    :> ( "farePolicy"
           :> ( Capture "farePolicyId" (Kernel.Types.Id.Id Dashboard.Common.FarePolicy)
                  :> ( "update"
                         :> ( ReqBody
                                '[JSON]
                                UpdateFarePolicyReq
                                :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
                            )
                     )
              )
       )

type PostMerchantConfigFarePolicyUpsert =
  "config"
    :> ( "farePolicy"
           :> ( "upsert"
                  :> ( Kernel.ServantMultipart.MultipartForm Kernel.ServantMultipart.Tmp UpsertFarePolicyReq
                         :> Post
                              '[JSON]
                              UpsertFarePolicyResp
                     )
              )
       )

type GetMerchantConfigFarePolicyExport = "config" :> ("farePolicy" :> ("export" :> Get '[JSON] Kernel.Prelude.Text))

type GetMerchantConfigFarePolicyDetails = "config" :> ("farePolicy" :> (Capture "farePolicyId" (Kernel.Types.Id.Id Dashboard.Common.FarePolicy) :> ("details" :> Get '[JSON] FarePolicyDetailsResp)))

type GetMerchantConfigFareProductList =
  "config"
    :> ( "fareProduct"
           :> ( "list"
                  :> ( MandatoryQueryParam "area" Lib.Types.SpecialLocation.Area
                         :> ( MandatoryQueryParam
                                "enabled"
                                Kernel.Prelude.Bool
                                :> (MandatoryQueryParam "tripCategory" Dashboard.Common.TripCategory :> Get '[JSON] FareProductListRes)
                            )
                     )
              )
       )

type PostMerchantConfigFareProductSetEnabled =
  "config"
    :> ( "fareProduct"
           :> ( "setEnabled"
                  :> ( ReqBody '[JSON] Dashboard.Common.Merchant.SetFareProductEnabledReq
                         :> Post
                              '[JSON]
                              Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostMerchantConfigOperatingCityCreate =
  "config"
    :> ( "operatingCity"
           :> ( "create"
                  :> ( Kernel.ServantMultipart.MultipartForm
                         Kernel.ServantMultipart.Tmp
                         Dashboard.Common.Merchant.CreateMerchantOperatingCityReq
                         :> Post '[JSON] Dashboard.Common.Merchant.CreateMerchantOperatingCityRes
                     )
              )
       )

type PostMerchantConfigOperatingCityCreateHelper =
  "config"
    :> ( "operatingCity"
           :> ( "create"
                  :> ( ReqBody '[JSON] Dashboard.Common.Merchant.CreateMerchantOperatingCityReqT
                         :> Post
                              '[JSON]
                              Dashboard.Common.Merchant.CreateMerchantOperatingCityRes
                     )
              )
       )

type PostMerchantSchedulerTrigger = "scheduler" :> ("trigger" :> (ReqBody '[JSON] SchedulerTriggerReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess))

type PostMerchantSchedulerRevive = "scheduler" :> ("revive" :> (ReqBody '[JSON] ReviveSchedulerJobsReq :> Post '[JSON] ReviveSchedulerJobsRes))

type PostMerchantUpdateOnboardingVehicleVariantMapping =
  "updateOnboardingVehicleVariantMapping"
    :> ( Kernel.ServantMultipart.MultipartForm
           Kernel.ServantMultipart.Tmp
           UpdateOnboardingVehicleVariantMappingReq
           :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
       )

type PostMerchantConfigSpecialLocationUpsert =
  "config"
    :> ( "specialLocation"
           :> ( "upsert"
                  :> ( Kernel.ServantMultipart.MultipartForm
                         Kernel.ServantMultipart.Tmp
                         Dashboard.Common.Merchant.UpsertSpecialLocationCsvReq
                         :> Post '[JSON] Dashboard.Common.Merchant.APISuccessWithUnprocessedEntities
                     )
              )
       )

type GetMerchantConfigSpecialLocationList =
  "config"
    :> ( "specialLocation"
           :> ( "list"
                  :> ( QueryParam "limit" Kernel.Prelude.Int
                         :> ( QueryParam "offset" Kernel.Prelude.Int
                                :> ( QueryParam
                                       "locationType"
                                       Lib.Types.SpecialLocation.SpecialLocationType
                                       :> ( QueryParam
                                              "locationTypes"
                                              [Lib.Types.SpecialLocation.SpecialLocationType]
                                              :> Get
                                                   '[JSON]
                                                   SpecialLocationResp
                                          )
                                   )
                            )
                     )
              )
       )

type GetMerchantConfigGeometryList = "config" :> ("geometry" :> ("list" :> (QueryParam "limit" Kernel.Prelude.Int :> (QueryParam "offset" Kernel.Prelude.Int :> Get '[JSON] GeometryResp))))

type PutMerchantConfigGeometryUpdate =
  "config"
    :> ( "geometry"
           :> ( "update"
                  :> ( Kernel.ServantMultipart.MultipartForm
                         Kernel.ServantMultipart.Tmp
                         Dashboard.Common.Merchant.UpdateGeometryReq
                         :> Put '[JSON] Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostMerchantSpecialLocationUpsert =
  "specialLocation"
    :> ( "upsert"
           :> ( QueryParam
                  "specialLocationId"
                  (Kernel.Types.Id.Id Lib.Types.SpecialLocation.SpecialLocation)
                  :> ( Kernel.ServantMultipart.MultipartForm
                         Kernel.ServantMultipart.Tmp
                         Dashboard.Common.Merchant.UpsertSpecialLocationReq
                         :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostMerchantSpecialLocationUpsertHelper =
  "specialLocation"
    :> ( "upsert"
           :> ( QueryParam "specialLocationId" (Kernel.Types.Id.Id Lib.Types.SpecialLocation.SpecialLocation)
                  :> ( ReqBody
                         '[JSON]
                         Dashboard.Common.Merchant.UpsertSpecialLocationReqT
                         :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type DeleteMerchantSpecialLocationDelete =
  "specialLocation"
    :> ( Capture "specialLocationId" (Kernel.Types.Id.Id Lib.Types.SpecialLocation.SpecialLocation)
           :> ( "delete"
                  :> Delete
                       '[JSON]
                       Kernel.Types.APISuccess.APISuccess
              )
       )

type PostMerchantSpecialLocationGatesUpsert =
  "specialLocation"
    :> ( Capture
           "specialLocationId"
           (Kernel.Types.Id.Id Lib.Types.SpecialLocation.SpecialLocation)
           :> ( "gates"
                  :> ( "upsert"
                         :> ( Kernel.ServantMultipart.MultipartForm
                                Kernel.ServantMultipart.Tmp
                                Dashboard.Common.Merchant.UpsertSpecialLocationGateReq
                                :> Post
                                     '[JSON]
                                     Kernel.Types.APISuccess.APISuccess
                            )
                     )
              )
       )

type PostMerchantSpecialLocationGatesUpsertHelper =
  "specialLocation"
    :> ( Capture
           "specialLocationId"
           (Kernel.Types.Id.Id Lib.Types.SpecialLocation.SpecialLocation)
           :> ( "gates"
                  :> ( "upsert"
                         :> ( ReqBody '[JSON] Dashboard.Common.Merchant.UpsertSpecialLocationGateReqT
                                :> Post
                                     '[JSON]
                                     Kernel.Types.APISuccess.APISuccess
                            )
                     )
              )
       )

type DeleteMerchantSpecialLocationGatesDelete =
  "specialLocation"
    :> ( Capture
           "specialLocationId"
           (Kernel.Types.Id.Id Lib.Types.SpecialLocation.SpecialLocation)
           :> ("gates" :> ("delete" :> (Capture "gateName" Kernel.Prelude.Text :> Delete '[JSON] Kernel.Types.APISuccess.APISuccess)))
       )

type PostMerchantConfigTollUpsert =
  "config"
    :> ( "toll"
           :> ( "upsert"
                  :> ( Kernel.ServantMultipart.MultipartForm Kernel.ServantMultipart.Tmp Dashboard.Common.Merchant.UpsertTollCsvReq
                         :> Post
                              '[JSON]
                              Dashboard.Common.Merchant.APISuccessWithUnprocessedEntities
                     )
              )
       )

type GetMerchantConfigTollList = "config" :> ("toll" :> ("list" :> (QueryParam "limit" Kernel.Prelude.Int :> (QueryParam "offset" Kernel.Prelude.Int :> Get '[JSON] TollListResp))))

type PostMerchantTollUpsert =
  "toll"
    :> ( "upsert"
           :> ( QueryParam "tollId" (Kernel.Types.Id.Id Toll.Domain.Types.Toll.Toll)
                  :> ( ReqBody
                         '[JSON]
                         Dashboard.Common.Merchant.UpsertTollReq
                         :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type DeleteMerchantTollDelete = "toll" :> (Capture "tollId" (Kernel.Types.Id.Id Toll.Domain.Types.Toll.Toll) :> ("delete" :> Delete '[JSON] Kernel.Types.APISuccess.APISuccess))

type GetMerchantToll = "toll" :> (Capture "tollId" (Kernel.Types.Id.Id Toll.Domain.Types.Toll.Toll) :> Get '[JSON] Dashboard.Common.Merchant.TollAPIEntity)

type PostMerchantConfigClearCacheSubscription = "config" :> ("clearCache" :> ("subscription" :> (ReqBody '[JSON] ClearCacheSubscriptionReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess)))

type PostMerchantConfigUpsertPlanAndConfigSubscription = "config" :> ("upsertPlanAndConfig" :> ("subscription" :> (ReqBody '[JSON] UpsertPlanAndConfigReq :> Post '[JSON] UpsertPlanAndConfigResp)))

type GetMerchantConfigVendorSplitDetailsList = "config" :> ("vendorSplitDetails" :> ("list" :> Get '[JSON] [VendorSplitDetailsAPIEntity]))

type GetMerchantConfigSubscriptionConfigList = "config" :> ("subscriptionConfig" :> ("list" :> Get '[JSON] [SubscriptionConfigAPIEntity]))

type PostMerchantConfigFailover =
  "config"
    :> ( Capture "configName" Dashboard.Common.Merchant.ConfigNames
           :> ( "failover"
                  :> ( ReqBody
                         '[JSON]
                         Dashboard.Common.Merchant.ConfigFailoverReq
                         :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostMerchantPayoutConfigUpdate = "payoutConfig" :> ("update" :> (ReqBody '[JSON] PayoutConfigReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess))

type PostMerchantConfigOperatingCityWhiteList =
  "config"
    :> ( "operatingCity"
           :> ( "whiteList"
                  :> ( ReqBody '[JSON] Dashboard.Common.Merchant.WhiteListOperatingCityReq
                         :> Post
                              '[JSON]
                              Dashboard.Common.Merchant.WhiteListOperatingCityRes
                     )
              )
       )

type GetMerchantConfigOperatingCityWhiteListList =
  "config"
    :> ( "operatingCity"
           :> ( "whiteList"
                  :> ( "list"
                         :> ( QueryParam "limit" Kernel.Prelude.Int
                                :> ( QueryParam
                                       "offset"
                                       Kernel.Prelude.Int
                                       :> Get '[JSON] Dashboard.Common.Merchant.WhiteListOrgListRes
                                   )
                            )
                     )
              )
       )

type PostMerchantConfigAllowedDestinationStates =
  "config"
    :> ( "allowedDestinationStates"
           :> ( ReqBody '[JSON] Dashboard.Common.Merchant.UpsertAllowedDestinationStatesReq
                  :> Post
                       '[JSON]
                       Kernel.Types.APISuccess.APISuccess
              )
       )

type GetMerchantConfigAllowedDestinationStates =
  "config"
    :> ( "allowedDestinationStates"
           :> ( MandatoryQueryParam "stateName" Kernel.Prelude.Text
                  :> Get
                       '[JSON]
                       Dashboard.Common.Merchant.AllowedDestinationStatesResp
              )
       )

type PostMerchantConfigMerchantCreate =
  "config"
    :> ( "merchant"
           :> ( "create"
                  :> ( Kernel.ServantMultipart.MultipartForm
                         Kernel.ServantMultipart.Tmp
                         Dashboard.Common.Merchant.CreateMerchantOperatingCityReq
                         :> Post '[JSON] Dashboard.Common.Merchant.CreateMerchantOperatingCityRes
                     )
              )
       )

type PostMerchantConfigMerchantCreateHelper =
  "config"
    :> ( "merchant"
           :> ( "create"
                  :> ( ReqBody '[JSON] Dashboard.Common.Merchant.CreateMerchantOperatingCityReqT
                         :> Post
                              '[JSON]
                              Dashboard.Common.Merchant.CreateMerchantOperatingCityRes
                     )
              )
       )

type GetMerchantConfigVehicleServiceTier = "config" :> ("vehicleServiceTier" :> (QueryParam "serviceTierType" Dashboard.Common.ServiceTierType :> Get '[JSON] VehicleServiceTierRes))

type GetMerchantConfigVehicleServiceTierList = "config" :> ("vehicleServiceTier" :> ("list" :> Get '[JSON] VehicleServiceTierListRes))

type PostMerchantConfigVehicleServiceTierUpdate =
  "config"
    :> ( "vehicleServiceTier"
           :> ( "update"
                  :> ( MandatoryQueryParam "serviceTierType" Dashboard.Common.ServiceTierType
                         :> ( ReqBody
                                '[JSON]
                                VehicleServiceTierConfigUpdateReq
                                :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
                            )
                     )
              )
       )

type PostMerchantConfigVehicleServiceTierCreate =
  "config"
    :> ( "vehicleServiceTier"
           :> ( "create"
                  :> ( ReqBody '[JSON] VehicleServiceTierConfigCreateReq
                         :> Post
                              '[JSON]
                              Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostMerchantConfigDebugLogUpdate =
  "config"
    :> ( "debugLog"
           :> ( "update"
                  :> ( ReqBody '[JSON] Lib.Yudhishthira.Tools.DebugLog.SetJsonLogicDebugReq
                         :> Post
                              '[JSON]
                              Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type GetMerchantMerchantDocumentList =
  "merchantDocument"
    :> ( "list"
           :> ( QueryParam "language" Kernel.External.Types.Language
                  :> ( MandatoryQueryParam "role" MerchantDocumentRoleT
                         :> Get
                              '[JSON]
                              MerchantDocumentListResp
                     )
              )
       )

type GetMerchantMerchantDocument =
  "merchantDocument"
    :> ( Capture "documentType" Kernel.Prelude.Text
           :> ( QueryParam "language" Kernel.External.Types.Language
                  :> ( MandatoryQueryParam
                         "role"
                         MerchantDocumentRoleT
                         :> Get '[JSON] MerchantDocumentItem
                     )
              )
       )

type PostMerchantMerchantDocumentCreate = "merchantDocument" :> ("create" :> (ReqBody '[JSON] CreateMerchantDocumentReq :> Post '[JSON] MerchantDocumentItem))

type PostMerchantMerchantDocumentUpdate = "merchantDocument" :> ("update" :> (ReqBody '[JSON] UpdateMerchantDocumentReq :> Post '[JSON] MerchantDocumentItem))

type PostMerchantMerchantDocumentDelete = "merchantDocument" :> ("delete" :> (ReqBody '[JSON] DeleteMerchantDocumentReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess))

type GetMerchantMerchantMessageCatalog = "merchantMessage" :> ("catalog" :> (MandatoryQueryParam "catalogType" MerchantMessageCatalogType :> Get '[JSON] MerchantMessageCatalogResp))

type PostMerchantMerchantMessageUpsert = "merchantMessage" :> ("upsert" :> (ReqBody '[JSON] UpsertMerchantMessageReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess))

type DeleteMerchantMerchantMessage =
  "merchantMessage"
    :> ( Capture "messageKey" Kernel.Prelude.Text
           :> ( QueryParam "vehicleCategory" Dashboard.Common.VehicleCategory
                  :> Delete
                       '[JSON]
                       Kernel.Types.APISuccess.APISuccess
              )
       )

type GetMerchantCityList = "cityList" :> Get '[JSON] CityListResp

type PostMerchantCloudUpdate = "cloud" :> ("update" :> (ReqBody '[JSON] Dashboard.Common.Merchant.MerchantCloudUpdateReq :> Post '[JSON] Dashboard.Common.Merchant.MerchantCloudUpdateRes))

type PostMerchantCloudCityUpdate =
  "cloud"
    :> ( "city"
           :> ( "update"
                  :> ( ReqBody '[JSON] Dashboard.Common.Merchant.MerchantOperatingCityCloudUpdateReq
                         :> Post
                              '[JSON]
                              Dashboard.Common.Merchant.MerchantOperatingCityCloudUpdateRes
                     )
              )
       )

type GetMerchantConfigDriverWallet = "config" :> ("driverWallet" :> Get '[JSON] DriverWalletConfigRes)

type PostMerchantConfigDriverWalletMigratePendingDues = "config" :> ("driverWallet" :> ("migratePendingDues" :> Post '[JSON] Kernel.Types.APISuccess.APISuccess))

type PostMerchantConfigDriverWalletAccountClassUpdate =
  "config"
    :> ( "driverWallet"
           :> ( "accountClass"
                  :> ( "update"
                         :> ( ReqBody '[JSON] DriverWalletAccountClassUpdateReq
                                :> Post
                                     '[JSON]
                                     Kernel.Types.APISuccess.APISuccess
                            )
                     )
              )
       )

type GetMerchantConfigFareBreakup = "config" :> ("fareBreakup" :> Get '[JSON] FareBreakupConfigRes)

type PostMerchantConfigFareBreakupUpdate = "config" :> ("fareBreakup" :> ("update" :> (ReqBody '[JSON] FareBreakupConfigUpdateReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess)))

type GetMerchantConfigWalletItemGroups = "config" :> ("walletItemGroups" :> Get '[JSON] WalletItemGroupsConfigRes)

type PostMerchantConfigWalletItemGroupsUpdate =
  "config"
    :> ( "walletItemGroups"
           :> ( "update"
                  :> ( ReqBody '[JSON] WalletItemGroupsConfigUpdateReq
                         :> Post
                              '[JSON]
                              Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

data MerchantAPIs = MerchantAPIs
  { postMerchantUpdate :: MerchantUpdateReq -> EulerHS.Types.EulerClient MerchantUpdateRes,
    getMerchantConfigCommon :: EulerHS.Types.EulerClient MerchantCommonConfigRes,
    postMerchantConfigCommonUpdate :: MerchantCommonConfigUpdateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    getMerchantConfigCalling :: EulerHS.Types.EulerClient CallingConfigRes,
    postMerchantConfigCallingUpdate :: UpdateCallingConfigReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    getMerchantConfigDriverPool :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters -> (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecDistance -> (Kernel.Prelude.Maybe Kernel.Types.Common.DistanceUnit -> EulerHS.Types.EulerClient DriverPoolConfigRes)),
    postMerchantConfigDriverPoolUpdate :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecDistance -> (Kernel.Prelude.Maybe Kernel.Types.Common.DistanceUnit -> (Kernel.Prelude.Maybe Dashboard.Common.VehicleVariant -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Types.Common.Meters -> (Lib.Types.SpecialLocation.Area -> (DriverPoolConfigUpdateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess)))))),
    postMerchantConfigDriverPoolCreate :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecDistance -> (Kernel.Prelude.Maybe Kernel.Types.Common.DistanceUnit -> (Kernel.Prelude.Maybe Dashboard.Common.VehicleVariant -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Types.Common.Meters -> (Lib.Types.SpecialLocation.Area -> (DriverPoolConfigCreateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess)))))),
    postMerchantConfigDriverPoolUpsert ::
      ( Data.ByteString.Lazy.ByteString,
        Dashboard.Common.Merchant.UpsertDriverPoolConfigCsvReq
      ) ->
      EulerHS.Types.EulerClient Dashboard.Common.Merchant.APISuccessWithUnprocessedEntities,
    getMerchantConfigDriverPoolList :: EulerHS.Types.EulerClient DriverPoolConfigListRes,
    getMerchantConfigDriverIntelligentPool :: EulerHS.Types.EulerClient DriverIntelligentPoolConfigRes,
    postMerchantConfigDriverIntelligentPoolUpdate :: DriverIntelligentPoolConfigUpdateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    getMerchantConfigOnboardingDocument :: Kernel.Prelude.Maybe DocumentType -> (Kernel.Prelude.Maybe Dashboard.Common.VehicleCategory -> EulerHS.Types.EulerClient DocumentVerificationConfigRes),
    postMerchantConfigOnboardingDocumentUpdate :: DocumentType -> (Dashboard.Common.VehicleCategory -> (DocumentVerificationConfigUpdateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess)),
    postMerchantConfigOnboardingDocumentCreate :: DocumentType -> (Dashboard.Common.VehicleCategory -> (DocumentVerificationConfigCreateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess)),
    getMerchantServiceUsageConfig :: EulerHS.Types.EulerClient Dashboard.Common.Merchant.ServiceUsageConfigRes,
    postMerchantServiceConfigMapsUpdate :: Dashboard.Common.Merchant.MapsServiceConfigUpdateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postMerchantServiceUsageConfigMapsUpdate :: Dashboard.Common.Merchant.MapsServiceUsageConfigUpdateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postMerchantServiceConfigSmsUpdate :: Dashboard.Common.Merchant.SmsServiceConfigUpdateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postMerchantServiceUsageConfigSmsUpdate :: Dashboard.Common.Merchant.SmsServiceUsageConfigUpdateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postMerchantServiceConfigVerificationUpdate :: Dashboard.Common.Merchant.VerificationServiceConfigUpdateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postMerchantConfigFarePolicyDriverExtraFeeBoundsCreate :: Kernel.Types.Id.Id Dashboard.Common.FarePolicy -> (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecDistance -> (Kernel.Prelude.Maybe Kernel.Types.Common.DistanceUnit -> (Kernel.Types.Common.Meters -> (CreateFPDriverExtraFeeReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess)))),
    postMerchantConfigFarePolicyDriverExtraFeeBoundsUpdate :: Kernel.Types.Id.Id Dashboard.Common.FarePolicy -> (Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecDistance -> (Kernel.Prelude.Maybe Kernel.Types.Common.DistanceUnit -> (Kernel.Types.Common.Meters -> (CreateFPDriverExtraFeeReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess)))),
    postMerchantConfigFarePolicyPerExtraKmRateUpdate :: Kernel.Types.Id.Id Dashboard.Common.FarePolicy -> (Kernel.Types.Common.Meters -> (UpdateFPPerExtraKmRateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess)),
    postMerchantConfigFarePolicyUpdate :: Kernel.Types.Id.Id Dashboard.Common.FarePolicy -> (UpdateFarePolicyReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postMerchantConfigFarePolicyUpsert :: (Data.ByteString.Lazy.ByteString, UpsertFarePolicyReq) -> EulerHS.Types.EulerClient UpsertFarePolicyResp,
    getMerchantConfigFarePolicyExport :: EulerHS.Types.EulerClient Kernel.Prelude.Text,
    getMerchantConfigFarePolicyDetails :: Kernel.Types.Id.Id Dashboard.Common.FarePolicy -> EulerHS.Types.EulerClient FarePolicyDetailsResp,
    getMerchantConfigFareProductList :: Lib.Types.SpecialLocation.Area -> (Kernel.Prelude.Bool -> (Dashboard.Common.TripCategory -> EulerHS.Types.EulerClient FareProductListRes)),
    postMerchantConfigFareProductSetEnabled :: Dashboard.Common.Merchant.SetFareProductEnabledReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postMerchantConfigOperatingCityCreate :: Dashboard.Common.Merchant.CreateMerchantOperatingCityReqT -> EulerHS.Types.EulerClient Dashboard.Common.Merchant.CreateMerchantOperatingCityRes,
    postMerchantSchedulerTrigger :: SchedulerTriggerReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postMerchantSchedulerRevive :: ReviveSchedulerJobsReq -> EulerHS.Types.EulerClient ReviveSchedulerJobsRes,
    postMerchantUpdateOnboardingVehicleVariantMapping :: (Data.ByteString.Lazy.ByteString, UpdateOnboardingVehicleVariantMappingReq) -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postMerchantConfigSpecialLocationUpsert ::
      ( Data.ByteString.Lazy.ByteString,
        Dashboard.Common.Merchant.UpsertSpecialLocationCsvReq
      ) ->
      EulerHS.Types.EulerClient Dashboard.Common.Merchant.APISuccessWithUnprocessedEntities,
    getMerchantConfigSpecialLocationList :: Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Lib.Types.SpecialLocation.SpecialLocationType -> (Kernel.Prelude.Maybe [Lib.Types.SpecialLocation.SpecialLocationType] -> EulerHS.Types.EulerClient SpecialLocationResp))),
    getMerchantConfigGeometryList :: Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> EulerHS.Types.EulerClient GeometryResp),
    putMerchantConfigGeometryUpdate :: (Data.ByteString.Lazy.ByteString, Dashboard.Common.Merchant.UpdateGeometryReq) -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postMerchantSpecialLocationUpsert :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Lib.Types.SpecialLocation.SpecialLocation) -> (Dashboard.Common.Merchant.UpsertSpecialLocationReqT -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    deleteMerchantSpecialLocationDelete :: Kernel.Types.Id.Id Lib.Types.SpecialLocation.SpecialLocation -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postMerchantSpecialLocationGatesUpsert :: Kernel.Types.Id.Id Lib.Types.SpecialLocation.SpecialLocation -> (Dashboard.Common.Merchant.UpsertSpecialLocationGateReqT -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    deleteMerchantSpecialLocationGatesDelete :: Kernel.Types.Id.Id Lib.Types.SpecialLocation.SpecialLocation -> (Kernel.Prelude.Text -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postMerchantConfigTollUpsert ::
      ( Data.ByteString.Lazy.ByteString,
        Dashboard.Common.Merchant.UpsertTollCsvReq
      ) ->
      EulerHS.Types.EulerClient Dashboard.Common.Merchant.APISuccessWithUnprocessedEntities,
    getMerchantConfigTollList :: Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> EulerHS.Types.EulerClient TollListResp),
    postMerchantTollUpsert :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Toll.Domain.Types.Toll.Toll) -> (Dashboard.Common.Merchant.UpsertTollReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    deleteMerchantTollDelete :: Kernel.Types.Id.Id Toll.Domain.Types.Toll.Toll -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    getMerchantToll :: Kernel.Types.Id.Id Toll.Domain.Types.Toll.Toll -> EulerHS.Types.EulerClient Dashboard.Common.Merchant.TollAPIEntity,
    postMerchantConfigClearCacheSubscription :: ClearCacheSubscriptionReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postMerchantConfigUpsertPlanAndConfigSubscription :: UpsertPlanAndConfigReq -> EulerHS.Types.EulerClient UpsertPlanAndConfigResp,
    getMerchantConfigVendorSplitDetailsList :: EulerHS.Types.EulerClient [VendorSplitDetailsAPIEntity],
    getMerchantConfigSubscriptionConfigList :: EulerHS.Types.EulerClient [SubscriptionConfigAPIEntity],
    postMerchantConfigFailover :: Dashboard.Common.Merchant.ConfigNames -> (Dashboard.Common.Merchant.ConfigFailoverReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postMerchantPayoutConfigUpdate :: PayoutConfigReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postMerchantConfigOperatingCityWhiteList :: Dashboard.Common.Merchant.WhiteListOperatingCityReq -> EulerHS.Types.EulerClient Dashboard.Common.Merchant.WhiteListOperatingCityRes,
    getMerchantConfigOperatingCityWhiteListList :: Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> EulerHS.Types.EulerClient Dashboard.Common.Merchant.WhiteListOrgListRes),
    postMerchantConfigAllowedDestinationStates :: Dashboard.Common.Merchant.UpsertAllowedDestinationStatesReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    getMerchantConfigAllowedDestinationStates :: Kernel.Prelude.Text -> EulerHS.Types.EulerClient Dashboard.Common.Merchant.AllowedDestinationStatesResp,
    postMerchantConfigMerchantCreate :: Dashboard.Common.Merchant.CreateMerchantOperatingCityReqT -> EulerHS.Types.EulerClient Dashboard.Common.Merchant.CreateMerchantOperatingCityRes,
    getMerchantConfigVehicleServiceTier :: Kernel.Prelude.Maybe Dashboard.Common.ServiceTierType -> EulerHS.Types.EulerClient VehicleServiceTierRes,
    getMerchantConfigVehicleServiceTierList :: EulerHS.Types.EulerClient VehicleServiceTierListRes,
    postMerchantConfigVehicleServiceTierUpdate :: Dashboard.Common.ServiceTierType -> (VehicleServiceTierConfigUpdateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postMerchantConfigVehicleServiceTierCreate :: VehicleServiceTierConfigCreateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postMerchantConfigDebugLogUpdate :: Lib.Yudhishthira.Tools.DebugLog.SetJsonLogicDebugReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    getMerchantMerchantDocumentList :: Kernel.Prelude.Maybe Kernel.External.Types.Language -> (MerchantDocumentRoleT -> EulerHS.Types.EulerClient MerchantDocumentListResp),
    getMerchantMerchantDocument :: Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.External.Types.Language -> (MerchantDocumentRoleT -> EulerHS.Types.EulerClient MerchantDocumentItem)),
    postMerchantMerchantDocumentCreate :: CreateMerchantDocumentReq -> EulerHS.Types.EulerClient MerchantDocumentItem,
    postMerchantMerchantDocumentUpdate :: UpdateMerchantDocumentReq -> EulerHS.Types.EulerClient MerchantDocumentItem,
    postMerchantMerchantDocumentDelete :: DeleteMerchantDocumentReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    getMerchantMerchantMessageCatalog :: MerchantMessageCatalogType -> EulerHS.Types.EulerClient MerchantMessageCatalogResp,
    postMerchantMerchantMessageUpsert :: UpsertMerchantMessageReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    deleteMerchantMerchantMessage :: Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Dashboard.Common.VehicleCategory -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    getMerchantCityList :: EulerHS.Types.EulerClient CityListResp,
    postMerchantCloudUpdate :: Dashboard.Common.Merchant.MerchantCloudUpdateReq -> EulerHS.Types.EulerClient Dashboard.Common.Merchant.MerchantCloudUpdateRes,
    postMerchantCloudCityUpdate :: Dashboard.Common.Merchant.MerchantOperatingCityCloudUpdateReq -> EulerHS.Types.EulerClient Dashboard.Common.Merchant.MerchantOperatingCityCloudUpdateRes,
    getMerchantConfigDriverWallet :: EulerHS.Types.EulerClient DriverWalletConfigRes,
    postMerchantConfigDriverWalletMigratePendingDues :: EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postMerchantConfigDriverWalletAccountClassUpdate :: DriverWalletAccountClassUpdateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    getMerchantConfigFareBreakup :: EulerHS.Types.EulerClient FareBreakupConfigRes,
    postMerchantConfigFareBreakupUpdate :: FareBreakupConfigUpdateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    getMerchantConfigWalletItemGroups :: EulerHS.Types.EulerClient WalletItemGroupsConfigRes,
    postMerchantConfigWalletItemGroupsUpdate :: WalletItemGroupsConfigUpdateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess
  }

mkMerchantAPIs :: Client EulerHS.Types.EulerClient API -> MerchantAPIs
mkMerchantAPIs merchantClient = (MerchantAPIs {..})
  where
    postMerchantUpdate :<|> getMerchantConfigCommon :<|> postMerchantConfigCommonUpdate :<|> getMerchantConfigCalling :<|> postMerchantConfigCallingUpdate :<|> getMerchantConfigDriverPool :<|> postMerchantConfigDriverPoolUpdate :<|> postMerchantConfigDriverPoolCreate :<|> postMerchantConfigDriverPoolUpsert :<|> getMerchantConfigDriverPoolList :<|> getMerchantConfigDriverIntelligentPool :<|> postMerchantConfigDriverIntelligentPoolUpdate :<|> getMerchantConfigOnboardingDocument :<|> postMerchantConfigOnboardingDocumentUpdate :<|> postMerchantConfigOnboardingDocumentCreate :<|> getMerchantServiceUsageConfig :<|> postMerchantServiceConfigMapsUpdate :<|> postMerchantServiceUsageConfigMapsUpdate :<|> postMerchantServiceConfigSmsUpdate :<|> postMerchantServiceUsageConfigSmsUpdate :<|> postMerchantServiceConfigVerificationUpdate :<|> postMerchantConfigFarePolicyDriverExtraFeeBoundsCreate :<|> postMerchantConfigFarePolicyDriverExtraFeeBoundsUpdate :<|> postMerchantConfigFarePolicyPerExtraKmRateUpdate :<|> postMerchantConfigFarePolicyUpdate :<|> postMerchantConfigFarePolicyUpsert :<|> getMerchantConfigFarePolicyExport :<|> getMerchantConfigFarePolicyDetails :<|> getMerchantConfigFareProductList :<|> postMerchantConfigFareProductSetEnabled :<|> postMerchantConfigOperatingCityCreate :<|> postMerchantSchedulerTrigger :<|> postMerchantSchedulerRevive :<|> postMerchantUpdateOnboardingVehicleVariantMapping :<|> postMerchantConfigSpecialLocationUpsert :<|> getMerchantConfigSpecialLocationList :<|> getMerchantConfigGeometryList :<|> putMerchantConfigGeometryUpdate :<|> postMerchantSpecialLocationUpsert :<|> deleteMerchantSpecialLocationDelete :<|> postMerchantSpecialLocationGatesUpsert :<|> deleteMerchantSpecialLocationGatesDelete :<|> postMerchantConfigTollUpsert :<|> getMerchantConfigTollList :<|> postMerchantTollUpsert :<|> deleteMerchantTollDelete :<|> getMerchantToll :<|> postMerchantConfigClearCacheSubscription :<|> postMerchantConfigUpsertPlanAndConfigSubscription :<|> getMerchantConfigVendorSplitDetailsList :<|> getMerchantConfigSubscriptionConfigList :<|> postMerchantConfigFailover :<|> postMerchantPayoutConfigUpdate :<|> postMerchantConfigOperatingCityWhiteList :<|> getMerchantConfigOperatingCityWhiteListList :<|> postMerchantConfigAllowedDestinationStates :<|> getMerchantConfigAllowedDestinationStates :<|> postMerchantConfigMerchantCreate :<|> getMerchantConfigVehicleServiceTier :<|> getMerchantConfigVehicleServiceTierList :<|> postMerchantConfigVehicleServiceTierUpdate :<|> postMerchantConfigVehicleServiceTierCreate :<|> postMerchantConfigDebugLogUpdate :<|> getMerchantMerchantDocumentList :<|> getMerchantMerchantDocument :<|> postMerchantMerchantDocumentCreate :<|> postMerchantMerchantDocumentUpdate :<|> postMerchantMerchantDocumentDelete :<|> getMerchantMerchantMessageCatalog :<|> postMerchantMerchantMessageUpsert :<|> deleteMerchantMerchantMessage :<|> getMerchantCityList :<|> postMerchantCloudUpdate :<|> postMerchantCloudCityUpdate :<|> getMerchantConfigDriverWallet :<|> postMerchantConfigDriverWalletMigratePendingDues :<|> postMerchantConfigDriverWalletAccountClassUpdate :<|> getMerchantConfigFareBreakup :<|> postMerchantConfigFareBreakupUpdate :<|> getMerchantConfigWalletItemGroups :<|> postMerchantConfigWalletItemGroupsUpdate = merchantClient

data MerchantUserActionType
  = POST_MERCHANT_UPDATE
  | GET_MERCHANT_CONFIG_COMMON
  | POST_MERCHANT_CONFIG_COMMON_UPDATE
  | GET_MERCHANT_CONFIG_CALLING
  | POST_MERCHANT_CONFIG_CALLING_UPDATE
  | GET_MERCHANT_CONFIG_DRIVER_POOL
  | POST_MERCHANT_CONFIG_DRIVER_POOL_UPDATE
  | POST_MERCHANT_CONFIG_DRIVER_POOL_CREATE
  | POST_MERCHANT_CONFIG_DRIVER_POOL_UPSERT
  | GET_MERCHANT_CONFIG_DRIVER_POOL_LIST
  | GET_MERCHANT_CONFIG_DRIVER_INTELLIGENT_POOL
  | POST_MERCHANT_CONFIG_DRIVER_INTELLIGENT_POOL_UPDATE
  | GET_MERCHANT_CONFIG_ONBOARDING_DOCUMENT
  | POST_MERCHANT_CONFIG_ONBOARDING_DOCUMENT_UPDATE
  | POST_MERCHANT_CONFIG_ONBOARDING_DOCUMENT_CREATE
  | GET_MERCHANT_SERVICE_USAGE_CONFIG
  | POST_MERCHANT_SERVICE_CONFIG_MAPS_UPDATE
  | POST_MERCHANT_SERVICE_USAGE_CONFIG_MAPS_UPDATE
  | POST_MERCHANT_SERVICE_CONFIG_SMS_UPDATE
  | POST_MERCHANT_SERVICE_USAGE_CONFIG_SMS_UPDATE
  | POST_MERCHANT_SERVICE_CONFIG_VERIFICATION_UPDATE
  | POST_MERCHANT_CONFIG_FARE_POLICY_DRIVER_EXTRA_FEE_BOUNDS_CREATE
  | POST_MERCHANT_CONFIG_FARE_POLICY_DRIVER_EXTRA_FEE_BOUNDS_UPDATE
  | POST_MERCHANT_CONFIG_FARE_POLICY_PER_EXTRA_KM_RATE_UPDATE
  | POST_MERCHANT_CONFIG_FARE_POLICY_UPDATE
  | POST_MERCHANT_CONFIG_FARE_POLICY_UPSERT
  | GET_MERCHANT_CONFIG_FARE_POLICY_EXPORT
  | GET_MERCHANT_CONFIG_FARE_POLICY_DETAILS
  | GET_MERCHANT_CONFIG_FARE_PRODUCT_LIST
  | POST_MERCHANT_CONFIG_FARE_PRODUCT_SET_ENABLED
  | POST_MERCHANT_CONFIG_OPERATING_CITY_CREATE
  | POST_MERCHANT_SCHEDULER_TRIGGER
  | POST_MERCHANT_SCHEDULER_REVIVE
  | POST_MERCHANT_UPDATE_ONBOARDING_VEHICLE_VARIANT_MAPPING
  | POST_MERCHANT_CONFIG_SPECIAL_LOCATION_UPSERT
  | GET_MERCHANT_CONFIG_SPECIAL_LOCATION_LIST
  | GET_MERCHANT_CONFIG_GEOMETRY_LIST
  | PUT_MERCHANT_CONFIG_GEOMETRY_UPDATE
  | POST_MERCHANT_SPECIAL_LOCATION_UPSERT
  | DELETE_MERCHANT_SPECIAL_LOCATION_DELETE
  | POST_MERCHANT_SPECIAL_LOCATION_GATES_UPSERT
  | DELETE_MERCHANT_SPECIAL_LOCATION_GATES_DELETE
  | POST_MERCHANT_CONFIG_TOLL_UPSERT
  | GET_MERCHANT_CONFIG_TOLL_LIST
  | POST_MERCHANT_TOLL_UPSERT
  | DELETE_MERCHANT_TOLL_DELETE
  | GET_MERCHANT_TOLL
  | POST_MERCHANT_CONFIG_CLEAR_CACHE_SUBSCRIPTION
  | POST_MERCHANT_CONFIG_UPSERT_PLAN_AND_CONFIG_SUBSCRIPTION
  | GET_MERCHANT_CONFIG_VENDOR_SPLIT_DETAILS_LIST
  | GET_MERCHANT_CONFIG_SUBSCRIPTION_CONFIG_LIST
  | POST_MERCHANT_CONFIG_FAILOVER
  | POST_MERCHANT_PAYOUT_CONFIG_UPDATE
  | POST_MERCHANT_CONFIG_OPERATING_CITY_WHITE_LIST
  | GET_MERCHANT_CONFIG_OPERATING_CITY_WHITE_LIST_LIST
  | POST_MERCHANT_CONFIG_ALLOWED_DESTINATION_STATES
  | GET_MERCHANT_CONFIG_ALLOWED_DESTINATION_STATES
  | POST_MERCHANT_CONFIG_MERCHANT_CREATE
  | GET_MERCHANT_CONFIG_VEHICLE_SERVICE_TIER
  | GET_MERCHANT_CONFIG_VEHICLE_SERVICE_TIER_LIST
  | POST_MERCHANT_CONFIG_VEHICLE_SERVICE_TIER_UPDATE
  | POST_MERCHANT_CONFIG_VEHICLE_SERVICE_TIER_CREATE
  | POST_MERCHANT_CONFIG_DEBUG_LOG_UPDATE
  | GET_MERCHANT_MERCHANT_DOCUMENT_LIST
  | GET_MERCHANT_MERCHANT_DOCUMENT
  | POST_MERCHANT_MERCHANT_DOCUMENT_CREATE
  | POST_MERCHANT_MERCHANT_DOCUMENT_UPDATE
  | POST_MERCHANT_MERCHANT_DOCUMENT_DELETE
  | GET_MERCHANT_MERCHANT_MESSAGE_CATALOG
  | POST_MERCHANT_MERCHANT_MESSAGE_UPSERT
  | DELETE_MERCHANT_MERCHANT_MESSAGE
  | GET_MERCHANT_CITY_LIST
  | POST_MERCHANT_CLOUD_UPDATE
  | POST_MERCHANT_CLOUD_CITY_UPDATE
  | GET_MERCHANT_CONFIG_DRIVER_WALLET
  | POST_MERCHANT_CONFIG_DRIVER_WALLET_MIGRATE_PENDING_DUES
  | POST_MERCHANT_CONFIG_DRIVER_WALLET_ACCOUNT_CLASS_UPDATE
  | GET_MERCHANT_CONFIG_FARE_BREAKUP
  | POST_MERCHANT_CONFIG_FARE_BREAKUP_UPDATE
  | GET_MERCHANT_CONFIG_WALLET_ITEM_GROUPS
  | POST_MERCHANT_CONFIG_WALLET_ITEM_GROUPS_UPDATE
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(mkHttpInstancesForEnum ''DocumentType)

$(mkHttpInstancesForEnum ''MerchantDocumentPlatformTypeT)

$(mkHttpInstancesForEnum ''MerchantDocumentRoleT)

$(mkHttpInstancesForEnum ''MerchantMessageCatalogType)

$(Data.Singletons.TH.genSingletons [''MerchantUserActionType])
