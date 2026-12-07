{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.ProviderPlatform.Management.Endpoints.Driver where

import qualified API.Types.UI.StclMembership
import qualified Dashboard.Common
import qualified Dashboard.Common.Driver
import qualified Dashboard.Common.VehicleOwnership
import qualified Data.ByteString.Lazy
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Data.Time
import qualified Domain.Types.TranslationKey
import EulerHS.Prelude hiding (id, state)
import qualified EulerHS.Types
import qualified Kernel.External.Maps.Types
import qualified Kernel.External.Payment.Interface.Types
import qualified Kernel.Prelude
import qualified Kernel.ServantMultipart
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import Kernel.Types.Common
import qualified Kernel.Types.Common
import qualified Kernel.Types.HideSecrets
import qualified Kernel.Types.Id
import qualified "payment" Lib.Payment.Domain.Types.PaymentOrder
import qualified Lib.Types.SpecialLocation
import qualified Lib.Yudhishthira.Types
import Servant
import Servant.Client

data AadhaarDetails = AadhaarDetails {aadhaarStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Text, aadhaarStatusTime :: Kernel.Prelude.UTCTime, aadhaarTransactionId :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data AadharPanSyncReq = AadharPanSyncReq {phoneNo :: Kernel.Prelude.Text, countryCode :: Kernel.Prelude.Text, documentType :: SyncDocType}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets AadharPanSyncReq where
  hideSecrets = Kernel.Prelude.identity

data AirportBlockHistoryItem = AirportBlockHistoryItem
  { blockReason :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    blockLiftTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    blockedBy :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    actionType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    reportedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data AirportPreferenceReq = AirportPreferenceReq
  { enableForAirport :: AirportRestrictionType,
    blockReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    blockExpiryTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    specialZoneId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    requestorId :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets AirportPreferenceReq where
  hideSecrets = Kernel.Prelude.identity

data AirportPreferenceRes = AirportPreferenceRes
  { driverId :: Kernel.Types.Id.Id Dashboard.Common.Driver,
    driverName :: Kernel.Prelude.Text,
    enableForAirport :: AirportRestrictionType,
    blockExpiryTime :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    blockHistory :: Kernel.Prelude.Maybe [AirportBlockHistoryItem]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data AirportRestrictionType
  = ENABLED
  | DISABLED
  | BLOCKED
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data AppendSelectedServiceTiersReq = AppendSelectedServiceTiersReq {selected_service_tiers :: [Dashboard.Common.ServiceTierType]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets AppendSelectedServiceTiersReq where
  hideSecrets = Kernel.Prelude.identity

data AssociationChangeType
  = ChangeDriverOperator
  | ChangeFleetOperator
  | ChangeFleetDriver
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets AssociationChangeType where
  hideSecrets = Kernel.Prelude.identity

data BlockDriverWithReasonReq = BlockDriverWithReasonReq {reasonCode :: Kernel.Prelude.Text, blockReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text, blockTimeInHours :: Kernel.Prelude.Maybe Kernel.Prelude.Int}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data BlockRCReq = BlockRCReq {rcNumber :: Kernel.Prelude.Text, isBlocked :: Kernel.Prelude.Bool, reason :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets BlockRCReq where
  hideSecrets = Kernel.Prelude.identity

data BlockReason = BlockReason
  { reasonCode :: Kernel.Types.Id.Id BlockReason,
    blockReason :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    blockTimeInHours :: Kernel.Prelude.Maybe Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data BulkAirportBlockReq = BulkAirportBlockReq {file :: Kernel.Prelude.FilePath, specialZoneId :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets BulkAirportBlockReq where
  hideSecrets = Kernel.Prelude.identity

data BulkBlockFailedItem = BulkBlockFailedItem {driverId :: Kernel.Types.Id.Id Dashboard.Common.Driver, errorMessage :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data BulkBlockReq = BulkBlockReq
  { driverIds :: [Kernel.Types.Id.Id Dashboard.Common.Driver],
    reasonCode :: Kernel.Prelude.Text,
    blockReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    blockTimeInHours :: Kernel.Prelude.Maybe Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets BulkBlockReq where
  hideSecrets = Kernel.Prelude.identity

data BulkBlockRes = BulkBlockRes {success :: Kernel.Prelude.Int, failed :: Kernel.Prelude.Int, failedItems :: [BulkBlockFailedItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data BulkServiceUpdateReq = BulkServiceUpdateReq {driverIds :: [Kernel.Prelude.Text], serviceNames :: [Dashboard.Common.Driver.ServiceNames]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets BulkServiceUpdateReq where
  hideSecrets = Kernel.Prelude.identity

data ChangeAssociationReq = ChangeAssociationReq {changeType :: AssociationChangeType, newOperatorCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text, fleetOwnerId :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ChangeAssociationReq where
  hideSecrets = Kernel.Prelude.identity

newtype ChangeOperatingCityReq = ChangeOperatingCityReq {operatingCity :: Kernel.Types.Beckn.Context.City}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets ChangeOperatingCityReq where
  hideSecrets = Kernel.Prelude.identity

data ClearDriverFeeReq = ClearDriverFeeReq
  { serviceName :: Dashboard.Common.Driver.ServiceNames,
    feeType :: DriverFeeType,
    platformFee :: Kernel.Types.Common.HighPrecMoney,
    sgstPercentage :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    cgstPercentage :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    currency :: Kernel.Prelude.Maybe Kernel.Types.Common.Currency,
    sendManualLink :: Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

newtype ClearOnRideStuckDriversRes = ClearOnRideStuckDriversRes {driverIds :: [Kernel.Types.Id.Id Dashboard.Common.Driver]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

newtype DeleteRCReq = DeleteRCReq {rcNo :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets DeleteRCReq where
  hideSecrets = Kernel.Prelude.identity

type DriverAadhaarInfoByPhoneReq = DriverAadhaarInfoRes

data DriverAadhaarInfoRes = DriverAadhaarInfoRes {driverName :: Kernel.Prelude.Text, driverGender :: Kernel.Prelude.Text, driverDob :: Kernel.Prelude.Text, driverImage :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DriverDecDataResp = DriverDecDataResp {driverIdResp :: Kernel.Types.Id.Id Dashboard.Common.Driver, driverDataResp :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets DriverDecDataResp where
  hideSecrets = Kernel.Prelude.identity

data DriverEncDataReq = DriverEncDataReq {driverIdReq :: Kernel.Types.Id.Id Dashboard.Common.Driver, driverDataReq :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets DriverEncDataReq where
  hideSecrets = Kernel.Prelude.identity

data DriverFeeType
  = PAYOUT_REGISTRATION
  | ONE_TIME_SECURITY_DEPOSIT
  deriving stock (Eq, Show, Generic, Read)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data DriverIdentityInfoRes = DriverIdentityInfoRes
  { driverId :: Kernel.Types.Id.Id Dashboard.Common.Driver,
    nomineeName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    nomineeRelationship :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    nomineeDob :: Kernel.Prelude.Maybe Data.Time.Day,
    address :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    addressDocumentType :: Kernel.Prelude.Maybe Dashboard.Common.Driver.AddressDocumentType,
    addressState :: Kernel.Prelude.Maybe Kernel.Types.Beckn.Context.IndianState
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets DriverIdentityInfoRes where
  hideSecrets = Kernel.Prelude.identity

data DriverListItem = DriverListItem
  { driverId :: Kernel.Types.Id.Id Dashboard.Common.Driver,
    firstName :: Kernel.Prelude.Text,
    middleName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    lastName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    phoneNo :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    mobileCountryCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    enabled :: Kernel.Prelude.Bool,
    blocked :: Kernel.Prelude.Bool,
    subscribed :: Kernel.Prelude.Bool,
    verified :: Kernel.Prelude.Bool,
    onRide :: Kernel.Prelude.Bool,
    active :: Kernel.Prelude.Bool,
    onboardingDate :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime,
    docsVerificationStatusUpdatedAt :: Kernel.Prelude.UTCTime,
    approved :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    onboardingAs :: Kernel.Prelude.Maybe Dashboard.Common.Driver.OnboardingAs,
    onboardingType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    companyOwnership :: Kernel.Prelude.Maybe Dashboard.Common.Driver.DriverCompanyOwnership,
    recentFleetInfo :: Kernel.Prelude.Maybe Dashboard.Common.Driver.DriverAssociationInfo,
    hasActiveRc :: Kernel.Prelude.Bool,
    disabledReasonFlag :: Kernel.Prelude.Maybe Dashboard.Common.Driver.DisabledReasonFlag,
    enableCashRide :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    linkedVehicleInfo :: [LinkedVehicleInfo]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DriverListRes = DriverListRes {totalItems :: Kernel.Prelude.Int, summary :: Dashboard.Common.Summary, drivers :: [DriverListItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DriverLocationItem = DriverLocationItem
  { driverId :: Kernel.Types.Id.Id Dashboard.Common.Driver,
    firstName :: Kernel.Prelude.Text,
    middleName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    lastName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleNo :: Kernel.Prelude.Text,
    phoneNo :: Kernel.Prelude.Text,
    active :: Kernel.Prelude.Bool,
    onRide :: Kernel.Prelude.Bool,
    location :: Kernel.External.Maps.Types.LatLong,
    lastLocationTimestamp :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DriverLocationRes = DriverLocationRes {driverLocationsNotFound :: Kernel.Prelude.Maybe (Kernel.Prelude.NonEmpty (Kernel.Types.Id.Id Dashboard.Common.Driver)), driverLocations :: [DriverLocationItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DriverLoginOtpRes = DriverLoginOtpRes
  { driverId :: Kernel.Types.Id.Id Dashboard.Common.Driver,
    otp :: Kernel.Prelude.Text,
    attemptsLeft :: Kernel.Prelude.Int,
    generatedAt :: Kernel.Prelude.UTCTime,
    authExpiryMinutes :: Kernel.Prelude.Int
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets DriverLoginOtpRes where
  hideSecrets = Kernel.Prelude.identity

data DriverSearchRequestDailyStats = DriverSearchRequestDailyStats {day :: Data.Time.Day, response :: Kernel.Prelude.Maybe SearchRequestForDriverResponse, count :: Kernel.Prelude.Int}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DriverSearchRequestStatsRes = DriverSearchRequestStatsRes {stats :: [DriverSearchRequestDailyStats]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DriverStatsRes = DriverStatsRes
  { numDriversOnboarded :: Kernel.Prelude.Int,
    numFleetsOnboarded :: Kernel.Prelude.Int,
    totalRides :: Kernel.Prelude.Int,
    totalEarnings :: Kernel.Types.Common.Money,
    totalDistance :: Kernel.Types.Common.Meters,
    bonusEarnings :: Kernel.Types.Common.Money,
    totalEarningsWithCurrency :: Kernel.Types.Common.PriceAPIEntity,
    totalEarningsPerKm :: Kernel.Types.Common.Money,
    totalEarningsPerKmWithCurrency :: Kernel.Types.Common.PriceAPIEntity,
    bonusEarningsWithCurrency :: Kernel.Types.Common.PriceAPIEntity,
    onlineDuration :: Kernel.Types.Common.Seconds
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DummyRideRequestRes = DummyRideRequestRes {result :: Kernel.Prelude.Text, reason :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data EarningPeriodStats = EarningPeriodStats
  { periodStart :: Data.Time.Day,
    totalEarnings :: Kernel.Types.Common.Money,
    totalDistance :: Kernel.Types.Common.Meters,
    totalRides :: Kernel.Prelude.Int,
    cancellationCharges :: Kernel.Types.Common.Money,
    tipAmount :: Kernel.Types.Common.Money,
    totalEarningsWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    cancellationChargesWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    tipAmountWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data EarningPeriodStatsRes = EarningPeriodStatsRes {earnings :: [EarningPeriodStats]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FyEarningsRes = FyEarningsRes {financialYear :: Kernel.Prelude.Int, quarters :: [FyQuarterEarnings], totalNetEarnings :: Kernel.Types.Common.HighPrecMoney, totalTdsDeducted :: Kernel.Types.Common.HighPrecMoney}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data FyQuarterEarnings = FyQuarterEarnings {quarter :: Kernel.Prelude.Int, netEarnings :: Kernel.Types.Common.HighPrecMoney, tdsDeducted :: Kernel.Types.Common.HighPrecMoney}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data GetDriversOnPlanRes = GetDriversOnPlanRes {driverIds :: [Kernel.Types.Id.Id Dashboard.Common.Driver]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets GetDriversOnPlanRes where
  hideSecrets = Kernel.Prelude.identity

newtype GetOperatingCityResp = GetOperatingCityResp {operatingCity :: Kernel.Types.Beckn.Context.City}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets GetOperatingCityResp where
  hideSecrets = Kernel.Prelude.identity

data LicDetails = LicDetails {licExpiry :: Kernel.Prelude.UTCTime, vehicleClass :: [Kernel.Prelude.Text]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data LinkedRcDriver = LinkedRcDriver
  { driverId :: Kernel.Types.Id.Id Dashboard.Common.Driver,
    name :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    isRcActive :: Kernel.Prelude.Bool,
    associatedOn :: Kernel.Prelude.UTCTime,
    associatedTill :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    isDriverBlocked :: Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data LinkedRcDriversRes = LinkedRcDriversRes {rcs :: [LinkedRcItem]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data LinkedRcItem = LinkedRcItem {rcNumber :: Kernel.Prelude.Text, isBlocked :: Kernel.Prelude.Bool, hasMoreDrivers :: Kernel.Prelude.Bool, drivers :: [LinkedRcDriver]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data LinkedVehicleInfo = LinkedVehicleInfo
  { rcId :: Kernel.Prelude.Text,
    vehicleNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleMake :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleModel :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleColor :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    vehicleClass :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    verified :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    approved :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isActive :: Kernel.Prelude.Bool,
    associatedTill :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    vehicleOwnership :: Kernel.Prelude.Maybe Dashboard.Common.VehicleOwnership.VehicleOwnership,
    vehicleType :: Kernel.Prelude.Maybe Dashboard.Common.Driver.DriverVehicleType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data MembershipFeeCreateReq = MembershipFeeCreateReq
  { driverId :: Kernel.Prelude.Text,
    firstName :: Kernel.Prelude.Text,
    lastName :: Kernel.Prelude.Text,
    memberCategory :: Kernel.Prelude.Text,
    numberOfShares :: Kernel.Prelude.Int,
    dateOfBirth :: Data.Time.Day,
    aadharNumber :: Kernel.Prelude.Text,
    panNumber :: Kernel.Prelude.Text,
    mobileNumber :: Kernel.Prelude.Text,
    emailId :: Kernel.Prelude.Text,
    fatherMotherName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    address :: API.Types.UI.StclMembership.Address,
    addressProofType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    addressProofImageId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    bankDetails :: Kernel.Prelude.Maybe API.Types.UI.StclMembership.BankDetails,
    vehicleInfo :: Kernel.Prelude.Maybe API.Types.UI.StclMembership.VehicleInfo,
    nomineeInfo :: Kernel.Prelude.Maybe API.Types.UI.StclMembership.NomineeInfo,
    declaration :: API.Types.UI.StclMembership.Declaration,
    amount :: Kernel.Types.Common.Money,
    paymentServiceType :: Kernel.Prelude.Maybe Lib.Payment.Domain.Types.PaymentOrder.PaymentServiceType
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data MigratePlanFailure = MigratePlanFailure {driverId :: Kernel.Types.Id.Id Dashboard.Common.Driver, reason :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets MigratePlanFailure where
  hideSecrets = Kernel.Prelude.identity

data MigratePlanReq = MigratePlanReq {driverIds :: [Kernel.Types.Id.Id Dashboard.Common.Driver], currentPlanId :: Kernel.Types.Id.Id Dashboard.Common.Plan, newPlanId :: Kernel.Types.Id.Id Dashboard.Common.Plan}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets MigratePlanReq where
  hideSecrets = Kernel.Prelude.identity

data MigratePlanRes = MigratePlanRes {success :: Kernel.Prelude.Int, failed :: Kernel.Prelude.Int, notOnCurrentPlan :: Kernel.Prelude.Int, failures :: [MigratePlanFailure]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets MigratePlanRes where
  hideSecrets = Kernel.Prelude.identity

data PanAadharSelfieDetailsListResp = PanAadharSelfieDetailsListResp
  { transactionId :: Kernel.Prelude.Text,
    verificationStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    failureReason :: Kernel.Prelude.Maybe Domain.Types.TranslationKey.TranslatedText,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime,
    imageId1 :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    imageId2 :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PanAadharSelfieDetailsResp = PanAadharSelfieDetailsResp
  { personName :: Kernel.Prelude.Text,
    personId :: Kernel.Prelude.Text,
    selfieDetails :: Kernel.Prelude.Maybe SelfieDetails,
    aadhaarDetails :: Kernel.Prelude.Maybe AadhaarDetails,
    panDetails :: Kernel.Prelude.Maybe PanDetails
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PanDetails = PanDetails {panStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Text, panStatusTime :: Kernel.Prelude.UTCTime, panTransactionId :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data PauseOrResumeServiceChargesReq = PauseOrResumeServiceChargesReq
  { serviceChargeEligibility :: Kernel.Prelude.Bool,
    vehicleId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    serviceName :: Dashboard.Common.Driver.ServiceNames,
    reason :: Kernel.Prelude.Maybe Dashboard.Common.Driver.ReasonForDisablingServiceCharge,
    planId :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets PauseOrResumeServiceChargesReq where
  hideSecrets = Kernel.Prelude.identity

data RCDetails = RCDetails
  { vehicleRegistrationCertNumber :: Kernel.Prelude.Text,
    vehicleClass :: Kernel.Prelude.Text,
    fitnessExpiry :: Kernel.Prelude.UTCTime,
    insuranceExpiry :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    failedRules :: [Kernel.Prelude.Text],
    verificationStatus :: Kernel.Prelude.Maybe Dashboard.Common.VerificationStatus
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data RefundByPayoutReq = RefundByPayoutReq
  { serviceName :: Dashboard.Common.Driver.ServiceNames,
    refundAmountDeduction :: Kernel.Types.Common.HighPrecMoney,
    payerVpa :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    driverFeeType :: DriverFeeType,
    refundAmountSegregation :: Kernel.Prelude.Maybe Kernel.Prelude.Text
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets RefundByPayoutReq where
  hideSecrets = Kernel.Prelude.identity

data RemoveSelectedServiceTiersReq = RemoveSelectedServiceTiersReq {selected_service_tiers :: [Dashboard.Common.ServiceTierType]}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets RemoveSelectedServiceTiersReq where
  hideSecrets = Kernel.Prelude.identity

data ReviewRCVariantReq = ReviewRCVariantReq {rcId :: Kernel.Prelude.Text, vehicleVariant :: Kernel.Prelude.Maybe Dashboard.Common.VehicleVariant, markReviewed :: Kernel.Prelude.Maybe Kernel.Prelude.Bool}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ReviewRCVariantRes = ReviewRCVariantRes {rcId :: Kernel.Prelude.Text, status :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SearchRequestForDriverResponse
  = Accept
  | Reject
  | Pulled
  deriving stock (Eq, Show, Generic, Read)
  deriving anyclass (ToJSON, FromJSON, ToSchema, Kernel.Prelude.ToParamSchema)

data SecurityDepositDfStatusRes = SecurityDepositDfStatusRes
  { securityDepositStatus :: Dashboard.Common.Driver.DriverFeeStatus,
    securityDepositAmountWithCurrency :: Kernel.Prelude.Maybe Kernel.Types.Common.PriceAPIEntity,
    driverFeeId :: Kernel.Prelude.Text,
    refundedAmount :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    createdAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SelfieDetails = SelfieDetails {latestStatus :: Kernel.Prelude.Maybe Kernel.Prelude.Text, latestStatusTime :: Kernel.Prelude.UTCTime, latestTransactionId :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data SyncDocType
  = Aadhaar
  | Pan
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data TdsOwnerType
  = DRIVER
  | FLEET_OWNER
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data UpdateACUsageRestrictionReq = UpdateACUsageRestrictionReq {isWorking :: Kernel.Prelude.Bool, downgradeReason :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpdateACUsageRestrictionReq where
  hideSecrets = Kernel.Prelude.identity

data UpdateDriverDataReq = UpdateDriverDataReq
  { driverName :: Kernel.Prelude.Text,
    driverGender :: Kernel.Prelude.Text,
    driverDob :: Kernel.Prelude.Text,
    driverAadhaarNumber :: Kernel.Prelude.Text,
    isVerified :: Kernel.Prelude.Bool
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data UpdateDriverIdentityInfoReq = UpdateDriverIdentityInfoReq
  { nomineeName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    nomineeRelationship :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    nomineeDob :: Kernel.Prelude.Maybe Data.Time.Day,
    address :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    addressDocumentType :: Kernel.Prelude.Maybe Dashboard.Common.Driver.AddressDocumentType,
    addressState :: Kernel.Prelude.Maybe Kernel.Types.Beckn.Context.IndianState
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpdateDriverIdentityInfoReq where
  hideSecrets = Kernel.Prelude.identity

data UpdateDriverMerchantReq = UpdateDriverMerchantReq {newMerchantId :: Kernel.Types.Id.Id Dashboard.Common.Merchant, newMerchantOperatingCityId :: Kernel.Types.Id.Id Dashboard.Common.MerchantOperatingCity}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpdateDriverMerchantReq where
  hideSecrets = Kernel.Prelude.identity

data UpdateDriverNameReq = UpdateDriverNameReq {firstName :: Kernel.Prelude.Text, middleName :: Kernel.Prelude.Maybe Kernel.Prelude.Text, lastName :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpdateDriverNameReq where
  hideSecrets = Kernel.Prelude.identity

data UpdateDriverSpecialLocWarriorReq = UpdateDriverSpecialLocWarriorReq
  { isSpecialLocWarrior :: Kernel.Prelude.Bool,
    preferredPrimarySpecialLocId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Lib.Types.SpecialLocation.SpecialLocation),
    preferredSecondarySpecialLocIds :: [Kernel.Types.Id.Id Lib.Types.SpecialLocation.SpecialLocation]
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpdateDriverSpecialLocWarriorReq where
  hideSecrets = Kernel.Prelude.identity

data UpdateDriverTagReq = UpdateDriverTagReq {driverTag :: Lib.Yudhishthira.Types.TagNameValue, isAddingTag :: Kernel.Prelude.Bool}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpdateDriverTagReq where
  hideSecrets = Kernel.Prelude.identity

data UpdatePhoneNumberReq = UpdatePhoneNumberReq {newPhoneNumber :: Kernel.Prelude.Text, newCountryCode :: Kernel.Prelude.Text}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpdatePhoneNumberReq where
  hideSecrets = Kernel.Prelude.identity

data UpdateRCInvalidStatusByRCNumberReq = UpdateRCInvalidStatusByRCNumberReq {rcNumber :: Kernel.Prelude.Text, vehicleVariant :: Dashboard.Common.VehicleVariant}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpdateRCInvalidStatusByRCNumberReq where
  hideSecrets = Kernel.Prelude.identity

data UpdateRCInvalidStatusReq = UpdateRCInvalidStatusReq {rcId :: Kernel.Prelude.Text, vehicleVariant :: Dashboard.Common.VehicleVariant}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpdateRCInvalidStatusReq where
  hideSecrets = Kernel.Prelude.identity

data UpdateTdsRateReq = UpdateTdsRateReq {ownerType :: TdsOwnerType, ownerId :: Kernel.Types.Id.Id Dashboard.Common.Person, tdsRate :: Kernel.Prelude.Maybe Kernel.Prelude.Double}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpdateTdsRateReq where
  hideSecrets = Kernel.Prelude.identity

data UpdateVehicleManufacturingReq = UpdateVehicleManufacturingReq {rcId :: Kernel.Prelude.Text, manufacturing :: Data.Time.Day}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpdateVehicleManufacturingReq where
  hideSecrets = Kernel.Prelude.identity

data UpdateVehicleVariantReq = UpdateVehicleVariantReq {rcId :: Kernel.Prelude.Text, vehicleVariant :: Dashboard.Common.VehicleVariant}
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Kernel.Types.HideSecrets.HideSecrets UpdateVehicleVariantReq where
  hideSecrets = Kernel.Prelude.identity

type API = "driver" :> (GetDriverDocumentsInfo :<|> (PostDriverPersonNumbers :<|> (PostDriverUpdateTagBulk :<|> (PostDriverDriverDataDecryption :<|> (PostDriverPersonId :<|> (GetDriverAadhaarInfo :<|> (GetDriverAadhaarInfobyMobileNumber :<|> (GetDriverLoginOtp :<|> (GetDriverList :<|> (GetDriverActivity :<|> (PostDriverDisable :<|> (PostDriverAcRestrictionUpdate :<|> (PostDriverBlockWithReasonHelper :<|> (PostDriverBlock :<|> (PostDriverBulkBlockHelper :<|> (GetDriverBlockReasonList :<|> (PostDriverUnblockHelper :<|> (GetDriverLocation :<|> (DeleteDriverPermanentlyDelete :<|> (PostDriverUnlinkDL :<|> (PostDriverUnlinkAadhaar :<|> (PostDriverUpdatePhoneNumber :<|> (PostDriverUpdateByPhoneNumber :<|> (PostDriverUpdateName :<|> (PostDriverDeleteRC :<|> (GetDriverClearStuckOnRide :<|> (PostDriverSendDummyNotification :<|> (PostDriverChangeOperatingCity :<|> (GetDriverGetOperatingCity :<|> (PostDriverPauseOrResumeServiceCharges :<|> (PostDriverUpdateRCInvalidStatus :<|> (PostDriverUpdateRCInvalidStatusByRCNumber :<|> (PostDriverBlockRC :<|> (GetDriverLinkedRcDrivers :<|> (PostDriverUpdateVehicleVariant :<|> (PostDriverBulkReviewRCVariant :<|> (PostDriverUpdateDriverTag :<|> (PostDriverUpdateSpecialLocWarrior :<|> (PostDriverClearFeeHelper :<|> (GetDriverPanAadharSelfieDetails :<|> (PostDriverSyncDocAadharPan :<|> (PostDriverUpdateVehicleManufacturing :<|> (PostDriverVehicleAppendSelectedServiceTiers :<|> (PostDriverVehicleRemoveSelectedServiceTiers :<|> (PostDriverVehicleUpsertSelectedServiceTiers :<|> (PostDriverRefundByPayoutHelper :<|> (GetDriverSecurityDepositStatus :<|> (GetDriverPanAadharSelfieDetailsList :<|> (PostDriverBulkSubscriptionServiceUpdate :<|> (GetDriverPlanDrivers :<|> (PostDriverPlanMigrate :<|> (GetDriverStatsHelper :<|> (GetDriverEarningsHelper :<|> (GetDriverFyEarningsHelper :<|> (PostDriverTdsRateUpdate :<|> (PostDriverUpdateMerchant :<|> (GetDriverAirportPreference :<|> (PostDriverAirportPreference :<|> (PostDriverBulkAirportBlockHelper :<|> (GetDriverSearchRequestStats :<|> (GetDriverIdentityInfoHelper :<|> (PostDriverIdentityInfoUpdateHelper :<|> (PostDriverAssociationChangeHelper :<|> PostDriverMembershipFeeCreate)))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))))

type GetDriverDocumentsInfo = "documents" :> ("info" :> Get '[JSON] Dashboard.Common.Driver.DriverDocumentsInfoRes)

type PostDriverPersonNumbers = "personNumbers" :> (Kernel.ServantMultipart.MultipartForm Kernel.ServantMultipart.Tmp Dashboard.Common.PersonIdsReq :> Post '[JSON] [Dashboard.Common.PersonRes])

type PostDriverUpdateTagBulk =
  "updateTagBulk"
    :> ( Kernel.ServantMultipart.MultipartForm Kernel.ServantMultipart.Tmp Dashboard.Common.UpdateTagBulkReq
           :> Post
                '[JSON]
                [Dashboard.Common.UpdateTagBulkRes]
       )

type PostDriverDriverDataDecryption = "driverDataDecryption" :> (ReqBody '[JSON] [DriverEncDataReq] :> Post '[JSON] [DriverDecDataResp])

type PostDriverPersonId = "personId" :> (Kernel.ServantMultipart.MultipartForm Kernel.ServantMultipart.Tmp Dashboard.Common.PersonMobileNoReq :> Post '[JSON] [Dashboard.Common.PersonRes])

type GetDriverAadhaarInfo = Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> ("aadhaarInfo" :> Get '[JSON] DriverAadhaarInfoRes)

type GetDriverAadhaarInfobyMobileNumber = Capture "mobileNo" Kernel.Prelude.Text :> ("aadhaarInfobyMobileNumber" :> Get '[JSON] DriverAadhaarInfoByPhoneReq)

type GetDriverLoginOtp =
  "loginOtp"
    :> ( QueryParam "mobileNumber" Kernel.Prelude.Text
           :> ( QueryParam "mobileCountryCode" Kernel.Prelude.Text
                  :> ( QueryParam
                         "driverId"
                         Kernel.Prelude.Text
                         :> Get '[JSON] DriverLoginOtpRes
                     )
              )
       )

type GetDriverList =
  "list"
    :> ( QueryParam "limit" Kernel.Prelude.Int
           :> ( QueryParam "offset" Kernel.Prelude.Int
                  :> ( QueryParam "verified" Kernel.Prelude.Bool
                         :> ( QueryParam
                                "enabled"
                                Kernel.Prelude.Bool
                                :> ( QueryParam "blocked" Kernel.Prelude.Bool
                                       :> ( QueryParam
                                              "subscribed"
                                              Kernel.Prelude.Bool
                                              :> ( QueryParam
                                                     "phone"
                                                     Kernel.Prelude.Text
                                                     :> ( QueryParam
                                                            "vehicleNumberSearchString"
                                                            Kernel.Prelude.Text
                                                            :> ( QueryParam
                                                                   "mbNameSearchString"
                                                                   Kernel.Prelude.Text
                                                                   :> ( QueryParam
                                                                          "approvalStatus"
                                                                          Dashboard.Common.Driver.ApprovalStatusFilter
                                                                          :> ( QueryParam
                                                                                 "onboardingAs"
                                                                                 Dashboard.Common.Driver.OnboardingAs
                                                                                 :> ( QueryParam
                                                                                        "fleetOwnerId"
                                                                                        Kernel.Prelude.Text
                                                                                        :> ( QueryParam
                                                                                               "from"
                                                                                               Kernel.Prelude.UTCTime
                                                                                               :> ( QueryParam
                                                                                                      "to"
                                                                                                      Kernel.Prelude.UTCTime
                                                                                                      :> ( QueryParam
                                                                                                             "fleetSeeker"
                                                                                                             Kernel.Prelude.Bool
                                                                                                             :> ( QueryParam
                                                                                                                    "consentPending"
                                                                                                                    Kernel.Prelude.Bool
                                                                                                                    :> Get
                                                                                                                         '[JSON]
                                                                                                                         DriverListRes
                                                                                                                )
                                                                                                         )
                                                                                                  )
                                                                                           )
                                                                                    )
                                                                             )
                                                                      )
                                                               )
                                                        )
                                                 )
                                          )
                                   )
                            )
                     )
              )
       )

type GetDriverActivity = "activity" :> Get '[JSON] Dashboard.Common.Driver.DriverActivityRes

type PostDriverDisable = Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> ("disable" :> Post '[JSON] Kernel.Types.APISuccess.APISuccess)

type PostDriverAcRestrictionUpdate =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
    :> ( "acRestriction"
           :> ( "update"
                  :> ( ReqBody
                         '[JSON]
                         UpdateACUsageRestrictionReq
                         :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostDriverBlockWithReason =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
    :> ( "blockWithReason"
           :> ( QueryParam "blockRC" Kernel.Prelude.Bool
                  :> ( ReqBody
                         '[JSON]
                         BlockDriverWithReasonReq
                         :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostDriverBlockWithReasonHelper =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
    :> ( "blockWithReason"
           :> ( Capture
                  "dashboardUserName"
                  Kernel.Prelude.Text
                  :> ( QueryParam "blockRC" Kernel.Prelude.Bool
                         :> ( ReqBody '[JSON] BlockDriverWithReasonReq
                                :> Post
                                     '[JSON]
                                     Kernel.Types.APISuccess.APISuccess
                            )
                     )
              )
       )

type PostDriverBlock = Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> ("block" :> Post '[JSON] Kernel.Types.APISuccess.APISuccess)

type PostDriverBulkBlock = "bulkBlock" :> (QueryParam "blockRC" Kernel.Prelude.Bool :> (ReqBody '[JSON] BulkBlockReq :> Post '[JSON] BulkBlockRes))

type PostDriverBulkBlockHelper =
  "bulkBlock"
    :> ( QueryParam "blockRC" Kernel.Prelude.Bool
           :> ( MandatoryQueryParam "requestorId" Kernel.Prelude.Text
                  :> ( MandatoryQueryParam
                         "requestorName"
                         Kernel.Prelude.Text
                         :> (ReqBody '[JSON] BulkBlockReq :> Post '[JSON] BulkBlockRes)
                     )
              )
       )

type GetDriverBlockReasonList = "blockReasonList" :> Get '[JSON] [BlockReason]

type PostDriverUnblock =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
    :> ( "unblock"
           :> ( QueryParam
                  "preventWeeklyCancellationRateBlockingTill"
                  Kernel.Prelude.UTCTime
                  :> ( QueryParam "preventDailyCancellationRateBlockingTill" Kernel.Prelude.UTCTime
                         :> ( QueryParam "unblockRC" Kernel.Prelude.Bool
                                :> Post
                                     '[JSON]
                                     Kernel.Types.APISuccess.APISuccess
                            )
                     )
              )
       )

type PostDriverUnblockHelper =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
    :> ( "unblock"
           :> ( Capture
                  "dashboardUserName"
                  Kernel.Prelude.Text
                  :> ( QueryParam "preventWeeklyCancellationRateBlockingTill" Kernel.Prelude.UTCTime
                         :> ( QueryParam
                                "preventDailyCancellationRateBlockingTill"
                                Kernel.Prelude.UTCTime
                                :> ( QueryParam
                                       "unblockRC"
                                       Kernel.Prelude.Bool
                                       :> Post
                                            '[JSON]
                                            Kernel.Types.APISuccess.APISuccess
                                   )
                            )
                     )
              )
       )

type GetDriverLocation =
  "location"
    :> ( QueryParam "limit" Kernel.Prelude.Int
           :> ( QueryParam "offset" Kernel.Prelude.Int
                  :> ( ReqBody '[JSON] Dashboard.Common.Driver.DriverIds
                         :> Get
                              '[JSON]
                              DriverLocationRes
                     )
              )
       )

type DeleteDriverPermanentlyDelete = Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> ("permanentlyDelete" :> Delete '[JSON] Kernel.Types.APISuccess.APISuccess)

type PostDriverUnlinkDL = Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> ("unlinkDL" :> Post '[JSON] Kernel.Types.APISuccess.APISuccess)

type PostDriverUnlinkAadhaar = Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> ("unlinkAadhaar" :> Post '[JSON] Kernel.Types.APISuccess.APISuccess)

type PostDriverUpdatePhoneNumber =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
    :> ( "updatePhoneNumber"
           :> ( ReqBody '[JSON] UpdatePhoneNumberReq
                  :> Post
                       '[JSON]
                       Kernel.Types.APISuccess.APISuccess
              )
       )

type PostDriverUpdateByPhoneNumber = Capture "mobileNo" Kernel.Prelude.Text :> ("updateByPhoneNumber" :> (ReqBody '[JSON] UpdateDriverDataReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess))

type PostDriverUpdateName =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
    :> ( "updateName"
           :> ( ReqBody '[JSON] UpdateDriverNameReq
                  :> Post
                       '[JSON]
                       Kernel.Types.APISuccess.APISuccess
              )
       )

type PostDriverDeleteRC = Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> ("deleteRC" :> (ReqBody '[JSON] DeleteRCReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess))

type GetDriverClearStuckOnRide = "clearStuck" :> ("onRide" :> (QueryParam "dbSyncTime" Kernel.Prelude.Int :> Get '[JSON] ClearOnRideStuckDriversRes))

type PostDriverSendDummyNotification = Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> ("sendDummyNotification" :> Post '[JSON] DummyRideRequestRes)

type PostDriverChangeOperatingCity =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
    :> ( "changeOperatingCity"
           :> ( ReqBody '[JSON] ChangeOperatingCityReq
                  :> Post
                       '[JSON]
                       Kernel.Types.APISuccess.APISuccess
              )
       )

type GetDriverGetOperatingCity =
  "getOperatingCity"
    :> ( QueryParam "mobileCountryCode" Kernel.Prelude.Text
           :> ( QueryParam "mobileNumber" Kernel.Prelude.Text
                  :> ( QueryParam
                         "rideId"
                         (Kernel.Types.Id.Id Dashboard.Common.Ride)
                         :> Get '[JSON] GetOperatingCityResp
                     )
              )
       )

type PostDriverPauseOrResumeServiceCharges =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
    :> ( "pauseOrResumeServiceCharges"
           :> ( ReqBody
                  '[JSON]
                  PauseOrResumeServiceChargesReq
                  :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
              )
       )

type PostDriverUpdateRCInvalidStatus =
  "updateRCInvalidStatus"
    :> ( Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
           :> ( ReqBody '[JSON] UpdateRCInvalidStatusReq
                  :> Post
                       '[JSON]
                       Kernel.Types.APISuccess.APISuccess
              )
       )

type PostDriverUpdateRCInvalidStatusByRCNumber = "updateRCInvalidStatusByRCNumber" :> (ReqBody '[JSON] UpdateRCInvalidStatusByRCNumberReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess)

type PostDriverBlockRC = "blockRC" :> (ReqBody '[JSON] BlockRCReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess)

type GetDriverLinkedRcDrivers = "linkedRcDrivers" :> (QueryParam "rcNumber" Kernel.Prelude.Text :> (QueryParam "driverId" Kernel.Prelude.Text :> Get '[JSON] LinkedRcDriversRes))

type PostDriverUpdateVehicleVariant =
  "updateVehicleVariant"
    :> ( Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
           :> ( ReqBody '[JSON] UpdateVehicleVariantReq
                  :> Post
                       '[JSON]
                       Kernel.Types.APISuccess.APISuccess
              )
       )

type PostDriverBulkReviewRCVariant = "bulkReviewRCVariant" :> (ReqBody '[JSON] [ReviewRCVariantReq] :> Post '[JSON] [ReviewRCVariantRes])

type PostDriverUpdateDriverTag =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
    :> ( "updateDriverTag"
           :> ( ReqBody '[JSON] UpdateDriverTagReq
                  :> Post
                       '[JSON]
                       Kernel.Types.APISuccess.APISuccess
              )
       )

type PostDriverUpdateSpecialLocWarrior =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
    :> ( "updateSpecialLocWarrior"
           :> ( ReqBody
                  '[JSON]
                  UpdateDriverSpecialLocWarriorReq
                  :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
              )
       )

type PostDriverClearFee =
  "clearFee"
    :> ( MandatoryQueryParam "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
           :> ( ReqBody '[JSON] ClearDriverFeeReq
                  :> Post
                       '[JSON]
                       Kernel.Types.APISuccess.APISuccess
              )
       )

type PostDriverClearFeeHelper =
  "clearFee"
    :> ( QueryParam "requestorId" Kernel.Prelude.Text
           :> ( MandatoryQueryParam "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
                  :> ( ReqBody
                         '[JSON]
                         ClearDriverFeeReq
                         :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type GetDriverPanAadharSelfieDetails =
  "panAadharSelfieDetails"
    :> ( MandatoryQueryParam "countryCode" Kernel.Prelude.Text
           :> ( MandatoryQueryParam "phoneNo" Kernel.Prelude.Text
                  :> Get
                       '[JSON]
                       PanAadharSelfieDetailsResp
              )
       )

type PostDriverSyncDocAadharPan = "syncDocAadharPan" :> (ReqBody '[JSON] AadharPanSyncReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess)

type PostDriverUpdateVehicleManufacturing =
  "updateVehicleManufacturing"
    :> ( Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
           :> ( ReqBody
                  '[JSON]
                  UpdateVehicleManufacturingReq
                  :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
              )
       )

type PostDriverVehicleAppendSelectedServiceTiers =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
    :> ( "vehicle"
           :> ( "appendSelectedServiceTiers"
                  :> ( ReqBody
                         '[JSON]
                         AppendSelectedServiceTiersReq
                         :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostDriverVehicleRemoveSelectedServiceTiers =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
    :> ( "vehicle"
           :> ( "removeSelectedServiceTiers"
                  :> ( ReqBody
                         '[JSON]
                         RemoveSelectedServiceTiersReq
                         :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostDriverVehicleUpsertSelectedServiceTiers =
  "vehicle"
    :> ( "upsertSelectedServiceTiers"
           :> ( QueryParam
                  "remove"
                  Kernel.Prelude.Bool
                  :> ( Kernel.ServantMultipart.MultipartForm Kernel.ServantMultipart.Tmp Dashboard.Common.Driver.UpsertDriverServiceTiersCsvReq
                         :> Post
                              '[JSON]
                              Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostDriverRefundByPayout =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
    :> ( "refundByPayout"
           :> ( ReqBody '[JSON] RefundByPayoutReq
                  :> Post
                       '[JSON]
                       Kernel.Types.APISuccess.APISuccess
              )
       )

type PostDriverRefundByPayoutHelper =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
    :> ( "refundByPayout"
           :> ( QueryParam "requestorId" Kernel.Prelude.Text
                  :> ( ReqBody
                         '[JSON]
                         RefundByPayoutReq
                         :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type GetDriverSecurityDepositStatus =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
    :> ( "securityDepositStatus"
           :> ( QueryParam
                  "serviceName"
                  Dashboard.Common.Driver.ServiceNames
                  :> Get '[JSON] [SecurityDepositDfStatusRes]
              )
       )

type GetDriverPanAadharSelfieDetailsList =
  "panAadharSelfieDetailsList"
    :> ( MandatoryQueryParam "docType" Kernel.Prelude.Text
           :> ( MandatoryQueryParam
                  "driverId"
                  (Kernel.Types.Id.Id Dashboard.Common.Driver)
                  :> Get '[JSON] [PanAadharSelfieDetailsListResp]
              )
       )

type PostDriverBulkSubscriptionServiceUpdate = "bulk" :> ("subscriptionServiceUpdate" :> (ReqBody '[JSON] BulkServiceUpdateReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess))

type GetDriverPlanDrivers = "plan" :> ("drivers" :> (MandatoryQueryParam "planId" (Kernel.Types.Id.Id Dashboard.Common.Plan) :> Get '[JSON] GetDriversOnPlanRes))

type PostDriverPlanMigrate = "plan" :> ("migrate" :> (ReqBody '[JSON] MigratePlanReq :> Post '[JSON] MigratePlanRes))

type GetDriverStats =
  "stats"
    :> ( QueryParam "entityId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
           :> ( QueryParam "fromDate" Data.Time.Day
                  :> ( QueryParam "toDate" Data.Time.Day
                         :> Get
                              '[JSON]
                              DriverStatsRes
                     )
              )
       )

type GetDriverStatsHelper =
  "stats"
    :> ( QueryParam "entityId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
           :> ( QueryParam "fromDate" Data.Time.Day
                  :> ( QueryParam
                         "toDate"
                         Data.Time.Day
                         :> (MandatoryQueryParam "requestorId" Kernel.Prelude.Text :> Get '[JSON] DriverStatsRes)
                     )
              )
       )

type GetDriverEarnings =
  "earnings"
    :> ( MandatoryQueryParam "from" Data.Time.Day
           :> ( MandatoryQueryParam "to" Data.Time.Day
                  :> ( MandatoryQueryParam
                         "earningType"
                         Dashboard.Common.Driver.EarningType
                         :> ( MandatoryQueryParam "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
                                :> Get
                                     '[JSON]
                                     EarningPeriodStatsRes
                            )
                     )
              )
       )

type GetDriverEarningsHelper =
  "earnings"
    :> ( MandatoryQueryParam "from" Data.Time.Day
           :> ( MandatoryQueryParam "to" Data.Time.Day
                  :> ( MandatoryQueryParam
                         "earningType"
                         Dashboard.Common.Driver.EarningType
                         :> ( MandatoryQueryParam
                                "driverId"
                                (Kernel.Types.Id.Id Dashboard.Common.Driver)
                                :> ( MandatoryQueryParam
                                       "requestorId"
                                       Kernel.Prelude.Text
                                       :> Get
                                            '[JSON]
                                            EarningPeriodStatsRes
                                   )
                            )
                     )
              )
       )

type GetDriverFyEarnings =
  "fyEarnings"
    :> ( QueryParam "quarter" Kernel.Prelude.Int
           :> ( MandatoryQueryParam "financialYear" Kernel.Prelude.Int
                  :> ( MandatoryQueryParam
                         "entityId"
                         (Kernel.Types.Id.Id Dashboard.Common.Driver)
                         :> Get '[JSON] FyEarningsRes
                     )
              )
       )

type GetDriverFyEarningsHelper =
  "fyEarnings"
    :> ( QueryParam "quarter" Kernel.Prelude.Int
           :> ( MandatoryQueryParam "financialYear" Kernel.Prelude.Int
                  :> ( MandatoryQueryParam
                         "entityId"
                         (Kernel.Types.Id.Id Dashboard.Common.Driver)
                         :> ( MandatoryQueryParam "requestorId" Kernel.Prelude.Text
                                :> Get
                                     '[JSON]
                                     FyEarningsRes
                            )
                     )
              )
       )

type PostDriverTdsRateUpdate = "tdsRate" :> ("update" :> (ReqBody '[JSON] UpdateTdsRateReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess))

type PostDriverUpdateMerchant =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
    :> ( "updateMerchant"
           :> ( ReqBody '[JSON] UpdateDriverMerchantReq
                  :> Post
                       '[JSON]
                       Kernel.Types.APISuccess.APISuccess
              )
       )

type GetDriverAirportPreference =
  "airportPreference"
    :> ( QueryParam "phoneNumber" Kernel.Prelude.Text
           :> ( QueryParam "vehicleNumber" Kernel.Prelude.Text
                  :> ( QueryParam
                         "specialZoneId"
                         Kernel.Prelude.Text
                         :> Get '[JSON] AirportPreferenceRes
                     )
              )
       )

type PostDriverAirportPreference =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
    :> ( "airportPreference"
           :> ( ReqBody '[JSON] AirportPreferenceReq
                  :> Post
                       '[JSON]
                       Kernel.Types.APISuccess.APISuccess
              )
       )

type PostDriverBulkAirportBlock = "bulkAirportBlock" :> (Kernel.ServantMultipart.MultipartForm Kernel.ServantMultipart.Tmp BulkAirportBlockReq :> Post '[JSON] BulkBlockRes)

type PostDriverBulkAirportBlockHelper =
  "bulkAirportBlock"
    :> ( MandatoryQueryParam "requestorId" Kernel.Prelude.Text
           :> ( MandatoryQueryParam
                  "requestorName"
                  Kernel.Prelude.Text
                  :> (Kernel.ServantMultipart.MultipartForm Kernel.ServantMultipart.Tmp BulkAirportBlockReq :> Post '[JSON] BulkBlockRes)
              )
       )

type GetDriverSearchRequestStats =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
    :> ( "searchRequestStats"
           :> ( QueryParam "fromDate" Data.Time.Day
                  :> ( QueryParam
                         "toDate"
                         Data.Time.Day
                         :> Get '[JSON] DriverSearchRequestStatsRes
                     )
              )
       )

type GetDriverIdentityInfo = Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver) :> ("identityInfo" :> Get '[JSON] DriverIdentityInfoRes)

type GetDriverIdentityInfoHelper =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
    :> ( "identityInfo"
           :> ( Capture "requestorId" Kernel.Prelude.Text
                  :> Get
                       '[JSON]
                       DriverIdentityInfoRes
              )
       )

type PostDriverIdentityInfoUpdate =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
    :> ( "identityInfo"
           :> ( "update"
                  :> ( ReqBody '[JSON] UpdateDriverIdentityInfoReq
                         :> Post
                              '[JSON]
                              Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostDriverIdentityInfoUpdateHelper =
  Capture "driverId" (Kernel.Types.Id.Id Dashboard.Common.Driver)
    :> ( "identityInfo"
           :> ( "update"
                  :> ( Capture
                         "requestorId"
                         Kernel.Prelude.Text
                         :> (ReqBody '[JSON] UpdateDriverIdentityInfoReq :> Post '[JSON] Kernel.Types.APISuccess.APISuccess)
                     )
              )
       )

type PostDriverAssociationChange =
  Capture "subjectId" Kernel.Prelude.Text
    :> ( "association"
           :> ( "change"
                  :> ( ReqBody '[JSON] ChangeAssociationReq
                         :> Post
                              '[JSON]
                              Kernel.Types.APISuccess.APISuccess
                     )
              )
       )

type PostDriverAssociationChangeHelper =
  Capture "requestorId" Kernel.Prelude.Text
    :> ( Capture "subjectId" Kernel.Prelude.Text
           :> ( "association"
                  :> ( "change"
                         :> ( ReqBody
                                '[JSON]
                                ChangeAssociationReq
                                :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
                            )
                     )
              )
       )

type PostDriverMembershipFeeCreate = "membershipFee" :> ("create" :> (ReqBody '[JSON] MembershipFeeCreateReq :> Post '[JSON] Kernel.External.Payment.Interface.Types.CreateOrderResp))

data DriverAPIs = DriverAPIs
  { getDriverDocumentsInfo :: EulerHS.Types.EulerClient Dashboard.Common.Driver.DriverDocumentsInfoRes,
    postDriverPersonNumbers :: (Data.ByteString.Lazy.ByteString, Dashboard.Common.PersonIdsReq) -> EulerHS.Types.EulerClient [Dashboard.Common.PersonRes],
    postDriverUpdateTagBulk :: (Data.ByteString.Lazy.ByteString, Dashboard.Common.UpdateTagBulkReq) -> EulerHS.Types.EulerClient [Dashboard.Common.UpdateTagBulkRes],
    postDriverDriverDataDecryption :: [DriverEncDataReq] -> EulerHS.Types.EulerClient [DriverDecDataResp],
    postDriverPersonId :: (Data.ByteString.Lazy.ByteString, Dashboard.Common.PersonMobileNoReq) -> EulerHS.Types.EulerClient [Dashboard.Common.PersonRes],
    getDriverAadhaarInfo :: Kernel.Types.Id.Id Dashboard.Common.Driver -> EulerHS.Types.EulerClient DriverAadhaarInfoRes,
    getDriverAadhaarInfobyMobileNumber :: Kernel.Prelude.Text -> EulerHS.Types.EulerClient DriverAadhaarInfoByPhoneReq,
    getDriverLoginOtp :: Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> EulerHS.Types.EulerClient DriverLoginOtpRes)),
    getDriverList :: Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Dashboard.Common.Driver.ApprovalStatusFilter -> (Kernel.Prelude.Maybe Dashboard.Common.Driver.OnboardingAs -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> EulerHS.Types.EulerClient DriverListRes))))))))))))))),
    getDriverActivity :: EulerHS.Types.EulerClient Dashboard.Common.Driver.DriverActivityRes,
    postDriverDisable :: Kernel.Types.Id.Id Dashboard.Common.Driver -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postDriverAcRestrictionUpdate :: Kernel.Types.Id.Id Dashboard.Common.Driver -> (UpdateACUsageRestrictionReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postDriverBlockWithReason :: Kernel.Types.Id.Id Dashboard.Common.Driver -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (BlockDriverWithReasonReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess))),
    postDriverBlock :: Kernel.Types.Id.Id Dashboard.Common.Driver -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postDriverBulkBlock :: Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Text -> (Kernel.Prelude.Text -> (BulkBlockReq -> EulerHS.Types.EulerClient BulkBlockRes))),
    getDriverBlockReasonList :: EulerHS.Types.EulerClient [BlockReason],
    postDriverUnblock :: Kernel.Types.Id.Id Dashboard.Common.Driver -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess)))),
    getDriverLocation :: Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Dashboard.Common.Driver.DriverIds -> EulerHS.Types.EulerClient DriverLocationRes)),
    deleteDriverPermanentlyDelete :: Kernel.Types.Id.Id Dashboard.Common.Driver -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postDriverUnlinkDL :: Kernel.Types.Id.Id Dashboard.Common.Driver -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postDriverUnlinkAadhaar :: Kernel.Types.Id.Id Dashboard.Common.Driver -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postDriverUpdatePhoneNumber :: Kernel.Types.Id.Id Dashboard.Common.Driver -> (UpdatePhoneNumberReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postDriverUpdateByPhoneNumber :: Kernel.Prelude.Text -> (UpdateDriverDataReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postDriverUpdateName :: Kernel.Types.Id.Id Dashboard.Common.Driver -> (UpdateDriverNameReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postDriverDeleteRC :: Kernel.Types.Id.Id Dashboard.Common.Driver -> (DeleteRCReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    getDriverClearStuckOnRide :: Kernel.Prelude.Maybe Kernel.Prelude.Int -> EulerHS.Types.EulerClient ClearOnRideStuckDriversRes,
    postDriverSendDummyNotification :: Kernel.Types.Id.Id Dashboard.Common.Driver -> EulerHS.Types.EulerClient DummyRideRequestRes,
    postDriverChangeOperatingCity :: Kernel.Types.Id.Id Dashboard.Common.Driver -> (ChangeOperatingCityReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    getDriverGetOperatingCity :: Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Ride) -> EulerHS.Types.EulerClient GetOperatingCityResp)),
    postDriverPauseOrResumeServiceCharges :: Kernel.Types.Id.Id Dashboard.Common.Driver -> (PauseOrResumeServiceChargesReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postDriverUpdateRCInvalidStatus :: Kernel.Types.Id.Id Dashboard.Common.Driver -> (UpdateRCInvalidStatusReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postDriverUpdateRCInvalidStatusByRCNumber :: UpdateRCInvalidStatusByRCNumberReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postDriverBlockRC :: BlockRCReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    getDriverLinkedRcDrivers :: Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> EulerHS.Types.EulerClient LinkedRcDriversRes),
    postDriverUpdateVehicleVariant :: Kernel.Types.Id.Id Dashboard.Common.Driver -> (UpdateVehicleVariantReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postDriverBulkReviewRCVariant :: [ReviewRCVariantReq] -> EulerHS.Types.EulerClient [ReviewRCVariantRes],
    postDriverUpdateDriverTag :: Kernel.Types.Id.Id Dashboard.Common.Driver -> (UpdateDriverTagReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postDriverUpdateSpecialLocWarrior :: Kernel.Types.Id.Id Dashboard.Common.Driver -> (UpdateDriverSpecialLocWarriorReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postDriverClearFee :: Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> (ClearDriverFeeReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess)),
    getDriverPanAadharSelfieDetails :: Kernel.Prelude.Text -> (Kernel.Prelude.Text -> EulerHS.Types.EulerClient PanAadharSelfieDetailsResp),
    postDriverSyncDocAadharPan :: AadharPanSyncReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postDriverUpdateVehicleManufacturing :: Kernel.Types.Id.Id Dashboard.Common.Driver -> (UpdateVehicleManufacturingReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postDriverVehicleAppendSelectedServiceTiers :: Kernel.Types.Id.Id Dashboard.Common.Driver -> (AppendSelectedServiceTiersReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postDriverVehicleRemoveSelectedServiceTiers :: Kernel.Types.Id.Id Dashboard.Common.Driver -> (RemoveSelectedServiceTiersReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postDriverVehicleUpsertSelectedServiceTiers ::
      Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
      ( ( Data.ByteString.Lazy.ByteString,
          Dashboard.Common.Driver.UpsertDriverServiceTiersCsvReq
        ) ->
        EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess
      ),
    postDriverRefundByPayout :: Kernel.Types.Id.Id Dashboard.Common.Driver -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (RefundByPayoutReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess)),
    getDriverSecurityDepositStatus :: Kernel.Types.Id.Id Dashboard.Common.Driver -> (Kernel.Prelude.Maybe Dashboard.Common.Driver.ServiceNames -> EulerHS.Types.EulerClient [SecurityDepositDfStatusRes]),
    getDriverPanAadharSelfieDetailsList :: Kernel.Prelude.Text -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> EulerHS.Types.EulerClient [PanAadharSelfieDetailsListResp]),
    postDriverBulkSubscriptionServiceUpdate :: BulkServiceUpdateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    getDriverPlanDrivers :: Kernel.Types.Id.Id Dashboard.Common.Plan -> EulerHS.Types.EulerClient GetDriversOnPlanRes,
    postDriverPlanMigrate :: MigratePlanReq -> EulerHS.Types.EulerClient MigratePlanRes,
    getDriverStats :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Driver) -> (Kernel.Prelude.Maybe Data.Time.Day -> (Kernel.Prelude.Maybe Data.Time.Day -> (Kernel.Prelude.Text -> EulerHS.Types.EulerClient DriverStatsRes))),
    getDriverEarnings :: Data.Time.Day -> (Data.Time.Day -> (Dashboard.Common.Driver.EarningType -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> (Kernel.Prelude.Text -> EulerHS.Types.EulerClient EarningPeriodStatsRes)))),
    getDriverFyEarnings :: Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Int -> (Kernel.Types.Id.Id Dashboard.Common.Driver -> (Kernel.Prelude.Text -> EulerHS.Types.EulerClient FyEarningsRes))),
    postDriverTdsRateUpdate :: UpdateTdsRateReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess,
    postDriverUpdateMerchant :: Kernel.Types.Id.Id Dashboard.Common.Driver -> (UpdateDriverMerchantReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    getDriverAirportPreference :: Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> EulerHS.Types.EulerClient AirportPreferenceRes)),
    postDriverAirportPreference :: Kernel.Types.Id.Id Dashboard.Common.Driver -> (AirportPreferenceReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess),
    postDriverBulkAirportBlock :: Kernel.Prelude.Text -> (Kernel.Prelude.Text -> ((Data.ByteString.Lazy.ByteString, BulkAirportBlockReq) -> EulerHS.Types.EulerClient BulkBlockRes)),
    getDriverSearchRequestStats :: Kernel.Types.Id.Id Dashboard.Common.Driver -> (Kernel.Prelude.Maybe Data.Time.Day -> (Kernel.Prelude.Maybe Data.Time.Day -> EulerHS.Types.EulerClient DriverSearchRequestStatsRes)),
    getDriverIdentityInfo :: Kernel.Types.Id.Id Dashboard.Common.Driver -> (Kernel.Prelude.Text -> EulerHS.Types.EulerClient DriverIdentityInfoRes),
    postDriverIdentityInfoUpdate :: Kernel.Types.Id.Id Dashboard.Common.Driver -> (Kernel.Prelude.Text -> (UpdateDriverIdentityInfoReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess)),
    postDriverAssociationChange :: Kernel.Prelude.Text -> (Kernel.Prelude.Text -> (ChangeAssociationReq -> EulerHS.Types.EulerClient Kernel.Types.APISuccess.APISuccess)),
    postDriverMembershipFeeCreate :: MembershipFeeCreateReq -> EulerHS.Types.EulerClient Kernel.External.Payment.Interface.Types.CreateOrderResp
  }

mkDriverAPIs :: Client EulerHS.Types.EulerClient API -> DriverAPIs
mkDriverAPIs driverClient = (DriverAPIs {..})
  where
    getDriverDocumentsInfo :<|> postDriverPersonNumbers :<|> postDriverUpdateTagBulk :<|> postDriverDriverDataDecryption :<|> postDriverPersonId :<|> getDriverAadhaarInfo :<|> getDriverAadhaarInfobyMobileNumber :<|> getDriverLoginOtp :<|> getDriverList :<|> getDriverActivity :<|> postDriverDisable :<|> postDriverAcRestrictionUpdate :<|> postDriverBlockWithReason :<|> postDriverBlock :<|> postDriverBulkBlock :<|> getDriverBlockReasonList :<|> postDriverUnblock :<|> getDriverLocation :<|> deleteDriverPermanentlyDelete :<|> postDriverUnlinkDL :<|> postDriverUnlinkAadhaar :<|> postDriverUpdatePhoneNumber :<|> postDriverUpdateByPhoneNumber :<|> postDriverUpdateName :<|> postDriverDeleteRC :<|> getDriverClearStuckOnRide :<|> postDriverSendDummyNotification :<|> postDriverChangeOperatingCity :<|> getDriverGetOperatingCity :<|> postDriverPauseOrResumeServiceCharges :<|> postDriverUpdateRCInvalidStatus :<|> postDriverUpdateRCInvalidStatusByRCNumber :<|> postDriverBlockRC :<|> getDriverLinkedRcDrivers :<|> postDriverUpdateVehicleVariant :<|> postDriverBulkReviewRCVariant :<|> postDriverUpdateDriverTag :<|> postDriverUpdateSpecialLocWarrior :<|> postDriverClearFee :<|> getDriverPanAadharSelfieDetails :<|> postDriverSyncDocAadharPan :<|> postDriverUpdateVehicleManufacturing :<|> postDriverVehicleAppendSelectedServiceTiers :<|> postDriverVehicleRemoveSelectedServiceTiers :<|> postDriverVehicleUpsertSelectedServiceTiers :<|> postDriverRefundByPayout :<|> getDriverSecurityDepositStatus :<|> getDriverPanAadharSelfieDetailsList :<|> postDriverBulkSubscriptionServiceUpdate :<|> getDriverPlanDrivers :<|> postDriverPlanMigrate :<|> getDriverStats :<|> getDriverEarnings :<|> getDriverFyEarnings :<|> postDriverTdsRateUpdate :<|> postDriverUpdateMerchant :<|> getDriverAirportPreference :<|> postDriverAirportPreference :<|> postDriverBulkAirportBlock :<|> getDriverSearchRequestStats :<|> getDriverIdentityInfo :<|> postDriverIdentityInfoUpdate :<|> postDriverAssociationChange :<|> postDriverMembershipFeeCreate = driverClient

data DriverUserActionType
  = GET_DRIVER_DOCUMENTS_INFO
  | POST_DRIVER_PERSON_NUMBERS
  | POST_DRIVER_UPDATE_TAG_BULK
  | POST_DRIVER_DRIVER_DATA_DECRYPTION
  | POST_DRIVER_PERSON_ID
  | GET_DRIVER_AADHAAR_INFO
  | GET_DRIVER_AADHAAR_INFOBY_MOBILE_NUMBER
  | GET_DRIVER_LOGIN_OTP
  | GET_DRIVER_LIST
  | GET_DRIVER_ACTIVITY
  | POST_DRIVER_DISABLE
  | POST_DRIVER_AC_RESTRICTION_UPDATE
  | POST_DRIVER_BLOCK_WITH_REASON
  | POST_DRIVER_BLOCK
  | POST_DRIVER_BULK_BLOCK
  | GET_DRIVER_BLOCK_REASON_LIST
  | POST_DRIVER_UNBLOCK
  | GET_DRIVER_LOCATION
  | DELETE_DRIVER_PERMANENTLY_DELETE
  | POST_DRIVER_UNLINK_DL
  | POST_DRIVER_UNLINK_AADHAAR
  | POST_DRIVER_UPDATE_PHONE_NUMBER
  | POST_DRIVER_UPDATE_BY_PHONE_NUMBER
  | POST_DRIVER_UPDATE_NAME
  | POST_DRIVER_DELETE_RC
  | GET_DRIVER_CLEAR_STUCK_ON_RIDE
  | POST_DRIVER_SEND_DUMMY_NOTIFICATION
  | POST_DRIVER_CHANGE_OPERATING_CITY
  | GET_DRIVER_GET_OPERATING_CITY
  | POST_DRIVER_PAUSE_OR_RESUME_SERVICE_CHARGES
  | POST_DRIVER_UPDATE_RC_INVALID_STATUS
  | POST_DRIVER_UPDATE_RC_INVALID_STATUS_BY_RC_NUMBER
  | POST_DRIVER_BLOCK_RC
  | GET_DRIVER_LINKED_RC_DRIVERS
  | POST_DRIVER_UPDATE_VEHICLE_VARIANT
  | POST_DRIVER_BULK_REVIEW_RC_VARIANT
  | POST_DRIVER_UPDATE_DRIVER_TAG
  | POST_DRIVER_UPDATE_SPECIAL_LOC_WARRIOR
  | POST_DRIVER_CLEAR_FEE
  | GET_DRIVER_PAN_AADHAR_SELFIE_DETAILS
  | POST_DRIVER_SYNC_DOC_AADHAR_PAN
  | POST_DRIVER_UPDATE_VEHICLE_MANUFACTURING
  | POST_DRIVER_VEHICLE_APPEND_SELECTED_SERVICE_TIERS
  | POST_DRIVER_VEHICLE_REMOVE_SELECTED_SERVICE_TIERS
  | POST_DRIVER_VEHICLE_UPSERT_SELECTED_SERVICE_TIERS
  | POST_DRIVER_REFUND_BY_PAYOUT
  | GET_DRIVER_SECURITY_DEPOSIT_STATUS
  | GET_DRIVER_PAN_AADHAR_SELFIE_DETAILS_LIST
  | POST_DRIVER_BULK_SUBSCRIPTION_SERVICE_UPDATE
  | GET_DRIVER_PLAN_DRIVERS
  | POST_DRIVER_PLAN_MIGRATE
  | GET_DRIVER_STATS
  | GET_DRIVER_EARNINGS
  | GET_DRIVER_FY_EARNINGS
  | POST_DRIVER_TDS_RATE_UPDATE
  | POST_DRIVER_UPDATE_MERCHANT
  | GET_DRIVER_AIRPORT_PREFERENCE
  | POST_DRIVER_AIRPORT_PREFERENCE
  | POST_DRIVER_BULK_AIRPORT_BLOCK
  | GET_DRIVER_SEARCH_REQUEST_STATS
  | GET_DRIVER_IDENTITY_INFO
  | POST_DRIVER_IDENTITY_INFO_UPDATE
  | POST_DRIVER_ASSOCIATION_CHANGE
  | POST_DRIVER_MEMBERSHIP_FEE_CREATE
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''DriverUserActionType])
