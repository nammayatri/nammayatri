{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.UI.Driver
  ( DriverInformationRes (..),
    GetHomeLocationsRes (..),
    AddHomeLocationReq (..),
    UpdateHomeLocationReq,
    DriverEntityRes (..),
    UpdateDriverReq (..),
    UpdateDriverRes,
    GetNearbySearchRequestsRes (..),
    DriverOfferReq (..),
    DriverRespondReq (..),
    DriverRespondRes (..),
    DriverStatsRes (..),
    DriverAlternateNumberReq (..),
    ScheduledBookingRes (..),
    ScheduleBooking (..),
    BookingAPIEntity (..),
    DriverAlternateNumberRes (..),
    DriverAlternateNumberOtpReq (..),
    DriverPhotoUploadReq (..),
    ResendAuth (..),
    DriverPaymentHistoryResp,
    MetaDataReq (..),
    HistoryEntityV2 (..),
    HistoryEntryDetailsEntityV2 (..),
    ClearDuesRes (..),
    GetCityReq (..),
    GetConsentReq (..),
    GetCityResp (..),
    DriverFeeResp (..),
    UpdateProfileInfoPoints (..),
    RefundByPayoutReq (..),
    SecurityDepositDfStatusRes (..),
    ClearManualSelectedDues (..),
    getInformation,
    activateGoHomeFeature,
    deactivateGoHomeFeature,
    addHomeLocation,
    updateHomeLocation,
    getHomeLocations,
    deleteHomeLocation,
    setActivity,
    deleteDriver,
    updateDriver,
    getNearbySearchRequests,
    offerQuote,
    respondQuote,
    acceptDynamicOfferDriverRequest,
    AcceptDynamicOfferFlow,
    offerQuoteLockKey,
    getStats,
    getStatsAllTime,
    getEarnings,
    driverPhotoUpload,
    driverProfileImagesUpload,
    validate,
    verifyAuth,
    resendOtp,
    remove,
    getDriverPayments,
    clearDriverDues,
    DriverInfo.DriverMode,
    updateMetaData,
    getDriverPaymentsHistoryV2,
    getHistoryEntryDetailsEntityV2,
    fetchDriverPhoto,
    getCity,
    getDownloadInvoiceData,
    getDummyRideRequest,
    DummyRideRequestRes (..),
    listScheduledBookings,
    acceptScheduledBooking,
    acceptScheduledBookingWithPreFetched,
    getScheduledBookings,
    buildBookingAPIEntityFromBooking,
    mkBreakupItem,
    getInformationV2,
    clearDriverFeeWithCreate,
    verifyVpaStatus,
    getSecurityDepositDfStatus,
    refundByPayoutDriverFee,
    mkPayoutLockKeyByDriverAndService,
    consentResponse,
    findOnboardedDriversOrFleets,
  )
where

import "this" API.Types.ProviderPlatform.Management.Driver (DummyRideRequestRes (..))
import qualified "this" API.Types.ProviderPlatform.Management.Driver as DCommon
import qualified "this" API.Types.ProviderPlatform.Management.Message as Common
import qualified API.Types.UI.DriverOnboardingV2 as DOVT
import API.UI.Issue (driverIssueHandle)
import AWS.S3 as S3
import qualified BecknV2.OnDemand.FareBreakup.Tax as Tax
import qualified BecknV2.OnDemand.Tags as Tags
import Control.Monad.Extra (mapMaybeM)
import qualified Data.Aeson as DA
import qualified Data.ByteString as BS
import Data.Either.Extra (eitherToMaybe)
import qualified Data.HashMap.Strict as HM
import Data.List (intersect, nub, (\\))
import qualified Data.List as DL
import qualified Data.Map as M
import Data.Maybe (listToMaybe)
import Data.OpenApi (ToSchema)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8)
import Data.Time (NominalDiffTime, defaultTimeLocale, parseTimeM)
import Data.Time.Calendar
import Data.Time.Calendar.WeekDate
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import qualified Data.Tuple.Extra as DTE
import Domain.Action.Beckn.Search
import Domain.Action.Dashboard.Driver.Notification as DriverNotify (triggerDummyRideRequest)
import qualified Domain.Action.Internal.DriverMode as DDriverMode
import qualified Domain.Action.Internal.ProcessingChangeOnline as DOnlineDuration
import Domain.Action.UI.DriverAcceptOffer (AcceptDynamicOfferFlow, acceptDynamicOfferDriverRequest)
import qualified Domain.Action.UI.DriverGoHomeRequest as DDGR
import qualified Domain.Action.UI.DriverHomeLocation as DDHL
import Domain.Action.UI.DriverOnboarding.AadhaarVerification (fetchAndCacheAadhaarImage)
import qualified Domain.Action.UI.DriverOnboarding.Image as ImageAction
import qualified Domain.Action.UI.DriverOnboardingV2 as DOV
import qualified Domain.Action.UI.DriverReferral as DUR
import qualified Domain.Action.UI.Merchant as DM
import qualified Domain.Action.UI.Payout as UIPayout
import qualified Domain.Action.UI.Person as SP
import qualified Domain.Action.UI.Plan as DAPlan
import qualified Domain.Action.UI.PolicyDocument as PolicyDoc
import qualified Domain.Action.UI.Ride.Common as RideCommon
import qualified Domain.Action.UI.SearchRequestForDriver as USRD
import qualified Domain.Action.UI.StclMembership as DStclMembershipAction
import qualified Domain.Types as DTC
import qualified Domain.Types as DVST
import qualified Domain.Types.Booking as DRB
import Domain.Types.Common
import qualified Domain.Types.Common as DriverInfo
import qualified Domain.Types.ConditionalCharges as DCC
import qualified Domain.Types.DailyStats as Fields
import qualified Domain.Types.DriverBankAccount as DOBA
import qualified Domain.Types.DriverBlockTransactions as DTDBT
import qualified Domain.Types.DriverFee as DDF
import qualified Domain.Types.DriverGoHomeRequest as DDGR
import qualified Domain.Types.DriverGstin as Fields
import qualified Domain.Types.DriverHomeLocation as DDHL
import Domain.Types.DriverInformation (DriverInformation)
import qualified Domain.Types.DriverInformation as DriverInfo
import qualified Domain.Types.DriverLocation as Fields
import qualified Domain.Types.DriverOperatorAssociation as Fields
import qualified Domain.Types.DriverPanCard as DPanCard
import qualified Domain.Types.DriverPlan as DPlan
import qualified Domain.Types.DriverPoolConfig as Fields
import qualified Domain.Types.DriverPreferencePolicy as DDPP
import qualified Domain.Types.DriverQuote as DDrQuote
import qualified Domain.Types.DriverReferral as DR
import Domain.Types.DriverStats
import qualified Domain.Types.DriverStats as DStats
import Domain.Types.Estimate
import qualified Domain.Types.Extra.MerchantServiceConfig as DEMSC
import Domain.Types.FareParameters
import qualified Domain.Types.FarePolicy as Fields
import qualified Domain.Types.FleetConfig as Fields
import qualified Domain.Types.FleetDriverAssociation as FDA
import qualified Domain.Types.FleetOwnership as DFO
import qualified Domain.Types.Geometry as Fields
import qualified Domain.Types.GoHomeConfig as Fields
import qualified Domain.Types.Image as DImage
import qualified Domain.Types.Invoice as Domain
import qualified Domain.Types.Invoice as INV
import qualified Domain.Types.Location as DLoc
import Domain.Types.Lockable (ownValue)
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantMessage as DTM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantPaymentMethod as DMPM
import qualified Domain.Types.PaymentChargeBearer as DPCB
import qualified Domain.Types.PayoutConfig as Fields
import Domain.Types.Person (Person)
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Person as SP
import Domain.Types.Plan as Plan
import qualified Domain.Types.PolicyAndComplianceDocument as Fields
import qualified Domain.Types.Quote as Fields
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.SearchRequest as Fields
import Domain.Types.SearchRequestForDriver
import qualified Domain.Types.SearchTry as DST
import qualified Domain.Types.StclMembership as DStclMembership
import qualified Domain.Types.SubscriptionConfig as Fields
import qualified Domain.Types.SubscriptionPurchase as DSP
import Domain.Types.TranslationKey (TranslatedText)
import Domain.Types.TransporterConfig
import Domain.Types.Vehicle (Vehicle (..), VehicleAPIEntity)
import Domain.Types.VehicleCategory
import qualified Domain.Types.VehicleCategory as DVC
import Domain.Types.VehicleRegistrationCertificate
import qualified Domain.Types.VehicleServiceTier as DVSTItem
import Domain.Types.VehicleVariant
import qualified Domain.Types.VehicleVariant as DV
import qualified Domain.Types.VendorFee as Fields
import Environment
import EulerHS.Prelude hiding (decodeUtf8, id, state)
import qualified EulerHS.Prelude as Prelude
import qualified IssueManagement.Common.UI.Issue as Issue
import qualified IssueManagement.Domain.Action.UI.Issue as Issue
import qualified IssueManagement.Domain.Types.MediaFile as Domain
import qualified IssueManagement.Storage.Queries.MediaFile as MFQuery
import Kernel.Beam.Functions
import Kernel.External.Encryption
import qualified Kernel.External.Maps as Maps
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.External.Notification.FCM.Types (FCMRecipientToken (..))
import Kernel.External.Payment.Interface
import qualified Kernel.External.Payment.Interface.Types as Payment
import qualified Kernel.External.Payment.Juspay.Types.CreateOrder as Fields
import qualified Kernel.External.Payout.Interface as IPayout
import qualified Kernel.External.Verification.Interface.InternalScripts as IF
import Kernel.Prelude (handle, intToNominalDiffTime, roundToIntegral)
import Kernel.Serviceability (rideServiceable)
import Kernel.Sms.Config
import Kernel.Storage.Clickhouse.Config
import qualified Kernel.Storage.Clickhouse.Config as CH
import qualified Kernel.Storage.ClickhouseV2 as CHV2
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Tools.Metrics.CoreMetrics.Types
import Kernel.Types.APISuccess (APISuccess (Success))
import qualified Kernel.Types.APISuccess as APISuccess
import qualified Kernel.Types.Beckn.Context as Context
import qualified Kernel.Types.Beckn.Domain as Domain
import qualified Kernel.Types.Documents as Documents
import qualified Kernel.Types.Geofencing as Geofencing
import Kernel.Types.Id
import Kernel.Types.Predicate
import Kernel.Types.Price
import Kernel.Types.SlidingWindowLimiter
import Kernel.Types.Version
import Kernel.Utils.CalculateDistance
import Kernel.Utils.Common
import Kernel.Utils.Error.BaseError.HTTPError.BecknAPIError
import qualified Kernel.Utils.Predicates as P
import Kernel.Utils.SlidingWindowLimiter
import Kernel.Utils.Validation
import Kernel.Utils.Version
import qualified Lib.BehaviorEngine.Orchestrator as BEOrch
import qualified Lib.BehaviorEngine.Types as Fields
import qualified Lib.BehaviorTracker.BlockTracker as BT
import qualified Lib.BehaviorTracker.Types as BTT
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified Lib.DriverCoins.Coins as Coins
import qualified Lib.DriverScore as DS
import qualified Lib.DriverScore.Types as DST
import qualified Lib.Finance.Account.Service as FAccount
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Domain.Types.Account as FAccountTypes
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import Lib.Payment.Domain.Types.PaymentTransaction
import qualified Lib.Payment.Storage.HistoryQueries.PaymentTransaction as HQTransaction
import qualified Lib.Queries.SpecialLocation as QSpecialLocation
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import Lib.Scheduler.Types (ExecutionResult (..))
import qualified Lib.Types.SpecialLocation as SL
import qualified Lib.Yudhishthira.Flow.Dashboard as YudhishthiraFlow
import qualified Lib.Yudhishthira.Tools.DebugLog as LYDL
import qualified Lib.Yudhishthira.Tools.Utils as Yudhishthira
import qualified Lib.Yudhishthira.Types as LYT
import qualified Lib.Yudhishthira.Types as Yudhishthira
import qualified Lib.Yudhishthira.Types.NammaTagV2 as Fields
import SMS.OtpCountryRestriction (validateSmsOtpCountryCode)
import SharedLogic.Allocator (AllocatorJobType (..), ScheduledRideAssignedOnUpdateJobData (..), SendSearchRequestToDriverJobData (..))
import qualified SharedLogic.Allocator.Jobs.SendSearchRequestToDrivers as SSRD
import qualified SharedLogic.Analytics as Analytics
import qualified SharedLogic.BehaviourManagement.CancellationRate as SCR
import qualified SharedLogic.BehaviourManagement.ConsequenceDispatcher as BehaviorDispatch
import qualified SharedLogic.BetterDriverSwap as BetterDriverSwap
import SharedLogic.Booking
import SharedLogic.CallBAP (sendRideAssignedUpdateToBAP)
import qualified SharedLogic.CallBAPInternal as CallBAPInternal
import qualified SharedLogic.ClientFeatures as SClientFeatures
import qualified SharedLogic.DeleteDriver as DeleteDriverOnCheck
import qualified SharedLogic.DriverFee as SLDriverFee
import qualified SharedLogic.DriverIdentityInfo as DIInfo
import SharedLogic.DriverOnboarding
import qualified SharedLogic.DriverOnboarding.OnboardingComms as SOnboardingComms
import qualified SharedLogic.DriverOnboarding.OnboardingFlags.Flow as SFlags
import qualified SharedLogic.DriverOnboarding.OnboardingFlags.Guard as SGuard
import SharedLogic.DriverOnboarding.OnboardingFlags.Types (OnboardingFlow)
import qualified SharedLogic.DriverOnboarding.OnboardingFlags.Types as SOnboardingFlags
import SharedLogic.DriverOnboarding.ProfilePhoto (storeDriverProfilePhoto)
import qualified SharedLogic.DriverOnboarding.Status as SStatus
import qualified SharedLogic.DriverOnlineHoursCache as DriverOnlineHoursCache
import SharedLogic.DriverPool as DP
import qualified SharedLogic.DriverPool.AreaPreference as AreaPref
import qualified SharedLogic.DriverPool.AvailableForRides as AvailableForRides
import qualified SharedLogic.DriverPool.Config as SCDPC
import qualified SharedLogic.DriverPool.DriverPoolDataBuilder as DPDBuilder
import qualified SharedLogic.DriverPreferencePolicy as DPP
import qualified SharedLogic.EventTracking as ET
import qualified SharedLogic.External.LocationTrackingService.Flow as LTF
import qualified SharedLogic.External.LocationTrackingService.Types as LT
import SharedLogic.FareCalculator
import qualified SharedLogic.FareCalculator as FC
import SharedLogic.FarePolicy
import qualified SharedLogic.Finance.ApplyOldDuesDiscount as OldDuesDiscount
import qualified SharedLogic.Finance.PostpaidFeeInvoice as PostpaidFeeInvoice
import SharedLogic.Finance.Prepaid (counterpartyDriver, counterpartyFleetOwner, getPrepaidAvailableBalanceByOwner, hasPrepaidCreditsValidAt)
import qualified SharedLogic.Finance.Wallet as FWallet
import SharedLogic.Finance.WalletAccount (isFleetWalletSubscriptionCity)
import qualified SharedLogic.Finance.WalletFloor as WalletFloor
import qualified SharedLogic.FleetDriverSettings as FleetDriverSettings
import qualified SharedLogic.FleetEngine as FleetEngine
import qualified SharedLogic.IncentiveJourney as SLJourney
import qualified SharedLogic.Merchant as SMerchant
import qualified SharedLogic.MessageBuilder as MessageBuilder
import qualified SharedLogic.MetricsLabels as SML
import qualified SharedLogic.OneShotAssign as OneShot
import qualified SharedLogic.PassengerLuggage as SPL
import qualified SharedLogic.Payment as SPayment
import SharedLogic.Payout.Bulk.Eligibility (mkBankVerificationStatus)
import SharedLogic.PayoutStatusCheck (afterPayoutOrderCreated)
import SharedLogic.Ride
import qualified SharedLogic.ScheduledBooking.OverlapCheck as SBOC
import SharedLogic.ScheduledRideVisibility (BookingVisibilityFacts (..), DriverVisibilityFacts (..), VisibilityFactNeeds (..), factsNeededBy, isVisibleUnderRules, resolveVisibilityStage)
import qualified SharedLogic.SearchTryLocker as CS
import SharedLogic.Settlement (driverTaxRates, netTotalTaxInclusive)
import qualified SharedLogic.SpecialZoneDriverDemand as SpecialZoneDriverDemand
import SharedLogic.Subscription.BillingModel (isPrepaidDriverWithCatalogueFallback)
import qualified SharedLogic.Type as SLT
import SharedLogic.VehicleServiceTier
import Storage.Beam.IncentiveJourney ()
import qualified Storage.CachedQueries.BapMetadata as CQSM
import Storage.CachedQueries.Driver.GoHomeRequest as CQDGR
import qualified Storage.CachedQueries.FareProduct as CQFP
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.SubscriptionConfig as CQSC
import qualified Storage.CachedQueries.ValueAddNP as CQVAN
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import qualified Storage.Clickhouse.DailyStats as CHDS
import Storage.ConfigPilot.Config.GoHomeConfig (GoHomeConfigDimensions (..))
import Storage.ConfigPilot.Config.PayoutConfig (PayoutConfigDimensions (..))
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.BookingExtra as QBE
import qualified Storage.Queries.DailyStats as SQDS
import qualified Storage.Queries.DriverBankAccount as QDBA
import qualified Storage.Queries.DriverFee as QDF
import qualified Storage.Queries.DriverGoHomeRequest as QDGR
import qualified Storage.Queries.DriverGstinExtra as QDGExtra
import qualified Storage.Queries.DriverHomeLocation as QDHL
import qualified Storage.Queries.DriverIdentityInfo as QDII
import qualified Storage.Queries.DriverInformation as QDriverInformation
import qualified Storage.Queries.DriverOperatorAssociationExtra as QDOA
import qualified Storage.Queries.DriverPanCard as QPanCard
import qualified Storage.Queries.DriverPlan as QDriverPlan
import qualified Storage.Queries.DriverQuote as QDrQt
import qualified Storage.Queries.DriverRCAssociation as QRCAssociation
import qualified Storage.Queries.DriverReferral as QDR
import qualified Storage.Queries.DriverStats as QDriverStats
import qualified Storage.Queries.Estimate as QEst
import qualified Storage.Queries.FareParameters as QFP
import qualified Storage.Queries.FleetDriverAssociationExtra as QFDA
import qualified Storage.Queries.FleetOwnerInformation as QFOI
import qualified Storage.Queries.Geometry as QGeometry
import qualified Storage.Queries.Invoice as QINV
import qualified Storage.Queries.MetaData as QMeta
import qualified Storage.Queries.OperationHubRequests as QOHR
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.QueriesExtra.SearchRequestLite as QSRLite
import qualified Storage.Queries.Quote as QQuote
import qualified Storage.Queries.RegistrationToken as QR
import qualified Storage.Queries.RegistrationToken as QRegister
import Storage.Queries.Ride as Ride
import qualified Storage.Queries.RiderDetails as QRiderDetails
import qualified Storage.Queries.RiderDriverCorrelation as QRDC
import qualified Storage.Queries.SearchRequest as QSR
import qualified Storage.Queries.SearchRequestForDriver as QSRD
import qualified Storage.Queries.SearchTry as QST
import qualified Storage.Queries.StclMembership as QStclMembership
import qualified Storage.Queries.SubscriptionPurchaseExtra as QSPE
import qualified Storage.Queries.Vehicle as QVehicle
import qualified Storage.Queries.VehicleRegistrationCertificate as QRC
import qualified Storage.Queries.VendorFee as QVF
import qualified Tools.Auth as Auth
import qualified Tools.DynamicLogic as TDL
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Maps as TMaps
import qualified Tools.Metrics as Metrics
import qualified Tools.Payment as TPayment
import qualified Tools.Payout as Payout
import Tools.SMS as Sms hiding (Success)
import Tools.Verification hiding (ImageType, length)

data OperatorInfo = OperatorInfo
  { id :: Text,
    firstName :: Text,
    lastName :: Text,
    phoneNumber :: Maybe Text,
    createdAt :: UTCTime
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data MembershipFeeInfo = MembershipFeeInfo
  { subscriptionAmount :: Int,
    pricePerShare :: Int,
    maxSharesPerDriver :: Int
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data ActiveRideType = SHARED_CAB
  deriving (Show, Eq, Generic, ToSchema)

instance ToJSON ActiveRideType where
  toJSON = DA.genericToJSON DA.defaultOptions {DA.tagSingleConstructors = True}

instance FromJSON ActiveRideType where
  parseJSON = DA.genericParseJSON DA.defaultOptions {DA.tagSingleConstructors = True}

data DriverInformationRes = DriverInformationRes
  { id :: Id Person,
    firstName :: Text,
    middleName :: Maybe Text,
    lastName :: Maybe Text,
    operatingCity :: Context.City,
    operatingCityName :: Text,
    numberOfRides :: Int,
    mobileNumber :: Maybe Text,
    mobileCountryCode :: Maybe Text,
    email :: Maybe Text,
    linkedVehicle :: Maybe VehicleAPIEntity,
    rating :: Maybe Centesimal,
    active :: Bool,
    onRide :: Bool,
    verified :: Bool,
    enabled :: Bool,
    blocked :: Bool,
    blockedReason :: Maybe Text,
    blockExpiryTime :: Maybe UTCTime,
    subscribed :: Bool,
    paymentPending :: Bool,
    referralCode :: Maybe Text,
    dynamicReferralCode :: Maybe Text,
    operatorReferralCode :: Maybe Text,
    organization :: DM.MerchantAPIEntity,
    language :: Maybe Maps.Language,
    alternateNumber :: Maybe Text,
    canDowngradeToSedan :: Bool,
    canDowngradeToHatchback :: Bool,
    canDowngradeToTaxi :: Bool,
    canSwitchToRental :: Bool,
    canSwitchToInterCity :: Bool,
    canSwitchToIntraCity :: Bool,
    forwardBatchingEnabled :: Bool,
    isPetModeEnabled :: Bool,
    mode :: Maybe DriverInfo.DriverMode,
    payerVpa :: Maybe Text,
    autoPayStatus :: Maybe DriverInfo.DriverAutoPayStatus,
    clientVersion :: Maybe Version,
    bundleVersion :: Maybe Version,
    gender :: Maybe SP.Gender,
    mediaUrl :: Maybe Text,
    aadhaarCardPhoto :: Maybe Text,
    isGoHomeEnabled :: Bool,
    driverGoHomeInfo :: DDGR.CachedGoHomeRequest,
    availableForRidesInfo :: Maybe AvailableForRides.AvailableForRidesInfo,
    freeTrialDaysLeft :: Int,
    maskedDeviceToken :: Maybe Text,
    currentDues :: Maybe HighPrecMoney,
    manualDues :: Maybe HighPrecMoney,
    currentDuesWithCurrency :: Maybe PriceAPIEntity,
    manualDuesWithCurrency :: Maybe PriceAPIEntity,
    blockStateModifier :: Maybe Text,
    isVehicleSupported :: Bool,
    checkIfACWorking :: Bool,
    bankDetails :: Maybe DOVT.BankAccountResp,
    payoutVpa :: Maybe Text,
    payoutVpaStatus :: Maybe DriverInfo.PayoutVpaStatus,
    isPayoutEnabled :: Maybe Bool,
    payoutRewardAmount :: Maybe HighPrecMoney,
    payoutVpaBankAccount :: Maybe Text,
    cancellationRateInWindow :: Maybe Int,
    cancelledRidesCountInWindow :: Maybe Int,
    assignedRidesCountInWindow :: Maybe Int,
    windowSize :: Maybe Int,
    assignedRidesCountDaily :: Maybe Int,
    cancelledRidesCountDaily :: Maybe Int,
    assignedRidesCountWeekly :: Maybe Int,
    cancelledRidesCountWeekly :: Maybe Int,
    isSubscriptionVehicleCategoryChanged :: Bool,
    isOnFreeTrial :: Bool,
    planMandatoryForCategory :: Bool,
    isSubscriptionCityChanged :: Bool,
    freeTrialDays :: Int,
    freeTrialRides :: Int,
    totalRidesTaken :: Maybe Int,
    favCount :: Maybe Int,
    subscriptionEnabledForVehicleCategory :: Bool,
    isSubscriptionEnabledAtCategoryLevel :: Bool,
    isSpecialLocWarrior :: Bool,
    safetyTag :: Maybe DA.Value,
    safetyScore :: Maybe DA.Value,
    overchargingTag :: Maybe DA.Value,
    ridesWithFareIssues :: Maybe DA.Value,
    totalRidesConsideredForFareIssues :: Maybe DA.Value,
    blockedReasonFlag :: Maybe BlockReasonFlag,
    disabledReasonFlag :: Maybe DriverInfo.DisabledReasonFlag,
    softBlockStiers :: Maybe [ServiceTierType],
    softBlockExpiryTime :: Maybe UTCTime,
    softBlockReasonFlag :: Maybe Text,
    -- active behaviour warnings pinned to the profile (WARN with showOnProfile);
    -- text is pre-localized to the driver's language with placeholders filled
    behaviourWarnings :: Maybe [BTT.ProfileWarningInfo],
    -- | Set while the driver runs a session with no driver-side Ride row, so the app can reopen it on launch.
    activeRideType :: Maybe ActiveRideType,
    -- | The feed version the app checks its cached public-transport routes against (Domain.Action.UI.PublicTransport).
    publicTransportVersion :: Maybe Text,
    -- | The feed version the app checks its cached shared-cab routes against.
    onboardingVehicleCategory :: Maybe VehicleCategory,
    subscriptionDown :: Maybe Bool,
    qrUrl :: Maybe Text,
    driverTags :: Maybe DA.Value,
    nyClubConsent :: Maybe Bool,
    cancellationRateSlabConfig :: Maybe Domain.Types.TransporterConfig.CancellationRateSlabConfig,
    enabledAt :: Maybe UTCTime,
    fleetOwnerId :: Maybe Text, -- deprecate later
    operatorId :: Maybe Text, -- deprecate later
    enableCashRide :: Maybe Bool,
    fleetRequest :: Maybe DOVT.FleetInfo,
    tripDistanceMaxThreshold :: Maybe Meters,
    tripDistanceMinThreshold :: Maybe Meters,
    maxPickupRadius :: Maybe Meters,
    isSilentModeEnabled :: Maybe Bool,
    reactVersion :: Maybe Text,
    rideRequestVolume :: Maybe Int,
    isTTSEnabled :: Maybe Bool,
    isHighAccuracyLocationEnabled :: Maybe Bool,
    rideRequestVolumeEnabled :: Maybe Bool,
    nomineeName :: Maybe Text,
    nomineeRelationship :: Maybe Text,
    profilePhotoUploadedAt :: Maybe UTCTime,
    activeFleet :: Maybe DOVT.FleetInfo,
    recentFleetInfo :: Maybe DOVT.FleetInfo,
    hasActiveRc :: Bool,
    onboardingAs :: Maybe DriverInfo.OnboardingAs,
    fleetType :: Maybe DFO.FleetType, -- type of the fleet the driver is linked to (active or pending)
    onboardingType :: Maybe DFO.OnboardingType,
    companyOwnership :: Maybe DFO.CompanyOwnership,
    vehicleImageUploadedAt :: Maybe UTCTime,
    subscriptionCreditBalance :: Maybe HighPrecMoney,
    operatorInfo :: Maybe OperatorInfo,
    fleetOwnerName :: Maybe Text,
    pan :: Maybe Text,
    panAadhaarLinkedFlag :: Maybe Bool,
    gstinApplicableFlag :: Maybe Bool,
    tdsApplicableFlag :: Maybe Bool,
    walletId :: Maybe Text,
    bankAccountNumber :: Maybe Text,
    bankIfsc :: Maybe Text,
    bankVerificationStatus :: Maybe Text,
    upiId :: Maybe Text,
    driverReferralApplied :: Bool,
    fleetReferralApplied :: Bool,
    operatorReferralApplied :: Bool,
    membershipId :: Maybe (Id DStclMembership.StclMembership),
    membershipFeeInfo :: Maybe MembershipFeeInfo,
    createdAt :: UTCTime,
    role :: SP.Role,
    operatorBadgeToken :: Maybe Text,
    nomineeDob :: Maybe Day,
    approved :: Maybe Bool,
    preferredMapProvider :: Maybe DriverInfo.MapProvider,
    mobileNumberRequired :: Bool,
    onNudgeRide :: Bool
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data DriverEntityRes = DriverEntityRes
  { id :: Id Person,
    firstName :: Text,
    middleName :: Maybe Text,
    lastName :: Maybe Text,
    mobileNumber :: Maybe Text,
    mobileCountryCode :: Maybe Text,
    email :: Maybe Text,
    linkedVehicle :: Maybe VehicleAPIEntity,
    rating :: Maybe Centesimal,
    active :: Bool,
    onRide :: Bool,
    enabled :: Bool,
    blocked :: Bool,
    blockExpiryTime :: Maybe UTCTime,
    blockedReasonFlag :: Maybe BlockReasonFlag,
    disabledReasonFlag :: Maybe DriverInfo.DisabledReasonFlag,
    subscribed :: Bool,
    paymentPending :: Bool,
    verified :: Bool,
    registeredAt :: UTCTime,
    language :: Maybe Maps.Language,
    alternateNumber :: Maybe Text,
    canDowngradeToSedan :: Bool,
    canDowngradeToHatchback :: Bool,
    canDowngradeToTaxi :: Bool,
    canSwitchToRental :: Bool,
    canSwitchToInterCity :: Bool,
    canSwitchToIntraCity :: Bool,
    isPetModeEnabled :: Bool,
    payerVpa :: Maybe Text,
    mode :: Maybe DriverInfo.DriverMode,
    autoPayStatus :: Maybe DriverInfo.DriverAutoPayStatus,
    clientVersion :: Maybe Version,
    bundleVersion :: Maybe Version,
    gender :: Maybe SP.Gender,
    mediaUrl :: Maybe Text,
    aadhaarCardPhoto :: Maybe Text,
    freeTrialDaysLeft :: Int,
    maskedDeviceToken :: Maybe Text,
    blockStateModifier :: Maybe Text,
    checkIfACWorking :: Bool,
    isVehicleSupported :: Bool,
    payoutVpa :: Maybe Text,
    payoutVpaStatus :: Maybe DriverInfo.PayoutVpaStatus,
    payoutVpaBankAccount :: Maybe Text,
    isSubscriptionVehicleCategoryChanged :: Bool,
    isOnFreeTrial :: Bool,
    planMandatoryForCategory :: Bool,
    isSubscriptionCityChanged :: Bool,
    freeTrialDays :: Int,
    freeTrialRides :: Int,
    totalRidesTaken :: Maybe Int,
    subscriptionEnabledForVehicleCategory :: Bool,
    isSubscriptionEnabledAtCategoryLevel :: Bool,
    isSpecialLocWarrior :: Bool,
    safetyTag :: Maybe DA.Value,
    safetyScore :: Maybe DA.Value,
    overchargingTag :: Maybe DA.Value,
    ridesWithFareIssues :: Maybe DA.Value,
    totalRidesConsideredForFareIssues :: Maybe DA.Value,
    softBlockStiers :: Maybe [ServiceTierType],
    softBlockExpiryTime :: Maybe UTCTime,
    softBlockReasonFlag :: Maybe Text,
    onboardingVehicleCategory :: Maybe VehicleCategory,
    subscriptionDown :: Maybe Bool,
    qrUrl :: Maybe Text,
    driverTags :: Maybe DA.Value,
    nyClubConsent :: Maybe Bool,
    enabledAt :: Maybe UTCTime,
    tripDistanceMaxThreshold :: Maybe Meters,
    tripDistanceMinThreshold :: Maybe Meters,
    maxPickupRadius :: Maybe Meters,
    isSilentModeEnabled :: Maybe Bool,
    reactVersion :: Maybe Text,
    rideRequestVolume :: Maybe Int,
    isTTSEnabled :: Maybe Bool,
    isHighAccuracyLocationEnabled :: Maybe Bool,
    rideRequestVolumeEnabled :: Maybe Bool,
    nomineeName :: Maybe Text,
    nomineeRelationship :: Maybe Text,
    profilePhotoUploadedAt :: Maybe UTCTime,
    vehicleImageUploadedAt :: Maybe UTCTime,
    subscriptionCreditBalance :: Maybe HighPrecMoney,
    role :: SP.Role,
    operatorBadgeToken :: Maybe Text,
    nomineeDob :: Maybe Day,
    mobileNumberRequired :: Bool
  }
  deriving (Show, Generic, FromJSON, ToJSON, ToSchema)

data UpdateDriverReq = UpdateDriverReq
  { firstName :: Maybe Text,
    middleName :: Maybe Text,
    lastName :: Maybe Text,
    deviceToken :: Maybe FCMRecipientToken,
    language :: Maybe Maps.Language,
    canDowngradeToSedan :: Maybe Bool,
    canDowngradeToHatchback :: Maybe Bool,
    canDowngradeToTaxi :: Maybe Bool,
    canSwitchToRental :: Maybe Bool,
    canSwitchToInterCity :: Maybe Bool,
    canSwitchToIntraCity :: Maybe Bool,
    isPetModeEnabled :: Maybe Bool,
    clientVersion :: Maybe Version,
    bundleVersion :: Maybe Version,
    gender :: Maybe SP.Gender,
    languagesSpoken :: Maybe [Text],
    hometown :: Maybe Text,
    vehicleName :: Maybe Text,
    availableUpiApps :: Maybe Text,
    tripDistanceMaxThreshold :: Maybe Meters,
    tripDistanceMinThreshold :: Maybe Meters,
    maxPickupRadius :: Maybe Meters,
    isSilentModeEnabled :: Maybe Bool,
    rideRequestVolume :: Maybe Int,
    reactVersion :: Maybe Text,
    isTTSEnabled :: Maybe Bool,
    isHighAccuracyLocationEnabled :: Maybe Bool,
    rideRequestVolumeEnabled :: Maybe Bool,
    onboardingAs :: Maybe DriverInfo.OnboardingAs,
    onboardingType :: Maybe DFO.OnboardingType,
    address :: Maybe Text,
    addressDocumentType :: Maybe DriverInfo.AddressDocumentType,
    nomineeName :: Maybe Text,
    nomineeRelationship :: Maybe Text,
    nomineeDob :: Maybe Day,
    addressState :: Maybe Context.IndianState,
    preferredMapProvider :: Maybe DriverInfo.MapProvider,
    enableCashRide :: Maybe Bool
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

newtype ScheduledBookingRes = ScheduledBookingRes
  { bookings :: [ScheduleBooking]
  }
  deriving (Generic, FromJSON, ToJSON, ToSchema)

data ScheduleBooking = ScheduleBooking
  { bookingDetails :: BookingAPIEntity,
    fareDetails :: [DOVT.RateCardItem]
  }
  deriving (Generic, FromJSON, ToJSON, ToSchema)

data BookingAPIEntity = BookingAPIEntity
  { id :: Id DRB.Booking,
    status :: DRB.BookingStatus,
    tripCategory :: DTC.TripCategory,
    specialZoneOtpCode :: Maybe Text,
    disabilityTag :: Maybe Text,
    area :: Maybe SL.Area,
    startTime :: UTCTime,
    fromLocation :: DLoc.Location,
    toLocation :: Maybe DLoc.Location,
    stops :: [DLoc.Location],
    vehicleServiceTier :: DVST.ServiceTierType,
    vehicleServiceTierName :: TranslatedText,
    vehicleServiceTierSeatingCapacity :: Maybe Int,
    vehicleServiceTierAirConditioned :: Maybe Double,
    isAirConditioned :: Maybe Bool,
    estimatedDistance :: Maybe Meters,
    maxEstimatedDistance :: Maybe HighPrecMeters,
    estimatedFare :: HighPrecMoney,
    estimatedFareNet :: Maybe HighPrecMoney,
    taxRates :: Maybe Tax.DriverTaxRates,
    currency :: Currency,
    estimatedDuration :: Maybe Seconds,
    fareParams :: FareParameters,
    tollNames :: Maybe [Text],
    billingCategory :: SLT.BillingCategory,
    createdAt :: UTCTime,
    updatedAt :: UTCTime,
    stopLocationId :: Maybe (Id DLoc.Location),
    roundTrip :: Maybe Bool,
    returnTime :: Maybe UTCTime,
    distanceToPickup :: Maybe Meters,
    isScheduled :: Bool,
    coinsRewardedOnGoldTierRide :: Maybe Int,
    isInsured :: Maybe Bool,
    insuredAmount :: Maybe Text,
    paymentInstrument :: Maybe DMPM.PaymentInstrument,
    numberOfPassengers :: Maybe Int,
    numberOfCheckInBags :: Maybe Int,
    numberOfCabinBags :: Maybe Int
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data UpdateProfileInfoPoints = UpdateProfileInfoPoints
  { isAdvancedBookingEnabled :: Maybe Bool,
    isInteroperable :: Maybe Bool,
    isCategoryLevelSubscriptionEnabled :: Maybe Bool
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema, Show)

-- data Stop = Stop
--   { location :: DLoc.Location,
--     stopInfo :: Maybe DSI.StopInformation
--   }
--   deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

validateUpdateDriverReq :: Validate UpdateDriverReq
validateUpdateDriverReq UpdateDriverReq {..} =
  sequenceA_
    [ validateField "firstName" firstName $ InMaybe $ MinLength 3 `And` P.name,
      validateField "middleName" middleName $ InMaybe P.middleName,
      validateField "lastName" lastName $ InMaybe $ NotEmpty `And` P.name
    ]

validateUpdateDriverReqWithLooseCheck :: Validate UpdateDriverReq
validateUpdateDriverReqWithLooseCheck UpdateDriverReq {..} =
  sequenceA_
    [ validateField "firstName" firstName $ InMaybe $ NotEmpty `And` P.nameWithSymbols,
      validateField "middleName" middleName $ InMaybe P.nameWithSymbols,
      validateField "lastName" lastName $ InMaybe $ NotEmpty `And` P.nameWithSymbols
    ]

type UpdateDriverRes = DriverInformationRes

newtype GetNearbySearchRequestsRes = GetNearbySearchRequestsRes
  { searchRequestsForDriver :: [USRD.SearchRequestForDriverAPIEntity]
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data DriverOfferReq = DriverOfferReq
  { offeredFare :: Maybe Money,
    offeredFareWithCurrency :: Maybe PriceAPIEntity,
    searchRequestId :: Id DST.SearchTry
  }
  deriving stock (Generic)
  deriving anyclass (FromJSON, ToJSON, ToSchema)

data DriverRespondReq = DriverRespondReq
  { offeredFare :: Maybe Money,
    offeredFareWithCurrency :: Maybe PriceAPIEntity,
    searchRequestId :: Maybe (Id DST.SearchTry), -- TODO: Deprecated, to be removed
    searchTryId :: Maybe (Id DST.SearchTry),
    response :: SearchRequestForDriverResponse,
    notificationSource :: Maybe NotificationSource,
    renderedAt :: Maybe UTCTime,
    respondedAt :: Maybe UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (FromJSON, ToJSON, ToSchema)

data DriverRespondRes = DriverRespondRes
  { -- | Always "Success": keeps the wire shape a superset of the legacy APISuccess
    -- response ({"result":"Success"}), so older app builds keep parsing it.
    result :: Text,
    -- | Present only when this call itself created the ride (one-shot assignment);
    -- exactly the /driver/ride/{rideId} payload. Nothing whenever the ride is
    -- created later in the Beckn select/confirm relay.
    ride :: Maybe RideCommon.DriverRideRes
  }
  deriving stock (Generic)
  deriving anyclass (FromJSON, ToJSON, ToSchema)

data DriverStatsRes = DriverStatsRes
  { totalRidesOfDay :: Int,
    totalEarningsOfDay :: Money,
    totalEarningsOfDayPerKm :: Money,
    bonusEarning :: Money,
    totalEarningsOfDayWithCurrency :: PriceAPIEntity,
    totalEarningsOfDayPerKmWithCurrency :: PriceAPIEntity,
    bonusEarningWithCurrency :: PriceAPIEntity,
    coinBalance :: Int,
    totalValidRidesOfDay :: Int,
    tipsEarning :: PriceAPIEntity,
    todayOnlineDuration :: Minutes
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data DriverPhotoUploadReq = DriverPhotoUploadReq
  { image :: Text,
    fileType :: S3.FileType,
    reqContentType :: Text,
    brisqueFeatures :: [Double],
    imageType :: Maybe ImageType,
    rcNo :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

data ImageType = ProfilePhoto | QrImage | VehiclePhoto
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema, Eq)

data DriverAlternateNumberReq = DriverAlternateNumberReq
  { mobileCountryCode :: Text,
    alternateNumber :: Text
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

newtype DriverAlternateNumberOtpReq = DriverAlternateNumberOtpReq
  { otp :: Text
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data ResendAuth = ResendAuth
  { auth :: Text,
    attemptsLeft :: Int
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

newtype DriverAlternateNumberRes = DriverAlternateNumberRes
  { attempts :: Int
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data DriverPaymentHistoryResp = DriverPaymentHistoryResp
  { date :: Day, -- window start day
    driverFeeId :: Id DDF.DriverFee,
    invoiceId :: Id INV.Invoice,
    status :: DDF.DriverFeeStatus,
    totalRides :: Int,
    totalEarnings :: Money,
    charges :: Money,
    totalEarningsWithCurrency :: PriceAPIEntity,
    chargesWithCurrency :: PriceAPIEntity,
    chargesBreakup :: [DriverPaymentBreakup],
    txnInfo :: [DriverTxnInfo]
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data DriverPaymentBreakup = DriverPaymentBreakup
  { component :: Text,
    amount :: HighPrecMoney,
    amountWithCurrency :: PriceAPIEntity
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data DriverTxnInfo = DriverTxnInfo
  { id :: Id PaymentTransaction,
    status :: TransactionStatus
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data AddHomeLocationReq = AddHomeLocationReq
  { position :: LatLong,
    address :: Text,
    tag :: Text
  }
  deriving (Generic, FromJSON, ToJSON, ToSchema)

type UpdateHomeLocationReq = AddHomeLocationReq

newtype GetHomeLocationsRes = GetHomeLocationsRes
  { locations :: [DDHL.DriverHomeLocationAPIEntity]
  }
  deriving (Generic, FromJSON, ToJSON, ToSchema)

data MetaDataReq = MetaDataReq
  { device :: Maybe Text,
    deviceOS :: Maybe Text,
    deviceDateTime :: Maybe UTCTime,
    appPermissions :: Maybe Text
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data ClearDuesRes = ClearDuesRes
  { orderId :: Id DOrder.PaymentOrder,
    orderResp :: Payment.CreateOrderResp
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data GetCityReq = GetCityReq
  { lat :: Double,
    lon :: Double,
    merchantId :: Maybe (Id DM.Merchant)
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data GetConsentReq = GetConsentReq
  { consent :: Bool
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data GetCityResp = GetCityResp
  { city :: Maybe Text,
    state :: Maybe Context.IndianState,
    language :: Maybe Maps.Language,
    location :: LatLong,
    status :: APISuccess
  }
  deriving (Generic, ToJSON, FromJSON, ToSchema)

data ClearManualSelectedDues = ClearManualSelectedDues
  { driverFeeIds :: [Id DDF.DriverFee]
  }
  deriving (Generic, ToJSON, ToSchema, FromJSON, Show, Ord, Eq)

getInformationV2 ::
  ( OnboardingFlow m r,
    BeamFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    Redis.HedisFlow m r,
    HasField "s3Env" r (S3.S3Env m),
    HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
    HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
    HasField "cloudType" r (Maybe CloudType),
    Redis.HedisLTSFlowEnv r,
    Finance.HasActorInfo m r
  ) =>
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  Maybe Text ->
  Maybe Plan.ServiceNames ->
  Maybe Bool ->
  UpdateProfileInfoPoints ->
  m DriverInformationRes
getInformationV2 (personId, merchantId, merchantOpCityId) mbClientId mbServiceName mbFleetInfo req = do
  driverInfo <- QDriverInformation.findById personId >>= fromMaybeM DriverInfoNotFound
  whenJust req.isAdvancedBookingEnabled $ \isAdvancedBookingEnabled ->
    unless (driverInfo.forwardBatchingEnabled == isAdvancedBookingEnabled) $
      QDriverInformation.updateForwardBatchingEnabled isAdvancedBookingEnabled personId
  whenJust req.isInteroperable $ \isInteroperable ->
    unless (driverInfo.isInteroperable == isInteroperable) $
      QDriverInformation.updateIsInteroperable isInteroperable personId
  whenJust req.isCategoryLevelSubscriptionEnabled $ \isCategoryLevelSubscriptionEnabled ->
    QDriverPlan.updateIsSubscriptionEnabledAtCategoryLevel personId YATRI_SUBSCRIPTION isCategoryLevelSubscriptionEnabled
  getInformation (personId, merchantId, merchantOpCityId) mbClientId mbServiceName (Just driverInfo) mbFleetInfo

getInformation ::
  ( OnboardingFlow m r,
    BeamFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    HasField "s3Env" r (S3.S3Env m),
    HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
    HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
    HasField "cloudType" r (Maybe CloudType),
    Redis.HedisLTSFlowEnv r,
    Finance.HasActorInfo m r
  ) =>
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  Maybe Text ->
  Maybe Plan.ServiceNames ->
  Maybe DriverInformation ->
  Maybe Bool ->
  m DriverInformationRes
getInformation (personId, merchantId, merchantOpCityId) mbClientId mbServiceName mbDriverInfo mbFleetInfo = do
  let driverId = cast personId
      serviceName = fromMaybe Plan.YATRI_SUBSCRIPTION mbServiceName
  person <- runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  when (isNothing person.clientId && isJust mbClientId) $ QPerson.updateClientId mbClientId person.id
  cloudType <- asks (.cloudType)
  when (person.cloudType /= cloudType) $ QPerson.updateCloudType cloudType person.id
  driverStats <- runInReplica $ QDriverStats.findById driverId >>= fromMaybeM DriverInfoNotFound
  driverInfo <- maybe (QDriverInformation.findById driverId >>= fromMaybeM DriverInfoNotFound) return mbDriverInfo
  when (driverInfo.onboardingAs == Just DriverInfo.FLEET_DRIVER) $ do
    mbTransporterConfigForFlags <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
    when (maybe False (\tc -> tc.unifiedOnboardingFlagsRecompute == Just True) mbTransporterConfigForFlags) $
      fork "refreshOnboardingFlags:getInformation" . void $
        SStatus.runRefreshOnboardingFlagsDriver (Just person) mbTransporterConfigForFlags personId
  driverReferralCode <- QDR.findById (cast driverId)
  operatorReferral <- case driverInfo.referredByOperatorId of
    Just opId -> QDR.findById (cast (Id opId))
    Nothing -> pure Nothing
  merchant <-
    CQM.findById merchantId
      >>= fromMaybeM (MerchantNotFound merchantId.getId)
  mbIdentity <- QDII.findByDriverId person.id
  (driverEntity, lockView) <- buildDriverEntityRes (person, driverInfo, driverStats, merchantOpCityId, DIInfo.getIdentityInfo mbIdentity driverInfo) merchant serviceName
  dues <- QDF.findAllFeeByTypeServiceStatusAndDriver serviceName driverId [DDF.RECURRING_INVOICE, DDF.RECURRING_EXECUTION_INVOICE] [DDF.PAYMENT_PENDING, DDF.PAYMENT_OVERDUE]
  let currentDues = sum $ map (\dueInvoice -> SLDriverFee.roundToHalf dueInvoice.currency (dueInvoice.govtCharges + dueInvoice.platformFee.fee + dueInvoice.platformFee.cgst + dueInvoice.platformFee.sgst)) dues
  let manualDues = sum $ map (\dueInvoice -> SLDriverFee.roundToHalf dueInvoice.currency (dueInvoice.govtCharges + dueInvoice.platformFee.fee + dueInvoice.platformFee.cgst + dueInvoice.platformFee.sgst)) $ filter (\due -> due.status == DDF.PAYMENT_OVERDUE) dues
  logDebug $ "alternateNumber-" <> show driverEntity.alternateNumber
  allFdas <- QFDA.findAllByDriverIdWithStatus driverId
  let activeFda = find (.isActive) allFdas
      inactiveFda = find (not . (.isActive)) allFdas
  doa <- QDOA.findByDriverId driverId True
  driverGoHomeInfo <- CQDGR.getDriverGoHomeRequestInfo driverId merchantOpCityId Nothing
  makeDriverInformationRes merchantOpCityId lockView driverEntity driverInfo merchant driverReferralCode driverStats driverGoHomeInfo person.driverTag (Just currentDues) (Just manualDues) operatorReferral ((.operatorId) <$> doa) inactiveFda activeFda mbFleetInfo

checkPrepaidGoOnlineEligibility ::
  (MonadFlow m, BeamFlow m r, CacheFlow m r, EsqDBFlow m r) =>
  Id SP.Person ->
  TransporterConfig ->
  DSP.SubscriptionOwnerType ->
  Text ->
  Maybe DVC.VehicleCategory ->
  m ()
checkPrepaidGoOnlineEligibility personId transporterConfig ownerType ownerId mbCurrentVehicleCategory = do
  let isolationEnabled = fromMaybe False transporterConfig.subscriptionConfig.vehicleCategoryScopedPrepaidEnabled
      mbVehicleCategory = if isolationEnabled then mbCurrentVehicleCategory else Nothing
      counterparty = case ownerType of
        DSP.FLEET_OWNER -> counterpartyFleetOwner
        DSP.DRIVER -> counterpartyDriver
      -- Minimum-balance threshold, mirroring the ride-accept check in initializeRide.
      prepaidThreshold =
        fromMaybe 0 $ case ownerType of
          DSP.FLEET_OWNER -> transporterConfig.subscriptionConfig.fleetPrepaidSubscriptionThreshold
          DSP.DRIVER -> transporterConfig.subscriptionConfig.prepaidSubscriptionThreshold
  mbActivePurchase <- QSPE.findLatestActiveByOwnerAndServiceName (\_ -> pure ()) ownerId ownerType Plan.PREPAID_SUBSCRIPTION mbVehicleCategory
  availableBalance <- fromMaybe 0 <$> getPrepaidAvailableBalanceByOwner counterparty ownerId mbVehicleCategory
  logInfo $
    "checkPrepaidGoOnlineEligibility driverId=" <> personId.getId
      <> " vehicleCategory="
      <> show mbVehicleCategory
      <> " hasActivePlan="
      <> show (isJust mbActivePurchase)
      <> " availableBalance="
      <> show availableBalance
      <> " threshold="
      <> show prepaidThreshold
  when (isNothing mbActivePurchase || availableBalance <= prepaidThreshold) $
    throwError (NoActivePrepaidPlan personId.getId)

setActivity ::
  ( BeamFlow m r,
    OnboardingFlow m r,
    Forkable m,
    CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
    HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
    Redis.HedisLTSFlowEnv r,
    Finance.HasActorInfo m r,
    HasKafkaProducer r
  ) =>
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  Bool ->
  Maybe DriverInfo.DriverMode ->
  m APISuccess.APISuccess
setActivity (personId, merchantId, merchantOpCityId) isActive mode = do
  isLocked <- withLockDriverIdForSetActivity personId
  unless isLocked $ throwError $ DriverActivityUpdateInProgress personId.getId
  finally
    ( do
        person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
        let driverId = cast personId
        driverInfo <- QDriverInformation.findById driverId >>= fromMaybeM DriverInfoNotFound
        transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
        let isGoingOnline = isActive || (isJust mode && (mode == Just DriverInfo.SILENT || mode == Just DriverInfo.ONLINE))
        when isGoingOnline $ do
          when (PolicyDoc.isGoOnlineBlockerActive transporterConfig) $ do
            blockingDocs <- PolicyDoc.findBlockingUnacceptedPolicies person
            unless (null blockingDocs) $
              throwError $ UnacceptedMandatoryPolicies (map (.policyType) blockingDocs)
          merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
          mbVehicle <- QVehicle.findById personId
          mbFinanceFleetOwnerId <- QFDA.findFinanceFleetOwnerIdByDriverId driverId
          let (ownerType, ownerId) = case mbFinanceFleetOwnerId of
                Just fleetOwnerId -> (DSP.FLEET_OWNER, fleetOwnerId)
                Nothing -> (DSP.DRIVER, personId.getId)
          let isPrepaidEnabled = fromMaybe False merchant.prepaidSubscriptionAndWalletEnabled
              isPrepaidDriver =
                isPrepaidDriverWithCatalogueFallback
                  isPrepaidEnabled
                  mbFinanceFleetOwnerId
                  driverInfo.rideBillingModel
                  driverInfo.servicesEnabledForSubscription
          fleetPays <- isFleetWalletSubscriptionCity transporterConfig
          mbPayingFleetOwnerId <- case mbFinanceFleetOwnerId of
            Just fleetOwnerId | fleetPays -> do
              fleetOwnerInfo <- QFOI.findByPrimaryKey (Id fleetOwnerId)
              pure $ if maybe True (.isEligibleForSubscription) fleetOwnerInfo then Just (Id fleetOwnerId) else Nothing
            _ -> pure Nothing
          if isPrepaidDriver
            then checkPrepaidGoOnlineEligibility personId transporterConfig ownerType ownerId (mbVehicle >>= (.category))
            else case mbPayingFleetOwnerId of
              Just fleetOwnerId -> do
                mbFleetPlan <- QDriverPlan.findByDriverIdWithServiceName fleetOwnerId Plan.YATRI_SUBSCRIPTION
                when (isNothing mbFleetPlan) $ throwError (FleetPlanNotSelected fleetOwnerId.getId)
              Nothing -> do
                DriverSpecificSubscriptionData {..} <- getDriverSpecificSubscriptionDataWithSubsConfig (personId, merchantId, merchantOpCityId) transporterConfig driverInfo mbVehicle Plan.YATRI_SUBSCRIPTION
                let commonSubscriptionChecks = not isOnFreeTrial && not transporterConfig.allowDefaultPlanAllocation
                (planBasedChecks, changeBasedChecks) <- do
                  if isSubscriptionEnabledAtCategoryLevel
                    then do
                      let planBasedChecks' = planMandatoryForCategory && isNothing autoPayStatus && commonSubscriptionChecks && isEnabledForCategory
                      let isSubscriptionEnabledAtCategoryLevelUI = (mbDriverPlan >>= (.isCategoryLevelSubscriptionEnabled)) == Just True
                      let changeBasedChecks' = (isSubscriptionVehicleCategoryChanged || isSubscriptionCityChanged) && commonSubscriptionChecks && isEnabledForCategory && isSubscriptionEnabledAtCategoryLevelUI
                      pure (planBasedChecks', changeBasedChecks')
                    else do
                      let isEnableForVariant = maybe False (`elem` transporterConfig.variantsToEnableForSubscription) (mbVehicle <&> (.variant))
                      let planBasedChecks' = transporterConfig.isPlanMandatory && isNothing autoPayStatus && commonSubscriptionChecks && isEnableForVariant
                      pure (planBasedChecks', False)
                let isVehicleVariantDisabledForSubscription = maybe False (`elem` fromMaybe [] vehicleVariantsDisabledForSubscription) (mbVehicle <&> (.variant))
                when ((planBasedChecks || changeBasedChecks) && not isVehicleVariantDisabledForSubscription) $ throwError (NoPlanSelected personId.getId)
                when (isSubscriptionVehicleCategoryChanged && not isOnFreeTrial && not isVehicleVariantDisabledForSubscription) $ throwError (NoPlanSelected personId.getId)
          when merchant.onlinePayment $ do
            driverBankAccount <-
              case mbFinanceFleetOwnerId of
                Just fleetOwnerId -> QDBA.findByPrimaryKey (Id @SP.Person fleetOwnerId) >>= fromMaybeM (DriverBankAccountNotFound driverId.getId)
                Nothing -> QDBA.findByPrimaryKey driverId >>= fromMaybeM (DriverBankAccountNotFound driverId.getId)
            unless driverBankAccount.chargesEnabled $ throwError (DriverChargesDisabled driverId.getId)
          unless (driverInfo.enabled) $ throwError DriverAccountDisabled
          unless isPrepaidDriver $
            unless (driverInfo.subscribed || transporterConfig.openMarketUnBlocked) $ throwError DriverUnsubscribed
          unless isPrepaidDriver $
            WalletFloor.checkWalletGoOnlineEligibility transporterConfig person (mbVehicle <&> (.variant)) mbPayingFleetOwnerId
          unless (isJust mbVehicle) $
            throwError $ InvalidRequest "Cannot go online: no active vehicle linked"
          when isPrepaidEnabled $ do
            whenJust mbFinanceFleetOwnerId $ \fleetOwnerId -> do
              fleetOwnerInfo <- QFOI.findByPrimaryKey (Id fleetOwnerId) >>= fromMaybeM (PersonNotFound fleetOwnerId)
              unless fleetOwnerInfo.enabled $
                throwError $ InvalidRequest "Cannot go online: fleet is not enabled"
          when driverInfo.blocked $ unblockIfBlockExpired driverId merchantId merchantOpCityId driverInfo
          clearExpiredSoftBlockInBackground driverId driverInfo
          when (driverInfo.onboardingAs == Just DriverInfo.FLEET_DRIVER) $
            fork "setActivity:resetOnboardingAs" $
              SOnboardingComms.resetOnboardingAsIfNoFleet transporterConfig personId
        when (driverInfo.active /= isActive || driverInfo.mode /= mode) $ do
          let newFlowStatus = DDriverMode.getDriverFlowStatus (mode <|> Just DriverInfo.OFFLINE) isActive
          -- Track offline timestamp when driver goes offline
          if mode == Just DriverInfo.OFFLINE && driverInfo.mode /= Just DriverInfo.OFFLINE
            then do
              now <- getCurrentTime
              logInfo $ "Driver going OFFLINE at: " <> show now <> " for driverId: " <> show driverId
              DDriverMode.updateDriverModeAndFlowStatus driverId transporterConfig isActive (mode <|> Just DriverInfo.OFFLINE) newFlowStatus driverInfo Nothing (Just now)
            else DDriverMode.updateDriverModeAndFlowStatus driverId transporterConfig isActive (mode <|> Just DriverInfo.OFFLINE) newFlowStatus driverInfo Nothing Nothing
        when (isActive && not driverInfo.active) $
          fork "FleetEngine:notifyDriverOnline" $
            FleetEngine.notifyDriverOnline merchantOpCityId personId
        when isGoingOnline $
          fork "setActivity:rebuildDriverPoolDataIfStale" $
            DPDBuilder.rebuildDriverPoolDataIfStale driverId
        pure APISuccess.Success
    )
    ( do
        Redis.unlockRedis (buildSetActivityLockKey personId)
    )
  where
    withLockDriverIdForSetActivity driverId' = do
      isLockSuccessful <- Redis.tryLockRedis (buildSetActivityLockKey driverId') setActivityLockTtl
      return isLockSuccessful

    buildSetActivityLockKey :: Id SP.Person -> Text
    buildSetActivityLockKey driverId' = "Driver:SetActivity:" <> show driverId'

-- | setActivity's own lock (no wait, not renewed): a second tap while it's held gets
-- "update in progress".
setActivityLockTtl :: Redis.ExpirationTime
setActivityLockTtl = 10

-- | How long go-online waits for the driver's block lock before unblocking without it. Must stay
-- below 'setActivityLockTtl' with margin, or an offline tap could get in while this request still
-- waits and then be overwritten by its stale go-online.
setActivityBlockLockMaxWait :: NominalDiffTime
setActivityBlockLockMaxWait = 8

-- | Go-online check for a hard block. Block end passed in this unlocked read: re-check under the
-- driver's block lock and unblock (or refuse with a block that arrived meanwhile); otherwise refuse.
unblockIfBlockExpired ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) =>
  Id SP.Driver ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  DriverInfo.DriverInformation ->
  m ()
unblockIfBlockExpired driverId merchantId merchantOpCityId driverInfo =
  case driverInfo.blockExpiryTime of
    Just expiryTime -> do
      now <- getCurrentTime
      if now > expiryTime
        then do
          -- The end has passed in this unlocked read: re-check and unblock under the driver's
          -- block lock, so a block written since this read is never lifted. Only this path takes
          -- the lock; a normal go-online doesn't.
          logInfo $ "setActivity: block end passed for driver " <> driverId.getId <> " (end=" <> show expiryTime <> "), re-checking under the block lock"
          mbLaterBlock <- QDriverInformation.withDriverBlockLockMaxWait setActivityBlockLockMaxWait driverId $ do
            mbFreshInfo <- QDriverInformation.findById driverId
            nowLocked <- getCurrentTime
            case mbFreshInfo of
              Just freshInfo
                | freshInfo.blocked && maybe False (nowLocked >) freshInfo.blockExpiryTime -> do
                  void $
                    SFlags.markBlockFlags (cast driverId) $
                      SFlags.Unblock
                        SFlags.SimplePayload
                          { SFlags.spModifier = Just "AUTOMATICALLY_UNBLOCKED",
                            SFlags.spMerchantId = merchantId,
                            SFlags.spMerchantOperatingCityId = merchantOpCityId,
                            SFlags.spBlockedBy = DTDBT.Application
                          }
                  pure Nothing
                | freshInfo.blocked -> pure (Just freshInfo)
              _ -> pure Nothing
          -- A later or permanent block arrived meanwhile: the error shows that block, not the old one.
          whenJust mbLaterBlock $ \freshInfo ->
            throwError $ DriverAccountBlocked (mkBlockErrorPayload freshInfo.blockExpiryTime freshInfo.blockReasonFlag freshInfo.blockedReason)
        else throwError $ DriverAccountBlocked (mkBlockErrorPayload driverInfo.blockExpiryTime driverInfo.blockReasonFlag driverInfo.blockedReason)
    Nothing -> throwError $ DriverAccountBlocked (mkBlockErrorPayload driverInfo.blockExpiryTime driverInfo.blockReasonFlag driverInfo.blockedReason)

-- | Go-online clear of an expired soft block, in a fork (see the comment inside).
clearExpiredSoftBlockInBackground ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) =>
  Id SP.Driver ->
  DriverInfo.DriverInformation ->
  m ()
clearExpiredSoftBlockInBackground driverId driverInfo = do
  -- Soft-block backstop, like the hard read-time unblock above: a soft block whose end time has
  -- passed but is still set (its unblock job was lost or never scheduled) is cleared on go-online.
  -- Go-online doesn't depend on it, so it runs in a fork: a failed or slow clear never fails or
  -- slows going online, and is retried on the next go-online.
  nowForSoftBlock <- getCurrentTime
  when (QDriverInformation.hasSoftBlockTiers driverInfo.softBlockStiers && maybe False (<= nowForSoftBlock) driverInfo.softBlockExpiryTime) $
    fork "setActivity:clearExpiredSoftBlock" $ do
      result <- withTryCatch "setActivity:clearExpiredSoftBlock" $
        QDriverInformation.withDriverBlockLock driverId $ do
          mbFreshInfo <- QDriverInformation.findById driverId
          nowLocked <- getCurrentTime
          case mbFreshInfo of
            Just freshInfo
              | QDriverInformation.hasSoftBlockTiers freshInfo.softBlockStiers && maybe False (<= nowLocked) freshInfo.softBlockExpiryTime -> do
                logInfo $ "setActivity: clearing expired soft block for driver " <> driverId.getId <> " (end=" <> show freshInfo.softBlockExpiryTime <> ")"
                QDriverInformation.clearSoftBlock (cast driverId)
            _ -> logInfo $ "setActivity: expired soft block for driver " <> driverId.getId <> " was already replaced or cleared, left as is"
      case result of
        Right () -> pure ()
        Left err -> logError $ "setActivity: clearing the expired soft block failed for driver " <> driverId.getId <> " (retried on the next go-online): " <> show err

activateGoHomeFeature :: (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> Id DDHL.DriverHomeLocation -> LatLong -> Flow APISuccess.APISuccess
activateGoHomeFeature (driverId, merchantId, merchantOpCityId) driverHomeLocationId driverLocation = do
  isLocked <- withLockDriverId driverId
  if isLocked
    then do
      finally
        ( do
            merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
            goHomeConfig <- getConfig (GoHomeConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (InvalidRequest $ "GoHome Config not found for MerchantOperatingCity: " <> merchantOpCityId.getId)
            unless (goHomeConfig.enableGoHome) $ throwError GoHomeFeaturePermanentlyDisabled
            driverInfo <- QDriverInformation.findById driverId >>= fromMaybeM DriverInfoNotFound
            unless driverInfo.enabled $ throwError DriverAccountDisabled
            when (driverInfo.blocked) $ throwError $ DriverAccountBlocked (mkBlockErrorPayload driverInfo.blockExpiryTime driverInfo.blockReasonFlag driverInfo.blockedReason)
            let currPos = LatLong {lat = driverLocation.lat, lon = driverLocation.lon}
            driverHomeLocation <- QDHL.findById driverHomeLocationId >>= fromMaybeM (DriverHomeLocationDoesNotExist driverHomeLocationId.getId)
            when (driverHomeLocation.driverId /= driverId) $ throwError DriverHomeLocationDoesNotBelongToDriver
            let homePos = LatLong {lat = driverHomeLocation.lat, lon = driverHomeLocation.lon}
            unlessM (isHomeLocationInBlockedSpecialLocation (fromMaybe [] goHomeConfig.blockedHomeSpecialLocationIds) homePos) $ do
              unless (distanceBetweenInMeters homePos currPos > fromIntegral goHomeConfig.destRadiusMeters) $ throwError DriverCloseToHomeLocation
              dghInfo <- CQDGR.getDriverGoHomeRequestInfo driverId merchantOpCityId (Just goHomeConfig)
              unless (dghInfo.cnt > 0) $ throwError DriverGoHomeRequestDailyUsageLimitReached
              unlessM (checkIfGoToInDifferentGeometry merchant driverLocation homePos) $ throwError CannotEnableGoHomeForDifferentCity
              whenM (fmap ((dghInfo.status == Just DDGR.ACTIVE) ||) (isJust <$> QDGR.findActive driverId)) $ throwError DriverGoHomeRequestAlreadyActive
              activateDriverGoHomeRequest merchantId merchantOpCityId driverId driverHomeLocation goHomeConfig dghInfo
            pure ()
        )
        ( do
            Redis.unlockRedis (buildActivateGoHomeKey driverId)
        )
    else throwError GoHomeRequestInProgress
  pure APISuccess.Success
  where
    checkIfGoToInDifferentGeometry :: DM.Merchant -> LatLong -> LatLong -> Flow Bool
    checkIfGoToInDifferentGeometry merchant driverLoc = uncurry (liftM2 (\dl hl -> dl == hl && dl /= Context.City "AnyCity" && hl /= Context.City "AnyCity")) . DTE.both ((((.city) . (.nearestOperatingCity)) <$>) . runInReplica . getNearestOperatingAndSourceCity merchant) . (driverLoc,)

    withLockDriverId driverId' = do
      isLockSuccussful <- Redis.tryLockRedis (buildActivateGoHomeKey driverId') 30
      return isLockSuccussful

    buildActivateGoHomeKey :: Id SP.Person -> Text
    buildActivateGoHomeKey driverId' = "Driver:GoHome:Activate:" <> show driverId'

deactivateGoHomeFeature :: (CacheFlow m r, EsqDBFlow m r, Redis.HedisLTSFlowEnv r) => (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> m APISuccess.APISuccess
deactivateGoHomeFeature (personId, _, merchantOpCityId) = do
  goHomeConfig <- getConfig (GoHomeConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (InvalidRequest $ "GoHome Config not found for MerchantOperatingCity: " <> merchantOpCityId.getId)
  unless (goHomeConfig.enableGoHome) $ throwError GoHomeFeaturePermanentlyDisabled
  let driverId = cast personId
  driverInfo <- QDriverInformation.findById driverId >>= fromMaybeM DriverInfoNotFound
  unless driverInfo.enabled $ throwError DriverAccountDisabled
  when (driverInfo.blocked) $ throwError $ DriverAccountBlocked (mkBlockErrorPayload driverInfo.blockExpiryTime driverInfo.blockReasonFlag driverInfo.blockedReason)
  ghInfo <- getDriverGoHomeRequestInfo driverId merchantOpCityId (Just goHomeConfig)
  ghrId <- fromMaybeM DriverGoHomeRequestNotPresent ghInfo.driverGoHomeRequestId
  currentRide <- Ride.findNewOrInProgressRideByGHRId ghrId
  when (isJust currentRide) $ throwError $ DriverGoHomeRequestRideInProgress
  succRide <- Ride.findCompletedRideByGHRId ghrId
  if isJust succRide
    then CQDGR.deactivateDriverGoHomeRequest merchantOpCityId driverId DDGR.SUCCESS ghInfo (Just False)
    else CQDGR.deactivateDriverGoHomeRequest merchantOpCityId driverId DDGR.FAILED ghInfo Nothing
  pure APISuccess.Success

addHomeLocation :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r) => (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> AddHomeLocationReq -> m APISuccess.APISuccess
addHomeLocation (driverId, merchantId, merchantOpCityId) req = do
  cfg <- getConfig (GoHomeConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (InvalidRequest $ "GoHome Config not found for MerchantOperatingCity: " <> merchantOpCityId.getId)
  unless (cfg.enableGoHome) $ throwError GoHomeFeaturePermanentlyDisabled
  driverInfo <- QDriverInformation.findById driverId >>= fromMaybeM DriverInfoNotFound
  unless driverInfo.enabled $ throwError DriverAccountDisabled
  when (driverInfo.blocked) $ throwError $ DriverAccountBlocked (mkBlockErrorPayload driverInfo.blockExpiryTime driverInfo.blockReasonFlag driverInfo.blockedReason)
  merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  unlessM (rideServiceable merchant.geofencingConfig QGeometry.someGeometriesContain req.position Nothing) $ throwError DriverHomeLocationOutsideServiceArea
  -- Silently skip persisting a home location that falls inside a blocked special location (e.g. airports).
  unlessM (isHomeLocationInBlockedSpecialLocation (fromMaybe [] cfg.blockedHomeSpecialLocationIds) req.position) $ do
    oldHomeLocations <- QDHL.findAllByDriverId driverId
    unless (length oldHomeLocations < cfg.numHomeLocations) $ throwError DriverHomeLocationLimitReached
    when (any (\homeLocation -> highPrecMetersToMeters (distanceBetweenInMeters req.position (LatLong {lat = homeLocation.lat, lon = homeLocation.lon})) <= cfg.newLocAllowedRadius) oldHomeLocations) $ throwError NewLocationTooCloseToPreviousHomeLocation
    QDHL.create =<< buildDriverHomeLocation driverId req
  pure APISuccess.Success

buildDriverHomeLocation :: (CacheFlow m r, EsqDBFlow m r) => Id SP.Person -> AddHomeLocationReq -> m DDHL.DriverHomeLocation
buildDriverHomeLocation driverId req = do
  id <- generateGUID
  now <- getCurrentTime
  return $
    DDHL.DriverHomeLocation
      { lat = req.position.lat,
        lon = req.position.lon,
        address = req.address,
        tag = req.tag,
        updatedAt = now,
        createdAt = now,
        ..
      }

-- | True when @position@ falls inside an enabled special location whose id is in
-- @blockedIds@ (per-city @go_home_config.blockedHomeSpecialLocationIds@). Skips the
-- geometry lookup entirely when nothing is configured, so it is a no-op by default.
isHomeLocationInBlockedSpecialLocation :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r) => [Text] -> LatLong -> m Bool
isHomeLocationInBlockedSpecialLocation blockedIds position
  | null blockedIds = pure False
  | otherwise = do
    mbSpecialLoc <- QSpecialLocation.findSpecialLocationByLatLong' position
    pure $ maybe False (\specialLoc -> specialLoc.id.getId `elem` blockedIds) mbSpecialLoc

updateHomeLocation :: (CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, Redis.HedisLTSFlowEnv r) => (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> Id DDHL.DriverHomeLocation -> UpdateHomeLocationReq -> m APISuccess.APISuccess
updateHomeLocation (driverId, merchantId, merchantOpCityId) homeLocationId req = do
  goHomeConfig <- getConfig (GoHomeConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (InvalidRequest $ "GoHome Config not found for MerchantOperatingCity: " <> merchantOpCityId.getId)
  unless (goHomeConfig.enableGoHome) $ throwError GoHomeFeaturePermanentlyDisabled
  driverInfo <- QDriverInformation.findById driverId >>= fromMaybeM DriverInfoNotFound
  unless driverInfo.enabled $ throwError DriverAccountDisabled
  unless (not driverInfo.blocked) $ throwError $ DriverAccountBlocked (mkBlockErrorPayload driverInfo.blockExpiryTime driverInfo.blockReasonFlag driverInfo.blockedReason)
  dghInfo <- CQDGR.getDriverGoHomeRequestInfo driverId merchantOpCityId (Just goHomeConfig)
  when (dghInfo.status == Just DDGR.ACTIVE) $ throwError DriverHomeLocationUpdateWhileActiveError
  merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
  unlessM (rideServiceable merchant.geofencingConfig QGeometry.someGeometriesContain req.position Nothing) $ throwError DriverHomeLocationOutsideServiceArea
  -- Silently skip updating to a home location that falls inside a blocked special location (e.g. airports).
  unlessM (isHomeLocationInBlockedSpecialLocation (fromMaybe [] goHomeConfig.blockedHomeSpecialLocationIds) req.position) $ do
    oldHomeLocation <- QDHL.findById homeLocationId >>= fromMaybeM (DriverHomeLocationDoesNotExist (T.pack "The given driver home location ID is invalid"))
    oldHomeLocations <- QDHL.findAllByDriverId driverId
    when (any (\homeLocation -> highPrecMetersToMeters (distanceBetweenInMeters req.position (LatLong {lat = homeLocation.lat, lon = homeLocation.lon})) <= goHomeConfig.newLocAllowedRadius) oldHomeLocations) $ throwError NewLocationTooCloseToPreviousHomeLocation
    currTime <- getCurrentTime
    when (diffUTCTime currTime oldHomeLocation.updatedAt < fromIntegral goHomeConfig.updateHomeLocationAfterSec) $ throwError DriverHomeLocationUpdateBeforeTime
    QDHL.updateHomeLocationById homeLocationId buildDriverHomeLocationUpdate
  return APISuccess.Success
  where
    buildDriverHomeLocationUpdate =
      DDHL.UpdateDriverHomeLocation
        { lat = req.position.lat,
          lon = req.position.lon,
          address = req.address,
          tag = req.tag
        }

getHomeLocations :: (CacheFlow m r, EsqDBFlow m r) => (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> m GetHomeLocationsRes
getHomeLocations (driverId, _, _) = do
  driverInfo <- QDriverInformation.findById driverId >>= fromMaybeM DriverInfoNotFound
  unless driverInfo.enabled $ throwError DriverAccountDisabled
  unless (not driverInfo.blocked) $ throwError $ DriverAccountBlocked (mkBlockErrorPayload driverInfo.blockExpiryTime driverInfo.blockReasonFlag driverInfo.blockedReason)
  driverHomeLocations <- QDHL.findAllByDriverId driverId
  return . GetHomeLocationsRes $ DDHL.makeDriverHomeLocationAPIEntity <$> driverHomeLocations

deleteHomeLocation :: (CacheFlow m r, EsqDBFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r) => (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> Id DDHL.DriverHomeLocation -> m APISuccess.APISuccess
deleteHomeLocation (driverId, _, merchantOpCityId) driverHomeLocationId = do
  goHomeConfig <- getConfig (GoHomeConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (InvalidRequest $ "GoHome Config not found for MerchantOperatingCity: " <> merchantOpCityId.getId)
  unless (goHomeConfig.enableGoHome) $ throwError GoHomeFeaturePermanentlyDisabled
  driverInfo <- QDriverInformation.findById driverId >>= fromMaybeM DriverInfoNotFound
  unless driverInfo.enabled $ throwError DriverAccountDisabled
  unless (not driverInfo.blocked) $ throwError $ DriverAccountBlocked (mkBlockErrorPayload driverInfo.blockExpiryTime driverInfo.blockReasonFlag driverInfo.blockedReason)
  dghInfo <- CQDGR.getDriverGoHomeRequestInfo driverId merchantOpCityId (Just goHomeConfig)
  when (dghInfo.status == Just DDGR.ACTIVE) $ throwError DriverHomeLocationDeleteWhileActiveError
  QDHL.deleteById driverHomeLocationId
  return APISuccess.Success

-- | The driver's vehicle and their locks, worked out once while building the driver entity and reused after.
data DriverLocksView = DriverLocksView
  { vehicle :: Maybe Vehicle,
    withLocks :: Maybe (DPP.DriverPreferenceLocks, DPP.LockedDriver)
  }

buildDriverEntityRes ::
  ( BeamFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    CacheFlow m r,
    HasField "s3Env" r (S3.S3Env m),
    HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
    HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
    Redis.HedisLTSFlowEnv r,
    EsqDBFlow m r,
    Finance.HasActorInfo m r
  ) =>
  (SP.Person, DriverInformation, DStats.DriverStats, Id DMOC.MerchantOperatingCity, DIInfo.IdentityInfo) ->
  DM.Merchant ->
  Plan.ServiceNames ->
  m (DriverEntityRes, DriverLocksView)
buildDriverEntityRes (person, driverInfo, driverStats, merchantOpCityId, identityInfo) merchant serviceName = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound person.merchantOperatingCityId.getId)
  vehicleMB <- QVehicle.findById person.id
  mbVehicleDims <- mapM vehicleDims vehicleMB
  -- What the driver sees: their rows with the fleet's and campaigns' locks applied.
  mbWithLocks <- forM vehicleMB $ \vehicle -> DPP.withPreferenceLocks merchantOpCityId (DPP.DriverRecords person driverInfo vehicle)
  let mbLocked = snd <$> mbWithLocks
      lockView = DriverLocksView {vehicle = vehicleMB, withLocks = mbWithLocks}
      shownTags = maybe person.driverTag (.driverTag) mbLocked
  DriverSpecificSubscriptionData {mbDriverPlan = driverPlan, ..} <- getDriverSpecificSubscriptionDataWithSubsConfig (person.id, transporterConfig.merchantId, merchantOpCityId) transporterConfig driverInfo vehicleMB serviceName
  fleetPaysSubscription <- if serviceName == Plan.YATRI_SUBSCRIPTION then DAPlan.isFleetPayingSubscription person.id transporterConfig else pure False
  now <- getCurrentTime
  decMobNum <- mapM decrypt person.mobileNumber
  decaltMobNum <- mapM decrypt person.alternateMobileNumber
  let maskedDeviceToken = maskText . (.getFCMRecipientToken) <$> person.deviceToken
  (mediaUrl, profilePhotoUploadedAt) <- case person.faceImageId of
    Just mediaId -> do
      mediaEntry <- runInReplica $ MFQuery.findById mediaId >>= fromMaybeM (FileDoNotExist mediaId.getId)
      return (Just mediaEntry.url, Just mediaEntry.createdAt)
    Nothing -> return (Nothing, driverInfo.enabledAt)
  vehicleImageUploadedAt <- case vehicleMB of
    Just vehicle -> case vehicle.vehicleImageId of
      Just vehicleImageId -> do
        mediaEntry <- runInReplica $ MFQuery.findById vehicleImageId >>= fromMaybeM (FileDoNotExist vehicleImageId.getId)
        return (Just mediaEntry.createdAt)
      Nothing -> return Nothing
    Nothing -> return Nothing
  aadhaarCardPhotoResp <- withTryCatch "fetchAndCacheAadhaarImage:buildDriverEntityRes" (fetchAndCacheAadhaarImage person driverInfo)
  let aadhaarCardPhoto = join (eitherToMaybe aadhaarCardPhotoResp)
  let rating =
        if transporterConfig.ratingAsDecimal
          then SP.roundToOneDecimal <$> driverStats.rating
          else driverStats.rating <&> (\(Centesimal x) -> Centesimal (fromInteger (round x)))
  qrUrl <- forM person.qrImageId $ \mediaId -> do
    mediaEntry <- runInReplica $ MFQuery.findById mediaId >>= fromMaybeM (FileDoNotExist person.id.getId)
    return mediaEntry.url
  supportedServiceTiers <- CQFP.findSupportedServiceTiersByMerchantOpCityId person.merchantOperatingCityId
  (checkIfACWorking, mbDefaultServiceTier, isVehicleSupported) <-
    case vehicleMB of
      Nothing -> return (False, Nothing, False)
      Just vehicle -> do
        cityServiceTiers <- CQVST.findAllByMerchantOpCityId person.merchantOperatingCityId Nothing
        let (ac, mbTier, supported) = getDriverDefaultSupportedServiceTier vehicle driverInfo transporterConfig supportedServiceTiers cityServiceTiers now
        fork "backfillSelectedServiceTiers" $
          backfillSelectedServiceTiers (ownValue vehicle.selectedServiceTiers) vehicle driverInfo transporterConfig person.merchantOperatingCityId
        return (ac, (.serviceTierType) <$> mbTier, supported)
  onRideFlag <-
    if driverInfo.onRide && driverInfo.onboardingVehicleCategory /= Just DVC.BUS
      then
        Ride.notOnRide person.id >>= \veryMuchNotOnRide ->
          if veryMuchNotOnRide
            then do
              fork "Update Wrongly Set OnRide" $ updateOnRideStatusWithAdvancedRideCheck person.id Nothing
              return False
            else return driverInfo.onRide
      else return driverInfo.onRide
  let driverTags = Yudhishthira.convertTags $ fromMaybe [] shownTags
  let mbDriverSafetyTag = Yudhishthira.accessTagKey (LYT.TagName "SafetyCohort") driverTags
      mbDriverSafetyScore = Yudhishthira.accessTagKey (LYT.TagName "SafetyScore") driverTags
      mbDriverOverchargingTag = Yudhishthira.accessTagKey (LYT.TagName "DriverChargingBehaviour") driverTags
      mbTotalRidesConsideredForFareIssues = Yudhishthira.accessTagKey (LYT.TagName "TotalRidesConsideredForFareIssues") driverTags
      mbRidesWithFareIssues = Yudhishthira.accessTagKey (LYT.TagName "RidesWithFareIssue") driverTags
      mbOverchargingBlockedTill = Yudhishthira.accessTagKey (LYT.TagName "OverchargingBlockedTill") driverTags
  currentLocalTime <- getLocalCurrentTime transporterConfig.timeDiffFromUtc
  let (overchargingBlocked, blockedTill, driverOverchargingTag) =
        case (mbDriverOverchargingTag, mbOverchargingBlockedTill) of
          (Just driverOverchargingTag', Just overchargingBlockedTillV) | transporterConfig.enableOverchargingBlocker -> do
            let bt :: DA.Result Integer = DA.fromJSON overchargingBlockedTillV
            case bt of
              DA.Success bt' -> do
                let bt'' = epochToUTCTime (bt' - fromIntegral transporterConfig.timeDiffFromUtc)
                let isInBlockedTimeRange = currentLocalTime < bt''
                let highOC = highOverchargingTag driverOverchargingTag' && isInBlockedTimeRange
                if highOC
                  then (highOC, Just bt'', Just driverOverchargingTag')
                  else (False, Nothing, Nothing)
              _ -> (False, Nothing, Nothing)
          _ -> (False, Nothing, Nothing)
  let isPrepaidSubscriptionAndWalletEnabled = fromMaybe False merchant.prepaidSubscriptionAndWalletEnabled
      vehicleCategoryScopedPrepaidEnabled = fromMaybe False transporterConfig.subscriptionConfig.vehicleCategoryScopedPrepaidEnabled
      mbSubLedger =
        if vehicleCategoryScopedPrepaidEnabled
          then (\v -> show $ fromMaybe (DV.castVehicleVariantToVehicleCategory v.variant) v.category) <$> vehicleMB
          else Nothing
  subsCreditBalance <-
    if isPrepaidSubscriptionAndWalletEnabled
      then do
        mbRideCreditAccount <- FAccount.findAccountByCounterpartyAndType (Just FAccountTypes.DRIVER) (Just person.id.getId) FAccountTypes.RideCredit mbSubLedger
        return $ (.balance) <$> mbRideCreditAccount
      else return Nothing
  return . (,lockView) $
    DriverEntityRes
      { id = person.id,
        mobileNumberRequired = isNothing person.mobileNumber && person.identifierType `elem` [SP.MOBILENUMBER, SP.EMAIL],
        firstName = person.firstName,
        middleName = person.middleName,
        lastName = person.lastName,
        mobileNumber = decMobNum,
        mobileCountryCode = person.mobileCountryCode,
        email = person.email,
        linkedVehicle = makeVehicleAPIEntity mbDefaultServiceTier <$> mbVehicleDims <*> vehicleMB,
        active = driverInfo.active,
        onRide = onRideFlag,
        enabled = driverInfo.enabled,
        isPetModeEnabled = driverInfo.isPetModeEnabled,
        blocked = driverInfo.blocked || overchargingBlocked,
        blockExpiryTime = driverInfo.blockExpiryTime <|> blockedTill,
        blockedReasonFlag = driverInfo.blockReasonFlag,
        disabledReasonFlag = driverInfo.disabledReasonFlag,
        verified = driverInfo.verified,
        subscribed = driverInfo.subscribed,
        paymentPending = driverInfo.paymentPending,
        registeredAt = person.createdAt,
        language = person.language,
        alternateNumber = decaltMobNum,
        canDowngradeToSedan = driverInfo.canDowngradeToSedan,
        canDowngradeToHatchback = driverInfo.canDowngradeToHatchback,
        canDowngradeToTaxi = driverInfo.canDowngradeToTaxi,
        canSwitchToRental = maybe (ownValue driverInfo.canSwitchToRental) (.canSwitchToRental) mbLocked,
        canSwitchToInterCity = maybe (ownValue driverInfo.canSwitchToInterCity) (.canSwitchToInterCity) mbLocked,
        canSwitchToIntraCity = maybe (ownValue driverInfo.canSwitchToIntraCity) (.canSwitchToIntraCity) mbLocked,
        mode = driverInfo.mode,
        payerVpa = driverPlan >>= (.payerVpa),
        blockStateModifier = driverInfo.blockStateModifier,
        autoPayStatus = driverPlan >>= (.autoPayStatus),
        clientVersion = person.clientSdkVersion,
        bundleVersion = person.clientBundleVersion,
        reactVersion = person.reactBundleVersion,
        gender = Just person.gender,
        payoutVpa = driverInfo.payoutVpa,
        payoutVpaStatus = driverInfo.payoutVpaStatus,
        payoutVpaBankAccount = driverInfo.payoutVpaBankAccount,
        subscriptionEnabledForVehicleCategory = isEnabledForCategory && not fleetPaysSubscription,
        isSpecialLocWarrior = driverInfo.isSpecialLocWarrior,
        safetyTag = mbDriverSafetyTag,
        safetyScore = mbDriverSafetyScore,
        overchargingTag = driverOverchargingTag,
        ridesWithFareIssues = mbRidesWithFareIssues,
        totalRidesConsideredForFareIssues = mbTotalRidesConsideredForFareIssues,
        softBlockStiers = driverInfo.softBlockStiers,
        softBlockExpiryTime = driverInfo.softBlockExpiryTime,
        softBlockReasonFlag = driverInfo.softBlockReasonFlag,
        onboardingVehicleCategory = driverInfo.onboardingVehicleCategory,
        qrUrl,
        driverTags = Just driverTags,
        nyClubConsent = person.nyClubConsent,
        enabledAt = driverInfo.enabledAt,
        tripDistanceMaxThreshold = driverInfo.tripDistanceMaxThreshold,
        tripDistanceMinThreshold = driverInfo.tripDistanceMinThreshold,
        maxPickupRadius = driverInfo.maxPickupRadius,
        isSilentModeEnabled = driverInfo.isSilentModeEnabled,
        rideRequestVolume = driverInfo.rideRequestVolume,
        isTTSEnabled = driverInfo.isTTSEnabled,
        isHighAccuracyLocationEnabled = driverInfo.isHighAccuracyLocationEnabled,
        rideRequestVolumeEnabled = driverInfo.rideRequestVolumeEnabled,
        nomineeName = identityInfo.nomineeName,
        nomineeRelationship = identityInfo.nomineeRelationship,
        nomineeDob = identityInfo.nomineeDob,
        subscriptionCreditBalance = subsCreditBalance,
        role = person.role,
        operatorBadgeToken = if person.role `elem` [SP.BUS_CONDUCTOR, SP.BUS_DRIVER] then person.operatorBadgeToken else Nothing,
        ..
      }
  where
    highOverchargingTag overchargingTag = overchargingTag `elem` ["SuperOverCharging", "HighOverCharging", "MediumOverCharginge"]

    epochToUTCTime epoch = posixSecondsToUTCTime (fromInteger epoch)

deleteDriver :: (CacheFlow m r, EsqDBFlow m r, Redis.HedisFlow m r, MonadReader r m, Redis.HedisLTSFlowEnv r) => SP.Person -> Id SP.Person -> m APISuccess
deleteDriver admin driverId = do
  driver <-
    QPerson.findById driverId
      >>= fromMaybeM (PersonDoesNotExist driverId.getId)
  unless (driver.merchantId == admin.merchantId || driver.role == SP.DRIVER) $ throwError Unauthorized
  -- this function uses tokens from db, so should be called before transaction
  Auth.clearDriverSession driverId
  QDriverInformation.deleteById (cast driverId)
  QDriverStats.deleteById (cast driverId)
  QR.deleteByPersonId driverId.getId
  QVehicle.deleteById driverId
  QDHL.deleteByDriverId driverId
  QOHR.deleteByDriverId driverId
  QPerson.deleteById driverId
  logTagInfo ("orgAdmin-" <> getId admin.id <> " -> deleteDriver : ") (show driverId)
  return Success

updateDriver ::
  ( BeamFlow m r,
    CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    Redis.HedisFlow m r,
    HasField "s3Env" r (S3.S3Env m),
    HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
    HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
    HasField "version" r DeploymentVersion,
    HasField "cloudType" r (Maybe CloudType),
    Redis.HedisLTSFlowEnv r,
    Forkable m,
    Finance.HasActorInfo m r,
    SOnboardingFlags.OnboardingFlow m r
  ) =>
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  Maybe Version ->
  Maybe Version ->
  Maybe Version ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  UpdateDriverReq ->
  m UpdateDriverRes
updateDriver (personId, _, merchantOpCityId) mbBundleVersion mbClientVersion mbConfigVersion mbReactBundleVersion mbDevice mbClientFeatures req = do
  transporterConfig' <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let validateFn = if transporterConfig'.isStrongNameCheckRequired then validateUpdateDriverReq else validateUpdateDriverReqWithLooseCheck
  runRequestValidation validateFn req
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  deploymentVersion <- asks (.version)
  cloudType <- asks (.cloudType)
  let updPerson =
        person{DP.firstName = fromMaybe person.firstName req.firstName,
               DP.middleName = req.middleName <|> person.middleName,
               DP.lastName = req.lastName <|> person.lastName,
               DP.deviceToken = req.deviceToken <|> person.deviceToken,
               DP.language = req.language <|> person.language,
               DP.clientSdkVersion = mbClientVersion <|> person.clientSdkVersion,
               DP.clientBundleVersion = mbBundleVersion <|> person.clientBundleVersion,
               DP.reactBundleVersion = mbReactBundleVersion <|> person.reactBundleVersion,
               DP.clientFeatures = (SClientFeatures.parseClientFeatures <$> mbClientFeatures) <|> person.clientFeatures,
               DP.clientConfigVersion = mbConfigVersion <|> person.clientConfigVersion,
               DP.clientDevice = getDeviceFromText mbDevice <|> person.clientDevice,
               DP.backendConfigVersion = person.backendConfigVersion,
               DP.backendAppVersion = Just deploymentVersion.getDeploymentVersion,
               DP.gender = fromMaybe person.gender req.gender,
               DP.hometown = req.hometown <|> person.hometown,
               DP.languagesSpoken = req.languagesSpoken <|> person.languagesSpoken,
               DP.cloudType = cloudType
              }
  mVehicle <- QVehicle.findById personId
  driverInfo <- QDriverInformation.findById (cast personId) >>= fromMaybeM DriverInfoNotFound
  let isPetModeEnabled = fromMaybe driverInfo.isPetModeEnabled req.isPetModeEnabled
      tripDistanceMaxThreshold = case req.tripDistanceMaxThreshold of
        Nothing -> driverInfo.tripDistanceMaxThreshold
        Just val -> if val.getMeters < 0 then Nothing else Just val
      tripDistanceMinThreshold = case req.tripDistanceMinThreshold of
        Nothing -> driverInfo.tripDistanceMinThreshold
        Just val -> if val.getMeters < 0 then Nothing else Just val
      maxPickupRadius = case req.maxPickupRadius of
        Nothing -> driverInfo.maxPickupRadius
        Just val -> if val.getMeters < 0 then Nothing else Just val
      isSilentModeEnabled = req.isSilentModeEnabled <|> driverInfo.isSilentModeEnabled
      rideRequestVolume = req.rideRequestVolume <|> driverInfo.rideRequestVolume
      isTTSEnabled = req.isTTSEnabled <|> driverInfo.isTTSEnabled
      isHighAccuracyLocationEnabled = req.isHighAccuracyLocationEnabled <|> driverInfo.isHighAccuracyLocationEnabled
      rideRequestVolumeEnabled = req.rideRequestVolumeEnabled <|> driverInfo.rideRequestVolumeEnabled
      preferredMapProvider = req.preferredMapProvider <|> driverInfo.preferredMapProvider
  whenJust req.preferredMapProvider $ \mp ->
    whenJust transporterConfig'.supportedMapProviders $ \supported ->
      unless (mp `elem` supported) $ throwError $ InvalidRequest "Map provider not supported by merchant"
  let downgrades = [req.canDowngradeToSedan, req.canDowngradeToHatchback, req.canDowngradeToTaxi]
      rebuildsTiers = isJust mVehicle && any isJust (downgrades <> [req.canSwitchToRental, req.canSwitchToInterCity])
      tripTypeToggles =
        [ (DDPP.Rental, req.canSwitchToRental),
          (DDPP.InterCity, req.canSwitchToInterCity),
          (DDPP.IntraCity, req.canSwitchToIntraCity)
        ]
  -- Checked before any write so a rejected request does not leave a partial update.
  mbFleetPolicy <-
    if rebuildsTiers || isJust req.enableCashRide
      then
        Just
          <$> DPP.enforcePreferenceLocks
            person
            merchantOpCityId
            DPP.noPreferenceUpdate
              { DPP.toggles = (DDPP.CashRide, req.enableCashRide) : if rebuildsTiers then tripTypeToggles else [],
                DPP.rebuildsTiers
              }
      else pure Nothing
  -- A locked trip type sent back unchanged keeps the driver's own value.
  let sentTripType preference sent = maybe sent (\locks -> DPP.valueToSave locks preference sent) mbFleetPolicy
  -- Compute vehicle-related fields (use existing values if no vehicle or no request)
  (canDowngradeToSedan, canDowngradeToHatchback, canDowngradeToTaxi, canSwitchToRental, canSwitchToInterCity, canSwitchToIntraCity, availableUpiApps) <-
    case mVehicle of
      Just vehicle | isJust req.canDowngradeToSedan || isJust req.canDowngradeToHatchback || isJust req.canDowngradeToTaxi || isJust req.canSwitchToRental || isJust req.canSwitchToInterCity -> do
        -- deprecated logic, moved to driver service tier options
        checkIfCanDowngrade vehicle
        pure
          ( fromMaybe driverInfo.canDowngradeToSedan req.canDowngradeToSedan,
            fromMaybe driverInfo.canDowngradeToHatchback req.canDowngradeToHatchback,
            fromMaybe driverInfo.canDowngradeToTaxi req.canDowngradeToTaxi,
            fromMaybe (ownValue driverInfo.canSwitchToRental) (sentTripType DDPP.Rental req.canSwitchToRental),
            fromMaybe (ownValue driverInfo.canSwitchToInterCity) (sentTripType DDPP.InterCity req.canSwitchToInterCity),
            fromMaybe (ownValue driverInfo.canSwitchToIntraCity) (sentTripType DDPP.IntraCity req.canSwitchToIntraCity),
            req.availableUpiApps <|> driverInfo.availableUpiApps
          )
      _ -> pure (driverInfo.canDowngradeToSedan, driverInfo.canDowngradeToHatchback, driverInfo.canDowngradeToTaxi, ownValue driverInfo.canSwitchToRental, ownValue driverInfo.canSwitchToInterCity, ownValue driverInfo.canSwitchToIntraCity, driverInfo.availableUpiApps)
  whenJust mVehicle $ \vehicle -> do
    when (isJust req.canDowngradeToSedan || isJust req.canDowngradeToHatchback || isJust req.canDowngradeToTaxi || isJust req.canSwitchToRental || isJust req.canSwitchToInterCity) $ do
      let selectedServiceTiers =
            case vehicle.variant of
              DV.AUTO_RICKSHAW -> [DVST.AUTO_RICKSHAW]
              DV.TAXI -> [DVST.TAXI]
              DV.HATCHBACK -> [DVST.HATCHBACK, DVST.ECO] <> [DVST.TAXI | canDowngradeToTaxi]
              DV.SEDAN -> [DVST.SEDAN, DVST.COMFY] <> [DVST.HATCHBACK | canDowngradeToHatchback] <> [DVST.TAXI | canDowngradeToTaxi] <> [DVST.ECO | canDowngradeToHatchback]
              DV.SUV -> [DVST.SUV] <> [DVST.SEDAN | canDowngradeToSedan] <> [DVST.COMFY | canDowngradeToSedan] <> [DVST.HATCHBACK | canDowngradeToHatchback] <> [DVST.TAXI | canDowngradeToTaxi] <> [DVST.ECO | canDowngradeToHatchback]
              DV.TAXI_PLUS -> [DVST.TAXI_PLUS]
              DV.PREMIUM_SEDAN -> [DVST.PREMIUM_SEDAN]
              DV.BLACK -> [DVST.BLACK]
              DV.BLACK_XL -> [DVST.BLACK_XL]
              DV.BIKE -> [DVST.BIKE]
              DV.DELIVERY_BIKE -> [DVST.DELIVERY_BIKE]
              DV.AMBULANCE_TAXI -> [DVST.AMBULANCE_TAXI] -- deprecated, only for compilation
              DV.AMBULANCE_TAXI_OXY -> [DVST.AMBULANCE_TAXI_OXY]
              DV.AMBULANCE_AC -> [DVST.AMBULANCE_AC]
              DV.AMBULANCE_AC_OXY -> [DVST.AMBULANCE_AC_OXY]
              DV.AMBULANCE_VENTILATOR -> [DVST.AMBULANCE_VENTILATOR]
              DV.SUV_PLUS -> [DVST.SUV_PLUS]
              DV.HERITAGE_CAB -> [DVST.HERITAGE_CAB]
              DV.EV_AUTO_RICKSHAW -> [DVST.EV_AUTO_RICKSHAW]
              DV.DELIVERY_LIGHT_GOODS_VEHICLE -> [DVST.DELIVERY_LIGHT_GOODS_VEHICLE]
              DV.DELIVERY_TRUCK_MINI -> [DVST.DELIVERY_TRUCK_MINI]
              DV.DELIVERY_TRUCK_SMALL -> [DVST.DELIVERY_TRUCK_SMALL]
              DV.DELIVERY_TRUCK_MEDIUM -> [DVST.DELIVERY_TRUCK_MEDIUM]
              DV.DELIVERY_TRUCK_LARGE -> [DVST.DELIVERY_TRUCK_LARGE]
              DV.DELIVERY_TRUCK_ULTRA_LARGE -> [DVST.DELIVERY_TRUCK_ULTRA_LARGE]
              DV.BUS_NON_AC -> [DVST.BUS_NON_AC]
              DV.BUS_AC -> [DVST.BUS_AC]
              DV.BOAT -> [DVST.BOAT]
              DV.AUTO_PLUS -> [DVST.AUTO_PLUS]
              DV.VIP_ESCORT -> [DVST.VIP_ESCORT]
              DV.VIP_OFFICER -> [DVST.VIP_OFFICER]
              DV.AC_PRIORITY -> [DVST.AC_PRIORITY]
              DV.BIKE_PLUS -> [DVST.BIKE_PLUS]
              DV.E_RICKSHAW -> [DVST.E_RICKSHAW]
              DV.AUTO_LITE -> [DVST.AUTO_LITE]
              DV.PINK_AUTO -> [DVST.PINK_AUTO]
              DV.EV_HATCHBACK -> [DVST.EV_HATCHBACK, DVST.HATCHBACK, DVST.ECO] <> [DVST.TAXI | canDowngradeToTaxi]
              DV.EV_SEDAN -> [DVST.EV_SEDAN, DVST.SEDAN, DVST.COMFY] <> [DVST.HATCHBACK | canDowngradeToHatchback] <> [DVST.TAXI | canDowngradeToTaxi] <> [DVST.ECO | canDowngradeToHatchback]
              DV.EV_SUV -> [DVST.EV_SUV, DVST.SUV] <> [DVST.SEDAN | canDowngradeToSedan] <> [DVST.COMFY | canDowngradeToSedan] <> [DVST.HATCHBACK | canDowngradeToHatchback] <> [DVST.TAXI | canDowngradeToTaxi] <> [DVST.ECO | canDowngradeToHatchback]
              DV.SHARED_CAB -> [DVST.SHARED_CAB]
      -- a shared-cab tier switched on for another variant survives these toggles
      QVehicle.updateSelectedServiceTiers (selectedServiceTiers <> [DVST.SHARED_CAB | vehicle.variant /= DV.SHARED_CAB, DVST.SHARED_CAB `elem` ownValue vehicle.selectedServiceTiers]) person.id
  let nomineeOrAddressChanged = isJust req.nomineeName || isJust req.nomineeRelationship || isJust req.nomineeDob || isJust req.address || isJust req.addressDocumentType || isJust req.addressState
  mbIdentityInfo <-
    if nomineeOrAddressChanged
      then Redis.withWaitAndLockRedis (DIInfo.driverIdentityInfoLockKey personId) 10 50000 $ do
        mbExisting <- QDII.findByDriverId personId
        Just <$> DIInfo.upsertDriverIdentityInfo mbExisting personId person.merchantId merchantOpCityId driverInfo req.nomineeName req.nomineeRelationship req.nomineeDob req.address req.addressDocumentType req.addressState
      else QDII.findByDriverId personId
  let (legacyAddress, legacyAddressDocumentType, legacyNomineeName, legacyNomineeRelationship) =
        if nomineeOrAddressChanged
          then (Nothing, Nothing, Nothing, Nothing)
          else (driverInfo.address, driverInfo.addressDocumentType, driverInfo.nomineeName, driverInfo.nomineeRelationship)
  -- Update driver information (works for both cases: with or without vehicle)
  when (isJust req.canDowngradeToSedan || isJust req.canDowngradeToHatchback || isJust req.canDowngradeToTaxi || isJust req.canSwitchToRental || isJust req.canSwitchToInterCity || isJust req.availableUpiApps || isJust req.isPetModeEnabled || isJust req.tripDistanceMaxThreshold || isJust req.tripDistanceMinThreshold || isJust req.maxPickupRadius || isJust req.isSilentModeEnabled || isJust req.rideRequestVolume || isJust req.isTTSEnabled || isJust req.isHighAccuracyLocationEnabled || isJust req.rideRequestVolumeEnabled || isJust req.address || isJust req.addressDocumentType || isJust req.nomineeName || isJust req.nomineeRelationship || isJust req.preferredMapProvider) $ do
    QDriverInformation.updateDriverInformation canDowngradeToSedan canDowngradeToHatchback canDowngradeToTaxi canSwitchToRental canSwitchToInterCity canSwitchToIntraCity availableUpiApps isPetModeEnabled tripDistanceMaxThreshold tripDistanceMinThreshold maxPickupRadius isSilentModeEnabled rideRequestVolume isTTSEnabled isHighAccuracyLocationEnabled rideRequestVolumeEnabled driverInfo.onboardingAs legacyAddress legacyAddressDocumentType legacyNomineeName legacyNomineeRelationship preferredMapProvider person.id

  -- driver_information.enableCashRide (unset means cash rides allowed); synced so the driver pool sees it immediately.
  whenJust req.enableCashRide $ \enableCashRide -> case mbFleetPolicy >>= (.fleetAssociation) of
    Just association ->
      unless (maybe False (DPP.isLockedOrHidden DDPP.CashRide) mbFleetPolicy) $
        QFDA.updateEnableCashRideForAssociations (Just enableCashRide) 1 [association]
    Nothing -> QFDA.updateEnableCashRideForDriversWithSync (Just enableCashRide) 1 [personId]

  whenJust req.onboardingAs $ \reqOnboardingAs ->
    SOnboardingComms.chooseOnboardingAs transporterConfig' SGuard.None person reqOnboardingAs
  whenJust req.onboardingType $ \onboardingType -> do
    when (DFO.isFleetOnboardingType onboardingType) $ throwError $ InvalidRequest "onboardingType must be an individual type"
    when (isNothing req.onboardingAs && driverInfo.onboardingAs /= Just DriverInfo.INDIVIDUAL) $
      SOnboardingComms.setOnboardingAs transporterConfig' SGuard.None person DriverInfo.INDIVIDUAL
    QDriverInformation.updateOnboardingType (Just onboardingType) (cast personId)

  let petTag = Yudhishthira.TagNameValue "PetDriver#\"true\""
  when (isPetModeEnabled && maybe False (Yudhishthira.elemTagNameValue petTag) person.driverTag) $
    logInfo "Tag already exists, update expiry"
  tag <-
    if isPetModeEnabled
      then do
        mbNammTag <- YudhishthiraFlow.verifyTag (cast merchantOpCityId) petTag
        now <- getCurrentTime
        let reqDriverTagWithExpiry = Yudhishthira.addTagExpiry petTag (mbNammTag >>= (.validity)) now
        return $ Yudhishthira.replaceTagNameValue person.driverTag reqDriverTagWithExpiry
      else return $ Yudhishthira.removeTagName person.driverTag petTag
  -- Saving a trip distance brings the driver's limit back after a fleet that ignored it, unless they are still in one.
  let distanceTag = LYT.TagNameValue AreaPref.distancePreferenceEnabledTagName
  clearDistanceTag <-
    if (isJust req.tripDistanceMaxThreshold || isJust req.tripDistanceMinThreshold) && Yudhishthira.elemTagName distanceTag tag
      then not . maybe False (.disableDriverAreaAndDistancePreference) <$> FleetDriverSettings.getDriverFleetAutoAssignConfig personId merchantOpCityId
      else pure False
  let updatedTag = if clearDistanceTag then Yudhishthira.removeTagName (Just tag) distanceTag else tag
  unless (Just (Yudhishthira.showRawTags updatedTag) == (Yudhishthira.showRawTags <$> person.driverTag)) $
    QPerson.updateDriverTag (Just updatedTag) personId

  updatedDriverInfo <- QDriverInformation.findById (cast personId) >>= fromMaybeM DriverInfoNotFound
  when (isJust req.vehicleName) $ QVehicle.updateVehicleName req.vehicleName personId
  QPerson.updatePersonRec personId updPerson
  driverStats <- runInReplica $ QDriverStats.findById (cast personId) >>= fromMaybeM DriverInfoNotFound
  let driverEntityArg :: (SP.Person, DriverInformation, DStats.DriverStats, Id DMOC.MerchantOperatingCity, DIInfo.IdentityInfo)
      driverEntityArg = (updPerson, updatedDriverInfo, driverStats, merchantOpCityId, DIInfo.getIdentityInfo mbIdentityInfo updatedDriverInfo)
  let merchantId = person.merchantId
  org <-
    CQM.findById merchantId
      >>= fromMaybeM (MerchantNotFound merchantId.getId)
  (driverEntity, lockView) <- buildDriverEntityRes driverEntityArg org Plan.YATRI_SUBSCRIPTION
  driverReferralCode <- QDR.findById personId
  allFdas <- QFDA.findAllByDriverIdWithStatus personId
  let activeFda = find (.isActive) allFdas
      inactiveFda = find (not . (.isActive)) allFdas
  doa <- QDOA.findByDriverId personId True
  operatorReferral <- case updatedDriverInfo.referredByOperatorId of
    Just opId -> QDR.findById (cast (Id opId))
    Nothing -> pure Nothing
  driverGoHomeInfo <- CQDGR.getDriverGoHomeRequestInfo personId merchantOpCityId Nothing
  makeDriverInformationRes merchantOpCityId lockView driverEntity updatedDriverInfo org driverReferralCode driverStats driverGoHomeInfo updPerson.driverTag Nothing Nothing operatorReferral ((.operatorId) <$> doa) inactiveFda activeFda Nothing
  where
    -- logic is deprecated, should be handle from driver service tier options now, kept it for backward compatibility
    checkIfCanDowngrade vehicle = do
      when
        ( (vehicle.variant == DV.AUTO_RICKSHAW || vehicle.variant == DV.AUTO_PLUS || vehicle.variant == DV.TAXI || vehicle.variant == DV.HATCHBACK || vehicle.variant == DV.AUTO_LITE || vehicle.variant == DV.PINK_AUTO)
            && (req.canDowngradeToSedan == Just True || req.canDowngradeToHatchback == Just True)
        )
        $ throwError $ InvalidRequest $ "Can't downgrade from " <> (show vehicle.variant)
      when (vehicle.variant == DV.SUV && req.canDowngradeToTaxi == Just True) $
        throwError $ InvalidRequest $ "Can't downgrade to NON-AC TAXI from " <> (show vehicle.variant)
      when
        ( (vehicle.variant == DV.AUTO_RICKSHAW || vehicle.variant == DV.AUTO_PLUS || vehicle.variant == DV.TAXI || vehicle.variant == DV.AUTO_LITE || vehicle.variant == DV.PINK_AUTO)
            && (req.canDowngradeToSedan == Just True || req.canDowngradeToHatchback == Just True || req.canDowngradeToTaxi == Just True)
        )
        $ throwError $ InvalidRequest $ "Can't downgrade from " <> (show vehicle.variant)
      when (vehicle.variant == DV.SEDAN && (req.canDowngradeToSedan == Just True)) $
        throwError $ InvalidRequest "Driver with sedan can't downgrade to sedan"
      when (vehicle.variant == DV.TAXI_PLUS && (req.canDowngradeToSedan == Just True || req.canDowngradeToHatchback == Just True)) $
        throwError $ InvalidRequest "Driver with TAXI_PLUS can't downgrade to either sedan or hatchback"

updateMetaData ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r
  ) =>
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  MetaDataReq ->
  m APISuccess
updateMetaData (personId, _, _) req = do
  void $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  QMeta.updateMetaData req.device req.deviceOS req.deviceDateTime req.appPermissions personId
  return Success

buildFleetInfo :: (EncFlow m r, CacheFlow m r, EsqDBFlow m r) => SP.Person -> FDA.FleetDriverAssociation -> m DOVT.FleetInfo
buildFleetInfo person fda = do
  fleetPhoneNumber <- decrypt `mapM` person.mobileNumber
  fleetOwnerInfo <- QFOI.findByPrimaryKey (Id fda.fleetOwnerId)
  mbFleetBankAccount <- QDBA.findByPrimaryKey (Id @SP.Person fda.fleetOwnerId)
  now <- getCurrentTime
  return $
    DOVT.FleetInfo
      { id = fda.fleetOwnerId,
        ownerName = person.firstName <> maybe "" (" " <>) person.lastName,
        fleetName = fleetOwnerInfo >>= (.fleetName),
        phoneNumber = fleetPhoneNumber,
        address = fleetOwnerInfo >>= (.stripeAddress),
        requestReason = fda.requestReason,
        responseReason = fda.responseReason,
        chargesEnabled = (.chargesEnabled) <$> mbFleetBankAccount,
        createdAt = fda.createdAt,
        isActive = fda.isActive,
        isAssociated = maybe False (> now) fda.associatedTill,
        associatedTill = fda.associatedTill,
        requestedBy = Just (QFDA.fleetLinkRequestedBy fda),
        consentGiven = QFDA.fleetConsentGiven fda
      }

buildOperatorInfo :: (EncFlow m r, CacheFlow m r) => SP.Person -> m OperatorInfo
buildOperatorInfo person = do
  operatorPhoneNumber <- decrypt `mapM` person.mobileNumber
  return $
    OperatorInfo
      { id = person.id.getId,
        firstName = person.firstName,
        lastName = fromMaybe "" person.lastName,
        phoneNumber = operatorPhoneNumber,
        createdAt = person.createdAt
      }

makeDriverInformationRes :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EsqDBReplicaFlow m r, EncFlow m r, BeamFlow m r, HasKafkaProducer r, Redis.HedisLTSFlowEnv r) => Id DMOC.MerchantOperatingCity -> DriverLocksView -> DriverEntityRes -> DriverInformation -> DM.Merchant -> Maybe DR.DriverReferral -> DriverStats -> DDGR.CachedGoHomeRequest -> Maybe [LYT.TagNameValueExpiry] -> Maybe HighPrecMoney -> Maybe HighPrecMoney -> Maybe DR.DriverReferral -> Maybe Text -> Maybe FDA.FleetDriverAssociation -> Maybe FDA.FleetDriverAssociation -> Maybe Bool -> m DriverInformationRes
makeDriverInformationRes merchantOpCityId lockView DriverEntityRes {..} driverInfo merchant referralCode driverStats dghInfo personTags currentDues manualDues operatorReferral operatorId mbInactiveFda mbActiveFda mbFleetInfo = do
  -- The locks were worked out with the driver entity: reuse them (no vehicle means none were, so read the lock).
  mbLockedFda <- maybe (DPP.lockCashRide driverInfo mbActiveFda) (\(locks, _) -> pure (DPP.withLockedCashRide locks <$> mbActiveFda)) lockView.withLocks
  (activeFleet, fleetRequest, fleetOwnerName') <-
    if mbFleetInfo == Just True || driverInfo.onboardingAs == Just DriverInfo.FLEET_DRIVER
      then do
        let fleetOwnerIds = catMaybes [(.fleetOwnerId) <$> mbActiveFda, (.fleetOwnerId) <$> mbInactiveFda]
        fleetOwners <- QPerson.findAllByPersonIds fleetOwnerIds

        activeFleetInfo <- case mbActiveFda of
          Just activeFda ->
            case find (\p -> p.id.getId == activeFda.fleetOwnerId) fleetOwners of
              Just person -> Just <$> buildFleetInfo person activeFda
              Nothing -> return Nothing
          Nothing -> return Nothing

        fleetRequestInfo <- case mbInactiveFda of
          Just inactiveFda ->
            case find (\p -> p.id.getId == inactiveFda.fleetOwnerId) fleetOwners of
              Just person -> Just <$> buildFleetInfo person inactiveFda
              Nothing -> return Nothing
          Nothing -> return Nothing

        -- Get fleet owner name from the already fetched fleetOwners list
        let fleetOwnerNameVal = case mbActiveFda of
              Just activeFda ->
                case find (\p -> p.id.getId == activeFda.fleetOwnerId) fleetOwners of
                  Just fleetOwner -> Just $ fleetOwner.firstName <> maybe "" (" " <>) fleetOwner.lastName
                  Nothing -> Nothing
              Nothing -> Nothing

        return (activeFleetInfo, fleetRequestInfo, fleetOwnerNameVal)
      else return (Nothing, Nothing, Nothing)
  lastEndedFleet <-
    if (mbFleetInfo == Just True || driverInfo.onboardingAs == Just DriverInfo.FLEET_DRIVER) && isNothing mbActiveFda && isNothing mbInactiveFda
      then QFDA.findLastEndedByDriverId id >>= maybe (pure Nothing) (\fda -> QPerson.findById (Id fda.fleetOwnerId) >>= mapM (`buildFleetInfo` fda))
      else pure Nothing
  operatorInfo <- case operatorId of
    Just opId -> do
      mbPerson <- QPerson.findById (Id opId)
      case mbPerson of
        Just person -> Just <$> buildOperatorInfo person
        Nothing -> return Nothing
    Nothing -> return Nothing
  merchantOperatingCity <- CQMOC.findById merchantOpCityId >>= fromMaybeM (MerchantOperatingCityDoesNotExist merchantOpCityId.getId)
  let mbVehicle = lockView.vehicle
      hasSharedCabTier = maybe False (\vehicle -> DPP.tierSelectedWith vehicle (snd <$> lockView.withLocks) DVST.SHARED_CAB) mbVehicle
  let vehicleCategory = fromMaybe DVC.AUTO_CATEGORY ((.category) =<< mbVehicle)
  mbPayoutConfig <- getOneConfig (PayoutConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, vehicleCategory = Just vehicleCategory, isPayoutEnabled = Nothing}) Nothing
  cancellationRateData <- SCR.getCancellationRateData merchantOpCityId id
  mbActiveFleetOwnerInfo <- maybe (pure Nothing) (\fda -> QFOI.findByPrimaryKey (Id fda.fleetOwnerId)) mbActiveFda
  fleetType <-
    if driverInfo.onboardingAs /= Just DriverInfo.FLEET_DRIVER
      then pure Nothing
      else case mbActiveFda of
        Just _ -> pure ((.fleetType) <$> mbActiveFleetOwnerInfo)
        Nothing -> maybe (pure Nothing) (\fda -> fmap (.fleetType) <$> QFOI.findByPrimaryKey (Id fda.fleetOwnerId)) mbInactiveFda
  resolvedOnboardingType <- QFDA.driverOnboardingType driverInfo <$> QFDA.findDriverFleetType driverInfo
  now <- getCurrentTime
  merchantConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  (membershipId, membershipFeeInfo) <-
    if fromMaybe False merchantConfig.sendMembershipIdInProfile
      then do
        memberships <- QStclMembership.findByDriverIdAndStatus id DStclMembership.SUBMITTED
        let stclCfg = merchantConfig.stclConfig
            feeInfo =
              MembershipFeeInfo
                { subscriptionAmount = fromMaybe DStclMembershipAction.defaultSubscriptionAmount (stclCfg >>= (.subscriptionAmount)),
                  pricePerShare = fromMaybe DStclMembershipAction.defaultPricePerShare (stclCfg >>= (.pricePerShare)),
                  maxSharesPerDriver = fromMaybe DStclMembershipAction.defaultMaxSharesPerDriver (stclCfg >>= (.maxSharesPerDriver))
                }
        pure ((.id) <$> listToMaybe (DL.sortOn (.createdAt) memberships), Just feeInfo)
      else return (Nothing, Nothing)
  bankDetails <-
    if merchant.onlinePayment
      then do
        mbDriverBankAccount <- QDBA.findByPrimaryKey id
        forM mbDriverBankAccount $ \DOBA.DriverBankAccount {..} -> do
          stripeLegalEntityName <- TPayment.fetchLegalEntityName merchantOpCityId paymentMode
          pure $ DOVT.BankAccountResp {paymentMode = fromMaybe DMPM.LIVE paymentMode, stripeLegalEntityName, ..}
      else return Nothing
  (refCode, dynamicReferralCode) <-
    case referralCode of
      Nothing -> do
        res <- DUR.generateReferralCode (Just SP.DRIVER) (driverStats.driverId, merchant.id, merchantOpCityId)
        return (Just $ Id res.referralCode, res.dynamicReferralCode)
      Just drc -> do
        transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
        fmap (\drc' -> (Just drc'.referralCode, drc'.dynamicReferralCode)) $
          if transporterConfig.dynamicReferralCodeEnabled
            then DUR.checkAndUpdateDynamicReferralCode merchantOperatingCity.merchantId merchantOpCityId transporterConfig onRide drc
            else pure drc
  let isPrepaidSubscriptionAndWalletEnabled = fromMaybe False merchant.prepaidSubscriptionAndWalletEnabled
      vehicleCategoryScopedPrepaidEnabled = fromMaybe False merchantConfig.subscriptionConfig.vehicleCategoryScopedPrepaidEnabled
      mbSubLedger =
        if vehicleCategoryScopedPrepaidEnabled
          then (\v -> show $ fromMaybe (DV.castVehicleVariantToVehicleCategory v.variant) v.category) <$> mbVehicle
          else Nothing
  (subsCreditBalance, panDec, panAadhaarLinkedFlag', gstinApplicableFlag', mbWalletAccount, bankAccountNumber', bankIfsc', bankVerificationStatus') <-
    if isPrepaidSubscriptionAndWalletEnabled
      then do
        mbRideCreditAccount <- FAccount.findAccountByCounterpartyAndType (Just FAccountTypes.DRIVER) (Just id.getId) FAccountTypes.RideCredit mbSubLedger
        mbPanCard <- QPanCard.findByDriverId id
        panDec' <- traverse (decrypt . (.panCardNumber)) mbPanCard
        mbGstin <- QDGExtra.findGSTInByDriverId id
        mbWalletAccount' <- FWallet.getWalletAccountByOwner FAccountTypes.DRIVER id.getId
        mbDriverBankAccountForRes <- QDBA.findByPrimaryKey id
        let panAadhaarLinkedFlag'' = (== DPanCard.PAN_AADHAAR_LINKED) <$> (mbPanCard >>= (.panAadhaarLinkage))
        let gstinApplicableFlag'' = (== Documents.VALID) . (.verificationStatus) <$> mbGstin
        let bankAccountNumber'' = mbDriverBankAccountForRes <&> (.accountId)
        let bankIfsc'' = mbDriverBankAccountForRes >>= (.ifscCode)
        let bankVerificationStatus'' = mbDriverBankAccountForRes <&> mkBankVerificationStatus
        return ((.balance) <$> mbRideCreditAccount, panDec', panAadhaarLinkedFlag'', gstinApplicableFlag'', mbWalletAccount', bankAccountNumber'', bankIfsc'', bankVerificationStatus'')
      else return (Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing)
  let driverReferralApplied = isJust driverInfo.referredByDriverId
      fleetReferralApplied = isJust driverInfo.referredByFleetOwnerId
      operatorReferralApplied = isJust driverInfo.referredByOperatorId
  hasActiveRc <- isJust <$> QRCAssociation.findActiveAssociationByDriver id True
  availableForRidesInfo <- AvailableForRides.getAvailableForRidesInfo merchantConfig id personTags
  activeProfileWarnings <- BT.readProfileWarnings BTT.DRIVER id.getId
  nudgeRideActive <-
    if fromMaybe False driverInfo.onNudgeRide
      then
        Ride.notOnNudgeRide id >>= \veryMuchNotOnNudgeRide ->
          if veryMuchNotOnNudgeRide
            then do
              fork "Update Wrongly Set OnNudgeRide" $ QDriverInformation.updateOnNudgeRide (Just False) id
              return False
            else return True
      else return False
  getConfig (GoHomeConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (InvalidRequest $ "GoHome Config not found for MerchantOperatingCity: " <> merchantOpCityId.getId) >>= \cfg ->
    return $
      DriverInformationRes
        { organization = DM.makeMerchantAPIEntity merchant,
          fleetOwnerName = fleetOwnerName',
          referralCode = refCode <&> (.getId),
          dynamicReferralCode = dynamicReferralCode,
          numberOfRides = driverStats.totalRides,
          driverGoHomeInfo = dghInfo,
          availableForRidesInfo,
          isGoHomeEnabled = cfg.enableGoHome,
          operatingCity = merchantOperatingCity.city,
          operatingCityName = T.pack $ show merchantOperatingCity.city,
          currentDuesWithCurrency = flip PriceAPIEntity merchantOperatingCity.currency <$> currentDues,
          manualDuesWithCurrency = flip PriceAPIEntity merchantOperatingCity.currency <$> manualDues,
          payoutVpa = payoutVpa,
          isPayoutEnabled = mbPayoutConfig <&> (.isPayoutEnabled),
          payoutVpaStatus = payoutVpaStatus,
          payoutRewardAmount = mbPayoutConfig <&> (.referralRewardAmountPerRide),
          payoutVpaBankAccount = payoutVpaBankAccount,
          cancellationRateInWindow = (.cancellationRate) <$> cancellationRateData,
          cancelledRidesCountInWindow = (.cancelledCount) <$> cancellationRateData,
          assignedRidesCountInWindow = (.assignedCount) <$> cancellationRateData,
          windowSize = (.windowSize) <$> cancellationRateData,
          assignedRidesCountDaily = (.assignedCountDaily) <$> cancellationRateData,
          cancelledRidesCountDaily = (.cancelledCountDaily) <$> cancellationRateData,
          assignedRidesCountWeekly = (.assignedCountWeekly) <$> cancellationRateData,
          cancelledRidesCountWeekly = (.cancelledCountWeekly) <$> cancellationRateData,
          cancellationRateSlabConfig = merchantConfig.cancellationRateSlabConfig,
          favCount = Just driverStats.favRiderCount,
          operatorReferralCode = (.referralCode.getId) <$> operatorReferral,
          activeFleet = activeFleet,
          recentFleetInfo = activeFleet <|> fleetRequest <|> lastEndedFleet,
          fleetRequest = fleetRequest,
          fleetOwnerId = (.fleetOwnerId) <$> mbActiveFda,
          enableCashRide = Just $ QFDA.effectiveEnableCashRide now (ownValue driverInfo.enableCashRide) mbLockedFda (mbActiveFleetOwnerInfo >>= (.enableCashRide)),
          onboardingAs = case activeFleet of
            Just _ -> Just DriverInfo.FLEET_DRIVER
            Nothing -> driverInfo.onboardingAs <|> merchantConfig.defaultOnboardingAs,
          fleetType,
          onboardingType = Just resolvedOnboardingType,
          companyOwnership = QFDA.companyOwnershipWith driverInfo mbActiveFda mbActiveFleetOwnerInfo,
          subscriptionCreditBalance = subsCreditBalance,
          operatorInfo = operatorInfo,
          pan = panDec,
          panAadhaarLinkedFlag = panAadhaarLinkedFlag',
          gstinApplicableFlag = gstinApplicableFlag',
          tdsApplicableFlag = Nothing,
          walletId = (\acc -> acc.id.getId) <$> mbWalletAccount,
          bankAccountNumber = bankAccountNumber',
          bankIfsc = bankIfsc',
          bankVerificationStatus = bankVerificationStatus',
          upiId = payoutVpa,
          createdAt = registeredAt,
          forwardBatchingEnabled = driverInfo.forwardBatchingEnabled,
          approved = driverInfo.approved,
          blockedReason = driverInfo.blockedReason,
          disabledReasonFlag = driverInfo.disabledReasonFlag,
          preferredMapProvider = driverInfo.preferredMapProvider,
          behaviourWarnings = if null activeProfileWarnings then Nothing else Just activeProfileWarnings,
          -- module-qualified: VehicleVariant's SHARED_CAB is also in scope
          activeRideType = if hasSharedCabTier then Just Domain.Action.UI.Driver.SHARED_CAB else Nothing,
          publicTransportVersion = Nothing,
          onNudgeRide = nudgeRideActive,
          ..
        }

getNearbySearchRequests ::
  ( EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    CacheFlow m r,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    CHV2.HasClickhouseEnv CHV2.APP_SERVICE_CLICKHOUSE m,
    ClickhouseFlow m r,
    HasField "enableAPILatencyLogging" r Bool,
    HasField "enableAPIPrometheusMetricLogging" r Bool
  ) =>
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  Maybe (Id DST.SearchTry) ->
  m GetNearbySearchRequestsRes
getNearbySearchRequests (driverId, _, merchantOpCityId) searchTryIdReq = do
  nearbyReqs <- if isJust searchTryIdReq then QSRD.findByDriver driverId else runInReplica $ QSRD.findByDriver driverId
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let cancellationScoreRelatedConfig = mkCancellationScoreRelatedConfig transporterConfig
  cancellationRatio <- DP.getLatestCancellationRatio cancellationScoreRelatedConfig merchantOpCityId (cast driverId)
  -- The language the tier names are shown in: read for the first card that is built, and kept for the rest.
  driverLanguageRef <- newIORef Nothing
  let getDriverLanguage =
        readIORef driverLanguageRef >>= \case
          Just language -> pure language
          Nothing -> do
            language <- fromMaybe Maps.ENGLISH . (.language) <$> (QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId))
            writeIORef driverLanguageRef (Just language)
            pure language
  -- Skip cards whose searchTry is no longer ACTIVE (e.g. the original round after a reallocation): accepting them only returns 409.
  searchRequestForDriverAPIEntity <- catMaybes <$> mapM (buildSearchRequestForDriverAPIEntity cancellationRatio cancellationScoreRelatedConfig transporterConfig getDriverLanguage) nearbyReqs
  case searchTryIdReq of
    Just stid -> do
      let filteredSearchRequestForDriverAPIEntity = filter (\srfd -> srfd.searchTryId == stid) searchRequestForDriverAPIEntity
      return $ GetNearbySearchRequestsRes filteredSearchRequestForDriverAPIEntity
    Nothing -> return $ GetNearbySearchRequestsRes searchRequestForDriverAPIEntity
  where
    buildSearchRequestForDriverAPIEntity cancellationRatio cancellationScoreRelatedConfig transporterConfig getDriverLanguage nearbyReq = do
      let searchTryId = nearbyReq.searchTryId
      searchTry <- QST.findById searchTryId >>= fromMaybeM (SearchTryNotFound searchTryId.getId)
      if searchTry.status /= DST.ACTIVE
        then pure Nothing
        else Just <$> (USRD.getSentEntity nearbyReq >>= maybe (buildActiveEntity cancellationRatio cancellationScoreRelatedConfig transporterConfig getDriverLanguage nearbyReq searchTry) pure)
    buildActiveEntity cancellationRatio cancellationScoreRelatedConfig transporterConfig getDriverLanguage nearbyReq searchTry = do
      searchRequest <- runInReplica $ QSR.findById searchTry.requestId >>= fromMaybeM (SearchRequestNotFound searchTry.requestId.getId)
      (estimate :: Maybe Estimate) <- runInReplica $ QEst.findById (Id searchTry.estimateId)
      bapMetadata <- CQSM.findBySubscriberIdAndDomain (Id searchRequest.bapId) Domain.MOBILITY
      isValueAddNP <- CQVAN.isValueAddNP searchRequest.bapId
      mbRiderDetails <- maybe (pure Nothing) (runInReplica . QRiderDetails.findById) searchRequest.riderId
      farePolicy <- getFarePolicyByEstOrQuoteId Nothing (Just $ Maps.getCoordinates searchRequest.fromLocation) (Just . Maps.getCoordinates =<< searchRequest.toLocation) searchRequest.fromLocGeohash searchRequest.toLocGeohash searchRequest.estimatedDistance searchRequest.estimatedDuration searchRequest.merchantOperatingCityId searchTry.tripCategory nearbyReq.vehicleServiceTier searchRequest.area (fromMaybe searchTry.estimateId nearbyReq.estimateId) Nothing Nothing searchRequest.dynamicPricingLogicVersion (Just searchRequest.transactionId) searchRequest.configInExperimentVersions searchRequest.specialLocationName
      popupDelaySeconds <- DP.getPopupDelay merchantOpCityId (cast driverId) cancellationRatio cancellationScoreRelatedConfig transporterConfig.defaultPopupDelay
      let useSilentFCMForForwardBatch = transporterConfig.useSilentFCMForForwardBatch
      let driverPickUpCharges = USRD.extractDriverPickupCharges farePolicy.farePolicyDetails
          parkingCharges = farePolicy.parkingCharge
      let safetyCharges = maybe 0 DCC.charge $ find (\ac -> DCC.SAFETY_PLUS_CHARGES == ac.chargeCategory) farePolicy.conditionalCharges
      -- Scheduled rides: when this driver is short of the minimum balance, send that minimum so the app can guide them to recharge.
      nowForWalletFlag <- getCurrentTime
      mbScheduledRideMinWalletBalance <- FWallet.getScheduledRideMinBalanceIfShort transporterConfig searchTry.isScheduled searchTry.startTime nowForWalletFlag (pure $ scheduledRideMinWalletFloor farePolicy.conditionalCharges) driverId.getId
      driverLanguage <- getDriverLanguage
      mbTierName <- USRD.translatedTierName driverLanguage searchRequest nearbyReq
      -- No booking is at hand here, so a shared run's is read; any other trip reads nothing.
      mbRunPassengers <-
        if DTC.isSharedRouteTrip searchTry.tripCategory
          then USRD.runPassengerCount searchTry <$> QBooking.findByQuoteId searchTry.estimateId
          else pure Nothing
      -- Seconds 0 as we don't know where he/she lies within the driver pool, anyways this API is not used in prod now.
      return $ (USRD.makeSearchRequestForDriverAPIEntity nearbyReq searchRequest searchTry bapMetadata popupDelaySeconds Nothing (Seconds 0) nearbyReq.vehicleServiceTier False isValueAddNP useSilentFCMForForwardBatch driverPickUpCharges parkingCharges safetyCharges (estimate >>= (.fareParams) >>= (.congestionCharge)) (estimate >>= (.fareParams) >>= (.petCharges)) (estimate >>= (.fareParams) >>= (.priorityCharges)) (estimate >>= (.fareParams) >>= (.tollCharges)) (estimate >>= (.fareParams) >>= (.govtCharges)) (Just farePolicy) transporterConfig.taxConfig.taxRegime (fromMaybe False transporterConfig.showGrossFares) mbRiderDetails transporterConfig.showRoutePerRequest Nothing) {USRD.scheduledRideMinWalletBalance = mbScheduledRideMinWalletBalance, USRD.vehicleServiceTier = mbTierName, USRD.numberOfPassengers = mbRunPassengers}
    mkCancellationScoreRelatedConfig :: TransporterConfig -> CancellationScoreRelatedConfig
    mkCancellationScoreRelatedConfig tc = CancellationScoreRelatedConfig tc.popupDelayToAddAsPenalty tc.thresholdCancellationScore tc.minRidesForCancellationScore

offerQuoteLockKey :: Id Person -> Text
offerQuoteLockKey driverId = "Driver:OfferQuote:DriverId-" <> driverId.getId

-- DEPRECATED
offerQuote :: (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> Maybe Text -> DriverOfferReq -> Flow APISuccess
offerQuote (driverId, merchantId, merchantOpCityId) clientId DriverOfferReq {..} = do
  let response = Accept
  void $ respondQuote (driverId, merchantId, merchantOpCityId) clientId Nothing Nothing Nothing Nothing Nothing Nothing DriverRespondReq {searchRequestId = Nothing, searchTryId = Just searchRequestId, notificationSource = Nothing, renderedAt = Nothing, respondedAt = Nothing, ..}
  pure Success

respondQuote :: (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> Maybe Text -> Maybe Version -> Maybe Version -> Maybe Version -> Maybe Text -> Maybe Text -> Maybe Text -> DriverRespondReq -> Flow DriverRespondRes
respondQuote (driverId, merchantId, merchantOpCityId) clientId mbBundleVersion mbClientVersion mbConfigVersion mbReactBundleVersion mbDevice mbClientFeatures req = do
  searchTryId <- req.searchRequestId <|> req.searchTryId & fromMaybeM (InvalidRequest "searchTryId field is not present.")
  searchTry <- QST.findById searchTryId >>= fromMaybeM (SearchTryNotFound searchTryId.getId)
  mSReqFD <- QSRD.findByDriverAndSearchTryId driverId searchTry.id
  sReqFD <-
    case mSReqFD of
      Just srfd -> return srfd
      Nothing -> do
        logWarning $ "Active Search request not found for the driver with driverId " <> driverId.getId <> " and searchTryId " <> searchTryId.getId
        if searchTry.status == DST.COMPLETED
          then throwError $ RideRequestAlreadyAccepted
          else throwError $ CustomerCancelled
  driverStats <- QDriverStats.findById driverId >>= fromMaybeM DriverInfoNotFound
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let metricsDistanceBucketEdges = SML.distanceBucketEdges transporterConfig
  mbOneShotRideRes <- case req.response of
    Accept -> do
      quoteRespondCoolDown <- asks (.quoteRespondCoolDown)
      lockRespondQuote <- Redis.tryLockRedis (offerQuoteLockKeyWithCoolDown driverId) quoteRespondCoolDown
      lockEditDestination <- Redis.tryLockRedis (editDestinationLockKey driverId) 10
      callWithErrorHandling $
        if lockRespondQuote && lockEditDestination
          then do
            let reqOfferedValue = (req.offeredFareWithCurrency <&> (.amount)) <|> (toHighPrecMoney <$> req.offeredFare)
            SMerchant.checkCurrencies searchTry.currency [req.offeredFareWithCurrency]
            now <- getCurrentTime
            when (searchTry.validTill < now) $ throwError SearchRequestExpired
            when (sReqFD.isForwardRequest) $ do
              mbGeohash <- Redis.runInMultiCloudRedisMaybeResult $ Redis.withMasterRedis $ Redis.get (editDestinationUpdatedLocGeohashKey driverId)
              when (maybe False (sReqFD.previousDropGeoHash /=) mbGeohash) $ throwError CustomerDestinationUpdated
            -- grace window so a last-second accept doesn't fail on API latency
            unless (QSRD.isRespondableAt now sReqFD) $ throwError (InvalidRequest "Quote can't be responded. SearchReqForDriver is expired")
            searchReq <- QSR.findById searchTry.requestId >>= fromMaybeM (SearchRequestNotFound searchTry.requestId.getId)
            -- fetch if any booking exist with same transaction id and status in activeBookingStatus
            when (DTC.isDynamicOfferTrip searchTry.tripCategory) $ do
              mbActiveBooking <- runInMasterRedis $ QBE.findByTransactionIdAndStatuses searchReq.transactionId [DRB.NEW, DRB.TRIP_ASSIGNED]
              -- Under BPP single-booking reallocation the reused booking (id == searchTry.messageId) is
              -- intentionally kept NEW to re-assign onto; that's not a double-accept. Any OTHER booking is.
              whenJust mbActiveBooking $ \activeBooking ->
                when (activeBooking.id.getId /= searchTry.messageId) $
                  throwError RideRequestAlreadyAccepted
            merchant <- CQM.findById searchReq.providerId >>= fromMaybeM (MerchantDoesNotExist searchReq.providerId.getId)
            driver <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
            -- Saved on accept, before the ride exists, so a stop change on it sees what this app supports.
            SClientFeatures.saveClientFeatures driver mbClientFeatures
            driverInfo <- QDriverInformation.findById (cast driverId) >>= fromMaybeM DriverInfoNotFound
            throwErrorOnRide transporterConfig.includeDriverCurrentlyOnRide driverInfo sReqFD.isForwardRequest
            when (sReqFD.response == Just Reject) $ do
              throwError QuoteAlreadyRejected
            -- Already accepted (e.g. silent-assign left response=Accept): do not bump ij:bm again.
            when (sReqFD.response == Just Accept) $ throwError RideRequestAlreadyAccepted
            whenM thereAreActiveQuotes (throwError FoundActiveQuotes)
            (driverFCMPulledList, mbRideRes) <- case DTC.tripCategoryToPricingPolicy searchTry.tripCategory of
              DTC.EstimateBased _ -> do
                let oneShotAssignAction driverQuote =
                      OneShot.oneShotAssign
                        OneShot.OneShotAssignReq
                          { merchant = merchant,
                            searchReq = searchReq,
                            searchTry = searchTry,
                            driverQuote = driverQuote,
                            driver = driver,
                            driverStats = driverStats,
                            clientId = clientId,
                            transporterConfig = transporterConfig
                          }
                    betterDriverSwapAction driverQuote =
                      BetterDriverSwap.betterDriverSwapAssign
                        BetterDriverSwap.BetterDriverSwapReq
                          { merchant = merchant,
                            searchReq = searchReq,
                            searchTry = searchTry,
                            driverQuote = driverQuote,
                            driver = driver,
                            driverStats = driverStats,
                            driverInfo = driverInfo,
                            clientId = clientId,
                            transporterConfig = transporterConfig
                          }
                acceptDynamicOfferDriverRequest (Just (assignReusedBookingForDynamicReallocation merchant searchTry sReqFD driver transporterConfig)) clientId merchantId merchantOpCityId merchant searchTry searchReq driver sReqFD mbBundleVersion mbClientVersion mbConfigVersion mbReactBundleVersion mbDevice reqOfferedValue driverStats transporterConfig (Just oneShotAssignAction) (Just betterDriverSwapAction)
              -- Static-offer: the booking already exists (created at confirm) and the ride is
              -- initialized inside the accept, so it returns the assigned-ride payload too.
              DTC.QuoteBased _ -> acceptStaticOfferDriverRequest (Just searchTry) (Just sReqFD) driver (fromMaybe searchTry.estimateId sReqFD.estimateId) reqOfferedValue merchant clientId transporterConfig Nothing Nothing
            Analytics.recordFleetOperatorAnalytics transporterConfig (Analytics.OfferAccepted driverId searchTry.id.getId)
            QSRD.updateDriverResponse (Just Accept) Inactive req.notificationSource req.renderedAt req.respondedAt sReqFD.id
            when (sReqFD.hasAvailableForRidesTag == Just True) $ AvailableForRides.resetRejectionStreak driverId
            when sReqFD.pickupZone $
              whenJust (searchReq.area >>= SL.pickupSpecialZoneIdFromArea) $ \specialLocationId ->
                SpecialZoneDriverDemand.resetQueueSkipCount specialLocationId driverId
            cityLabel <- SML.getCityLabel merchantOpCityId
            Metrics.incrementDriverResponseCounter merchant.shortId.getShortId cityLabel (show sReqFD.vehicleServiceTier) (show sReqFD.batchNumber) (show req.response) (SML.driverSearchReqFunnelLabels metricsDistanceBucketEdges sReqFD)
            -- City bt: + campaign ij:bm rrAccepted (policy in Lib.BehaviorTracker.CampaignQuote).
            -- Do not also publish bare QUOTE_RESPONSE_ACCEPT — that duplicated the tick and
            -- the old 3s debounce could drop a later legitimate accept/cancel sync.
            -- Single-count: AlreadyAccepted / inactive SRFD (incl. after silent assign).
            SLJourney.recordQuoteResponseAndCampaignMetrics
              merchantId
              merchantOpCityId
              transporterConfig.timeDiffFromUtc
              driverId
              Accept
            DS.driverScoreEventHandler merchantOpCityId $ buildDriverRespondEventPayload searchTry.id searchTry.requestId driverFCMPulledList
            unless (sReqFD.isForwardRequest) $ Redis.unlockRedis (editDestinationLockKey driverId)
            pure mbRideRes
          else do
            if not lockEditDestination
              then throwError $ DriverTransactionTryAgain Nothing
              else do
                void $ Redis.unlockRedis (editDestinationLockKey driverId)
                pure Nothing
    Reject -> do
      Analytics.recordFleetOperatorAnalytics transporterConfig (Analytics.OfferRejected driverId searchTry.id.getId)
      QSRD.updateDriverResponse (Just Reject) Inactive req.notificationSource req.renderedAt req.respondedAt sReqFD.id
      when (sReqFD.hasAvailableForRidesTag == Just True) $
        whenJust ((,) <$> transporterConfig.availableForRidesTagValidityMinutes <*> mfilter (> 0) transporterConfig.availableForRidesMaxConsecutiveRejections) $ \(validity, maxRejections) ->
          fork "availableForRidesRejectionStreak" $ AvailableForRides.recordRejection driverId validity maxRejections
      -- bt: QUOTE_RESPONSE_REJECT, anchored to the committed response (same series the
      -- POOLING ruleset reads via getSrdStatsCountersBulk).
      DP.recordQuoteResponseCounters merchantOpCityId driverId Reject
      -- Judge the reject against per-city QUOTE_RESPONSE_BEHAVIOR JsonLogic rules (snapshot →
      -- rules → consequences). Forked so rule evaluation never adds latency to the respond path.
      fork "quoteResponseBehavior" $ do
        snapshot <- DP.buildQuoteResponseSnapshot merchantOpCityId driverId Reject
        let fetchRules = \dom -> do
              localTime <- getLocalCurrentTime transporterConfig.timeDiffFromUtc
              TDL.getAppDynamicLogic (cast merchantOpCityId) dom localTime Nothing Nothing
        output <- BEOrch.orchestrate snapshot LYDL.Driver (cast merchantOpCityId) (BehaviorDispatch.behaviourEventCity (cast merchantOpCityId)) LYT.QUOTE_RESPONSE_BEHAVIOR fetchRules
        when (not (null output.consequences) || not (null output.communications)) $ do
          let dispatchCtx =
                BehaviorDispatch.DispatchContext
                  { merchantId = merchantId,
                    merchantOperatingCityId = merchantOpCityId,
                    counterConfig = Nothing,
                    actionEvent = Nothing
                  }
          dispatchOutcome <- BehaviorDispatch.handleConsequences dispatchCtx driverId output.consequences
          BehaviorDispatch.handleCommunications dispatchCtx driverId dispatchOutcome output.communications
      (merchantLabel, cityLabel) <- SML.getMetricsLabels merchantId merchantOpCityId
      Metrics.incrementDriverResponseCounter merchantLabel cityLabel (show sReqFD.vehicleServiceTier) (show sReqFD.batchNumber) (show req.response) (SML.driverSearchReqFunnelLabels metricsDistanceBucketEdges sReqFD)
      DP.removeSearchReqIdFromMap merchantId driverId searchTry.requestId
      -- Cross-batch reject accounting: the cumulative count reaches the POOLING ruleset on the
      -- next batch, the per-batch count tells us when a batch has been turned down outright.
      void $ DP.incrementSearchTryRejectCount searchTry.id
      batchRejectCount <- DP.incrementBatchRejectCount searchTry.id sReqFD.batchNumber
      -- Forked for the same reason as the queue-skip below: nothing here should add latency to
      -- the driver-respond hot path, and an early advance is fire-and-forget.
      -- Scheduled tries dispatch on their own timers; an early advance or top-up would send an unfiltered batch.
      unless searchTry.isScheduled $
        fork "continuousTopUpOrEarlyBatchAdvance" $ tryTopUpOrAdvanceBatchEarly searchTry sReqFD batchRejectCount
      fork "releaseOfferHoldsOnDriverReject" $ releaseOfferHoldsOnReject merchantId transporterConfig sReqFD searchTry.id
      -- Handle queue skip for special zone rides — forked so a slow Redis/LTS hop
      -- can't add latency to the driver-respond hot path.
      fork "specialZoneQueueSkipOnDriverReject" $ do
        searchReq <- QSRLite.findByIdLite searchTry.requestId >>= fromMaybeM (SearchRequestNotFound searchTry.requestId.getId)
        SpecialZoneDriverDemand.handleQueueSkipIfApplicable searchReq.pickupZoneGateId (show sReqFD.vehicleVariant) driverId merchantId (searchTry.id.getId <> ":" <> driverId.getId)
      unlockRedisQuoteKeys
      pure Nothing
    Pulled -> do
      Analytics.recordFleetOperatorAnalytics transporterConfig (Analytics.OfferPulled driverId searchTry.id.getId)
      QSRD.updateDriverResponse (Just Pulled) Inactive req.notificationSource req.renderedAt req.respondedAt sReqFD.id
      (merchantLabel, cityLabel) <- SML.getMetricsLabels merchantId merchantOpCityId
      Metrics.incrementDriverResponseCounter merchantLabel cityLabel (show sReqFD.vehicleServiceTier) (show sReqFD.batchNumber) (show req.response) (SML.driverSearchReqFunnelLabels metricsDistanceBucketEdges sReqFD)
      throwError UnexpectedResponseValue
  pure $ DriverRespondRes {result = "Success", ride = mbOneShotRideRes}
  where
    buildDriverRespondEventPayload searchTryId searchReqId restActiveDriverSearchReqs =
      DST.OnDriverAcceptingSearchRequest
        { restDriverIds = map (.driverId) restActiveDriverSearchReqs,
          response = req.response,
          ..
        }
    unlockRedisQuoteKeys = do
      Redis.unlockRedis (offerQuoteLockKeyWithCoolDown driverId)
      Redis.unlockRedis (editDestinationLockKey driverId)

    -- Every driver in the batch has now rejected, so waiting out singleBatchProcessTime before
    -- the next batch is pure dead time. Bump the search try's batch epoch — which orphans the
    -- job already scheduled, see isBatchChainSuperseded — and enqueue an immediate one in its
    -- place, so exactly one chain stays live and no batch is sent twice.
    --
    -- Only a *full* rejection qualifies: a batch still holding an unanswered offer may yet be
    -- accepted, and pulling that offer early would waste it.
    tryTopUpOrAdvanceBatchEarly searchTry sReqFD batchRejectCount = do
      mbSentCount <- DP.getBatchSentCount searchTry.id sReqFD.batchNumber
      hasReserve <- DP.hasDriverReserveList searchTry.id
      let isFullReject = maybe False (\sentCount -> sentCount > 0 && batchRejectCount >= sentCount) mbSentCount
      when (isFullReject || hasReserve) $ do
        searchReq <- QSR.findById searchTry.requestId >>= fromMaybeM (SearchRequestNotFound searchTry.requestId.getId)
        driverPoolConfig <-
          SCDPC.getDriverPoolConfig
            searchReq.merchantOperatingCityId
            searchTry.vehicleServiceTier
            searchTry.tripCategory
            (fromMaybe SL.Default searchReq.area)
            searchReq.estimatedDistance
            searchTry.searchRepeatType
            searchTry.searchRepeatCounter
            searchTry.baseFare
            searchReq
        if DP.isContinuousBatchingEnabled driverPoolConfig
          then do
            logInfo $
              "ContinuousBatchingTopUp: searchTryId=" <> searchTry.id.getId
                <> " batchNum="
                <> show sReqFD.batchNumber
            void $
              SSRD.processSendSearchRequestJob ("inline-topup-" <> searchTry.id.getId) $
                SendSearchRequestToDriverJobData
                  { searchTryId = searchTry.id,
                    estimatedRideDistance = searchReq.estimatedDistance,
                    batchEpoch = Nothing,
                    topUpSize = Just 1
                  }
          else do
            singleBatchProcessingTempDelay <- asks (.singleBatchProcessingTempDelay)
            now <- getCurrentTime
            let isEnabled = fromMaybe False driverPoolConfig.enableEarlyBatchAdvanceOnFullReject
                -- Never advance into the final batch: that one ends in the terminal cancel path,
                -- and pulling it in would change when the customer is told the search failed.
                hasBatchesLeft = sReqFD.batchNumber + 1 < driverPoolConfig.maxNumberOfBatches
                -- The same delay the normal reschedule carries: a second FCM arriving before the
                -- first has rendered costs more than the wait it saves.
                batchOldEnough = addUTCTime singleBatchProcessingTempDelay sReqFD.startTime <= now
            when (isFullReject && isEnabled && hasBatchesLeft && batchOldEnough) $ do
              epoch <- DP.bumpBatchEpoch searchTry.id
              logInfo $
                "EarlyBatchAdvance: searchTryId=" <> searchTry.id.getId
                  <> " batchNum="
                  <> show sReqFD.batchNumber
                  <> " epoch="
                  <> show epoch
              let advanceJobData =
                    SendSearchRequestToDriverJobData
                      { searchTryId = searchTry.id,
                        estimatedRideDistance = searchReq.estimatedDistance,
                        batchEpoch = Just epoch,
                        topUpSize = Nothing
                      }
              -- Dispatch the next batch inline (we are already inside a fork), like the
              -- continuous-batching top-up above, instead of paying the scheduler's
              -- enqueue -> producer-poll round trip exactly when every driver has already
              -- rejected. The job's ReSchedule result must be converted back into a
              -- scheduled job here, or the batch chain would end with this batch.
              res <- withTryCatch "inlineEarlyBatchAdvance" $ SSRD.processSendSearchRequestJob ("inline-early-advance-" <> searchTry.id.getId) advanceJobData
              case res of
                Right (ReSchedule scheduleTime) -> do
                  now' <- getCurrentTime
                  createJobIn @_ @'SendSearchRequestToDriver (Just searchReq.providerId) (Just searchReq.merchantOperatingCityId) (max 1 (diffUTCTime scheduleTime now')) advanceJobData
                Right _ -> pure ()
                Left err -> do
                  -- The epoch is already bumped (the pending job is orphaned), so the chain
                  -- must survive an inline failure: fall back to the scheduler path.
                  logError $ "inlineEarlyBatchAdvance failed, falling back to scheduled dispatch: " <> show err
                  createJobIn @_ @'SendSearchRequestToDriver (Just searchReq.providerId) (Just searchReq.merchantOperatingCityId) 0 advanceJobData
    callWithErrorHandling func = do
      exep <- withTryCatch "callWithErrorHandling:respondQuote" func
      case exep of
        Left e -> do
          unlockRedisQuoteKeys
          someExceptionToAPIErrorThrow e
        Right a -> pure a

    someExceptionToAPIErrorThrow exc
      | Just (HTTPException err) <- fromException exc = throwError err
      | Just (BaseException err) <- fromException exc =
        throwError . InternalError . fromMaybe (show err) $ toMessage err
      | otherwise = throwError . InternalError $ show exc

    thereAreActiveQuotes = do
      driverUnlockDelay <- asks (.driverUnlockDelay)
      activeQuotes <- QDrQt.findActiveQuotesByDriverId driverId driverUnlockDelay
      logDebug $ "active quotes for driverId = " <> driverId.getId <> show activeQuotes
      pure $ not $ null activeQuotes

-- | On driver reject, release the offer holds for this search try — unless the
--   holds belong to a fleet that still has another driver actively offered.
--   Gated on the merchant actually placing offer holds (driver wallet or
--   prepaid enabled), so every other merchant's rejects skip the Redis work;
--   the merchant read itself runs inside the caller's fork, off the respond
--   hot path.
--   TODO : Handle race if needed later
releaseOfferHoldsOnReject :: Id DM.Merchant -> TransporterConfig -> SearchRequestForDriver -> Id DST.SearchTry -> Flow ()
releaseOfferHoldsOnReject merchantId transporterConfig sReqFD searchTryId = do
  merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantDoesNotExist merchantId.getId)
  let offerHoldsEnabled = transporterConfig.driverWalletConfig.enableDriverWallet || fromMaybe False merchant.prepaidSubscriptionAndWalletEnabled
  when offerHoldsEnabled $ do
    mbFinanceFleetOwnerId <- QFDA.resolveFinanceFleetOwner sReqFD.driverId sReqFD.fleetOwnerId
    let holdOwnerId = maybe sReqFD.driverId.getId (.getId) mbFinanceFleetOwnerId
    sameFleetStillActive <- case mbFinanceFleetOwnerId of
      Nothing -> pure False
      Just fleetOwnerId -> do
        activeSRFDs <- runInMasterRedis $ QSRD.findAllActiveBySTId searchTryId Active
        pure $ any (\srfd -> srfd.id /= sReqFD.id && srfd.fleetOwnerId == Just fleetOwnerId) activeSRFDs
    unless sameFleetStillActive $ FWallet.removeOfferHolds holdOwnerId searchTryId.getId

-- Dynamic-reallocation assign (enableBppReallocation): D2 accepts the re-dispatched offer for a booking D1 left
-- reset to NEW, so we skip the offer/on_select and directly re-price + assign the reused booking BPP-side, then
-- send on_update. Concrete Flow (initializeRide/deactivateExistingQuotes); injected into the polymorphic accept path.
assignReusedBookingForDynamicReallocation ::
  DM.Merchant ->
  DST.SearchTry ->
  SearchRequestForDriver ->
  SP.Person ->
  TransporterConfig ->
  DDrQuote.DriverQuote ->
  DRB.Booking ->
  Flow [SearchRequestForDriver]
assignReusedBookingForDynamicReallocation merchant searchTry sReqFD driver transporterConfig driverQuote' reusedBooking = do
  isBookingCancelled' <- CS.isBookingCancelled reusedBooking.id
  when isBookingCancelled' $ throwError (InternalError "BOOKING_CANCELLED")
  assignmentClaimed <- CS.tryMarkBookingAssignmentInprogress reusedBooking.id
  unless assignmentClaimed $ throwError RideRequestAlreadyAccepted
  -- Past the assignment claim every failure must release the marker, else Booking:Assigned survives its
  -- full 120s TTL and whenBookingCancellable rejects the rider's cancel on a booking that has no ride.
  result <- withTryCatch "assignReusedBookingForDynamicReallocation" $ do
    ensureBookingUnassigned reusedBooking
    mbFarePolicyForCommission <- getFarePolicyByEstOrQuoteIdWithoutFallback driverQuote'.id.getId
    commission <- FC.calculateCommission driverQuote'.fareParams mbFarePolicyForCommission
    let cancellationDuesCommission = FC.calculateCancellationDuesCommission reusedBooking.cancellationDuesCommission driverQuote'.fareParams
    refreshedDiscount <- CallBAPInternal.refreshOfferDiscount reusedBooking reusedBooking.discountAmount (Just driverQuote'.vehicleServiceTier) reusedBooking.fareParams driverQuote'.fareParams
    let mbClampedDiscount = FC.clampDiscountToDiscountable reusedBooking.fixedPriceIncludedCharges driverQuote'.fareParams refreshedDiscount
        chargeRes = FC.finalisePaymentCharge reusedBooking.paymentChargeDetails driverQuote'.estimatedFare (fromMaybe 0 driverQuote'.fareParams.paymentProcessingFee + fromMaybe 0 driverQuote'.fareParams.paymentProcessingFeeTax) mbClampedDiscount driverQuote'.fareParams
        mbPaymentCharge = chargeRes.paymentCharge
        mbPaymentChargeBearer = chargeRes.paymentChargeBearer
    now <- getCurrentTime
    -- Re-derive tier-dependent fields from the new driver's quote: a multi-tier search try can reassign the reused booking to a different service tier. Mirrors buildBooking's source of truth (Init.hs).
    vehicleServiceTierItem <- CQVST.findByServiceTierTypeAndCityIdInRideFlow driverQuote'.vehicleServiceTier reusedBooking.merchantOperatingCityId (reusedBooking.area >>= SL.pickupSpecialZoneIdFromArea) >>= fromMaybeM (VehicleServiceTierNotFound (show driverQuote'.vehicleServiceTier))
    let tollApplicable = DTC.isTollApplicableForTrip driverQuote'.vehicleServiceTier reusedBooking.tripCategory
    mFleetAssociation <- QFDA.findByDriverId driver.id True
    -- in-mem re-priced booking, not a re-read: the KV cluster is connectReadOnly=True, so findById can be served by a lagging replica and feed initializeRide a stale (pre-reallocation) fare. This record is the single source of truth persisted by updateReallocationResetDynamic below.
    let uBookingPre =
          reusedBooking
            { DRB.quoteId = driverQuote'.id.getId,
              DRB.estimatedFare = chargeRes.adjustedFare,
              DRB.fareParams = chargeRes.adjustedFareParams,
              DRB.estimatedCongestionCharge = driverQuote'.fareParams.congestionCharge,
              DRB.commission = commission,
              DRB.cancellationDuesCommission = cancellationDuesCommission,
              DRB.cancellationDuesCommissionTaxBreakup = FC.calculateCancellationDuesCommissionTax reusedBooking.cancellationDuesCommissionTaxBreakup driverQuote'.fareParams,
              DRB.paymentCharge = mbPaymentCharge,
              DRB.paymentChargeBearer = mbPaymentChargeBearer,
              DRB.discountAmount = mbClampedDiscount,
              DRB.isPetRide = isJust driverQuote'.fareParams.petCharges,
              DRB.vehicleServiceTier = driverQuote'.vehicleServiceTier,
              DRB.vehicleServiceTierName = vehicleServiceTierItem.name,
              DRB.vehicleServiceTierSeatingCapacity = vehicleServiceTierItem.seatingCapacity,
              DRB.vehicleServiceTierAirConditioned = vehicleServiceTierItem.airConditionedThreshold,
              DRB.isAirConditioned = vehicleServiceTierItem.isAirConditioned,
              DRB.isSafetyPlus = DCC.SAFETY_PLUS_CHARGES `elem` map (.chargeCategory) driverQuote'.fareParams.conditionalCharges,
              DRB.distanceToPickup = Just driverQuote'.distanceToPickup,
              DRB.tollCharges = if tollApplicable then reusedBooking.tollCharges else Nothing,
              DRB.tollIds = if tollApplicable then reusedBooking.tollIds else Nothing,
              DRB.tollNames = if tollApplicable then reusedBooking.tollNames else Nothing,
              DRB.coinsRewardedOnGoldTierRide = driverQuote'.coinsRewardedOnGoldTierRide,
              DRB.preferenceMatchScore = driverQuote'.preferenceMatchScore,
              DRB.isAutoAccepted = driverQuote'.isAutoAccepted,
              DRB.dqDurationToPickup = Just sReqFD.durationToPickup,
              DRB.status = DRB.NEW,
              DRB.startTime = now,
              DRB.updatedAt = now
            }
    QFP.updatePaymentCharge driverQuote'.fareParams uBookingPre.fareParams
    QBE.updateReallocationResetDynamic uBookingPre now
    (ride, _, vehicle) <- initializeRide merchant driver uBookingPre Nothing Nothing driverQuote'.clientId Nothing (mFleetAssociation <&> (.fleetOwnerId) <&> Id) True False Nothing
    -- after initializeRide: a pre-ride failure then leaves the searchTry dispatchable, so the allocator's
    -- cancelBookingIfApplies still rescues the reused booking instead of stranding it NEW with no ride.
    QST.updateStatus DST.COMPLETED searchTry.id
    QST.markReallocationOutcome searchTry
    void $ deactivateExistingQuotes reusedBooking.merchantOperatingCityId merchant.id driver.id searchTry.id (mkPrice (Just driverQuote'.currency) driverQuote'.estimatedFare) (Just transporterConfig)
    uBooking <- QBooking.findById reusedBooking.id >>= fromMaybeM (BookingNotFound reusedBooking.id.getId)
    handle (reallocErrHandler uBooking) $ sendRideAssignedUpdateToBAP uBooking ride driver vehicle
    CS.markBookingCancellationCompleted uBooking.id
    CS.markBookingAssignmentCompleted uBooking.id
    return []
  case result of
    Right res -> pure res
    Left exc -> releaseBookingMarkers reusedBooking >> throwM exc
  where
    -- release both markers, else they block a cancel of the now-assigned booking for the rest of their TTL
    releaseBookingMarkers uBooking = CS.markBookingCancellationCompleted uBooking.id >> CS.markBookingAssignmentCompleted uBooking.id
    reallocErrHandler uBooking exc
      | Just BecknAPICallError {} <- fromException @BecknAPICallError exc = releaseBookingMarkers uBooking >> cancelBooking uBooking (Just driver) merchant >> throwM exc
      | Just ExternalAPICallError {} <- fromException @ExternalAPICallError exc = releaseBookingMarkers uBooking >> cancelBooking uBooking (Just driver) merchant >> throwM exc
      | otherwise = throwM exc

-- A booking is not accepted by a driver whose vehicle cannot take its group, whichever way it reached them.
ensurePassengerLuggageFits :: SP.Person -> DRB.Booking -> Flow ()
ensurePassengerLuggageFits driver booking =
  whenJust (SPL.storedPassengerLuggage booking.numberOfPassengers booking.numberOfCheckInBags booking.numberOfCabinBags) $ \_ -> do
    mbVehicle <- QVehicle.findById driver.id
    mbServiceTier <- CQVST.findByServiceTierTypeAndCityIdInRideFlow booking.vehicleServiceTier booking.merchantOperatingCityId Nothing
    unless (SPL.fitsStoredPassengerLuggage (mbVehicle >>= (.luggageCapacity)) mbServiceTier booking.numberOfPassengers booking.numberOfCheckInBags booking.numberOfCabinBags) $
      throwError (InvalidRequest "Your vehicle cannot take this booking's passengers and luggage.")

-- | The booking is still to be assigned (NEW). A cancelled one says so, instead of "already accepted": an ops retry on a
-- run whose first assignment failed and was undone reads the truth. Any other status is a booking taken already.
ensureBookingUnassigned :: DRB.Booking -> Flow ()
ensureBookingUnassigned booking = case booking.status of
  DRB.NEW -> pure ()
  DRB.CANCELLED -> throwError (BookingInvalidStatus ("Booking " <> booking.id.getId <> " is cancelled"))
  _ -> throwError RideRequestAlreadyAccepted

acceptStaticOfferDriverRequest :: Maybe DST.SearchTry -> Maybe SearchRequestForDriver -> SP.Person -> Text -> Maybe HighPrecMoney -> DM.Merchant -> Maybe Text -> TransporterConfig -> Maybe DRB.Booking -> Maybe DRide.ScheduledAcceptanceMode -> Flow ([SearchRequestForDriver], Maybe RideCommon.DriverRideRes)
acceptStaticOfferDriverRequest mbSearchTry mbDriverSReqFD driver quoteId reqOfferedValue merchant clientId transporterConfig mbBooking mbForcedAcceptanceMode = do
  whenJust reqOfferedValue $ \_ -> throwError (InvalidRequest "Driver can't offer fare in static trips")
  quote <- QQuote.findById (Id quoteId) >>= fromMaybeM (QuoteNotFound quoteId)
  booking <- maybe (QBooking.findByQuoteId quote.id.getId >>= fromMaybeM (BookingDoesNotExist quote.id.getId)) pure mbBooking
  ensurePassengerLuggageFits driver booking
  when booking.isScheduled $ do
    nowT <- getCurrentTime
    mbShortOf <- FWallet.getScheduledRideMinBalanceIfShort transporterConfig booking.isScheduled booking.startTime nowT (getScheduledRideMinWalletBalance quote transporterConfig) driver.id.getId
    whenJust mbShortOf $ \minBalance ->
      throwError (InvalidRequest $ "Insufficient wallet balance to accept a scheduled ride. You need a minimum balance of " <> show minBalance <> ".")
  when booking.isScheduled $ SBOC.ensureNoScheduledOverlap merchant.id driver.id transporterConfig booking
  mFleetAssociation <- QFDA.findByDriverId driver.id True
  let mFleetOwnerId = mFleetAssociation <&> (.fleetOwnerId) <&> Id
  isBookingCancelled' <- CS.isBookingCancelled booking.id
  when isBookingCancelled' $ throwError (InternalError "BOOKING_CANCELLED")
  assignmentClaimed <- CS.tryMarkBookingAssignmentInprogress booking.id
  unless assignmentClaimed $ throwError RideRequestAlreadyAccepted
  -- Past the claim the booking is this driver's to assign, so every failure undoes the accept: it releases
  -- the claim (else retries read RideRequestAlreadyAccepted for its 120s TTL) and, when no ride was created,
  -- voids the booking's holds and puts a scheduled booking back on the board.
  assignResult <- withTryCatch "acceptStaticOfferDriverRequest:assign" $ do
    -- the caller's booking may be older than the claim: a seat of a shared run that read the run before another seat's
    -- accept finished would otherwise assign it again, to a second driver
    currentBooking <- QBooking.findById booking.id >>= fromMaybeM (BookingNotFound booking.id.getId)
    ensureBookingUnassigned currentBooking
    -- This accept's only cash-ride wallet check, before the booking leaves the board:
    -- initializeRide finds the hold it places and does not check again.
    reserveCashRideWalletForBooking transporterConfig driver booking mFleetOwnerId
    -- Closed before initializeRide so the allocator stops dispatching it; a short wallet above leaves it open.
    whenJust mbSearchTry $ \searchTry -> do
      QST.updateStatus DST.COMPLETED searchTry.id
      QST.markReallocationOutcome searchTry
    when booking.isScheduled $ removeBookingFromRedis booking
    whenJust mbDriverSReqFD $ \sReqFD -> QBooking.updateDqDurationToPickup booking.id sReqFD.durationToPickup
    if booking.isScheduled
      then -- per-driver lock: two overlapping scheduled accepts hold different per-booking locks, so serialize
      -- here; 60s TTL covers the worst-case critical section (feasibility legs + initializeRide)
      CS.withDriverScheduledHoldLock driver.id $ do
        -- authoritative re-check; a conflict here means we lost a race after the pre-flight passed
        SBOC.ensureNoScheduledOverlap merchant.id driver.id transporterConfig booking
        res <- initializeRide merchant driver booking Nothing Nothing clientId Nothing mFleetOwnerId False False mbForcedAcceptanceMode
        -- gate write stays under the lock so concurrent accepts/releases cannot lose the min
        SBOC.updateLatestScheduledAsMin driver.id booking
        pure res
      else initializeRide merchant driver booking Nothing Nothing clientId Nothing mFleetOwnerId False False mbForcedAcceptanceMode
  (ride, rideDetails, vehicle) <- case assignResult of
    Right res -> pure res
    Left exc -> do
      let failureLogTag = "Failed to undo static-offer accept for booking " <> booking.id.getId
      cleanup <- withTryCatch "acceptStaticOfferDriverRequest:undo" $ do
        CS.markBookingAssignmentCompleted booking.id
        mbRide <- Ride.findActiveByRBId booking.id
        when (isNothing mbRide) $ do
          releaseBookingHolds booking driver.id mFleetOwnerId "Static offer accept failed" failureLogTag
          when (booking.isScheduled && booking.status == DRB.NEW) $ addScheduledBookingInRedis booking
      case cleanup of
        Left err -> logTagError failureLogTag (show err)
        Right () -> pure ()
      throwM exc
  driverFCMPulledList <-
    case mbSearchTry of
      Just searchTry -> deactivateExistingQuotes booking.merchantOperatingCityId merchant.id driver.id searchTry.id (mkPrice (Just quote.currency) quote.estimatedFare) (Just transporterConfig)
      Nothing -> pure []
  uBooking <- QBooking.findById booking.id >>= fromMaybeM (BookingNotFound booking.id.getId)
  handle (errHandler uBooking) $ sendRideAssignedUpdateToBAP uBooking ride driver vehicle
  CS.markBookingCancellationCompleted uBooking.id
  when uBooking.isScheduled $ do
    now <- getCurrentTime
    let jobScheduledTime = max 2 ((diffUTCTime uBooking.startTime now) - transporterConfig.scheduleRideBufferTime)
    createJobIn @_ @'ScheduledRideAssignedOnUpdate (Just merchant.id) (Just booking.merchantOperatingCityId) jobScheduledTime $
      ScheduledRideAssignedOnUpdateJobData
        { driverId = driver.id,
          bookingId = uBooking.id,
          rideId = ride.id
        }
  CS.markBookingAssignmentCompleted uBooking.id
  -- Response enrichment only: a failure here must not fail an accept whose ride is
  -- already created and announced to the BAP, so it degrades to Nothing.
  rideResResult <- withTryCatch "staticOfferAccept:driverRideRes" $ do
    driverInfo <- QDriverInformation.findById driver.id >>= fromMaybeM DriverInfoNotFound
    OneShot.buildAssignedDriverRideRes driver driverInfo transporterConfig uBooking ride rideDetails
  mbRideRes <- case rideResResult of
    Right res -> pure (Just res)
    Left err -> do
      logError $ "Static-offer accept: building driver ride response failed for ride " <> ride.id.getId <> ": " <> show err
      pure Nothing
  return (driverFCMPulledList, mbRideRes)
  where
    releaseBookingMarkers uBooking = CS.markBookingCancellationCompleted uBooking.id >> CS.markBookingAssignmentCompleted uBooking.id
    errHandler uBooking exc
      | Just BecknAPICallError {} <- fromException @BecknAPICallError exc = releaseBookingMarkers uBooking >> cancelBooking uBooking (Just driver) merchant >> throwM exc
      | Just ExternalAPICallError {} <- fromException @ExternalAPICallError exc = releaseBookingMarkers uBooking >> cancelBooking uBooking (Just driver) merchant >> throwM exc
      | otherwise = throwM exc

getStats ::
  (EsqDBReplicaFlow m r, EsqDBFlow m r, EncFlow m r, CacheFlow m r) =>
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  Day ->
  m DriverStatsRes
getStats (driverId, _, merchantOpCityId) date = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  driverDailyStats <- runInReplica $ SQDS.findByDriverIdAndDate driverId date
  coinBalance_ <- Coins.getCoinsByDriverId driverId transporterConfig.timeDiffFromUtc
  validRideCountOfDriver <- fromMaybe 0 <$> Coins.getValidRideCountByDriverIdKey driverId
  currency <- SMerchant.getCurrencyByMerchantOpCity merchantOpCityId
  now <- getCurrentTime
  let today = DriverOnlineHoursCache.localDay transporterConfig.timeDiffFromUtc now
  todayOnlineDuration <-
    if date == today
      then secondsToMinutes <$> DriverOnlineHoursCache.getTodayOnlineDuration driverId transporterConfig.timeDiffFromUtc
      else pure (Minutes 0)

  let earningsOfDayExcludingTips = maybe 0.0 (\ds -> if fromMaybe False transporterConfig.showGrossFares then ds.totalGrossEarnings else ds.totalEarnings) driverDailyStats
      tipsEarningOfDay = maybe 0.0 (.tipAmount) driverDailyStats
      totalEarningsOfDay = earningsOfDayExcludingTips + tipsEarningOfDay
      totalDistanceTravelledInKilometers = maybe 0 (.totalDistance) driverDailyStats `div` 1000
      totalEarningOfDayExcludingTollCharges = earningsOfDayExcludingTips - maybe 0.0 (.tollCharges) driverDailyStats
      bonusEarning = maybe 0.0 (.bonusEarnings) driverDailyStats
      totalEarningsOfDayPerKm =
        if totalDistanceTravelledInKilometers.getMeters == 0
          then HighPrecMoney 0.0
          else toHighPrecMoney $ roundToIntegral totalEarningOfDayExcludingTollCharges `div` totalDistanceTravelledInKilometers.getMeters
  return $
    DriverStatsRes
      { coinBalance = coinBalance_,
        tipsEarning = PriceAPIEntity tipsEarningOfDay currency,
        totalRidesOfDay = maybe 0 (.numRides) driverDailyStats,
        totalEarningsOfDay = roundToIntegral totalEarningsOfDay,
        totalEarningsOfDayWithCurrency = PriceAPIEntity (roundAmountByCurrency currency totalEarningsOfDay) currency,
        totalValidRidesOfDay = validRideCountOfDriver,
        totalEarningsOfDayPerKm = roundToIntegral totalEarningsOfDayPerKm,
        totalEarningsOfDayPerKmWithCurrency = PriceAPIEntity totalEarningsOfDayPerKm currency,
        bonusEarning = roundToIntegral bonusEarning,
        bonusEarningWithCurrency = PriceAPIEntity bonusEarning currency,
        todayOnlineDuration = todayOnlineDuration
      }

getEarnings :: (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> Day -> Day -> DCommon.EarningType -> Flow DCommon.EarningPeriodStatsRes
getEarnings (driverId, _, merchantOpCityId) from to earningType = do
  when (from > to) $
    throwError $ InvalidRequest $ "Start date must not be after end date."
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let earningsWindowSize = transporterConfig.analyticsConfig.earningsWindowSize
  case earningType of
    DCommon.DAILY -> do
      when (daysBetween > earningsWindowSize) $
        throwError $ InvalidRequest $ "For daily earnings, the date range must be less than or equal to " <> T.pack (show earningsWindowSize) <> " days (inclusive)."
      driverStats <- runInReplica $ SQDS.findAllInRangeByDriverId_ driverId from to
      let dailyEarningData = CHDS.mkEarningsBar <$> map (\d -> (driverId, d.merchantLocalDate, (if fromMaybe False transporterConfig.showGrossFares then d.totalGrossEarnings else d.totalEarnings) + d.tipAmount, d.totalDistance, d.numRides, d.cancellationCharges, d.bonusEarnings)) driverStats
      pure $ mkEarningPeriodStatsRes transporterConfig.currency dailyEarningData
    DCommon.WEEKLY -> do
      when (weeksBetween > earningsWindowSize) $
        throwError $ InvalidRequest $ "For weekly earnings, the date range must be less than or equal to " <> T.pack (show earningsWindowSize) <> " weeks (inclusive)."
      let weekStartMode = transporterConfig.analyticsConfig.weekStartMode
      weeklyEarningData <- runInReplica $ CHDS.aggregatePeriodStatsWithBoundaries driverId from to (CHDS.WeeklyStats weekStartMode) (fromMaybe False transporterConfig.showGrossFares)
      pure $ mkEarningPeriodStatsRes transporterConfig.currency weeklyEarningData
    DCommon.MONTHLY -> do
      when (monthsBetween > earningsWindowSize) $
        throwError $ InvalidRequest $ "For monthly earnings, the date range must be less than or equal to " <> T.pack (show earningsWindowSize) <> " months (inclusive)."
      monthlyEarningData <- runInReplica $ CHDS.aggregatePeriodStatsWithBoundaries driverId from to CHDS.MonthlyStats (fromMaybe False transporterConfig.showGrossFares)
      pure $ mkEarningPeriodStatsRes transporterConfig.currency monthlyEarningData
  where
    mkEarningPeriodStatsRes :: Currency -> [CHDS.EarningsBar] -> DCommon.EarningPeriodStatsRes
    mkEarningPeriodStatsRes currency earningsBar =
      let earningData = map (\e -> DCommon.EarningPeriodStats {periodStart = e.periodStartDate, totalEarnings = roundToIntegral e.earnings, totalDistance = e.distance, totalRides = e.rides, cancellationCharges = roundToIntegral e.cancellationChargesReceived, tipAmount = roundToIntegral e.bonusEarningsReceived, totalEarningsWithCurrency = Just (roundedPrice e.earnings), cancellationChargesWithCurrency = Just (roundedPrice e.cancellationChargesReceived), tipAmountWithCurrency = Just (roundedPrice e.bonusEarningsReceived)}) earningsBar
          roundedPrice amount = PriceAPIEntity (roundAmountByCurrency currency amount) currency
       in DCommon.EarningPeriodStatsRes {earnings = earningData}

    daysBetween :: Int
    daysBetween =
      let days_diff = diffDays to from
       in fromIntegral days_diff + 1

    weeksBetween :: Int
    weeksBetween =
      let (fromYear, fromWeek, _) = toWeekDate from
          (toYear, toWeek, _) = toWeekDate to
          fullYearRange = [fromYear .. toYear -1]
          weeksInFullYears = sum $ map totalWeeksOfYear fullYearRange
          weeksInPartialYear = toWeek - fromWeek + 1
       in weeksInFullYears + weeksInPartialYear

    monthsBetween :: Int
    monthsBetween =
      let (fromYear, fromMonth, _) = toGregorian from
          (toYear, toMonth, _) = toGregorian to
       in fromIntegral (toYear - fromYear) * 12 + (toMonth - fromMonth + 1)

    totalWeeksOfYear :: Integer -> Int
    totalWeeksOfYear year =
      let lastDayOfYear = fromGregorian year 12 31
          (yearData, lastWeek, _) = toWeekDate lastDayOfYear
       in if yearData == year then lastWeek else 52

driverPhotoUploadHitsCountKey :: Id SP.Person -> Text
driverPhotoUploadHitsCountKey driverId = "BPP:ProfilePhoto:verify:" <> getId driverId <> ":hitsCount"

driverQrUploadHitsCountKey :: Id SP.Person -> Text
driverQrUploadHitsCountKey driverId = "BPP:QRImage" <> getId driverId <> ":hitsCount"

driverVehiclePhotoUploadHitsCountKey :: Id SP.Person -> Text
driverVehiclePhotoUploadHitsCountKey driverId = "BPP:VehiclePhoto:verify:" <> getId driverId <> ":hitsCount"

driverProfileImagesUpload :: (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> Issue.IssueMediaUploadReq -> Flow Issue.IssueMediaUploadRes
driverProfileImagesUpload (driverId, merchantId, merchantOpCityId) Issue.IssueMediaUploadReq {..} = do
  Issue.issueMediaUpload' (cast driverId, cast merchantId, cast merchantOpCityId) driverIssueHandle Issue.IssueMediaUploadReq {..} "driver-profile-images" ("driverId-" <> getId driverId)

driverPhotoUpload :: (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> DriverPhotoUploadReq -> Flow APISuccess
driverPhotoUpload (driverId, merchantId, merchantOpCityId) DriverPhotoUploadReq {..} = do
  let imageType_ = fromMaybe ProfilePhoto imageType
  let (hitsCountKey, basePath, domain) = case imageType_ of
        ProfilePhoto -> (driverPhotoUploadHitsCountKey, "/driver-profile-picture/", "driver/profile/photo")
        QrImage -> (driverQrUploadHitsCountKey, "/driver-qr/", "driver/qr/image")
        VehiclePhoto -> (driverVehiclePhotoUploadHitsCountKey, "/driver-vehicle-photo/", "driver/vehicle/photo")
  checkSlidingWindowLimit (hitsCountKey driverId)
  person <- runInReplica $ QPerson.findById driverId >>= fromMaybeM (PersonNotFound (getId driverId))
  imageExtension <- validateContentType
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  mbRc <-
    case rcNo of
      Just rcNumber -> runInReplica $ QRC.findLastVehicleRCWrapper rcNumber
      Nothing -> pure Nothing

  when (imageType_ == ProfilePhoto && transporterConfig.enableFaceVerification) $ do
    let req = IF.FaceValidationReq {file = image, brisqueFeatures}
    void $ validateFaceImage merchantId merchantOpCityId req

  case imageType_ of
    ProfilePhoto -> do
      storeDriverProfilePhoto transporterConfig person image imageExtension
      pure Success
    _ -> do
      filePath <- S3.createFilePath basePath ("driver-" <> getId driverId) fileType imageExtension
      let fileUrl =
            transporterConfig.mediaFileUrlPattern
              & T.replace "<DOMAIN>" domain
              & T.replace "<FILE_PATH>" filePath

      result <- withTryCatch "S3:put:driverPhotoUpload" $ S3.put (T.unpack filePath) image
      case result of
        Left err -> throwError $ InternalError ("S3 Upload Failed: " <> show err)
        Right _ -> do
          case imageType_ of
            QrImage -> whenJust person.qrImageId $ \mediaFileId -> do
              QPerson.updateQrMediaId driverId Nothing
              MFQuery.deleteById mediaFileId
            VehiclePhoto -> do
              whenJust mbRc $ \rc -> do
                whenJust rc.vehicleImageId $ \mediaFileId -> do
                  QRC.updateVehicleImageId Nothing rc.id
                  QVehicle.updateVehicleImageId Nothing driverId
                  MFQuery.deleteById mediaFileId
      createMediaEntry driverId Common.AddLinkAsMedia {url = fileUrl, fileType} filePath imageType_ mbRc
  where
    validateContentType = do
      case fileType of
        S3.Image -> case reqContentType of
          "image/png" -> pure "png"
          "image/jpeg" -> pure "jpg"
          _ -> throwError $ FileFormatNotSupported reqContentType
        _ -> throwError $ FileFormatNotSupported reqContentType

fetchDriverPhoto :: (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> Maybe Text -> Maybe (Id DImage.Image) -> Flow Text
fetchDriverPhoto (personId, merchantId, _) mbFilePath mbImageId =
  case mbImageId of
    Just imageId -> ImageAction.getImageWithAccessCheck personId merchantId imageId
    Nothing -> case mbFilePath of
      Just filePath -> S3.get $ T.unpack filePath
      Nothing -> throwError $ InvalidRequest "Either filePath or imageId must be provided"

createMediaEntry :: Id SP.Person -> Common.AddLinkAsMedia -> Text -> ImageType -> Maybe VehicleRegistrationCertificate -> Flow APISuccess
createMediaEntry driverId Common.AddLinkAsMedia {..} filePath imageType mbRc = do
  fileEntity <- mkFile url
  MFQuery.create fileEntity
  case imageType of
    ProfilePhoto -> QPerson.updateMediaId driverId (Just fileEntity.id)
    QrImage -> QPerson.updateQrMediaId driverId (Just fileEntity.id)
    VehiclePhoto -> do
      whenJust mbRc $ \rc -> do
        QRC.updateVehicleImageId (Just fileEntity.id) rc.id
        QVehicle.updateVehicleImageId (Just fileEntity.id) driverId
  return Success
  where
    mkFile fileUrl = do
      id <- generateGUID
      now <- getCurrentTime
      return $
        Domain.MediaFile
          { id,
            _type = S3.Image,
            url = fileUrl,
            s3FilePath = Just filePath,
            status = Just Domain.COMPLETED,
            fileHash = Nothing,
            name = Nothing,
            size = Nothing,
            createdAt = now,
            updatedAt = Just now
          }

makeAlternatePhoneNumberKey :: Id SP.Person -> Text
makeAlternatePhoneNumberKey id = "DriverAlternatePhoneNumber:PersonId-" <> id.getId

makeAlternateNumberOtpKey :: Id SP.Person -> Text
makeAlternateNumberOtpKey id = "DriverAlternateNumberOtp:PersonId-" <> id.getId

makeAlternateNumberAttemptsKey :: Id SP.Person -> Text
makeAlternateNumberAttemptsKey id = "DriverAlternateNumberAttempts:PersonId-" <> id.getId

makeAlternateNumberVerifiedKey :: Id SP.Person -> Text
makeAlternateNumberVerifiedKey id = "DriverAlternateNumberVerified:PersonId-" <> id.getId

cacheAlternateNumberInfo :: (CacheFlow m r) => Id SP.Person -> Text -> Text -> Int -> Bool -> m ()
cacheAlternateNumberInfo personId phoneNumber otp attemptsLeft verified = do
  expTime <- fromIntegral <$> asks (.cacheConfig.configsExpTime)
  let alternatePhoneNumberKey = makeAlternatePhoneNumberKey personId
      alternateNumberOtpKey = makeAlternateNumberOtpKey personId
      alternateNumberAttemptsKey = makeAlternateNumberAttemptsKey personId
      alternateNumberVerifiedKey = makeAlternateNumberVerifiedKey personId

  Redis.setExp alternatePhoneNumberKey phoneNumber expTime
  Redis.setExp alternateNumberOtpKey otp expTime
  Redis.setExp alternateNumberAttemptsKey attemptsLeft expTime
  Redis.setExp alternateNumberVerifiedKey verified expTime

invalidateAlternateNoCache :: (CacheFlow m r) => Id SP.Person -> m ()
invalidateAlternateNoCache personId = do
  let alternatePhoneNumberKey = makeAlternatePhoneNumberKey personId
      alternateNumberOtpKey = makeAlternateNumberOtpKey personId
      alternateNumberAttemptsKey = makeAlternateNumberAttemptsKey personId

  Redis.del alternatePhoneNumberKey
  Redis.del alternateNumberOtpKey
  Redis.del alternateNumberAttemptsKey

validationCheck :: Validate DriverAlternateNumberReq
validationCheck DriverAlternateNumberReq {..} = do
  sequenceA_
    [ validateField "mobileCountryCode" mobileCountryCode P.mobileCountryCode,
      validateField "alternateNumber" alternateNumber P.mobileNumber
    ]

validate ::
  ( EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    CacheFlow m r,
    HasFlowEnv m r ["apiRateLimitOptions" ::: APIRateLimitOptions, "smsCfg" ::: SmsConfig],
    HasKafkaProducer r
  ) =>
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  DriverAlternateNumberReq ->
  m DriverAlternateNumberRes
validate (personId, _, merchantOpCityId) phoneNumber = do
  person <- runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  altNoAttempt <- runInReplica $ QRegister.getAlternateNumberAttempts personId
  runRequestValidation validationCheck phoneNumber
  mobileNumberHash <- getDbHash phoneNumber.alternateNumber
  merchant <- CQM.findById person.merchantId >>= fromMaybeM (MerchantNotFound person.merchantId.getId)
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  mbPerson <- QPerson.findByMobileNumberAndMerchantAndRole phoneNumber.mobileCountryCode mobileNumberHash person.merchantId SP.DRIVER
  deleteOldPersonCheck <- case mbPerson of
    Nothing -> return False
    Just oldPerson -> do
      when (oldPerson.id == person.id) $ throwError $ InvalidRequest "Alternate number already linked"
      DeleteDriverOnCheck.validateDriver merchant oldPerson (transporterConfig.unifiedOnboardingFlagsRecompute == Just True)
  logDebug $ "Delete Driver Check" <> show deleteOldPersonCheck
  when deleteOldPersonCheck $ throwError $ InvalidRequest "Alternate number can't be validated"
  validateSmsOtpCountryCode transporterConfig.smsOtpAllowedCountryCodes phoneNumber.mobileCountryCode
  smsCfg <- asks (.smsCfg)
  let useFakeOtpM = useFakeSms smsCfg
  otpCode <- maybe generateOTPCode (return . show) useFakeOtpM
  whenNothing_ useFakeOtpM $ do
    let otpHash = smsCfg.credConfig.otpHash
    let altPhoneNumber = phoneNumber.mobileCountryCode <> phoneNumber.alternateNumber
    withLogTag ("personId_" <> getId person.id) $ do
      (mbSender, message, templateId, messageType) <-
        MessageBuilder.buildSendAlternateNumberOTPMessage merchantOpCityId person.language $
          MessageBuilder.BuildSendOTPMessageReq
            { otp = otpCode,
              hash = otpHash
            }
      let sender = fromMaybe smsCfg.sender mbSender
      Sms.sendSMS person.merchantId merchantOpCityId (Sms.SendSMSReq message altPhoneNumber sender templateId messageType)
        >>= Sms.checkSmsResult
  let verified = False
  cacheAlternateNumberInfo personId phoneNumber.alternateNumber otpCode altNoAttempt verified
  return $ DriverAlternateNumberRes {attempts = altNoAttempt}

validateAuthVerifyReq :: Validate DriverAlternateNumberOtpReq
validateAuthVerifyReq DriverAlternateNumberOtpReq {..} =
  sequenceA_
    [ validateField "otp" otp $ ExactLength 4 `And` star P.digit
    ]

verifyHitsCountKey :: Id SP.Person -> Text
verifyHitsCountKey id = "Driver:AlternateNumberOtp:verify:" <> getId id <> ":hitsCount"

verifyAuth ::
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  DriverAlternateNumberOtpReq ->
  Flow APISuccess
verifyAuth (personId, _, _) req = do
  Redis.whenWithLockRedis (makeAlternatePhoneNumberKey personId) 60 $ do
    runRequestValidation validateAuthVerifyReq req
    person <- runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
    checkSlidingWindowLimit (verifyHitsCountKey personId)
    verified <- Redis.withMasterRedis (Redis.get (makeAlternateNumberVerifiedKey personId)) >>= fromMaybeM (InvalidRequest "Verified not found")
    when verified $ throwError $ AuthBlocked "Already verified."
    altMobNo <- Redis.withMasterRedis (Redis.get (makeAlternatePhoneNumberKey personId)) >>= fromMaybeM (InvalidRequest "Alternate Number not found")
    val <- Redis.withMasterRedis $ Redis.get (makeAlternateNumberOtpKey personId)
    authValueHash <- case val of
      Nothing -> throwError $ InternalError "Auth not found"
      Just a -> return a
    unless (authValueHash == req.otp) $ throwError InvalidAuthData
    encNewNum <- encrypt altMobNo
    let driver =
          person
            { SP.alternateMobileNumber = Just encNewNum
            }
        mobileCountryCode = fromMaybe "+91" person.mobileCountryCode
    mobileNumberHash <- getDbHash altMobNo
    mbPerson <- QPerson.findByMobileNumberAndMerchantAndRole mobileCountryCode mobileNumberHash person.merchantId SP.DRIVER
    void $ QPerson.updateAlternateMobileNumberAndCode driver
    expTime <- fromIntegral <$> asks (.cacheConfig.configsExpTime)
    Redis.setExp (makeAlternateNumberVerifiedKey personId) True expTime
    whenJust mbPerson $ \oldPerson -> do
      merchant <- CQM.findById person.merchantId >>= fromMaybeM (MerchantNotFound person.merchantId.getId)
      void $ DeleteDriverOnCheck.deleteDriver merchant.shortId (cast oldPerson.id)
    invalidateAlternateNoCache personId
  return Success

resendOtp ::
  ( HasFlowEnv m r ["apiRateLimitOptions" ::: APIRateLimitOptions, "smsCfg" ::: SmsConfig],
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    CacheFlow m r,
    HasKafkaProducer r
  ) =>
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  DriverAlternateNumberReq ->
  m ResendAuth
resendOtp (personId, merchantId, merchantOpCityId) req = do
  attemptsLeft :: Int <- do
    res <- Redis.get (makeAlternateNumberAttemptsKey personId)
    return $ fromMaybe 0 res
  logDebug $ "attemptsLeft" <> show attemptsLeft
  unless (attemptsLeft > 0) $ throwError $ AuthBlocked "Attempts limit exceed."
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  validateSmsOtpCountryCode transporterConfig.smsOtpAllowedCountryCodes req.mobileCountryCode
  person <- runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  smsCfg <- asks (.smsCfg)
  let altNumber = req.alternateNumber
      counCode = req.mobileCountryCode
  otpCode <-
    Redis.get (makeAlternateNumberOtpKey personId) >>= \case
      Nothing -> do
        let fakeOtp = show <$> useFakeSms smsCfg
        newOtp <- maybe generateOTPCode return fakeOtp
        expTime <- fromIntegral <$> asks (.cacheConfig.configsExpTime)
        Redis.setExp (makeAlternateNumberOtpKey personId) newOtp expTime
        return newOtp
      Just a -> return a
  let otpHash = smsCfg.credConfig.otpHash
      altphoneNumber = counCode <> altNumber
  withLogTag ("personId_" <> getId personId) $ do
    (mbSender, message, templateId, messageType) <-
      MessageBuilder.buildSendAlternateNumberOTPMessage merchantOpCityId person.language $
        MessageBuilder.BuildSendOTPMessageReq
          { otp = otpCode,
            hash = otpHash
          }
    let sender = fromMaybe smsCfg.sender mbSender
    Sms.sendSMS merchantId merchantOpCityId (Sms.SendSMSReq message altphoneNumber sender templateId messageType)
      >>= Sms.checkSmsResult
  updAttempts <- Redis.decrby (makeAlternateNumberAttemptsKey personId) 1
  let updAttempt = fromIntegral updAttempts
  return $ ResendAuth {auth = otpCode, attemptsLeft = updAttempt}

remove ::
  ( EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    CacheFlow m r
  ) =>
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  m APISuccess
remove (personId, _, _) = do
  person <- runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  let driver =
        person
          { SP.alternateMobileNumber = Nothing
          }
  void $ QPerson.updateAlternateMobileNumberAndCode driver
  return Success

-- history should be on basis of invoice instead of driverFee id
getDriverPayments ::
  (EsqDBReplicaFlow m r, EsqDBFlow m r, EncFlow m r, CacheFlow m r) =>
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  Maybe Day ->
  Maybe Day ->
  Maybe DDF.DriverFeeStatus ->
  Maybe Int ->
  Maybe Int ->
  ServiceNames ->
  m [DriverPaymentHistoryResp]
getDriverPayments (personId, _, merchantOpCityId) mbFrom mbTo mbStatus mbLimit mbOffset serviceName = do
  let limit = min maxLimit . fromMaybe defaultLimit $ mbLimit -- TODO move to common code
      offset = fromMaybe 0 mbOffset
      defaultFrom = fromMaybe (fromGregorian 2020 1 1) mbFrom
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  currency <- SMerchant.getCurrencyByMerchantOpCity merchantOpCityId
  now <- getLocalCurrentTime transporterConfig.timeDiffFromUtc
  let today = utctDay now
      from = fromMaybe defaultFrom mbFrom
      to = fromMaybe today mbTo
  let windowStartTime = UTCTime from 0
      windowEndTime = addUTCTime (86399 + transporterConfig.driverPaymentCycleDuration) (UTCTime to 0)
  driverFees <- runInReplica $ QDF.findWindowsWithStatusAndServiceName personId windowStartTime windowEndTime mbStatus limit offset serviceName

  driverFeeByInvoices <- case driverFees of
    [] -> pure []
    _ -> SLDriverFee.groupDriverFeeByInvoices currency driverFees

  mapM buildPaymentHistory driverFeeByInvoices
  where
    maxLimit = 20
    defaultLimit = 10

    buildPaymentHistory SLDriverFee.DriverFeeByInvoice {..} = do
      let charges = totalFee
          chargesBreakup = mkChargesBreakup currency govtCharges platformFee.fee platformFee.cgst platformFee.sgst
          totalRides = numRides
          driverFeeId = cast invoiceId
      transactionDetails <- HQTransaction.findAllByOrderId (cast invoiceId)
      let txnInfo = map mkDriverTxnInfo transactionDetails
      return
        DriverPaymentHistoryResp
          { totalEarnings = roundToIntegral totalEarnings,
            totalEarningsWithCurrency = PriceAPIEntity (roundAmountByCurrency currency totalEarnings) currency,
            charges = roundToIntegral charges,
            chargesWithCurrency = PriceAPIEntity charges currency,
            ..
          }

    mkDriverTxnInfo PaymentTransaction {..} = DriverTxnInfo {..}

    mkChargesBreakup currency govtCharges platformFee cgst sgst =
      [ DriverPaymentBreakup
          { component = "Government Charges",
            amount = govtCharges,
            amountWithCurrency = PriceAPIEntity govtCharges currency
          },
        DriverPaymentBreakup
          { component = "Platform Fee",
            amount = platformFee,
            amountWithCurrency = PriceAPIEntity platformFee currency
          },
        DriverPaymentBreakup
          { component = "CGST",
            amount = cgst,
            amountWithCurrency = PriceAPIEntity cgst currency
          },
        DriverPaymentBreakup
          { component = "SGST",
            amount = sgst,
            amountWithCurrency = PriceAPIEntity sgst currency
          }
      ]

clearDriverDues ::
  (EsqDBReplicaFlow m r, EsqDBFlow m r, EncFlow m r, CacheFlow m r, EncFlow m r, HasField "smsCfg" r SmsConfig, MonadFlow m, HasKafkaProducer r, HasFlowEnv m r '["nwAddress" ::: BaseUrl], Finance.HasActorInfo m r) =>
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  ServiceNames ->
  Maybe ClearManualSelectedDues ->
  Maybe SPayment.DeepLinkData ->
  m ClearDuesRes
-- Locked per driver so a concurrent call cannot read a half-written invoice and order only part of its fees.
clearDriverDues (personId, _merchantId, opCityId) serviceName clearSelectedReq mbDeepLinkData = Redis.withWaitAndLockRedis (DDF.clearDuesLockKey personId.getId) 60 100000 $ do
  subscriptionConfig <-
    CQSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName opCityId Nothing serviceName
      >>= fromMaybeM (NoSubscriptionConfigForService opCityId.getId $ show serviceName)
  now <- getCurrentTime
  (dueDriverFees', mKey) <- do
    case clearSelectedReq of
      Just req -> do
        dfees <- runInMasterDbAndRedis $ QDF.findAllByStatusAndDriverIdWithServiceName personId [DDF.PAYMENT_OVERDUE] (Just $ req.driverFeeIds) serviceName
        let len = length dfees
        let paymentIdLength = length req.driverFeeIds
        unless (len == paymentIdLength) $
          throwError $ InvalidRequest "Status of some id is not PAYMENT_OVERDUE."
        return (dfees, subscriptionConfig.partialDueClearanceMessageKey)
      Nothing -> do
        dfees <- runInMasterDbAndRedis $ QDF.findAllByStatusAndDriverIdWithServiceName personId [DDF.PAYMENT_OVERDUE] Nothing serviceName
        return (dfees, Nothing)

  --------- to crub up cases related to double debit ----------
  successfulInvoices <- mapM (\fee -> runInMasterDbAndRedis (QINV.findInvoiceByFeeIdAndStatus fee.id Domain.SUCCESS)) dueDriverFees'
  let allPaidFeeNotMarkedCleared = nub $ map INV.driverFeeId (concat successfulInvoices)
  -- collectedAt must be when the payment actually succeeded (the SUCCESS
  -- invoice's updatedAt), not "now": this path can run days after a missed
  -- clear, and stamping "now" lands the fee in the wrong collection window
  -- in finance reports.
  forM_ allPaidFeeNotMarkedCleared $ \feeId -> do
    let paidAt = maybe now minimum $ nonEmpty [inv.updatedAt | inv <- concat successfulInvoices, inv.driverFeeId == feeId]
    QDF.updateClearedStatusByIdsWithCollectedAt [feeId] paidAt now
  -- Never fails clear-dues: the fees above are already CLEARED, so an error here would fail the
  -- request and, on retry, the fees are no longer overdue and this path is never reached again.
  unless (null allPaidFeeNotMarkedCleared || serviceName /= YATRI_SUBSCRIPTION) $ do
    invoiceRes <- withTryCatch "clearDriverDues:postpaidFeeInvoice" $ do
      mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = opCityId.getId}) Nothing
      whenJust mbTransporterConfig $ \transporterConfig ->
        when (fromMaybe False (transporterConfig.invoiceConfig >>= (.enablePostpaidFeeInvoice))) $ do
          person <- QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
          -- Per order, so one order's failed read does not skip the invoices of the others.
          forM_ (nub $ map (.id) (concat successfulInvoices)) $ \paidOrderId -> do
            orderRes <- withTryCatch "clearDriverDues:postpaidFeeInvoice:order" $ do
              orderInvoices <- runInMasterDbAndRedis (QINV.findById paidOrderId)
              orderFees <- QDF.findAllByDriverFeeIds (nub $ map (.driverFeeId) orderInvoices)
              PostpaidFeeInvoice.createPostpaidFeeInvoice transporterConfig person paidOrderId.getId (Just paidOrderId.getId) PostpaidFeeInvoice.PostpaidOnline orderFees
            case orderRes of
              Left err -> logError $ "clearDriverDues: postpaid fee invoice failed for order " <> paidOrderId.getId <> " driver " <> personId.getId <> ": " <> show err
              Right () -> pure ()
    case invoiceRes of
      Left err -> logError $ "clearDriverDues: postpaid fee invoice step failed for driver " <> personId.getId <> ": " <> show err
      Right () -> pure ()
  let unpaidDriverFees = filter (\fee -> not $ fee.id `elem` allPaidFeeNotMarkedCleared) dueDriverFees'
  -- Only after the paid ones are settled above at the amount paid: the old-dues discount campaign then takes its
  -- discount off the unpaid dues it covers, so the order is for what is owed after it.
  mbTransporterConfigForDiscount <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = opCityId.getId}) Nothing
  dueDriverFees <- maybe (pure unpaidDriverFees) (`OldDuesDiscount.applyOldDuesDiscount` unpaidDriverFees) mbTransporterConfigForDiscount
  ----------------------------------------------------------
  Redis.runInMasterCloudRedisCell $
    forM_ dueDriverFees $ \fee -> Redis.setExp (DDF.manualPaymentInProgressKey fee.id.getId) True DDF.manualPaymentInProgressTtl
  invoices <- mapM (\fee -> runInMasterDbAndRedis (QINV.findActiveManualInvoiceByFeeId fee.id Domain.MANUAL_INVOICE Domain.ACTIVE_INVOICE)) dueDriverFees
  let paymentService = subscriptionConfig.paymentServiceName
      sortedInvoices = mergeSortAndRemoveDuplicate invoices
      splitEnabled = subscriptionConfig.isVendorSplitEnabled == Just True
  vendorFees' <- if splitEnabled then concat <$> mapM (QVF.findAllByDriverFeeId . DDF.id) dueDriverFees else pure []
  let roundedVendorFees = map SPayment.roundVendorFee vendorFees'
  (vendorFees, finalInvoices) <- applyVendorMigrations subscriptionConfig.vendorMigrationMappings roundedVendorFees sortedInvoices
  clearDueResp <- do
    case finalInvoices of
      [] -> mkClearDuesResp <$> SPayment.createOrder (personId, _merchantId, opCityId) paymentService (dueDriverFees, []) Nothing INV.MANUAL_INVOICE Nothing vendorFees mbDeepLinkData splitEnabled Nothing
      (invoice_ : restinvoices) -> do
        mapM_ (QINV.updateInvoiceStatusByInvoiceId INV.INACTIVE . (.id)) restinvoices
        (invoice, currentDuesForExistingInvoice, newDues) <- validateExistingInvoice invoice_ dueDriverFees
        let driverFeeForCurrentInvoice = filter (\dfee -> dfee.id.getId `elem` currentDuesForExistingInvoice) dueDriverFees
        let driverFeeToBeAddedOnExpiry = filter (\dfee -> dfee.id.getId `elem` newDues) dueDriverFees
        mkClearDuesResp <$> SPayment.createOrder (personId, _merchantId, opCityId) paymentService (driverFeeForCurrentInvoice, driverFeeToBeAddedOnExpiry) Nothing INV.MANUAL_INVOICE invoice vendorFees mbDeepLinkData splitEnabled Nothing
  let mbPaymentLink = clearDueResp.orderResp.payment_links
      payload = clearDueResp.orderResp.sdk_payload.payload
      mbAmount = readMaybe (T.unpack payload.amount) :: Maybe HighPrecMoney
  whenJust mKey $ \messageKey -> do
    fork "send link through dasboard" $ do
      SPayment.sendLinkTroughChannelProvided mbPaymentLink personId mbAmount (Just subscriptionConfig.paymentLinkChannel) False messageKey
  return clearDueResp
  where
    applyVendorMigrations mbMappings vendorFees' sortedInvoices = do
      let (vendorFees, hasMigrations) = SPayment.applyVendorMigrations mbMappings vendorFees'
      when hasMigrations $ do
        forM_ vendorFees' $ \vf ->
          whenJust (mbMappings >>= find (\m -> m.oldVendorId == vf.vendorId)) $ \mapping ->
            QVF.updateVendorId vf.driverFeeId mapping.oldVendorId mapping.newVendorId
        unless (null sortedInvoices) $
          mapM_ (QINV.updateInvoiceStatusByInvoiceId INV.INACTIVE . (.id)) sortedInvoices
      let finalInvoices = if hasMigrations then [] else sortedInvoices
      return (vendorFees, finalInvoices)

    validateExistingInvoice invoice driverFees = do
      invoices <- runInMasterDbAndRedis $ QINV.findAllByInvoiceId invoice.id
      let driverFeeIds = driverFees <&> getId . (.id)
      let currentDueDriverFee = (invoices <&> getId . (.driverFeeId)) `intersect` driverFeeIds
      if isJust clearSelectedReq
        then do
          QINV.updateInvoiceStatusByInvoiceId INV.INACTIVE invoice.id
          return (Nothing, driverFeeIds, [])
        else
          if length currentDueDriverFee == length invoices
            then do
              return (Just (invoice.id, invoice.invoiceShortId), currentDueDriverFee, (driverFees <&> getId . (.id)) \\ (invoices <&> getId . (.driverFeeId)))
            else do
              QINV.updateInvoiceStatusByInvoiceId INV.INACTIVE invoice.id
              return (Nothing, driverFeeIds, [])

    mkClearDuesResp (orderResp, orderId) = ClearDuesRes {orderId = orderId, orderResp}

mergeSortAndRemoveDuplicate :: [[INV.Invoice]] -> [INV.Invoice]
mergeSortAndRemoveDuplicate invoices = do
  let uniqueInvoices = DL.nubBy (\x y -> x.id == y.id) (concat invoices)
  sortOn (Down . (.createdAt)) uniqueInvoices

data HistoryEntityV2 = HistoryEntityV2
  { autoPayInvoices :: [AutoPayInvoiceHistory],
    manualPayInvoices :: [ManualInvoiceHistory]
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data AutoPayInvoiceHistory = AutoPayInvoiceHistory
  { invoiceId :: Text,
    amount :: HighPrecMoney,
    amountWithCurrency :: PriceAPIEntity,
    executionAt :: UTCTime,
    autoPayStage :: Maybe DDF.AutopayPaymentStage,
    rideTakenOn :: UTCTime,
    isCoinCleared :: Bool,
    coinDiscountAmount :: Maybe HighPrecMoney,
    coinDiscountAmountWithCurrency :: Maybe PriceAPIEntity,
    -- What the old-dues discount took off (fee + GST); amount is already after it.
    oldDuesDiscountAmount :: Maybe HighPrecMoney,
    oldDuesDiscountAmountWithCurrency :: Maybe PriceAPIEntity
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data ManualInvoiceHistory = ManualInvoiceHistory
  { invoiceId :: Text,
    createdAt :: UTCTime,
    rideDays :: Int,
    rideTakenOn :: Maybe UTCTime,
    amount :: HighPrecMoney,
    amountWithCurrency :: PriceAPIEntity,
    feeType :: DDF.FeeType,
    isCoinCleared :: Bool,
    coinDiscountAmount :: Maybe HighPrecMoney,
    coinDiscountAmountWithCurrency :: Maybe PriceAPIEntity,
    -- What the old-dues discount took off the invoice's fees (fee + GST); amount is already after it.
    oldDuesDiscountAmount :: Maybe HighPrecMoney,
    oldDuesDiscountAmountWithCurrency :: Maybe PriceAPIEntity,
    paymentStatus :: INV.InvoiceStatus
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

getDriverPaymentsHistoryV2 ::
  (EsqDBReplicaFlow m r, EsqDBFlow m r, EncFlow m r, CacheFlow m r) =>
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  Maybe INV.InvoicePaymentMode ->
  Maybe Int ->
  Maybe Int ->
  ServiceNames ->
  m HistoryEntityV2
getDriverPaymentsHistoryV2 (driverId, _, merchantOpCityId) mPaymentMode mbLimit mbOffset serviceName = do
  let defaultLimit = 20
      limit = min defaultLimit . fromMaybe defaultLimit $ mbLimit
      offset = fromMaybe 0 mbOffset
      manualInvoiceModes = [INV.MANUAL_INVOICE, INV.MANDATE_SETUP_INVOICE, INV.CASH_COLLECTED_INVOICE]
      modes = maybe manualInvoiceModes (\mode -> if mode == INV.AUTOPAY_INVOICE then [INV.AUTOPAY_INVOICE] else manualInvoiceModes) mPaymentMode
  invoices <- QINV.findAllInvoicesByDriverIdWithLimitAndOffset driverId modes limit offset serviceName
  driverFeeForInvoices <- QDF.findAllByDriverFeeIds (invoices <&> (.driverFeeId))
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId) -- check if there is error type already for this
  let mapDriverFeeByDriverFeeId = M.fromList (map (\dfee -> (dfee.id, dfee)) driverFeeForInvoices)

  (manualPayInvoices, autoPayInvoices) <-
    case mPaymentMode of
      Just INV.AUTOPAY_INVOICE -> do
        autoPayInvoices <- mapMaybeM (mkAutoPayPaymentEntity mapDriverFeeByDriverFeeId transporterConfig) invoices
        return ([], autoPayInvoices)
      _ -> do
        manualPayInvoices_ <- mapMaybeM (mkManualPaymentEntity mapDriverFeeByDriverFeeId) invoices
        return (manualPayInvoices_, [])

  return HistoryEntityV2 {autoPayInvoices, manualPayInvoices}

mkManualPaymentEntity :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Map (Id DDF.DriverFee) DDF.DriverFee -> INV.Invoice -> m (Maybe ManualInvoiceHistory)
mkManualPaymentEntity mapDriverFeeByDriverFeeId' manualInvoice = do
  allEntriesByInvoiceId <- QINV.findAllByInvoiceId manualInvoice.id
  allDriverFeeForInvoice <- QDF.findAllByDriverFeeIds (allEntriesByInvoiceId <&> (.driverFeeId))
  let amount = sum $ mapToAmount $ filter ((DDF.CLEARED_BY_YATRI_COINS /=) . (.status)) allDriverFeeForInvoice
      invoiceOldDuesDiscount = case mapMaybe (.oldDuesDiscountAmount) allDriverFeeForInvoice of
        [] -> Nothing
        discounts -> Just (sum discounts)
  case mapDriverFeeByDriverFeeId' M.!? (manualInvoice.driverFeeId) of
    Just dfee ->
      return $
        Just
          ManualInvoiceHistory
            { invoiceId = manualInvoice.invoiceShortId,
              rideDays = length allDriverFeeForInvoice,
              rideTakenOn = if length allDriverFeeForInvoice == 1 then (.startTime) <$> listToMaybe allDriverFeeForInvoice else Nothing,
              amount,
              amountWithCurrency = PriceAPIEntity amount dfee.currency,
              createdAt = manualInvoice.createdAt,
              feeType = if any (\dfee' -> dfee'.feeType == DDF.MANDATE_REGISTRATION) allDriverFeeForInvoice then DDF.MANDATE_REGISTRATION else DDF.RECURRING_INVOICE,
              paymentStatus = manualInvoice.invoiceStatus,
              isCoinCleared = dfee.status == DDF.CLEARED_BY_YATRI_COINS,
              coinDiscountAmount = dfee.amountPaidByCoin,
              coinDiscountAmountWithCurrency = flip PriceAPIEntity dfee.currency <$> dfee.amountPaidByCoin,
              oldDuesDiscountAmount = invoiceOldDuesDiscount,
              oldDuesDiscountAmountWithCurrency = flip PriceAPIEntity dfee.currency <$> invoiceOldDuesDiscount
            }
    Nothing -> return Nothing
  where
    mapToAmount = map (\dueDfee -> SLDriverFee.roundToHalf dueDfee.currency (dueDfee.govtCharges + dueDfee.platformFee.fee + dueDfee.platformFee.cgst + dueDfee.platformFee.sgst))

mkAutoPayPaymentEntity :: MonadFlow m => Map (Id DDF.DriverFee) DDF.DriverFee -> TransporterConfig -> INV.Invoice -> m (Maybe AutoPayInvoiceHistory)
mkAutoPayPaymentEntity mapDriverFeeByDriverFeeId' transporterConfig autoInvoice = do
  now <- getCurrentTime
  case mapDriverFeeByDriverFeeId' M.!? (autoInvoice.driverFeeId) of
    Just dfee ->
      let executionTime =
            if dfee.status == DDF.CLEARED_BY_YATRI_COINS
              then autoInvoice.createdAt
              else maybe now (DAPlan.calcExecutionTime transporterConfig dfee.autopayPaymentStage) dfee.stageUpdatedAt
       in return $
            Just
              AutoPayInvoiceHistory
                { invoiceId = autoInvoice.invoiceShortId,
                  amount = sum $ mapToAmount $ filter ((DDF.CLEARED_BY_YATRI_COINS /=) . (.status)) [dfee],
                  amountWithCurrency = PriceAPIEntity (sum $ mapToAmount [dfee]) dfee.currency,
                  executionAt = executionTime,
                  autoPayStage = dfee.autopayPaymentStage,
                  rideTakenOn = dfee.startTime,
                  isCoinCleared = dfee.status == DDF.CLEARED_BY_YATRI_COINS,
                  coinDiscountAmount = dfee.amountPaidByCoin,
                  coinDiscountAmountWithCurrency = flip PriceAPIEntity dfee.currency <$> (dfee.amountPaidByCoin),
                  oldDuesDiscountAmount = dfee.oldDuesDiscountAmount,
                  oldDuesDiscountAmountWithCurrency = flip PriceAPIEntity dfee.currency <$> dfee.oldDuesDiscountAmount
                }
    Nothing -> return Nothing
  where
    mapToAmount = map (\dueDfee -> SLDriverFee.roundToHalf dueDfee.currency (dueDfee.govtCharges + dueDfee.platformFee.fee + dueDfee.platformFee.cgst + dueDfee.platformFee.sgst)) . filter ((DDF.CLEARED_BY_YATRI_COINS /=) . (.status))

data HistoryEntryDetailsEntityV2 = HistoryEntryDetailsEntityV2
  { invoiceId :: Text,
    amount :: HighPrecMoney,
    amountWithCurrency :: PriceAPIEntity,
    createdAt :: Maybe UTCTime,
    executionAt :: Maybe UTCTime,
    feeType :: DDF.FeeType,
    driverFeeInfo :: [DriverFeeInfoEntity]
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data DriverFeeInfoEntity = DriverFeeInfoEntity
  { autoPayStage :: Maybe DDF.AutopayPaymentStage,
    paymentStatus :: Maybe INV.InvoiceStatus,
    totalEarnings :: HighPrecMoney,
    totalEarningsWithCurrency :: PriceAPIEntity,
    totalRides :: Int,
    planAmount :: HighPrecMoney,
    planAmountWithCurrency :: PriceAPIEntity,
    rideTakenOn :: UTCTime,
    driverFeeAmount :: HighPrecMoney,
    driverFeeAmountWithCurrency :: PriceAPIEntity,
    maxRidesEligibleForCharge :: Maybe Int,
    isSplit :: Bool,
    offerAndPlanDetails :: Maybe Text,
    isCoinCleared :: Bool,
    coinDiscountAmount :: Maybe HighPrecMoney,
    coinDiscountAmountWithCurrency :: Maybe PriceAPIEntity,
    -- What the old-dues discount took off this due (fee + GST); driverFeeAmount is already after it.
    oldDuesDiscountAmount :: Maybe HighPrecMoney,
    oldDuesDiscountAmountWithCurrency :: Maybe PriceAPIEntity,
    specialZoneRideCount :: Int,
    totalSpecialZoneCharges :: HighPrecMoney,
    totalSpecialZoneChargesWithCurrency :: PriceAPIEntity,
    specialZoneRideCharges :: Maybe [DDF.SpecialZoneRideCharge],
    gst :: HighPrecMoney,
    gstWithCurrency :: PriceAPIEntity,
    gstPercentage :: HighPrecMoney,
    vehicleNumber :: Maybe Text
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data SecurityDepositDfStatusRes = SecurityDepositDfStatusRes
  { securityDepositStatus :: DDF.DriverFeeStatus,
    securityDepositAmountWithCurrency :: Maybe PriceAPIEntity,
    refundedAmount :: Maybe HighPrecMoney,
    driverFeeId :: Text,
    createdAt :: UTCTime
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

getHistoryEntryDetailsEntityV2 ::
  (EsqDBReplicaFlow m r, EsqDBFlow m r, EncFlow m r, CacheFlow m r) =>
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  Text ->
  ServiceNames ->
  m HistoryEntryDetailsEntityV2
getHistoryEntryDetailsEntityV2 (_, _, merchantOpCityId) invoiceShortId serviceName = do
  allEntiresByInvoiceId <- QINV.findAllByInvoiceShortId invoiceShortId
  allDriverFeeForInvoice <- QDF.findAllByDriverFeeIds (allEntiresByInvoiceId <&> (.driverFeeId))
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  now <- getCurrentTime
  let amount = sum $ mapToAmount allDriverFeeForInvoice
      invoiceType = listToMaybe allEntiresByInvoiceId <&> (.paymentMode)
      createdAt = if invoiceType `elem` [Just INV.MANUAL_INVOICE, Just INV.MANDATE_SETUP_INVOICE, Nothing] then listToMaybe allEntiresByInvoiceId <&> (.createdAt) else Nothing
      mbAutoPayStage = listToMaybe allDriverFeeForInvoice >>= (.autopayPaymentStage)
      mbStageUpdatedAt = listToMaybe allDriverFeeForInvoice >>= (.stageUpdatedAt)
      executionAt =
        if invoiceType == Just INV.AUTOPAY_INVOICE
          then
            if ((.invoiceStatus) <$> listToMaybe allEntiresByInvoiceId) == Just INV.CLEARED_BY_YATRI_COINS
              then (.createdAt) <$> listToMaybe allEntiresByInvoiceId
              else Just $ maybe now (DAPlan.calcExecutionTime transporterConfig mbAutoPayStage) mbStageUpdatedAt
          else Nothing
      feeType
        | any (\dfee -> dfee.feeType == DDF.MANDATE_REGISTRATION) allDriverFeeForInvoice = DDF.MANDATE_REGISTRATION
        | invoiceType == Just INV.AUTOPAY_INVOICE = DDF.RECURRING_EXECUTION_INVOICE
        | otherwise = DDF.RECURRING_INVOICE
  currency <- case allDriverFeeForInvoice of
    [] -> SMerchant.getCurrencyByMerchantOpCity merchantOpCityId
    (fee : _) -> pure fee.currency

  driverFeeInfo' <- mkDriverFeeInfoEntity allDriverFeeForInvoice (listToMaybe allEntiresByInvoiceId <&> (.invoiceStatus)) transporterConfig serviceName
  return $ HistoryEntryDetailsEntityV2 {invoiceId = invoiceShortId, amount, amountWithCurrency = PriceAPIEntity amount currency, createdAt, executionAt, feeType, driverFeeInfo = driverFeeInfo'}
  where
    mapToAmount = map (\dueDfee -> SLDriverFee.roundToHalf dueDfee.currency (dueDfee.govtCharges + dueDfee.platformFee.fee + dueDfee.platformFee.cgst + dueDfee.platformFee.sgst))

mkDriverFeeInfoEntity ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  [DDF.DriverFee] ->
  Maybe INV.InvoiceStatus ->
  TransporterConfig ->
  ServiceNames ->
  m [DriverFeeInfoEntity]
mkDriverFeeInfoEntity driverFees invoiceStatus transporterConfig serviceName = do
  mapM
    ( \driverFee -> do
        driverFeesInWindow <- QDF.findFeeInRangeAndDriverIdAndServiceName driverFee.startTime driverFee.endTime driverFee.driverId serviceName
        mbPlan <- DAPlan.getPlanDataFromDriverFee driverFee
        let maxRidesEligibleForCharge = DAPlan.planMaxRides =<< mbPlan
            driverFeeAmount =
              if driverFee.status == DDF.CLEARED_BY_YATRI_COINS
                then 0.0
                else SLDriverFee.roundToHalf driverFee.currency (driverFee.govtCharges + driverFee.platformFee.fee + driverFee.platformFee.cgst + driverFee.platformFee.sgst)
            cgst = maybe 0.0 (.cgstPercentage) mbPlan
            sgst = maybe 0.0 (.sgstPercentage) mbPlan
            gst = (driverFeeAmount + fromMaybe 0.0 driverFee.amountPaidByCoin) * (cgst + sgst)
        return
          DriverFeeInfoEntity
            { autoPayStage = driverFee.autopayPaymentStage,
              paymentStatus = invoiceStatus,
              totalEarnings = driverFee.totalEarnings,
              totalEarningsWithCurrency = PriceAPIEntity driverFee.totalEarnings driverFee.currency,
              driverFeeAmount = driverFeeAmount,
              driverFeeAmountWithCurrency = PriceAPIEntity driverFeeAmount driverFee.currency,
              totalRides = SLDriverFee.calcNumRides driverFee transporterConfig,
              planAmount = fromMaybe 0 driverFee.feeWithoutDiscount,
              planAmountWithCurrency = PriceAPIEntity (fromMaybe 0 driverFee.feeWithoutDiscount) driverFee.currency,
              isSplit = length driverFeesInWindow > 1,
              rideTakenOn = driverFee.startTime,
              offerAndPlanDetails = driverFee.planOfferTitle,
              isCoinCleared = driverFee.status == DDF.CLEARED_BY_YATRI_COINS,
              coinDiscountAmount = driverFee.amountPaidByCoin,
              coinDiscountAmountWithCurrency = flip PriceAPIEntity driverFee.currency <$> driverFee.amountPaidByCoin,
              oldDuesDiscountAmount = driverFee.oldDuesDiscountAmount,
              oldDuesDiscountAmountWithCurrency = flip PriceAPIEntity driverFee.currency <$> driverFee.oldDuesDiscountAmount,
              specialZoneRideCount = driverFee.specialZoneRideCount,
              totalSpecialZoneCharges = driverFee.specialZoneAmount,
              totalSpecialZoneChargesWithCurrency = flip PriceAPIEntity driverFee.currency driverFee.specialZoneAmount,
              specialZoneRideCharges = driverFee.specialZoneRideCharges,
              vehicleNumber = driverFee.vehicleNumber,
              gstWithCurrency = PriceAPIEntity gst driverFee.currency,
              gst = gst,
              gstPercentage = cgst + sgst,
              maxRidesEligibleForCharge
            }
    )
    driverFees

getCity :: GetCityReq -> Flow GetCityResp
getCity req = do
  let latLng = LatLong {lat = req.lat, lon = req.lon}
      mkResp mbCity mbState mbLang = GetCityResp {city = mbCity, state = mbState, language = mbLang, location = latLng, status = APISuccess.Success}
      withMOCInfo cityVal mbMId = do
        mbMoc <- case mbMId of
          Just mId -> CQMOC.findByMerchantIdAndCity mId cityVal
          Nothing -> return Nothing
        return $ mkResp (Just $ show cityVal) ((.state) <$> mbMoc) ((.language) <$> mbMoc)
  case req.merchantId of -- only for backward compatibility, Nothing part to be removed later
    Just mId -> do
      merchant <- CQM.findById mId >>= fromMaybeM (MerchantDoesNotExist mId.getId)
      nearestAndSourceCity <- withTryCatch "getNearestOperatingAndSourceCity:getCity" $ getNearestOperatingAndSourceCity merchant latLng
      case nearestAndSourceCity of
        Left _ -> return $ mkResp Nothing Nothing Nothing
        Right nearestSourceCity -> do
          let cs = nearestSourceCity.nearestOperatingCity
          mbMoc <- CQMOC.findByMerchantIdAndCity mId cs.city
          return $ mkResp (Just $ show cs.city) (Just cs.state) ((.language) <$> mbMoc)
    Nothing -> do
      geometry <- runInReplica $ QGeometry.findGeometriesContainingGps latLng
      case filter (\geom -> geom.city /= Context.City "AnyCity") geometry of
        [] ->
          find (\geom -> geom.city == Context.City "AnyCity") geometry & \case
            Just anyCityGeom -> withMOCInfo anyCityGeom.city Nothing
            Nothing -> return $ mkResp Nothing Nothing Nothing
        (g : _) -> withMOCInfo g.city Nothing

data DriverFeeResp = DriverFeeResp
  { createdAt :: UTCTime, -- window start day
    driverFeeId :: Id DDF.DriverFee,
    chargesBreakup :: [DriverPaymentBreakup],
    status :: DDF.DriverFeeStatus,
    totalRides :: Int,
    planOfferTitle :: Maybe Text,
    billNumber :: Maybe Int,
    debitedOn :: Maybe UTCTime,
    amountPaidByCoin :: Maybe HighPrecMoney,
    feeWithoutDiscount :: Maybe HighPrecMoney,
    amountPaidByCoinWithCurrency :: Maybe PriceAPIEntity,
    feeWithoutDiscountWithCurrency :: Maybe PriceAPIEntity,
    oldDuesDiscountAmount :: Maybe HighPrecMoney,
    oldDuesDiscountAmountWithCurrency :: Maybe PriceAPIEntity,
    invoiceStatus :: Maybe INV.InvoiceStatus
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

getDownloadInvoiceData :: (EsqDBReplicaFlow m r, EsqDBFlow m r, EncFlow m r, CacheFlow m r) => (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> Day -> Maybe Day -> m [DriverFeeResp]
getDownloadInvoiceData (personId, _merchantId, merchantOpCityId) from mbTo = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  now <- getLocalCurrentTime transporterConfig.timeDiffFromUtc
  let today = utctDay now
      to = fromMaybe today mbTo
  let windowStartTime = UTCTime from 0
      windowEndTime = addUTCTime transporterConfig.driverPaymentCycleDuration (UTCTime to 0)
  driverFees <- runInReplica $ QDF.findWindowsWithoutLimit personId windowStartTime windowEndTime
  mapM buildDriverFeeRespEntity driverFees
  where
    buildDriverFeeRespEntity DDF.DriverFee {..} = do
      mbInvoice <- QINV.findLatestByDriverFeeId id
      return
        DriverFeeResp
          { chargesBreakup = mkChargesBreakup currency govtCharges platformFee.fee platformFee.cgst platformFee.sgst,
            totalRides = numRides,
            driverFeeId = id,
            debitedOn = mbInvoice <&> (.updatedAt),
            invoiceStatus = mbInvoice <&> (.invoiceStatus),
            amountPaidByCoinWithCurrency = flip PriceAPIEntity currency <$> amountPaidByCoin,
            feeWithoutDiscountWithCurrency = flip PriceAPIEntity currency <$> feeWithoutDiscount,
            oldDuesDiscountAmountWithCurrency = flip PriceAPIEntity currency <$> oldDuesDiscountAmount,
            ..
          }

    mkChargesBreakup currency _ platformFee cgst sgst =
      [ DriverPaymentBreakup
          { component = "Final Platform Fee",
            amount = platformFee + cgst + sgst,
            amountWithCurrency = PriceAPIEntity (platformFee + cgst + sgst) currency
          },
        DriverPaymentBreakup
          { component = "Platform Fee",
            amount = platformFee,
            amountWithCurrency = PriceAPIEntity platformFee currency
          },
        DriverPaymentBreakup
          { component = "CGST",
            amount = cgst,
            amountWithCurrency = PriceAPIEntity cgst currency
          },
        DriverPaymentBreakup
          { component = "SGST",
            amount = sgst,
            amountWithCurrency = PriceAPIEntity sgst currency
          }
      ]

getDummyRideRequest ::
  ( EsqDBReplicaFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    CacheFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    HasFlowEnv m r '["ltsCfg" ::: LT.LocationTrackingeServiceConfig],
    HasFlowEnv m r '["cloudType" ::: Maybe CloudType],
    HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
    HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
    HasKafkaProducer r,
    HasShortDurationRetryCfg r c,
    Redis.HedisLTSFlowEnv r
  ) =>
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  m DummyRideRequestRes
getDummyRideRequest (personId, _, merchantOpCityId) = do
  driver <- runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  DriverNotify.triggerDummyRideRequest driver merchantOpCityId False

listScheduledBookings ::
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  Maybe Integer ->
  Maybe Integer ->
  Maybe Day ->
  Maybe Day ->
  Maybe DTC.TripCategory ->
  Maybe LatLong ->
  Maybe Text ->
  Flow ScheduledBookingRes
listScheduledBookings (personId, merchantId, registeredCityId) mbLimit mbOffset mbFromDay mbToDay mbTripCategory mbDLoc mbClientFeatures = do
  driver <- QPerson.findById personId >>= fromMaybeM (PersonDoesNotExist personId.getId)
  -- Saved here, on the request that needs it, so a shared run is listed only for an app that says it can show one.
  SClientFeatures.saveClientFeatures driver mbClientFeatures
  let showsSharedRuns = SClientFeatures.hasClientFeature SClientFeatures.SHARED_ROUTE_REQUESTS ((SClientFeatures.parseClientFeatures <$> mbClientFeatures) <|> driver.clientFeatures)
  driverInfo <- runInReplica $ QDriverInformation.findById personId >>= fromMaybeM DriverInfoNotFound
  let isDriverOnline = driverInfo.mode `elem` [Just DriverInfo.ONLINE, Just DriverInfo.SILENT]
  mbDLoc' <- case (mbDLoc, isDriverOnline) of
    (Just dLoc, _) -> pure $ Just dLoc
    (Nothing, True) -> getCurrentDriverLocUsingLTS driver
    _ -> pure Nothing
  cityId <- maybe (pure registeredCityId) findCityOfLocation mbDLoc'
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = cityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound cityId.getId)
  if transporterConfig.disableListScheduledBookingAPI
    then pure $ ScheduledBookingRes []
    else case (mbFromDay, mbToDay, mbDLoc') of
      (Just from, Just to, Just dLoc) -> do
        when (from > to) $ throwError (InvalidRequest "From date should be less than to date")
        -- no commitment -> full board; at hold cap -> empty; else filter per-booking feasibility vs committed set
        mbCommittedForBoard <-
          if isNothing driverInfo.latestScheduledBooking && not driverInfo.onRide
            then pure (Just [])
            else do
              committed <- SBOC.getDriverCommittedRides personId
              pure $
                if SBOC.countActiveHolds committed >= transporterConfig.scheduledRideConfig.maxHoldsPerDriver
                  then Nothing
                  else Just committed
        case mbCommittedForBoard of
          Nothing -> pure $ ScheduledBookingRes []
          Just committed -> do
            mbVehicle <- QVehicle.findById personId
            serviceTierItems <- fetchVehicleTierForDriverWithUsageRestriction AllowedVariants (Just driverInfo) mbVehicle Nothing Nothing personId cityId
            let availableServiceTierItems = map fst $ filter (not . snd) serviceTierItems
            let availableServiceTiers = (.serviceTierType) <$> availableServiceTierItems
            now <- getCurrentTime
            let driverActiveTags = LYT.getTagNameValue . Yudhishthira.removeTagExpiry <$> Yudhishthira.filterExpiredTags' now (fromMaybe [] driver.driverTag)
                tripCategory = maybe (possibleScheduledTripCategories <> [DTC.SharedRoute DTC.OnDemandStaticOffer | showsSharedRuns]) (: []) mbTripCategory
                limit = fromMaybe 10 mbLimit
                offset = fromMaybe 0 mbOffset
                safelimit = toInteger transporterConfig.recentScheduledBookingsSafeLimit
            scheduledBookings <- getReachableScheduledBookingsInPickupOrder from cityId availableServiceTiers dLoc transporterConfig tripCategory safelimit
            visibleBookings <- filterBookingsByVisibilityStages driver transporterConfig now driverActiveTags dLoc (catMaybes scheduledBookings)
            stageVisibleBookings <- filterBookingsByPassengerLuggage (mbVehicle >>= (.luggageCapacity)) availableServiceTierItems visibleBookings
            -- Board feasibility: drop candidates that overlap the driver's already-committed intervals.
            feasibleBookings <-
              if null committed
                then pure stageVisibleBookings
                else do
                  let committedIntervals = SBOC.mkCommittedIntervals now Nothing committed
                      isBookingFeasibleForBoard scheduledBooking =
                        either (const False) identity
                          <$> withTryCatch "boardScheduledOverlap" (SBOC.isCandidateFeasible driver.merchantId cityId transporterConfig (SBOC.mkCandidateFromBooking scheduledBooking) committedIntervals)
                  filterM isBookingFeasibleForBoard stageVisibleBookings
            -- Offset and limit count the bookings that pass every filter.
            bookings <- mapM (buildBookingAPIEntityFromBooking driver.language mbDLoc) (take (fromIntegral limit) (drop (fromIntegral offset) feasibleBookings))
            let sortedBookings = sortBookingsByDistance (catMaybes bookings)
            return $ ScheduledBookingRes sortedBookings
      _ -> pure $ ScheduledBookingRes []
  where
    findCityOfLocation dLoc = do
      merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantDoesNotExist merchantId.getId)
      case merchant.geofencingConfig.origin of
        Geofencing.Unrestricted -> pure registeredCityId
        Geofencing.Regions _ -> do
          nearestAndSourceCity <- withTryCatch "getNearestOperatingAndSourceCity:listScheduledBookings" $ getNearestOperatingAndSourceCity merchant dLoc
          case nearestAndSourceCity of
            Left _ -> pure registeredCityId
            Right nearestSourceCity -> maybe registeredCityId (.id) <$> CQMOC.findByMerchantIdAndCity merchant.id nearestSourceCity.nearestOperatingCity.city

    getCurrentDriverLocUsingLTS person = do
      result <- withTryCatch "driversLocation:getCurrentDriverLocUsingLTS" $ LTF.driversLocationByCloudType [person.id] person.cloudType
      return $ case result of
        Left _ -> Nothing
        Right locations -> listToMaybe locations >>= \x -> Just LatLong {lat = x.lat, lon = x.lon}

    possibleScheduledTripCategories :: [DTC.TripCategory]
    possibleScheduledTripCategories = [DTC.Rental DTC.OnDemandStaticOffer, DTC.IntercityRental DTC.OnDemandStaticOffer Nothing, DTC.InterCity DTC.OneWayOnDemandStaticOffer Nothing, DTC.OneWay DTC.OneWayOnDemandStaticOffer]

    sortBookingsByDistance :: [ScheduleBooking] -> [ScheduleBooking]
    sortBookingsByDistance = sortBy (compareDistances `on` (\booking -> booking.bookingDetails.distanceToPickup))

    compareDistances :: Maybe Meters -> Maybe Meters -> Ordering
    compareDistances (Just d1) (Just d2) = compare (getMeters d1) (getMeters d2)
    compareDistances (Just _) Nothing = LT
    compareDistances Nothing (Just _) = GT
    compareDistances Nothing Nothing = EQ

filterNearbyBookings :: UTCTime -> LatLong -> [(Text, Double, Double, UTCTime, ServiceTierType)] -> Maybe [ServiceTierType] -> [Text]
filterNearbyBookings currentTime dLoc parsedRes mbPossibleServiceTierTypes =
  map (\(id, _, _, _, _) -> id) $
    filter
      ( \(_, lat, lon, pickupTime, bookingServiceTier) ->
          checkNearbyBookingsWithServiceTier currentTime pickupTime lat lon dLoc mbPossibleServiceTierTypes bookingServiceTier
      )
      parsedRes

checkNearbyBookingsWithServiceTier :: UTCTime -> UTCTime -> Double -> Double -> LatLong -> Maybe [ServiceTierType] -> ServiceTierType -> Bool
checkNearbyBookingsWithServiceTier currentTime pickupTime lat lon dLoc mbPossibleServiceTierTypes bookingServiceTierType =
  let bookingLoc = LatLong {lat = lat, lon = lon}
      distanceToPickup = highPrecMetersToMeters $ distanceBetweenInMeters bookingLoc dLoc
      distanceInKm = metersToKilometers distanceToPickup
      avgSpeedOfVehicleInKM :: Int = 25 -- consider avg speed of vehicle to be 25 kmph
      speedInMinPerKm = if avgSpeedOfVehicleInKM == 0 then 3 else truncate (60.0 / toRational avgSpeedOfVehicleInKM)
      estimatedTime = intToNominalDiffTime $ distanceInKm.getKilometers * speedInMinPerKm * 60
      isValidServiceTierType = maybe True (bookingServiceTierType `elem`) mbPossibleServiceTierTypes
   in (isValidServiceTierType && addUTCTime estimatedTime currentTime <= pickupTime)

parseMember :: Text -> Maybe (Text, Double, Double, UTCTime, ServiceTierType)
parseMember member = do
  let parts = T.splitOn "|" member
  case parts of
    [idText, latText, lonText, startTimeText, serviceTierTypeText] -> do
      lat <- readMaybe (T.unpack latText) :: Maybe Double
      lon <- readMaybe (T.unpack lonText) :: Maybe Double
      startTime <- parseTimeM True defaultTimeLocale "%FT%T%z" (T.unpack startTimeText)
      serviceTierType <- readMaybe (T.unpack serviceTierTypeText) :: Maybe ServiceTierType
      return (idText, lat, lon, startTime, serviceTierType)
    _ -> Nothing

-- Filters booking IDs by distance/time and fetches full booking data.
-- Parses member strings to extract location/time, checks if driver can reach in time.
-- Returns full booking objects from hash set for bookings within reach.
returnFilteredBookings :: UTCTime -> [BS.ByteString] -> Maybe LatLong -> Maybe [ServiceTierType] -> Text -> Integer -> Flow [Maybe DRB.Booking]
returnFilteredBookings now res mbDLoc mbPossibleServiceTierTypes redisKeyForHset limit = do
  let parsedRes = mapMaybe (parseMember . decodeUtf8) res
      -- Dual-read (service-tier + legacy variant keys) can surface the same booking twice; dedupe
      -- booking ids (keeping first occurrence) before applying the limit and the hash-set fetch.
      nearbyBookings = case mbDLoc of
        Just dLoc -> take (fromIntegral limit) $ nub $ filterNearbyBookings now dLoc parsedRes mbPossibleServiceTierTypes
        Nothing -> take (fromIntegral limit) $ nub $ map (\(id, _, _, _, _) -> id) parsedRes
  if not $ null nearbyBookings
    then Redis.hmGet redisKeyForHset nearbyBookings
    else pure []

buildBookingAPIEntityFromBooking :: Maybe Maps.Language -> Maybe LatLong -> DRB.Booking -> Flow (Maybe ScheduleBooking)
buildBookingAPIEntityFromBooking mbLanguage mbDriverLocation booking@DRB.Booking {..} = do
  let pickup = LatLong {lat = fromLocation.lat, lon = fromLocation.lon}
      distanceToPickup' = highPrecMetersToMeters . (`distanceBetweenInMeters` pickup) <$> mbDriverLocation
  mbQuote <- QQuote.findById (Id quoteId)
  mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing
  case mbQuote of
    Nothing -> do
      fork "Error in case of no quote - Potential drainer lag" $ throwError (ShouldNotHappen $ "Quote with quoteId = \"" <> quoteId <> "\" not found.")
      pure Nothing
    Just quote -> do
      let mbBearer = paymentChargeBearer >>= (readMaybe . T.unpack)
          farePolicyBreakups = maybe [] (mkFarePolicyBreakups Prelude.id (mkBreakupItem currency) estimatedDistance quote.fareParams.customerCancellationDues Nothing estimatedFare quote.fareParams.congestionChargeViaDp mbTransporterConfig (not $ null stops) . withPricedStateEntryPermitCharges fareParams) quote.farePolicy
      let luggageChargeCaption = show Tags.LUGGAGE_CHARGE
          -- The policy lists the price of one bag. The driver is shown what this booking is charged.
          luggageChargeItem = mfilter (> 0) fareParams.luggageCharge >>= \luggageCharge -> mkBreakupItem currency luggageChargeCaption (show luggageCharge)
          fareDetails = catMaybes (filter (\item -> fmap (.title) item /= Just luggageChargeCaption) farePolicyBreakups) <> maybeToList luggageChargeItem
      let estimatedFareNet' = netTotalTaxInclusive (if fromMaybe False fareParams.isVatTaxType then Tax.VAT else Tax.GST) (Just (fromMaybe 0 commission + fromMaybe 0 cancellationDuesCommission)) paymentCharge mbBearer (sum (map (fromMaybe 0) ([fareParams.govtCharges, fareParams.tollFareTax, fareParams.cancellationDuesTax] <> if SL.edcCollectsParking fareParams.fareSettlementType then [] else [fareParams.parkingChargeTax, fareParams.airportEntryFeeTax]))) (estimatedFare - (if mbBearer == Just DPCB.PAYMENT_CUSTOMER then fromMaybe 0 fareParams.paymentProcessingFee + fromMaybe 0 fareParams.paymentProcessingFeeTax else 0))
      tierName <- RideCommon.translatedTierName mbLanguage booking
      return $ Just $ ScheduleBooking BookingAPIEntity {distanceToPickup = distanceToPickup', vehicleServiceTierName = tierName, isInsured = Just isInsured, taxRates = (\tc -> driverTaxRates tc (quote.farePolicy >>= (.rideTaxConfig)) (quote.farePolicy >>= (.tollTaxConfig)) (quote.farePolicy >>= (.parkingTaxConfig)) (quote.farePolicy >>= (.commissionTaxConfig)) paymentChargeDetails) <$> mbTransporterConfig, estimatedFare = if fromMaybe False (mbTransporterConfig >>= (.showGrossFares)) then estimatedFare else estimatedFareNet', estimatedFareNet = Just estimatedFareNet', ..} fareDetails

mkBreakupItem :: Currency -> Text -> Text -> Maybe DOVT.RateCardItem
mkBreakupItem currency title valueInText = do
  priceObject <- DOV.stringToPrice currency valueInText
  return $
    DOVT.RateCardItem
      { title,
        price = priceObject.amountInt,
        priceWithCurrency = mkPriceAPIEntity priceObject
      }

-- | Keeps the bookings whose group the driver's vehicle can take, given the vehicle's trunk.
filterBookingsByPassengerLuggage :: Maybe Int -> [DVSTItem.VehicleServiceTier] -> [DRB.Booking] -> Flow [DRB.Booking]
filterBookingsByPassengerLuggage mbVehicleTrunk serviceTierItems bookings
  | all (\booking -> isNothing $ SPL.storedPassengerLuggage booking.numberOfPassengers booking.numberOfCheckInBags booking.numberOfCabinBags) bookings = pure bookings
  | otherwise = do
    let fitsVehicle booking = SPL.fitsStoredPassengerLuggage mbVehicleTrunk (find (\item -> item.serviceTierType == booking.vehicleServiceTier) serviceTierItems) booking.numberOfPassengers booking.numberOfCheckInBags booking.numberOfCabinBags
    pure $ filter fitsVehicle bookings

-- | Keeps the bookings whose visibility stage, chosen from the time left to pickup, admits this driver.
-- A booking inside the open-to-all window is kept whatever the stages say.
-- Facts are loaded only for the rules that the stages in play use.
filterBookingsByVisibilityStages :: SP.Person -> TransporterConfig -> UTCTime -> [Text] -> LatLong -> [DRB.Booking] -> Flow [DRB.Booking]
filterBookingsByVisibilityStages driver transporterConfig now activeTagTexts boardLocation bookings =
  case transporterConfig.scheduledRideConfig.scheduledRideVisibilityStages of
    Just configuredStages@(_ : _) -> do
      let rulesForBooking booking
            | DP.isScheduledOpenToAll transporterConfig.scheduledRideOpenToAllThresholdMinutes booking.startTime now = Nothing
            | otherwise = (.rules) <$> resolveVisibilityStage booking.vehicleServiceTier configuredStages (diffUTCTime booking.startTime now)
          bookingsWithRules = [(booking, rulesForBooking booking) | booking <- bookings]
          needsDriverStatsForBoard = any (needsDriverStats . factsNeededBy) (mapMaybe snd bookingsWithRules)
      mbDriverStats <- if needsDriverStatsForBoard then QDriverStats.findById (cast driver.id) else pure Nothing
      let driverFacts =
            DriverVisibilityFacts
              { driverRating = mbDriverStats >>= \ratedStats -> if fromMaybe 0 ratedStats.totalRatings > 0 then ratedStats.rating <&> (\(Centesimal ratingValue) -> realToFrac ratingValue) else Nothing,
                driverCompletedRides = (.totalRides) <$> mbDriverStats,
                driverCancellationRatePct = mbDriverStats >>= cancellationRatePctOf,
                driverActiveTags = activeTagTexts,
                driverLocation = Just boardLocation
              }
      map fst <$> filterM (isBookingVisible driverFacts) bookingsWithRules
    _ -> pure bookings
  where
    cancellationRatePctOf :: DStats.DriverStats -> Maybe Double
    cancellationRatePctOf driverStats = case driverStats.totalRidesAssigned of
      Just assigned | assigned > 0 -> Just (fromIntegral (fromMaybe 0 driverStats.ridesCancelled) * 100 / fromIntegral assigned :: Double)
      _ -> Nothing

    isBookingVisible driverFacts (booking, mbVisibilityRules) = case mbVisibilityRules of
      Nothing -> pure True
      Just visibilityRules -> do
        let factNeeds = factsNeededBy visibilityRules
        walletFact <- if needsWalletBalance factNeeds then Just <$> driverMeetsMinWalletFor booking else pure Nothing
        favouriteFact <- if needsFavouriteLookup factNeeds then Just <$> driverIsFavouriteOf booking else pure Nothing
        let bookingFacts =
              BookingVisibilityFacts
                { bookingPickup = LatLong {lat = booking.fromLocation.lat, lon = booking.fromLocation.lon},
                  walletMeetsMinimum = walletFact,
                  isFavouriteOfRider = favouriteFact
                }
        pure $ isVisibleUnderRules driverFacts bookingFacts visibilityRules

    driverMeetsMinWalletFor booking =
      QQuote.findById (Id booking.quoteId) >>= \case
        Nothing -> pure False
        Just quote -> do
          minBalance <- getScheduledRideMinWalletBalance quote transporterConfig
          FWallet.hasMinWalletBalance counterpartyDriver minBalance driver.id.getId

    driverIsFavouriteOf booking = case booking.riderId of
      Nothing -> pure False
      Just favouriteRiderId -> isJust <$> QRDC.checkRiderFavDriver favouriteRiderId driver.id True

-- | Reads the open scheduled bookings in pickup order, up to the safe limit, with no offset.
-- For today the window runs from now to the end of the local day. For a later day it covers that day.
getReachableScheduledBookingsInPickupOrder :: Day -> Id DMOC.MerchantOperatingCity -> [ServiceTierType] -> LatLong -> TransporterConfig -> [DTC.TripCategory] -> Integer -> Flow [Maybe DRB.Booking]
getReachableScheduledBookingsInPickupOrder from mocCityId serviceTiers dLoc transporterConfig tripCategories safelimit = do
  now <- getCurrentTime
  let timeDiff = secondsToNominalDiffTime transporterConfig.timeDiffFromUtc
      localNow = addUTCTime timeDiff now
      isToday = utctDay now >= from
      referenceTime = if isToday then localNow else addUTCTime timeDiff (UTCTime from 0)
      redisKeys = createRedisKeysForCombinations referenceTime mocCityId tripCategories serviceTiers
      redisKeyForHset = createRedisKeyForHset referenceTime mocCityId
      windowEnd = if isToday then UTCTime (addDays 1 (utctDay localNow)) 0 else addUTCTime 86400 referenceTime
  res <- concat <$> mapM (\key -> Redis.zRangeByScoreByCount key (calculateSortedSetScore referenceTime) (calculateSortedSetScore windowEnd) 0 safelimit) redisKeys
  let inPickupOrder = sortOn (fmap (\(_, _, _, pickupTime, _) -> pickupTime) . parseMember . decodeUtf8) res
  returnFilteredBookings now inPickupOrder (Just dLoc) (Just serviceTiers) redisKeyForHset safelimit

-- Retrieves scheduled bookings for a specified day from Redis.
-- Gets current time and local time internally, then determines query strategy based on day comparison.
-- For today: queries two windows (30min-2hrs with safelimit, 2hrs-midnight with limit), skips next 30min.
-- For future days: queries full 24-hour window from midnight to midnight with limit.
-- Uses local time for Redis keys/scores, converts to UTC for distance filtering.
getScheduledBookings :: Day -> Id DMOC.MerchantOperatingCity -> [ServiceTierType] -> Maybe LatLong -> TransporterConfig -> Maybe [ServiceTierType] -> [DTC.TripCategory] -> Integer -> Integer -> Integer -> Flow [Maybe DRB.Booking]
getScheduledBookings from mocCityId serviceTiers mbDLoc transporterConfig mbPossibleServiceTierTypes tripCategories limit offset safelimit = do
  now <- getCurrentTime
  let timeDiff = secondsToNominalDiffTime transporterConfig.timeDiffFromUtc
      localNow = addUTCTime timeDiff now
      isToday = utctDay now >= from
      referenceTime = if isToday then localNow else addUTCTime timeDiff (UTCTime from 0)
      redisKeys = createRedisKeysForCombinations referenceTime mocCityId tripCategories serviceTiers
      redisKeyForHset = createRedisKeyForHset referenceTime mocCityId
      queryTimeRange startTime endTime off lim =
        concat <$> mapM (\key -> Redis.zRangeByScoreByCount key (calculateSortedSetScore startTime) (calculateSortedSetScore endTime) off lim) redisKeys
      fetchTodayBookings = do
        let window1Start = addUTCTime 1800 localNow
            window1End = addUTCTime 7200 localNow
            window2Start = addUTCTime 7201 localNow
            window2End = UTCTime (addDays 1 (utctDay localNow)) 0
        res1 <- queryTimeRange window1Start window1End offset safelimit
        let remainingOffset = max 0 (offset - toInteger (length res1))
        res2 <- queryTimeRange window2Start window2End remainingOffset limit
        return $ res1 ++ res2
      fetchFutureBookings =
        queryTimeRange referenceTime (addUTCTime 86400 referenceTime) offset limit
  res <- if isToday then fetchTodayBookings else fetchFutureBookings
  returnFilteredBookings now res mbDLoc mbPossibleServiceTierTypes redisKeyForHset limit

acceptScheduledBookingWithPreFetched ::
  DM.Merchant ->
  TransporterConfig ->
  DRB.Booking ->
  SP.Person ->
  Maybe Text ->
  Maybe DRB.Booking ->
  Maybe DRide.ScheduledAcceptanceMode ->
  Flow APISuccess
acceptScheduledBookingWithPreFetched merchant transporterConfig booking driver clientId mbBooking mbForcedAcceptanceMode = do
  -- overlap enforced by the shared accept guard (SBOC.ensureNoScheduledOverlap) inside acceptStaticOfferDriverRequest
  -- Prepaid credits valid today can still be swept before pickup, so mirror the dispatch-side gate
  -- on the direct-accept path. Solvency is not relaxed inside the R4 open-to-all window.
  when (fromMaybe False merchant.prepaidSubscriptionAndWalletEnabled) $ do
    mbFinanceFleetOwnerId <- QFDA.findFinanceFleetOwnerIdByDriverId driver.id
    let (ownerType, ownerId) = case mbFinanceFleetOwnerId of
          Just fleetOwnerId -> (DSP.FLEET_OWNER, fleetOwnerId)
          Nothing -> (DSP.DRIVER, driver.id.getId)
        mbVehicleCategory =
          if fromMaybe False transporterConfig.subscriptionConfig.vehicleCategoryScopedPrepaidEnabled
            then Just (castServiceTierToVehicleCategory booking.vehicleServiceTier)
            else Nothing
    creditsValid <- hasPrepaidCreditsValidAt ownerId ownerType mbVehicleCategory booking.startTime
    unless creditsValid $
      throwError (InvalidRequest "Your ride credits expire before this booking's pickup time. Recharge to accept it.")
  when (booking.isScheduled && isNothing mbForcedAcceptanceMode) $ do
    now <- getCurrentTime
    driverLocations <- LTF.driversLocationByCloudType [driver.id] driver.cloudType
    driverLocation <- listToMaybe driverLocations & fromMaybeM (InvalidRequest "Current driver location is unavailable. Please update your location and try again.")
    let pickupLocation = LatLong {lat = booking.fromLocation.lat, lon = booking.fromLocation.lon}
        currentDriverLocation = LatLong {lat = driverLocation.lat, lon = driverLocation.lon}
    distanceResponse <-
      TMaps.getDistanceForScheduledRides booking.providerId booking.merchantOperatingCityId (Just booking.id.getId) $
        Maps.GetDistanceReq
          { origin = currentDriverLocation,
            destination = pickupLocation,
            travelMode = Just Maps.CAR,
            distanceUnit = booking.distanceUnit,
            sourceDestinationMapping = Nothing
          }
    when (addUTCTime (secondsToNominalDiffTime distanceResponse.duration) now > booking.startTime) $
      throwError (InvalidRequest "You cannot reach the pickup location before the scheduled pickup time.")
  mbActiveSearchTry <- QST.findActiveTryByQuoteId booking.quoteId
  -- Every popup this driver got for this try, whatever its status, read once. Any row means the
  -- request was already counted (even if they rejected it); the accept uses the active one.
  driverSReqFDs <- case mbActiveSearchTry of
    Just searchTry -> QSRD.findAllByDriverAndSearchTryId driver.id searchTry.id
    Nothing -> pure []
  let mbDriverSReqFD = find ((== Active) . (.status)) driverSReqFDs
  void $ acceptStaticOfferDriverRequest mbActiveSearchTry mbDriverSReqFD driver booking.quoteId Nothing merchant clientId transporterConfig mbBooking mbForcedAcceptanceMode
  recordScheduledAcceptAnalytics transporterConfig driver.id booking mbActiveSearchTry (not (null driverSReqFDs))
  pure Success

-- | A scheduled booking taken from the list, or assigned by ops or a fleet owner, never goes through
-- respondQuote, so fleet analytics would see a completed ride with no request and no accept.
-- Count one request and one accept here. A driver who already got a popup for this search try
-- (answered or not) had the request counted when it was sent, so only the accept is added.
recordScheduledAcceptAnalytics :: TransporterConfig -> Id SP.Person -> DRB.Booking -> Maybe DST.SearchTry -> Bool -> Flow ()
recordScheduledAcceptAnalytics transporterConfig driverId booking mbSearchTry alreadyRequested = do
  -- Same id respondQuote would use for this accept, so the consumer dedups if both ever fire.
  let searchTryOrBookingId = maybe booking.id.getId (.id.getId) mbSearchTry
  -- The driver is in the batch key so two drivers taking the same booking each get counted.
  unless alreadyRequested $
    Analytics.recordFleetOperatorAnalytics transporterConfig $
      Analytics.SearchRequested [driverId] searchTryOrBookingId (Analytics.searchBatchKey [booking.id.getId, driverId.getId])
  Analytics.recordFleetOperatorAnalytics transporterConfig (Analytics.OfferAccepted driverId searchTryOrBookingId)

acceptScheduledBooking ::
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  Maybe Text ->
  Id DRB.Booking ->
  -- | mbForcedAcceptanceMode: Nothing for a driver's own self-accept; Just AssignedByOps /
  -- Just AssignedByFleetOwner when a dashboard call site is assigning on the driver's behalf.
  Maybe DRide.ScheduledAcceptanceMode ->
  Flow APISuccess
acceptScheduledBooking (personId, merchantId, merchantOpCityId) clientId bookingId mbForcedAcceptanceMode = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigDoesNotExist merchantOpCityId.getId)
  merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantDoesNotExist merchantId.getId)
  booking <- runInReplica $ QBooking.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
  bookingCityConfig <-
    if booking.merchantOperatingCityId == merchantOpCityId
      then pure transporterConfig
      else getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigDoesNotExist booking.merchantOperatingCityId.getId)
  -- the list-disable flag also gates assignment, so one switch turns the board feature fully off
  when bookingCityConfig.disableListScheduledBookingAPI $ throwError (InvalidRequest "Scheduled booking assignment is disabled")
  driver <- runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  acceptScheduledBookingWithPreFetched merchant transporterConfig booking driver clientId (Just booking) mbForcedAcceptanceMode

clearDriverFeeWithCreate ::
  (EsqDBReplicaFlow m r, EsqDBFlow m r, EncFlow m r, CacheFlow m r, HasField "smsCfg" r SmsConfig, HasKafkaProducer r, HasFlowEnv m r '["nwAddress" ::: BaseUrl], Finance.HasActorInfo m r) =>
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  ServiceNames ->
  (HighPrecMoney, Maybe HighPrecMoney, Maybe HighPrecMoney) ->
  DDF.FeeType ->
  Currency ->
  Maybe SPayment.DeepLinkData ->
  Bool ->
  m ClearDuesRes
clearDriverFeeWithCreate (personId, merchantId, opCityId) serviceName (fee', mbCgst, mbSgst) feeType currency mbDeepLinkData sendPaymentLink = do
  dueDriverFee <- QDF.findAllFeeByTypeServiceStatusAndDriver serviceName personId [feeType] [DDF.PAYMENT_PENDING]
  subscriptionConfig <-
    CQSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName opCityId Nothing serviceName
      >>= fromMaybeM (NoSubscriptionConfigForService opCityId.getId $ show serviceName)
  (sgst, cgst) <- case gstPercentagesByFeeTypeAndServiceName feeType subscriptionConfig of
    Just (sgstPercentage, cgstPercentage) -> do
      let sgst' = fromMaybe (calcPercentage sgstPercentage) mbSgst
          cgst' = fromMaybe (calcPercentage cgstPercentage) mbCgst
      return (sgst', cgst')
    Nothing -> return (0.0, 0.0)
  mbVehicle <- runInReplica $ QVehicle.findById personId
  let vehicleCategory = fromMaybe subscriptionConfig.defaultCityVehicleCategory (mbVehicle >>= (.category))
  let fee = fee' - if isJust mbSgst && isJust mbCgst then 0.0 else sgst + cgst
  -- Mark all previous pending fees as INACTIVE before creating new entry
  now <- getCurrentTime
  unless (null dueDriverFee) $ do
    let oldFeeIds = map (.id) dueDriverFee
    -- Find and mark only ACTIVE_INVOICE invoices as INACTIVE to avoid touching paid/failed invoices
    oldInvoices <- mapM (\oldFee -> QINV.findActiveManualInvoiceByFeeId oldFee.id (feeTypeToInvoicetype feeType) Domain.ACTIVE_INVOICE) dueDriverFee
    mapM_ (mapM_ (QINV.updateInvoiceStatusByInvoiceId INV.INACTIVE . (.id))) oldInvoices
    QDF.updateStatusByIds DDF.INACTIVE oldFeeIds now
  -- Always create a new driver fee entry
  driverFee' <- mkDriverFee fee cgst sgst vehicleCategory
  QDF.create driverFee'
  let driverFee = [driverFee']
  invoices <- mapM (\fee_ -> runInReplica (QINV.findActiveManualInvoiceByFeeId fee_.id (feeTypeToInvoicetype feeType) Domain.ACTIVE_INVOICE)) driverFee
  let paymentService = subscriptionConfig.paymentServiceName
      sortedInvoices = mergeSortAndRemoveDuplicate invoices
      splitEnabled = subscriptionConfig.isVendorSplitEnabled == Just True
  vendorFees' <- if splitEnabled then concat <$> mapM (QVF.findAllByDriverFeeId . DDF.id) driverFee else pure []
  let roundedVendorFees = map SPayment.roundVendorFee vendorFees'
  let (vendorFees, hasMigrations) = SPayment.applyVendorMigrations subscriptionConfig.vendorMigrationMappings roundedVendorFees
  when hasMigrations $
    forM_ vendorFees' $ \vf ->
      whenJust (subscriptionConfig.vendorMigrationMappings >>= find (\m -> m.oldVendorId == vf.vendorId)) $ \mapping ->
        QVF.updateVendorId vf.driverFeeId mapping.oldVendorId mapping.newVendorId
  resp <- do
    case sortedInvoices of
      -- if no invoice is present, then create a new invoice for all the driver fees
      [] -> do mkClearDuesResp <$> SPayment.createOrder (personId, merchantId, opCityId) paymentService (driverFee, []) Nothing (feeTypeToInvoicetype feeType) Nothing vendorFees mbDeepLinkData splitEnabled Nothing
      (invoice_ : restinvoices) -> do
        mapM_ (QINV.updateInvoiceStatusByInvoiceId INV.INACTIVE . (.id)) restinvoices
        (invoice, currentDuesForExistingInvoice, newDues) <- validateExistingInvoice invoice_ driverFee
        let driverFeeForCurrentInvoice = filter (\dfee -> dfee.id.getId `elem` currentDuesForExistingInvoice) driverFee
        let driverFeeToBeAddedOnExpiry = filter (\dfee -> dfee.id.getId `elem` newDues) driverFee
        mkClearDuesResp <$> SPayment.createOrder (personId, merchantId, opCityId) paymentService (driverFeeForCurrentInvoice, driverFeeToBeAddedOnExpiry) Nothing (feeTypeToInvoicetype feeType) invoice vendorFees mbDeepLinkData splitEnabled Nothing
  let mbPaymentLink = resp.orderResp.payment_links
      payload = resp.orderResp.sdk_payload.payload
      mbAmount = readMaybe (T.unpack payload.amount) :: Maybe HighPrecMoney
      mbMessageKey = messageByFeeType feeType
  whenJust mbMessageKey $ \messageKey -> do
    when sendPaymentLink $ do
      fork "send link through dasboard" $ do
        SPayment.sendLinkTroughChannelProvided mbPaymentLink personId mbAmount (Just subscriptionConfig.paymentLinkChannel) False messageKey
  return resp
  where
    validateExistingInvoice invoice driverFees = do
      invoices <- runInReplica $ QINV.findAllByInvoiceId invoice.id
      let driverFeeIds = driverFees <&> getId . (.id)
      let currentDueDriverFee = (invoices <&> getId . (.driverFeeId)) `intersect` driverFeeIds
      if length currentDueDriverFee <= length invoices
        then do
          return (Just (invoice.id, invoice.invoiceShortId), currentDueDriverFee, (driverFees <&> getId . (.id)) \\ (invoices <&> getId . (.driverFeeId)))
        else do
          QINV.updateInvoiceStatusByInvoiceId INV.INACTIVE invoice.id
          return (Nothing, driverFeeIds, [])
    mkDriverFee fee cgst sgst vehicleCategory = do
      id <- generateGUID
      now <- getCurrentTime
      return $
        DDF.DriverFee
          { id = id,
            merchantId = merchantId,
            payBy = now,
            status = DDF.PAYMENT_PENDING,
            numRides = 0,
            createdAt = now,
            updatedAt = now,
            platformFee = DDF.PlatformFee {fee, cgst, sgst, currency},
            totalEarnings = 0,
            feeType = feeType,
            govtCharges = 0,
            startTime = now,
            endTime = now,
            collectedBy = Nothing,
            driverId = cast personId,
            offerId = Nothing,
            planOfferTitle = Nothing, -- change
            autopayPaymentStage = Nothing,
            stageUpdatedAt = Nothing,
            billNumber = Nothing,
            feeWithoutDiscount = Nothing,
            oldDuesDiscountAmount = Nothing,
            schedulerTryCount = 0,
            collectedAt = Nothing,
            overlaySent = False,
            amountPaidByCoin = Nothing,
            specialZoneRideCount = 0,
            specialZoneAmount = 0,
            specialZoneRideCharges = Nothing,
            perRideBaseAmount = Nothing,
            dailyBaseCount = 0,
            dailyBaseAmount = Nothing,
            planId = Nothing,
            planMode = Nothing,
            notificationRetryCount = 0,
            badDebtDeclarationDate = Nothing,
            vehicleNumber = Nothing,
            badDebtRecoveryDate = Nothing,
            merchantOperatingCityId = opCityId,
            serviceName,
            refundedBy = Nothing,
            refundEntityId = Nothing,
            refundedAt = Nothing,
            refundedAmount = Nothing,
            hasSibling = Nothing,
            siblingFeeId = Nothing,
            splitOfDriverFeeId = Nothing,
            vehicleCategory = vehicleCategory,
            validDays = Nothing,
            cancellationPenaltyAmount = Nothing,
            addedToFeeId = Nothing,
            collectedAtVendorId = Nothing,
            fleetOwnerId = Nothing,
            currency
          }
    mkClearDuesResp (orderResp, orderId) = ClearDuesRes {orderId = orderId, orderResp}

    feeTypeToInvoicetype driverFeeType =
      case driverFeeType of
        DDF.ONE_TIME_SECURITY_DEPOSIT -> Domain.ONE_TIME_SECURITY_INVOICE
        DDF.PAYOUT_REGISTRATION -> Domain.PAYOUT_REGISTRATION_INVOICE
        _ -> Domain.MANUAL_INVOICE

    messageByFeeType driverFeeType =
      case (driverFeeType, serviceName) of
        (DDF.ONE_TIME_SECURITY_DEPOSIT, YATRI_RENTAL) -> Just DTM.WHATSAPP_SEND_ONE_TIME_SECURITY_PAYMENT_LINK
        (DDF.RECURRING_INVOICE, YATRI_RENTAL) -> Just DTM.WHATSAPP_SEND_MANUAL_PAYMENT_LINK
        (_, _) -> Nothing

    gstPercentagesByFeeTypeAndServiceName driverFeeType subscriptionConfig =
      case (driverFeeType, serviceName) of
        (DDF.ONE_TIME_SECURITY_DEPOSIT, YATRI_RENTAL) -> (,) <$> subscriptionConfig.sgstPercentageOneTimeSecurityDeposit <*> subscriptionConfig.cgstPercentageOneTimeSecurityDeposit
        (_, _) -> Just (0.0, 0.0)

    calcPercentage percentage = (percentage * fee') / 100.0

verifyVpaStatus ::
  SLJourney.JourneyCashPayoutFlow m r =>
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  m APISuccess
verifyVpaStatus (personId, _, opCityId) = do
  void $ QDriverInformation.updatePayoutVpaStatus (Just DriverInfo.VERIFIED_BY_USER) personId
  driverInfo <- QDriverInformation.findById personId >>= fromMaybeM DriverInfoNotFound
  fork ("processing backlog payout for driver via verify vpaStatus " <> personId.getId) $ UIPayout.processPreviousPayoutAmount (cast personId) driverInfo.payoutVpa opCityId
  pure Success

getSecurityDepositDfStatus ::
  (EsqDBReplicaFlow m r, EsqDBFlow m r, EncFlow m r, CacheFlow m r) =>
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  ServiceNames ->
  m [SecurityDepositDfStatusRes]
getSecurityDepositDfStatus (personId, _, _) serviceName = do
  driverFees <- runInReplica $ QDF.findAllFeeByTypeServiceStatusAndDriver serviceName personId [DDF.ONE_TIME_SECURITY_DEPOSIT] [DDF.PAYMENT_PENDING, DDF.CLEARED, DDF.PAYMENT_OVERDUE, DDF.EXEMPTED, DDF.COLLECTED_CASH, DDF.REFUND_FAILED, DDF.REFUNDED]
  concat <$> mapM buildSecurityDepositDfStatus (sortOn (.createdAt) driverFees)
  where
    buildSecurityDepositDfStatus dfee = do
      let securityDepositAmount = SLDriverFee.roundToHalf dfee.currency dfee.govtCharges + dfee.platformFee.fee + dfee.platformFee.cgst + dfee.platformFee.sgst
          securityDepositAmountWithCurrency = Just $ PriceAPIEntity securityDepositAmount dfee.currency

      let refundStatuses = [DDF.REFUNDED, DDF.REFUND_FAILED]
      if dfee.status `elem` refundStatuses
        then
          return
            [ SecurityDepositDfStatusRes
                { securityDepositStatus = DDF.CLEARED,
                  securityDepositAmountWithCurrency = securityDepositAmountWithCurrency,
                  refundedAmount = Nothing,
                  driverFeeId = dfee.id.getId,
                  createdAt = dfee.createdAt
                },
              SecurityDepositDfStatusRes
                { securityDepositStatus = dfee.status,
                  securityDepositAmountWithCurrency = securityDepositAmountWithCurrency,
                  refundedAmount = dfee.refundedAmount,
                  driverFeeId = dfee.id.getId,
                  createdAt = fromMaybe dfee.updatedAt dfee.refundedAt
                }
            ]
        else
          return
            [ SecurityDepositDfStatusRes
                { securityDepositStatus = dfee.status,
                  securityDepositAmountWithCurrency = securityDepositAmountWithCurrency,
                  refundedAmount = dfee.refundedAmount,
                  driverFeeId = dfee.id.getId,
                  createdAt = dfee.createdAt
                }
            ]

data RefundByPayoutReq = RefundByPayoutReq
  { serviceName :: ServiceNames,
    refundAmountDeduction :: HighPrecMoney,
    payerVpa :: Maybe Text,
    refundAmountSegregation :: Maybe Text,
    driverFeeType :: DDF.FeeType
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

mkPayoutLockKeyByDriverAndService :: Id SP.Person -> ServiceNames -> Text
mkPayoutLockKeyByDriverAndService person serviceName = "POUT:REF:DRIVER:ID:" <> person.getId <> ":SN:" <> show serviceName

refundByPayoutDriverFee :: (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> RefundByPayoutReq -> Flow APISuccess
refundByPayoutDriverFee (personId, _, opCityId) refundByPayoutReq = do
  let serviceName = refundByPayoutReq.serviceName
  when (refundByPayoutReq.refundAmountDeduction < 0.0) $ throwError (InternalError "Repair charge is less than 0")
  Redis.whenWithLockRedis (mkPayoutLockKeyByDriverAndService personId serviceName) 60 $ do
    let driverFeeType = refundByPayoutReq.driverFeeType
        refundAmountDeduction = refundByPayoutReq.refundAmountDeduction
    (_, mDriverPlan) <- DAPlan.getSubcriptionStatusWithPlan serviceName personId
    driverInfo <- QDriverInformation.findById personId >>= fromMaybeM DriverInfoNotFound
    ------------ todo :-  put check for access post rbac implemtation --------------
    let mbVpa = refundByPayoutReq.payerVpa <|> driverInfo.payoutVpa <|> (mDriverPlan >>= (.payerVpa))
    person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
    (payoutServiceFlow, payoutServiceName, mbPersonBankAccount) <- Payout.getCreatePayoutServiceFlow (Payout.SubscriptionConfigOption serviceName) DEMSC.PayoutService person.clientSdkVersion opCityId person.id
    let payoutVpaValid = case payoutServiceFlow of
          IPayout.JuspayFlow -> isJust mbVpa
          IPayout.StripeFlow -> True
          IPayout.BulkFlow -> isJust mbPersonBankAccount
    unless payoutVpaValid $ throwError (InternalError $ "payer vpa not present for " <> personId.getId)
    when payoutVpaValid $ do
      pendingDriverFees <- runInReplica $ QDF.findAllFeeByTypeServiceStatusAndDriver serviceName personId [DDF.RECURRING_EXECUTION_INVOICE] [DDF.PAYMENT_PENDING]
      unless (null pendingDriverFees) $ throwError (InternalError "some driver fee currently in auto pay execution")
      driverFees <- runInReplica $ QDF.findAllFeeByTypeServiceStatusAndDriver serviceName personId [driverFeeType] [DDF.CLEARED, DDF.REFUND_FAILED, DDF.COLLECTED_CASH]
      dueDriverFees <- QDF.findAllByStatusAndDriverIdWithServiceName personId [DDF.PAYMENT_OVERDUE] Nothing serviceName
      let totalSecurityDeposit = sum $ map mapToAmount driverFees
          dueDriverFeesAmount = sum $ map mapToAmount dueDriverFees
          refundAmount = totalSecurityDeposit - dueDriverFeesAmount - refundAmountDeduction
      when (refundAmount < 0.0) $ throwError (InternalError "refund amount is less than 0")
      let driverFeeSorted = sortOn (.platformFee.fee) driverFees
      uid <- generateGUID
      now <- getCurrentTime
      let ((driverFeeToPayout, driverFeeToSettle), _) = driverFeeWithRefundData driverFeeSorted refundAmount uid now
      phoneNo <- mapM decrypt person.mobileNumber
      merchantOperatingCity <- CQMOC.findById (cast opCityId) >>= fromMaybeM (MerchantOperatingCityNotFound opCityId.getId)
      let payoutCurrency = maybe merchantOperatingCity.currency (.currency) (listToMaybe driverFeeToPayout)
          createPayoutOrderReq = mkPayoutReq driverFeeToPayout person mbVpa uid phoneNo payoutCurrency payoutServiceFlow
          entityName = DPayment.DRIVER_FEE
          createPayoutOrderCall = Payout.createPayoutOrder payoutServiceName opCityId person.id mbPersonBankAccount
      logDebug $ "calling create payoutOrder with driverId: " <> personId.getId <> " | amount: " <> show createPayoutOrderReq.amount <> " | orderId: " <> show uid
      when (createPayoutOrderReq.amount < 0.0) $ throwError (InternalError "refund amount is less than 0")
      (_, mbPayoutOrder) <- do
        if createPayoutOrderReq.amount > 0.0
          then DPayment.createPayoutService (cast person.merchantId) (Just $ cast person.merchantOperatingCityId) (cast personId) (Just $ map ((.getId) . (.id)) driverFeeToPayout) (Just entityName) (show merchantOperatingCity.city) createPayoutOrderReq createPayoutOrderCall Nothing afterPayoutOrderCreated
          else pure (Nothing, Nothing)
      whenJust mbPayoutOrder $ \payoutOrder -> do
        let refundAmountSegregation = fromMaybe "NA" refundByPayoutReq.refundAmountSegregation
        ET.trackRefundSegregation payoutOrder refundAmountSegregation (show serviceName)
      when (createPayoutOrderReq.amount >= 0.0) $ do
        forM_ driverFeeToPayout $ \refundFee -> do
          let refundData =
                DDF.RefundInfo
                  { refundedBy = refundFee.refundedBy,
                    refundEntityId = refundFee.refundEntityId,
                    refundedAt = refundFee.refundedAt,
                    status = Just refundFee.status,
                    refundedAmount = refundFee.refundedAmount
                  }
          QDF.updateRefundData refundFee.id refundData
        forM_ driverFeeToSettle $ \settleFee -> do
          QDF.updateStatus settleFee.status settleFee.id =<< getCurrentTime
        when (createPayoutOrderReq.amount == 0.0) $ SLDriverFee.adjustDues dueDriverFees
  return Success
  where
    mapToAmount = \dueDfee -> SLDriverFee.roundToHalf dueDfee.currency (dueDfee.govtCharges + dueDfee.platformFee.fee + dueDfee.platformFee.cgst + dueDfee.platformFee.sgst)
    driverFeeWithRefundData driverFeeSorted refundAmount uid refundInitiatedAt =
      foldl'
        ( \acc dfee@DDF.DriverFee {serviceName = planServiceName, ..} -> do
            let amount = mapToAmount dfee
            let driverFeesToAccumulate = fst acc
            if snd acc > 0.0
              then do
                let dfee' =
                      DDF.DriverFee
                        { status = DDF.REFUND_PENDING,
                          refundedBy = Just DDF.PAYOUT,
                          refundEntityId = Just uid,
                          refundedAmount = Just $ min (snd acc) amount,
                          refundedAt = Just refundInitiatedAt,
                          serviceName = planServiceName,
                          ..
                        }
                ((dfee' : fst driverFeesToAccumulate, snd driverFeesToAccumulate), snd acc - fromMaybe 0.0 dfee'.refundedAmount)
              else do
                let dfee' = DDF.DriverFee {status = DDF.SETTLED, serviceName = planServiceName, ..}
                ((fst driverFeesToAccumulate, dfee' : snd driverFeesToAccumulate), snd acc - fromMaybe 0.0 dfee'.refundedAmount)
        )
        (([], []), refundAmount)
        driverFeeSorted
    mkPayoutReq driverFeeToPayout person vpa uid phoneNo currency payoutServiceFlow = do
      let amount = foldl (\acc dfee -> acc + fromMaybe 0.0 dfee.refundedAmount) 0.0 driverFeeToPayout
      DPayment.CreatePayoutServiceReq
        { orderId = uid,
          amount,
          currency,
          customerPhone = fromMaybe "6666666666" phoneNo, -- dummy no.
          customerEmail = fromMaybe "dummymail@gmail.com" person.email, -- dummy mail
          customerId = personId.getId,
          orderType = "FULFILL_ONLY",
          remark = "Refund for security deposit",
          customerName = person.firstName,
          customerVpa = vpa,
          transferAmount = amount, -- for now keep it the same
          payoutServiceFlow,
          batchId = Nothing
        }

isPlanVehCategoryOrCityChanged :: Id DMOC.MerchantOperatingCity -> Maybe DPlan.DriverPlan -> Maybe Vehicle -> (Bool, Bool)
isPlanVehCategoryOrCityChanged opCityId mbDPlan mbVehicle = do
  let isVehicleCategoryChanged = ((mbVehicle >>= (.category)) /= (mbDPlan >>= (.vehicleCategory))) && isJust mbDPlan
      isCityChanged = maybe False (opCityId /=) (mbDPlan <&> (.merchantOpCityId))
  (isVehicleCategoryChanged, isCityChanged)

data DriverSpecificSubscriptionData = DriverSpecificSubscriptionData
  { isOnFreeTrial :: Bool,
    planMandatoryForCategory :: Bool,
    freeTrialDaysLeft :: Int,
    mbDriverPlan :: Maybe DPlan.DriverPlan,
    autoPayStatus :: Maybe DriverInfo.DriverAutoPayStatus,
    isEnabledForCategory :: Bool,
    isSubscriptionVehicleCategoryChanged :: Bool,
    isSubscriptionCityChanged :: Bool,
    isSubscriptionEnabledAtCategoryLevel :: Bool,
    freeTrialDays :: Int,
    freeTrialRides :: Int,
    totalRidesTaken :: Maybe Int,
    subscriptionDown :: Maybe Bool,
    vehicleVariantsDisabledForSubscription :: Maybe [VehicleVariant]
  }
  deriving (Generic, Show, Eq, Ord)

getDriverSpecificSubscriptionDataWithSubsConfig ::
  ( BeamFlow m r,
    EsqDBFlow m r,
    CacheFlow m r,
    Redis.HedisFlow m r,
    HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
    HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
    Finance.HasActorInfo m r
  ) =>
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  TransporterConfig ->
  DriverInformation ->
  Maybe Vehicle ->
  Plan.ServiceNames ->
  m DriverSpecificSubscriptionData
getDriverSpecificSubscriptionDataWithSubsConfig (personId, _, opCityId) transporterConfig driverInfo mbVehicle serviceName = do
  let mbVehicleCategory = mbVehicle >>= (.category)
  subscriptionConfig <- CQSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName opCityId Nothing serviceName
  (autoPayStatus, mbDriverPlan) <- DAPlan.getSubcriptionStatusWithPlan serviceName personId
  freeTrialDaysLeft <- if isFreeTrialEnabled subscriptionConfig then getFreeTrialDaysLeft transporterConfig.freeTrialDays driverInfo else return 0
  let freeTrialDays = if isFreeTrialEnabled subscriptionConfig then transporterConfig.freeTrialDays else 0
      freeTrialRides = fromMaybe 0 $ subscriptionConfig >>= (.numberOfFreeTrialRides)
      isSubscriptionEnabledAtCategoryLevel = fromMaybe False $ subscriptionConfig <&> (.isSubscriptionEnabledAtCategoryLevel)
      (isSubscriptionVehicleCategoryChanged, isSubscriptionCityChanged) = isPlanVehCategoryOrCityChanged opCityId mbDriverPlan mbVehicle
  (isOnFreeTrial, totalRidesTaken, subscriptionDown) <- do
    case subscriptionConfig of
      Just subsConfig -> do
        (ft, numRides) <- DAPlan.isOnFreeTrial personId subsConfig freeTrialDaysLeft mbDriverPlan
        return (ft, numRides, subsConfig.subscriptionDown)
      Nothing -> return (True, Nothing, Nothing)
  let planMandatoryForCategory = maybe False (\vcList -> isJust $ DL.find (\enabledVc -> maybe False (enabledVc ==) mbVehicleCategory) vcList) (subscriptionConfig >>= (.executionEnabledForVehicleCategories))
      isEnabledForCategory = maybe False (\vcList -> isJust $ DL.find (\enabledVc -> maybe False (enabledVc ==) mbVehicleCategory) vcList) (subscriptionConfig >>= (.subscriptionEnabledForVehicleCategories))
      vehicleVariantsDisabledForSubscription = subscriptionConfig >>= (.disabledVariantsForSubscription)
  return $ DriverSpecificSubscriptionData {..}
  where
    isFreeTrialEnabled subscriptionConfig = (subscriptionConfig <&> (.isFreeTrialDaysApplicable)) == Just True

consentResponse :: (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) -> GetConsentReq -> Flow APISuccess
consentResponse (personId, _, _) req = do
  logInfo $ "Driver consent request - Driver ID: " <> personId.getId <> ", Consent: " <> show req.consent
  QPerson.updateNyClubConsent (Just req.consent) personId
  pure APISuccess.Success

-- | Returns all-time stats for a driver (for /driver/stats/alltime endpoint)
getStatsAllTime ::
  (EsqDBReplicaFlow m r, EsqDBFlow m r, EncFlow m r, CacheFlow m r) =>
  (Id SP.Person, Id DM.Merchant, Id DMOC.MerchantOperatingCity) ->
  m DCommon.DriverStatsRes
getStatsAllTime (driverId, _, merchantOpCityId) = findOnboardedDriversOrFleets driverId merchantOpCityId Nothing Nothing

-- TODO: Need to implement clickhouse aggregated query to fetch data for the given date range
findOnboardedDriversOrFleets :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Id SP.Person -> Id DMOC.MerchantOperatingCity -> Maybe Day -> Maybe Day -> m DCommon.DriverStatsRes
findOnboardedDriversOrFleets personId merchantOpCityId maybeFrom maybeTo = do
  currency <- SMerchant.getCurrencyByMerchantOpCity merchantOpCityId
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  DOnlineDuration.updateOnlineDurationDuringFetchingDailyStats personId transporterConfig
  let defaultStats =
        DCommon.DriverStatsRes
          { numDriversOnboarded = 0,
            numFleetsOnboarded = 0,
            totalRides = 0,
            totalEarnings = Money 0,
            totalDistance = Meters 0,
            bonusEarnings = Money 0,
            totalEarningsWithCurrency = PriceAPIEntity 0.0 currency,
            totalEarningsPerKm = Money 0,
            totalEarningsPerKmWithCurrency = PriceAPIEntity 0.0 currency,
            bonusEarningsWithCurrency = PriceAPIEntity 0.0 currency,
            onlineDuration = Seconds 0
          }
  let earningsWindowSize = transporterConfig.analyticsConfig.earningsWindowSize
  case (maybeFrom, maybeTo) of
    (Nothing, Nothing) -> do
      stats <- runInReplica $ QDriverStats.findByPrimaryKey personId >>= fromMaybeM (InternalError $ "Driver Stats data not found for entity " <> show personId.getId)
      let earningsExcludingTips = if fromMaybe False transporterConfig.showGrossFares then stats.totalGrossEarnings else stats.totalEarnings
          totalEarnings = earningsExcludingTips + stats.totalTipAmount
          totalEarningsPerKm = calculateEarningsPerKm stats.totalDistance earningsExcludingTips
      return $
        DCommon.DriverStatsRes
          { numDriversOnboarded = stats.numDriversOnboarded,
            numFleetsOnboarded = stats.numFleetsOnboarded,
            totalRides = stats.totalRides,
            totalEarnings = roundToIntegral totalEarnings,
            totalDistance = stats.totalDistance,
            bonusEarnings = roundToIntegral stats.bonusEarned,
            totalEarningsWithCurrency = PriceAPIEntity (roundAmountByCurrency currency totalEarnings) currency,
            totalEarningsPerKm = roundToIntegral totalEarningsPerKm,
            totalEarningsPerKmWithCurrency = PriceAPIEntity (roundAmountByCurrency currency totalEarningsPerKm) currency,
            bonusEarningsWithCurrency = PriceAPIEntity (roundAmountByCurrency currency stats.bonusEarned) currency,
            onlineDuration = stats.onlineDuration
          }
    (Just fromDate, Just toDate) | fromDate == toDate -> do
      mbStats <- runInReplica $ SQDS.findByDriverIdAndDate personId fromDate
      case mbStats of
        Nothing -> return defaultStats
        Just stats -> do
          let earningsExcludingTips = if fromMaybe False transporterConfig.showGrossFares then stats.totalGrossEarnings else stats.totalEarnings
              totalEarnings = earningsExcludingTips + stats.tipAmount
              totalEarningsPerKm = calculateEarningsPerKm stats.totalDistance earningsExcludingTips
          return $
            DCommon.DriverStatsRes
              { numDriversOnboarded = stats.numDriversOnboarded,
                numFleetsOnboarded = stats.numFleetsOnboarded,
                totalRides = stats.numRides,
                totalEarnings = roundToIntegral totalEarnings,
                totalDistance = stats.totalDistance,
                bonusEarnings = roundToIntegral stats.bonusEarnings,
                totalEarningsWithCurrency = PriceAPIEntity (roundAmountByCurrency currency totalEarnings) currency,
                totalEarningsPerKm = roundToIntegral totalEarningsPerKm,
                totalEarningsPerKmWithCurrency = PriceAPIEntity (roundAmountByCurrency currency totalEarningsPerKm) currency,
                bonusEarningsWithCurrency = PriceAPIEntity (roundAmountByCurrency currency stats.bonusEarnings) currency,
                onlineDuration = fromMaybe (Seconds 0) stats.onlineDuration
              }
    (Just fromDate, Just toDate) | fromIntegral (diffDays toDate fromDate) <= earningsWindowSize -> do
      statsList <- runInReplica $ SQDS.findAllInRangeByDriverId_ personId fromDate toDate
      if null statsList
        then return defaultStats
        else do
          let agg f = sum (map f statsList)
              aggMoney f = HighPrecMoney $ sum (map (getHighPrecMoney . f) statsList)
              aggMeters f = Meters $ sum (map (getMeters . f) statsList)
              aggMbSeconds f = Seconds $ sum (map (getSeconds . fromMaybe (Seconds 0) . f) statsList)
              earningsExcludingTips = aggMoney (\s -> if fromMaybe False transporterConfig.showGrossFares then s.totalGrossEarnings else s.totalEarnings)
              totalEarnings = earningsExcludingTips + aggMoney (.tipAmount)
              totalDistance = aggMeters (.totalDistance)
              bonusEarnings = aggMoney (.bonusEarnings)
              totalEarningsPerKm = calculateEarningsPerKm totalDistance earningsExcludingTips
          return $
            DCommon.DriverStatsRes
              { numDriversOnboarded = agg (.numDriversOnboarded),
                numFleetsOnboarded = agg (.numFleetsOnboarded),
                totalRides = agg (.numRides),
                totalEarnings = roundToIntegral totalEarnings,
                totalDistance = totalDistance,
                bonusEarnings = roundToIntegral bonusEarnings,
                totalEarningsWithCurrency = PriceAPIEntity (roundAmountByCurrency currency totalEarnings) currency,
                totalEarningsPerKm = roundToIntegral totalEarningsPerKm,
                totalEarningsPerKmWithCurrency = PriceAPIEntity (roundAmountByCurrency currency totalEarningsPerKm) currency,
                bonusEarningsWithCurrency = PriceAPIEntity (roundAmountByCurrency currency bonusEarnings) currency,
                onlineDuration = aggMbSeconds (.onlineDuration)
              }
    _ -> throwError (InvalidRequest "Invalid date range: Dates must be empty, same day, or max 7 days apart.")
  where
    calculateEarningsPerKm :: Meters -> HighPrecMoney -> HighPrecMoney
    calculateEarningsPerKm distance earnings =
      let distanceInKm = distance `div` 1000
       in if distanceInKm.getMeters == 0
            then HighPrecMoney 0.0
            else toHighPrecMoney $ roundToIntegral earnings `div` distanceInKm.getMeters
