{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.RiderConfig (module Domain.Types.RiderConfig, module ReExport) where

import qualified AppAttestation.Domain.Types.AppAttestationConfig
import qualified BecknV2.FRFS.Enums
import qualified BecknV2.OnDemand.Enums
import Data.Aeson
import qualified Data.Time
import Domain.Types.Extra.RiderConfig as ReExport
import qualified Domain.Types.Extra.RiderConfig
import qualified Domain.Types.Extra.RiderPreferences
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.MultimodalPreferences
import qualified Domain.Types.RentalsIntercityCache
import qualified Domain.Types.ServiceTierType
import qualified Domain.Types.VehicleVariant
import qualified Email.Types
import qualified IssueManagement.Common
import qualified Kernel.External.MultiModal.Interface.Types
import Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import qualified Servant.Client.Core
import qualified Tools.Beam.UtilsTH

data RiderConfig = RiderConfig
  { allowMultipleOpenMeterRides :: Kernel.Prelude.Bool,
    alwaysAllowedNotificationCategories :: [Domain.Types.Extra.RiderPreferences.NotificationCategory],
    appAttestationConfig :: Kernel.Prelude.Maybe AppAttestation.Domain.Types.AppAttestationConfig.AppAttestationConfig,
    appUrl :: Kernel.Prelude.Text,
    autoFavouriteDriverOnFiveStarRating :: Kernel.Prelude.Bool,
    autoSendBookingDetailsViaWhatsapp :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    autoUnblockSafetyCenterAfterDays :: Kernel.Prelude.Int,
    avgSpeedInKmPerHr :: Kernel.Types.Common.Kilometers,
    betterDriverSearchEligibilityProbability :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    betterDriverSearchEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    betterPointLoadSuggestionsAsync :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    betterPointMaxOffRouteDistance :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    betterPointMaxWalkPctOfRide :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    betterPointMaxWalkPctOfRideAtDrop :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    betterPointMinSavingPctOfRide :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    betterPointResolvePlaceNameOnSelect :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    betterPointWalkAversion :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    betterPointWalkDistanceSource :: Kernel.Prelude.Maybe Domain.Types.RiderConfig.BetterPointWalkDistanceSource,
    blockedUntilInMins :: Kernel.Prelude.Maybe Kernel.Types.Common.Minutes,
    boardingBusPingMaxAgeSeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    boardingMatchRadiusInMeters :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    boardingMaxBookingStartDriftSeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    bookingSyncStatusCallSecondsDiffThreshold :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    boostSearchPreSelectionServiceTierConfig :: [Domain.Types.Extra.RiderConfig.VehicleServiceTierOrderConfig],
    busApproachingNotificationTiers :: Kernel.Prelude.Maybe [BecknV2.FRFS.Enums.ServiceTierType],
    busBookingAllowed :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    busFareCachingAllowed :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    busScanRouteCalculationEnabledModes :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    busTicketAllowed :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    busTierSortingConfig :: Kernel.Prelude.Maybe [Domain.Types.RiderConfig.BusTierSortingConfig],
    busTrackingConfig :: Kernel.Prelude.Maybe Domain.Types.RiderConfig.BusTrackingConfig,
    busTrackingNotificationTiers :: Kernel.Prelude.Maybe [BecknV2.FRFS.Enums.ServiceTierType],
    busTransitTypes :: Kernel.Prelude.Maybe [BecknV2.FRFS.Enums.ServiceTierType],
    busTripTtl :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    cancellationRateCalculationThreshold :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    cancellationRateThresholdDaily :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    cancellationRateThresholdMonthly :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    cancellationRateThresholdWeekly :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    cancellationRateWindow :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    corporateShuttleConfig :: Kernel.Prelude.Maybe Domain.Types.RiderConfig.CorporateShuttleConfig,
    csAlertTriggerDelay :: Kernel.Prelude.NominalDiffTime,
    cxAgentDetails :: Kernel.Prelude.Maybe [IssueManagement.Common.CxAgentDetails],
    dailyConditionCooldownTimeHours :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    dailyMinRidesForBlocking :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    dailyMinRidesForNudging :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    dailyOffenceSuspensionTimeHours :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    dashboardMediaFileUrlPattern :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    defaultOtpLessRide :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    defaultServiceTierOrderConfig :: [Domain.Types.ServiceTierType.ServiceTierType],
    distanceToNearestStopThreshold :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    distanceWeightage :: Kernel.Prelude.Int,
    domainPublicTransportDataVersion :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    domainRouteCalculationEnabledModes :: Kernel.Prelude.Maybe [Kernel.External.MultiModal.Interface.Types.GeneralVehicleType],
    driverReferredSearchReqExpiry :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    dropSchedulesPastSourceStop :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    dynamicLinkTagValidityHours :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    dynamicLogicUpdatePassword :: Kernel.Prelude.Text,
    earlyRideEndSafetyCheckThreshold :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    emailBusinessVerificationConfig :: Kernel.Prelude.Maybe Email.Types.EmailBusinessVerificationConfig,
    emailMagicLinkConfig :: Kernel.Prelude.Maybe Email.Types.EmailMagicLinkConfig,
    emailOtpConfig :: Kernel.Prelude.Maybe Email.Types.EmailOTPConfig,
    enableAcUpgrade :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enableAdjacentGeoHashPlaceNameLookup :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enableAutoJourneyRefund :: Kernel.Prelude.Bool,
    enableBetterRoutePointSuggestion :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enableBoardingProximityCheck :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enableBusFiltering :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enableCustomerCancellationRateBlocking :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enableDynamicPickupEta :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enableEditLocationWithoutRide :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enableEmergencyContactAddedMessage :: Kernel.Prelude.Bool,
    enableGoOnlinePolicyBlocker :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enableIGMIssueFlow :: Kernel.Prelude.Bool,
    enableLegalComplianceDocuments :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enableLocalPoliceSupport :: Kernel.Prelude.Bool,
    enableMetroFrfsSearch :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enableMultiModalForAllUsers :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enableOneWayStopEdits :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enablePersonCallIdentity :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enableRentalStopUpdates :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enableRewardsManagement :: Kernel.Prelude.Bool,
    enableRideEndOffers :: Kernel.Prelude.Bool,
    enableRideHailingOffers :: Kernel.Prelude.Bool,
    enableRouteCacheRead :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enableShareNumberWithDriver :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enableSubwayFrfsSearch :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enableSupportForSafety :: Kernel.Prelude.Bool,
    enableXyneSupportBot :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    excludedVehicleVariants :: Kernel.Prelude.Maybe [Domain.Types.ServiceTierType.ServiceTierType],
    exotelAppIdMapping :: Kernel.Prelude.Maybe Domain.Types.Extra.RiderConfig.ExotelMapping,
    exotelStatusCheckSchedulerDelay :: Kernel.Prelude.Int,
    externalSOSConfig :: Kernel.Prelude.Maybe Domain.Types.RiderConfig.ExternalSOSConfig,
    fareCacheInterCitySearchLocations :: Kernel.Prelude.Maybe [Domain.Types.RentalsIntercityCache.IntercitySearchLocation],
    fareCacheRentalsConfig :: Kernel.Prelude.Maybe [Domain.Types.RentalsIntercityCache.RentalsConfig],
    favouriteBusConfig :: Kernel.Prelude.Maybe Domain.Types.RiderConfig.FavouriteBusConfig,
    feedbackAlertRatingThreshold :: Kernel.Prelude.Int,
    filterWalkAndUnspecifiedTransitModes :: Kernel.Prelude.Bool,
    flowStatusCancellationInfoWindowSec :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    flowStatusFeedbackWindowSec :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    flowStatusLiveJourneyWindowSec :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    flowStatusStaleJourneyLookbackSec :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    flowStatusUnpaidJourneyWindowSec :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    frfsDriverDetailsLeadTimeSeconds :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    frfsKeepJourneyConfirmedUntilDeparture :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    frfsMetricsApiKey :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    hardLimitForSafetyJobs :: Kernel.Prelude.Int,
    incidentReportSupport :: Kernel.Prelude.Bool,
    includeVehiclesWithNoEta :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    initiateFirstMultimodalJourney :: Kernel.Prelude.Bool,
    intercitySearchLocations :: Kernel.Prelude.Maybe [Domain.Types.RentalsIntercityCache.IntercitySearchLocation],
    invoiceEmailEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    invoiceLogoUrl :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    isAvoidToll :: Kernel.Prelude.Bool,
    isDeviceIdCheckDisabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isFirstReferredRideEnabled :: Kernel.Prelude.Bool,
    ivrTriggerDelay :: Kernel.Prelude.NominalDiffTime,
    journeyOptionsSortingType :: Kernel.Prelude.Maybe Domain.Types.MultimodalPreferences.JourneyOptionsSortingType,
    kafkaTopicName :: Kernel.Prelude.Text,
    kaptureConfig :: IssueManagement.Common.KaptureConfig,
    kaptureQueue :: Kernel.Prelude.Text,
    legalPolicyNotificationBatchSize :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    localPoliceNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    makeMultiModalSearch :: Kernel.Prelude.Bool,
    manualChargeApprovalMinCustomerVersion :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    maxAllowedPublicTransportLegs :: Kernel.Prelude.Int,
    maxAlternateRouteVehicles :: Kernel.Prelude.Int,
    maxLiveVehiclesPerRoute :: Kernel.Prelude.Int,
    maxNearbyBuses :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxNumberOfLuggages :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxStopsOnOneWayRide :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxWalkDistanceForBetterPoint :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    maxWalkDistanceForBetterPointAtDrop :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    maximumWalkDistance :: Kernel.Types.Common.Meters,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    metricsBlacklistPatterns :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    metroBookingAllowed :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    metroFareCachingAllowed :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    metroTicketAllowed :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    minDistanceBetweenStops :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    minRideDistanceSavingForBetterPoint :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    minRidesToBlock :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    minRidesToShowCancellationRate :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    minTripDistanceForBetterDriverSearch :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    minimumWalkDistance :: Kernel.Types.Common.Meters,
    monthlyConditionCooldownTimeHours :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    monthlyMinRidesForBlocking :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    monthlyMinRidesForNudging :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    monthlyOffenceSuspensionTimeHours :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    multimodalTesting :: Kernel.Prelude.Bool,
    nearByDriverRingBucketCfg :: Kernel.Prelude.Maybe [Domain.Types.RiderConfig.RingBucketCfg],
    nearbyBusMaxTimeThreshold :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    nearbyBusRadiusBucketStep :: Kernel.Prelude.Maybe Kernel.Types.Common.Meters,
    nearbyBusSearchRadius :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    nearbyDriverSearchRadius :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    nearestWaypointsWaitMs :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    noOfRideRequestsConfig :: Kernel.Prelude.Int,
    nonAllowedOverrideFleetNoServiceTiers :: Kernel.Prelude.Maybe [BecknV2.FRFS.Enums.ServiceTierType],
    nyRegularExecutionTimeOffsetMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    nyRegularMasterJobNextRunOffsetSeconds :: Kernel.Prelude.NominalDiffTime,
    nyRegularMinGapSeconds :: Kernel.Types.Common.Seconds,
    nyRegularSubscriptionBatchSize :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    offerListCacheVersion :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    openMeterMaxIdleHours :: Kernel.Prelude.Int,
    parkingConfig :: Kernel.Prelude.Maybe Domain.Types.RiderConfig.ParkingConfig,
    passExpiryReminderBatchSize :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    passExpiryReminderDays :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    passExpiryReminderNextRunLocalTime :: Kernel.Prelude.Maybe Data.Time.TimeOfDay,
    passExtraConfig :: Kernel.Prelude.Maybe Domain.Types.RiderConfig.PassExtraConfig,
    passStatusUpdateBatchSize :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    payoutBatchDelay :: Kernel.Prelude.NominalDiffTime,
    payoutBatchSize :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    payoutReferralProgram :: Kernel.Prelude.Bool,
    payoutReferralStartDate :: Kernel.Prelude.UTCTime,
    payoutReferralThresholdPerDay :: Kernel.Prelude.Int,
    payoutReferralThresholdPerMonth :: Kernel.Prelude.Int,
    permissibleModes :: Kernel.Prelude.Maybe [Kernel.External.MultiModal.Interface.Types.GeneralVehicleType],
    pickupEtaRefreshIntervalSeconds :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    pickupInstructionsProximityMeters :: Kernel.Prelude.Int,
    pickupInstructionsThreshold :: Kernel.Prelude.Int,
    placeNameCacheExpiryDays :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    policeTriggerDelay :: Kernel.Prelude.NominalDiffTime,
    postRideSafetyNotificationDelay :: Kernel.Prelude.NominalDiffTime,
    ptCircuitBreakerConfig :: Kernel.Prelude.Maybe Data.Aeson.Value,
    pushConsentToBpp :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    qrTicketRestrictionEndTime :: Kernel.Prelude.Maybe Data.Time.TimeOfDay,
    qrTicketRestrictionStartTime :: Kernel.Prelude.Maybe Data.Time.TimeOfDay,
    refundBufferTTLSec :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    remindEverydayUntilPassExpiry :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    rentalsConfig :: Kernel.Prelude.Maybe [Domain.Types.RentalsIntercityCache.RentalsConfig],
    routeCacheMaxDurationDeviation :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    routeServiceabilityMaxPublicTransportLegs :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    safetyCheckEndTime :: Kernel.Types.Common.Seconds,
    safetyCheckStartTime :: Kernel.Types.Common.Seconds,
    seatBookingCleanupTtl :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    seatBookingTtl :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    sendLegalPolicyUpdateEmail :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    sensitiveWords :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    sensitiveWordsForExactMatch :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    serviceTierRelationshipCfg :: Kernel.Prelude.Maybe [Domain.Types.RiderConfig.ServiceTierRelationshipCfg],
    silentReallocationWindowSeconds :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    singleModeWalkSpeed :: Kernel.Prelude.Maybe Kernel.Prelude.Double,
    smsOtpAllowedCountryCodes :: Kernel.Prelude.Maybe [Kernel.Prelude.Text],
    sosTrackingLink :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    sourceOfServiceTier :: Domain.Types.RiderConfig.ServiceTierSource,
    specialLocationTierOrderConfig :: Kernel.Prelude.Maybe [Domain.Types.Extra.RiderConfig.SpecialLocationTierOrderConfig],
    specialVehicleNotificationConfigs :: Kernel.Prelude.Maybe [Domain.Types.RiderConfig.SpecialVehicleNotificationConfig],
    specialZoneRadius :: Kernel.Prelude.Int,
    staticCustomerIdThresholdDay :: Kernel.Prelude.Maybe Data.Time.Day,
    studentPassVerifyConfig :: Kernel.Prelude.Maybe Domain.Types.RiderConfig.StudentPassVerifyConfig,
    suburbanBookingAllowed :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    suburbanFareCachingAllowed :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    suburbanTicketAllowed :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    subwayRestrictionEndTime :: Kernel.Prelude.Maybe Data.Time.TimeOfDay,
    subwayRestrictionStartTime :: Kernel.Prelude.Maybe Data.Time.TimeOfDay,
    subwayTransitTypes :: Kernel.Prelude.Maybe [BecknV2.FRFS.Enums.ServiceTierType],
    syncSearchDispatchConfig :: Kernel.Prelude.Maybe Domain.Types.Extra.RiderConfig.SyncSearchDispatchConfig,
    thresholdCancellationPercentageToBlock :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    ticketAssetDomain :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    ticketingPermissionConfig :: Kernel.Prelude.Maybe Data.Aeson.Value,
    timeDiffFromUtc :: Kernel.Types.Common.Seconds,
    trackVehicleKeyExpiry :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    trackingShortUrlPattern :: Kernel.Prelude.Text,
    unifiedQREnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    upcomingBusThresholdSec :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    updateTicketValidityInSecondsPostSetOnboarding :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    useUserSettingsForSafetyIVR :: Kernel.Prelude.Bool,
    userServiceTierOrderConfig :: [Domain.Types.Extra.RiderConfig.VehicleServiceTierOrderConfig],
    validateSetOnboardingVehicleRequest :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    variantListForNearByReq :: Kernel.Prelude.Maybe [Domain.Types.VehicleVariant.VehicleVariant],
    videoFileSizeUpperLimit :: Kernel.Prelude.Int,
    weeklyConditionCooldownTimeHours :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    weeklyMinRidesForBlocking :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    weeklyMinRidesForNudging :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    weeklyOffenceSuspensionTimeHours :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    merchantId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Merchant.Merchant),
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Show, (Generic), (ToJSON), (FromJSON), (Eq))

data BetterPointWalkDistanceSource
  = STRAIGHT_LINE
  | MAPS
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data BusTierSortingConfig = BusTierSortingConfig {rank :: Kernel.Prelude.Int, tier :: BecknV2.FRFS.Enums.ServiceTierType} deriving (Generic, Show, ToJSON, FromJSON, ToSchema, Eq)

data BusTrackingConfig = BusTrackingConfig
  { fairScore :: Kernel.Prelude.Double,
    fairScoreDistanceInMeters :: Kernel.Prelude.Double,
    goodScore :: Kernel.Prelude.Double,
    goodScoreDistanceInMeters :: Kernel.Prelude.Double,
    maxScore :: Kernel.Prelude.Double,
    maxScoreDistanceInMeters :: Kernel.Prelude.Double,
    movementThresholdInMeters :: Kernel.Prelude.Double,
    thresholdFactor :: Kernel.Prelude.Double,
    thresholdSeconds :: Kernel.Prelude.Double
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema, Eq)

data CitizenReportLimits = CitizenReportLimits {perDay :: Kernel.Prelude.Maybe Kernel.Prelude.Int, perHour :: Kernel.Prelude.Maybe Kernel.Prelude.Int, plateCooldownSeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Int}
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema, Eq)

data CorporateShuttleConfig = CorporateShuttleConfig
  { allowNewStops :: Kernel.Prelude.Bool,
    enrolmentClosesAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    eveningSlots :: Kernel.Prelude.Maybe [Data.Time.TimeOfDay],
    finaliseBeforeSec :: Kernel.Prelude.Int,
    morningSlots :: Kernel.Prelude.Maybe [Data.Time.TimeOfDay],
    planner :: Kernel.Prelude.Maybe Domain.Types.RiderConfig.ShuttlePlannerConfig,
    requireSubscription :: Kernel.Prelude.Bool,
    sendTripPlannedViaWhatsapp :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    vehicles :: Kernel.Prelude.Maybe [Domain.Types.RiderConfig.ShuttleVehicle]
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema, Eq)

data ExternalSOSConfig = ExternalSOSConfig
  { flow :: Domain.Types.RiderConfig.ExternalSOSFlow,
    latLonRequired :: Kernel.Prelude.Bool,
    mediaRequired :: Kernel.Prelude.Bool,
    stateCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    tracePollingIntervalSeconds :: Kernel.Prelude.Maybe Kernel.Types.Common.Seconds,
    trackingLinkRequired :: Kernel.Prelude.Bool,
    triggerSource :: Domain.Types.RiderConfig.ExternalSOSTriggerSource
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema, Eq)

data ExternalSOSFlow
  = ERSS
  | GJ112
  | Trinity
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data ExternalSOSTriggerSource
  = FRONTEND
  | DASHBOARD
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data FavouriteBusConfig = FavouriteBusConfig
  { arrivalAlertGapSecs :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    arrivalAlertMinSecs :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    arrivalAlertSecs :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    cardEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    excludedServiceTiers :: Kernel.Prelude.Maybe [BecknV2.FRFS.Enums.ServiceTierType],
    highPriorityEverySecs :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    liveActivityStaleAfterSecs :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    liveEtaThresholdSecs :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxArrivalAlerts :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxFavouriteRoutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxRoutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxShardsPerRoute :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxWindowMins :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    pushConcurrency :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    routeBatchSize :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    routeLockSecs :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    scheduleEtaThresholdSecs :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    secondPushDelaySecs :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    slowTickSecs :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    stallAlertSecs :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    tickIntervalSecs :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    tickerLockSecs :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    urgentEtaSecs :: Kernel.Prelude.Maybe Kernel.Prelude.Int
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema, Eq)

data ParkingConfig = ParkingConfig
  { advanceBookingMaxDays :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    citizenReportLimits :: Kernel.Prelude.Maybe Domain.Types.RiderConfig.CitizenReportLimits,
    holdSeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    plateOcrUrl :: Kernel.Prelude.Maybe Servant.Client.Core.BaseUrl,
    stayEndReminderMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    storageFeePerDay :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    towingFee :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    violationFines :: Kernel.Prelude.Maybe Domain.Types.RiderConfig.ParkingViolationFines,
    violationNoticeDays :: Kernel.Prelude.Maybe Kernel.Prelude.Int
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema, Eq)

data ParkingViolationFines = ParkingViolationFines {clamping :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney, towing :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney}
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema, Eq)

data PassExtraConfig = PassExtraConfig {profilePhotoRefill :: Kernel.Prelude.Maybe Kernel.Prelude.Bool, profilePhotoRefillMaxSdkVersion :: Kernel.Prelude.Maybe Kernel.Prelude.Text}
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema, Eq)

data RingBucketCfg = RingBucketCfg {radiusInMeters :: Kernel.Types.Common.Meters, size :: Kernel.Prelude.Int, vehVariant :: Domain.Types.VehicleVariant.VehicleVariant}
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema, Eq)

data ServiceTierRelationshipCfg = ServiceTierRelationshipCfg {canBoardIn :: [BecknV2.FRFS.Enums.ServiceTierType], serviceTierType :: BecknV2.FRFS.Enums.ServiceTierType, vehicleType :: BecknV2.OnDemand.Enums.VehicleCategory}
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema, Eq)

data ServiceTierSource
  = NANDI
  | QUOTES
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data SharedCabCallMode
  = MASKED
  | DIRECT
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema)

data SharedCabConfig = SharedCabConfig
  { allocationWindowSec :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    arrivingSoonRadiusM :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    atStopRadiusM :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    autoEndAfterDropSec :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    boardAttemptsPer10Min :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    boardProximityM :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    callEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    callMode :: Kernel.Prelude.Maybe Domain.Types.RiderConfig.SharedCabCallMode,
    chatEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    checkInLeadSec :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    degradedTimeoutSec :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    demandStopsPerRoute :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    driverAcceptEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    enabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    fallbackAfterSec :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    findingTimeoutSec :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    interestWindowSec :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    ltsMaxAgeSec :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxAttempts :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxCabSpeedMps :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxDemandRoutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxNoShows :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxSkipsAndCancels :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    movingTimerSec :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    noLocationSpotBookingsPerVehiclePerDay :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    offRouteSec :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    offerRetryTimeoutSec :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    offerTimeoutSec :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    onTheWayM :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    pickEnabled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    riderSkipTtlSec :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    skipCancelCountTtlSec :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    skipMinEtaSec :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    standTimerSec :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    tickSec :: Kernel.Prelude.Maybe Kernel.Prelude.Int
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema, Eq)

data ShuttlePlannerConfig = ShuttlePlannerConfig
  { bufferMaxMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    bufferWarnMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    defaultPlan :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    endStopDetourSec :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    extraRidePercent :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    extraRidePercentCap :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    loneRideExtraMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxPickupShiftMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxRideMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxWalkMeters :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxWalkMetersCap :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    mergeStopsMeters :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    minRidersToRun :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    morningLeadMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    slotGapMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    stopWaitSec :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    testMode :: Kernel.Prelude.Maybe Kernel.Prelude.Bool
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema, Eq)

data ShuttleVehicle = ShuttleVehicle {count :: Kernel.Prelude.Maybe Kernel.Prelude.Int, minRiders :: Kernel.Prelude.Int, seats :: Kernel.Prelude.Int, serviceTier :: Domain.Types.ServiceTierType.ServiceTierType}
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema, Eq)

data SpecialVehicleNotificationConfig = SpecialVehicleNotificationConfig {notificationMessage :: Kernel.Prelude.Text, notificationTitle :: Kernel.Prelude.Text, vehicleNo :: Kernel.Prelude.Text}
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema, Eq)

data StudentPassVerifyConfig = StudentPassVerifyConfig {distanceThresholdMeters :: Kernel.Types.Common.Meters, minMatchingStops :: Kernel.Prelude.Int, validityDurationDays :: Kernel.Prelude.Int}
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema, Eq)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList (''BetterPointWalkDistanceSource))

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList (''ExternalSOSFlow))

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList (''ExternalSOSTriggerSource))

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList (''ServiceTierSource))

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList (''SharedCabCallMode))
