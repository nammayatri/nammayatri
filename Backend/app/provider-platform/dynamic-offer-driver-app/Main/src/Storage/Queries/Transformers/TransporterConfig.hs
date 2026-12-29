module Storage.Queries.Transformers.TransporterConfig
  ( fallBackVersionInText,
    parseFieldM,
    parseFieldWithDefaultM,
    parseAnalyticsConfig,
    parseScheduledRideConfig,
    parseDriverWalletConfig,
    parseIncentiveUiConfig,
    parseSubscriptionConfig,
    parseTaxConfig,
    parseKnowledgeCenterSopTypesConfig,
  )
where

import qualified Data.Aeson as A
import qualified Domain.Types.Extra.TransporterConfig as Extra
import Domain.Types.TransporterConfig hiding (SubscriptionConfig (..))
import Kernel.Prelude
import Kernel.Types.Common
import Kernel.Types.Version
import Storage.Queries.Transformers.SubscriptionConfigParser (parseSubscriptionConfig)
import Tools.FieldParse as FieldParse

fallbackVersion :: Version
fallbackVersion =
  Version
    { major = 9999,
      minor = 9999,
      maintenance = 9999,
      preRelease = Nothing,
      build = Nothing
    }

fallBackVersionInText :: Text
fallBackVersionInText = versionToText fallbackVersion

$(mkFieldParserWithDefault ''AnalyticsConfig)

parseAnalyticsConfig :: (Monad m, Log m) => Text -> Maybe A.Value -> m AnalyticsConfig
parseAnalyticsConfig merchantOperatingCityId mbVal = do
  let def =
        AnalyticsConfig
          { weekStartMode = 3,
            earningsWindowSize = 7,
            financialYearStartMonth = 4,
            allowCacheDriverFlowStatus = False,
            enableFleetOperatorDashboardAnalytics = False,
            maxOnlineDurationDays = 10,
            onlineDurationCalculateFrom = Nothing,
            onlineDurationClickhouseFrom = Nothing,
            useDbForEarningAndMetrics = False,
            lowSubscriptionBalanceThreshold = 400,
            inactiveAvgLoginHoursPerDayThreshold = 6.0
          }
  parseFieldWithDefaultM "transporterConfig" "analyticsConfig" merchantOperatingCityId def parseAnalyticsConfigWithDefault mbVal

$(mkFieldParserWithDefault ''ScheduledRideConfig)

parseScheduledRideConfig :: (Monad m, Log m) => Text -> Maybe A.Value -> m ScheduledRideConfig
parseScheduledRideConfig merchantOperatingCityId mbVal = do
  let def =
        ScheduledRideConfig
          { minLeadTime = Nothing,
            maxLeadTime = Nothing,
            avgSpeedKmph = Nothing,
            maxHoldsPerDriver = 1,
            enableScheduledRideActivationChecks = Just True,
            activationCheckTripCategories = Nothing,
            driverActivationWindow = Nothing,
            scheduledRideVisibilityStages = Nothing,
            enableScheduledRidePenaltyOrReward = Nothing,
            topDriversFirstAdvanceTime = Nothing
          }
  parseFieldWithDefaultM "transporterConfig" "scheduledRideConfig" merchantOperatingCityId def parseScheduledRideConfigWithDefault mbVal

$(mkFieldParserWithDefault ''DriverWalletConfig)

parseDriverWalletConfig :: (Monad m, Log m) => Text -> Maybe A.Value -> m DriverWalletConfig
parseDriverWalletConfig merchantOperatingCityId mbVal = do
  let def =
        DriverWalletConfig
          { enableDriverWallet = False,
            driverWalletPayoutThreshold = 0,
            gstPercentage = 0.0,
            enableWalletPayout = False,
            enableWalletTopup = False,
            forceOnlineLedger = Nothing,
            maxWalletPayoutsPerDay = Nothing,
            minWalletAmountForCashRides = Nothing,
            minWalletAmountForScheduledRides = Nothing,
            fleetMinWalletBalanceToGoOnline = Nothing,
            fleetMinWalletAmountForCashRides = Nothing,
            fleetLinkedDriverWalletView = Nothing,
            minimumWalletPayoutAmount = 0,
            payoutCutOffDays = 7,
            payoutFee = Nothing,
            fetchWalletTransactionsFromClickhouse = Nothing,
            enableWalletGatedTierCheck = Nothing,
            connectAccountCharge = Nothing,
            connectAccountChargeFrequency = Nothing,
            connectAccountChargeBearer = Nothing,
            connectAccountChargeTimeOfDay = Nothing,
            connectAccountChargeDayOfWeek = Nothing,
            connectAccountChargeDayOfMonth = Nothing,
            instantPayoutExcludedRoles = Nothing,
            requireBapSettlementConfirmation = Nothing,
            showWithdrawOption = Nothing
          }
  parseFieldWithDefaultM "transporterConfig" "driverWalletConfig" merchantOperatingCityId def parseDriverWalletConfigWithDefault mbVal

$(mkFieldParserWithDefault ''IncentiveUiConfig)

-- | Defaults match the provider app's bundled incentiveConfig, so a city with no JSON keeps the current screens.
parseIncentiveUiConfig :: (Monad m, Log m) => Text -> Maybe A.Value -> m IncentiveUiConfig
parseIncentiveUiConfig merchantOperatingCityId mbVal = do
  let def =
        IncentiveUiConfig
          { incentiveRewardDisplay = Just "coins",
            incentivesFooterStaticKey = Nothing,
            incentivesHeadlineKey = Nothing,
            journeyRewardDisplay = Just "coins",
            learnMoreVideoLink = Nothing,
            mgCampaignVideoUrl = Just "https://www.youtube.com/shorts/NUTNKPzslpw",
            onlineTimeRefreshInterval = Just 30,
            progressBannerAchievedFooterKey = Just "free_rides_unlocked_points_added",
            progressBannerInProgressFooterKey = Just "more_rides_to_earn_points",
            progressBannerZeroRidesFooterKey = Just "complete_rides_and_earn_points",
            showIncentiveMilestoneBanner = Just False,
            showIncentiveOnBenefits = Just False,
            showOnlineHoursRefreshButton = Just False,
            upiPayout = Just False
          }
  parseFieldWithDefaultM "transporterConfig" "incentiveUiConfig" merchantOperatingCityId def parseIncentiveUiConfigWithDefault mbVal

$(mkFieldParserWithDefault ''TaxConfig)

parseTaxConfig :: (Monad m, Log m) => Text -> Maybe A.Value -> m TaxConfig
parseTaxConfig merchantOperatingCityId mbVal = do
  let emptyGst = GstBreakup {cgstPercentage = Nothing, sgstPercentage = Nothing, igstPercentage = Nothing}
      def =
        TaxConfig
          { taxRegime = Nothing,
            rideGst = emptyGst,
            subscriptionGst = emptyGst,
            airportEntryFeeGst = Nothing,
            airportEntryFeeTaxConfig = Nothing,
            securityDepositGst = Nothing,
            defaultTdsRate = Nothing,
            subscriptionTdsRate = Nothing,
            invalidPanTdsRate = TdsConfig {rate = 0, thresholdAmount = Nothing},
            individualLinked = Nothing,
            individualNotLinked = Nothing,
            businessTds = Nothing
          }
  -- Legacy flat-number TDS fields are tolerated by TdsConfig's hand-written
  -- FromJSON (Domain.Types.Extra.TransporterConfig), so no post-parse backfill
  -- is needed here.
  parseFieldWithDefaultM "transporterConfig" "taxConfig" merchantOperatingCityId def parseTaxConfigWithDefault mbVal

parseKnowledgeCenterSopTypesConfig :: (Monad m, Log m) => Text -> Maybe A.Value -> m Extra.KnowledgeCenterSopTypesConfig
parseKnowledgeCenterSopTypesConfig _mocId = \case
  Nothing -> pure (Extra.KnowledgeCenterSopTypesConfig [])
  Just v -> case A.fromJSON v of
    A.Success cfg -> pure cfg
    A.Error _ -> pure (Extra.KnowledgeCenterSopTypesConfig [])
