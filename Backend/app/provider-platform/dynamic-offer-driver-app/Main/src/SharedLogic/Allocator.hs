{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE StandaloneKindSignatures #-}

module SharedLogic.Allocator where

import Control.Applicative ((<|>))
import qualified Dashboard.Common as Common
import qualified DashboardAlert.Domain.Types.DashboardAlert as DAR
import Data.Aeson (object, withObject, (.!=), (.:), (.:?), (.=))
import qualified Data.Map as M
import Data.Singletons.TH
import qualified Domain.Action.WebhookHandler as AWebhook
import qualified Domain.Types.Booking as DB
import qualified Domain.Types.Common as DCommon
import qualified Domain.Types.DailyStats as DS
import qualified Domain.Types.FarePolicy as DFP
import qualified "beckn-spec" Domain.Types.Invoice as BeckInvoice
import qualified Domain.Types.Merchant as DM
import Domain.Types.MerchantMessage
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.MerchantServiceConfig (ServiceName)
import qualified Domain.Types.Message as DMessage
import Domain.Types.Overlay
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Plan as Plan
import qualified Domain.Types.PolicyAndComplianceDocument as DPCD
import qualified Domain.Types.Reminder as DR
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.Ride as SRide
import qualified Domain.Types.RideRelatedNotificationConfig as DRN
import qualified Domain.Types.ScheduledPayout as DSPayout
import qualified Domain.Types.SearchTry as DST
import qualified Domain.Types.SubscriptionPurchase as DSP
import qualified Domain.Types.TDSDistributionBatch as DTDB
import qualified Domain.Types.VehicleCategory as DVC
import qualified IssueManagement.Domain.Types.MediaFile as DMF
import Kernel.External.Maps (LatLong)
import Kernel.External.Settlement.Types (SettlementService)
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney, Meters, Seconds)
import Kernel.Types.Id
import Kernel.Utils.Dhall (FromDhall)
import qualified Lib.Finance.Reconciliation.Job
import qualified Lib.Finance.Reconciliation.Types
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PayoutRequest as DPR
import qualified Lib.Payment.Payout.StatusCheck as PSC
import Lib.Scheduler
import qualified Lib.Yudhishthira.Types as LYT
import qualified Tools.Notifications as Notify

data AllocatorJobType
  = SendSearchRequestToDriver
  | SendScheduledSearchRequestToDriver
  | SendScheduledSearchRequestToTopDrivers
  | UnblockDriver
  | UnblockAirportDriver
  | UnblockSoftBlockedDriver
  | SoftBlockNotifyDriver
  | SupplyDemand
  | CongestionCharge
  | SendPDNNotificationToDriver
  | MandateExecution
  | CalculateDriverFees
  | OrderAndNotificationStatusUpdate
  | RetryAutopayCollection
  | SendOverlay
  | BadDebtCalculation
  | SendManualPaymentLink
  | RetryDocumentVerification
  | ScheduledRideNotificationsToDriver
  | ScheduleTagActionNotification
  | DriverReferralPayout
  | CoinAutoWithdraw
  | ScheduledRideAssignedOnUpdate
  | CheckDriverPickupProgress
  | CheckBetterDriverSearchProximity
  | CheckExotelCallStatusAndNotifyBAP
  | Daily
  | Weekly
  | Monthly
  | Quarterly
  | DailyUpdateTag
  | WeeklyUpdateTag
  | MonthlyUpdateTag
  | QuarterlyUpdateTag
  | FleetAlert
  | SendWebhookToExternal
  | ScheduledFCMS
  | CheckDashCamInstallationStatus
  | MediaFileDocumentComplete
  | SendFeedbackPN
  | SpecialZonePayout
  | ProcessReminder
  | ExpireSubscriptionPurchase
  | Reconciliation
  | ReconciliationScheduler
  | ReconciliationSweep
  | ScheduledBatchPayout
  | PayoutStatusCheck
  | BulkPayoutStatusCheck
  | WalletPayoutRetry
  | SettlementReportIngestion
  | PgSettlementIngestion
  | CheckPickupZoneArrival
  | TriggerSpecialZoneNotify
  | ScheduledTDSDistribution
  | IffcoTokioInsurance
  | AggregatedCommissionInvoiceCreation
  | SAPSubscriptionPurchaseDispatch
  | SAPPGSettlementDispatch
  | SAPRideRevenueDispatch
  | ConnectAccountChargeDeduction
  | BulkUserCohortMappingUpload
  | FleetAnalyticsRedisRecon
  | FleetEngineRetry
  | DeleteUnreferencedFarePolicies
  | GenerateInvoicePdf
  | SendLegalPolicyNotification
  | MigratePendingDuesToWallet
  | ProcessEndRideFinance
  | WalletIntegrityCheck
  | ChargeWalletPenalty
  | JudgeBehaviour
  | CancelUnassignedScheduledBooking
  | CompleteStaleNudgeRide
  | ApplyPreferencePolicy
  | BulkSetDriverActivity
  deriving (Generic, FromDhall, Eq, Ord, Show, Read, FromJSON, ToJSON)

-- | Environment constraints required to enqueue any SchedulerJob via 'createJobIn'.
-- Use this in signatures of functions that (transitively) call createJobIn — saves
-- listing 5 HasField constraints at each call site. Named 'SchedulerJobFlow' to avoid
-- clash with 'Kernel.External.Types.SchedulerFlow'.
type SchedulerJobFlow r =
  ( HasField "maxShards" r Int,
    HasField "schedulerSetName" r Text,
    HasField "schedulerType" r SchedulerType,
    HasField "jobInfoMap" r (M.Map Text Bool),
    HasField "blackListedJobs" r [Text]
  )

genSingletons [''AllocatorJobType]
showSingInstance ''AllocatorJobType

instance JobProcessor AllocatorJobType where
  type MerchantType AllocatorJobType = DM.Merchant
  type MerchantOperatingCityType AllocatorJobType = DMOC.MerchantOperatingCity
  restoreAnyJobInfo :: Sing (e :: AllocatorJobType) -> Text -> Maybe (AnyJobInfo AllocatorJobType)
  restoreAnyJobInfo SSendSearchRequestToDriver jobData = AnyJobInfo <$> restoreJobInfo SSendSearchRequestToDriver jobData
  restoreAnyJobInfo SSendScheduledSearchRequestToDriver jobData = AnyJobInfo <$> restoreJobInfo SSendScheduledSearchRequestToDriver jobData
  restoreAnyJobInfo SSendScheduledSearchRequestToTopDrivers jobData = AnyJobInfo <$> restoreJobInfo SSendScheduledSearchRequestToTopDrivers jobData
  restoreAnyJobInfo SUnblockDriver jobData = AnyJobInfo <$> restoreJobInfo SUnblockDriver jobData
  restoreAnyJobInfo SUnblockAirportDriver jobData = AnyJobInfo <$> restoreJobInfo SUnblockAirportDriver jobData
  restoreAnyJobInfo SUnblockSoftBlockedDriver jobData = AnyJobInfo <$> restoreJobInfo SUnblockSoftBlockedDriver jobData
  restoreAnyJobInfo SSoftBlockNotifyDriver jobData = AnyJobInfo <$> restoreJobInfo SSoftBlockNotifyDriver jobData
  restoreAnyJobInfo SSupplyDemand jobData = AnyJobInfo <$> restoreJobInfo SSupplyDemand jobData
  restoreAnyJobInfo SCongestionCharge jobData = AnyJobInfo <$> restoreJobInfo SCongestionCharge jobData
  restoreAnyJobInfo SSendPDNNotificationToDriver jobData = AnyJobInfo <$> restoreJobInfo SSendPDNNotificationToDriver jobData
  restoreAnyJobInfo SMandateExecution jobData = AnyJobInfo <$> restoreJobInfo SMandateExecution jobData
  restoreAnyJobInfo SCalculateDriverFees jobData = AnyJobInfo <$> restoreJobInfo SCalculateDriverFees jobData
  restoreAnyJobInfo SOrderAndNotificationStatusUpdate jobData = AnyJobInfo <$> restoreJobInfo SOrderAndNotificationStatusUpdate jobData
  restoreAnyJobInfo SRetryAutopayCollection jobData = AnyJobInfo <$> restoreJobInfo SRetryAutopayCollection jobData
  restoreAnyJobInfo SSendOverlay jobData = AnyJobInfo <$> restoreJobInfo SSendOverlay jobData
  restoreAnyJobInfo SBadDebtCalculation jobData = AnyJobInfo <$> restoreJobInfo SBadDebtCalculation jobData
  restoreAnyJobInfo SSendManualPaymentLink jobData = AnyJobInfo <$> restoreJobInfo SSendManualPaymentLink jobData
  restoreAnyJobInfo SRetryDocumentVerification jobData = AnyJobInfo <$> restoreJobInfo SRetryDocumentVerification jobData
  restoreAnyJobInfo SScheduledRideNotificationsToDriver jobData = AnyJobInfo <$> restoreJobInfo SScheduledRideNotificationsToDriver jobData
  restoreAnyJobInfo SScheduleTagActionNotification jobData = AnyJobInfo <$> restoreJobInfo SScheduleTagActionNotification jobData
  restoreAnyJobInfo SDriverReferralPayout jobData = AnyJobInfo <$> restoreJobInfo SDriverReferralPayout jobData
  restoreAnyJobInfo SCoinAutoWithdraw jobData = AnyJobInfo <$> restoreJobInfo SCoinAutoWithdraw jobData
  restoreAnyJobInfo SScheduledRideAssignedOnUpdate jobData = AnyJobInfo <$> restoreJobInfo SScheduledRideAssignedOnUpdate jobData
  restoreAnyJobInfo SCheckDriverPickupProgress jobData = AnyJobInfo <$> restoreJobInfo SCheckDriverPickupProgress jobData
  restoreAnyJobInfo SCheckBetterDriverSearchProximity jobData = AnyJobInfo <$> restoreJobInfo SCheckBetterDriverSearchProximity jobData
  restoreAnyJobInfo SCheckExotelCallStatusAndNotifyBAP jobData = AnyJobInfo <$> restoreJobInfo SCheckExotelCallStatusAndNotifyBAP jobData
  restoreAnyJobInfo SDaily jobData = AnyJobInfo <$> restoreJobInfo SDaily jobData
  restoreAnyJobInfo SWeekly jobData = AnyJobInfo <$> restoreJobInfo SWeekly jobData
  restoreAnyJobInfo SMonthly jobData = AnyJobInfo <$> restoreJobInfo SMonthly jobData
  restoreAnyJobInfo SQuarterly jobData = AnyJobInfo <$> restoreJobInfo SQuarterly jobData
  restoreAnyJobInfo SDailyUpdateTag jobData = AnyJobInfo <$> restoreJobInfo SDailyUpdateTag jobData
  restoreAnyJobInfo SWeeklyUpdateTag jobData = AnyJobInfo <$> restoreJobInfo SWeeklyUpdateTag jobData
  restoreAnyJobInfo SMonthlyUpdateTag jobData = AnyJobInfo <$> restoreJobInfo SMonthlyUpdateTag jobData
  restoreAnyJobInfo SQuarterlyUpdateTag jobData = AnyJobInfo <$> restoreJobInfo SQuarterlyUpdateTag jobData
  restoreAnyJobInfo SFleetAlert jobData = AnyJobInfo <$> restoreJobInfo SFleetAlert jobData
  restoreAnyJobInfo SSendWebhookToExternal jobData = AnyJobInfo <$> restoreJobInfo SSendWebhookToExternal jobData
  restoreAnyJobInfo SScheduledFCMS jobData = AnyJobInfo <$> restoreJobInfo SScheduledFCMS jobData
  restoreAnyJobInfo SCheckDashCamInstallationStatus jobData = AnyJobInfo <$> restoreJobInfo SCheckDashCamInstallationStatus jobData
  restoreAnyJobInfo SMediaFileDocumentComplete jobData = AnyJobInfo <$> restoreJobInfo SMediaFileDocumentComplete jobData
  restoreAnyJobInfo SSendFeedbackPN jobData = AnyJobInfo <$> restoreJobInfo SSendFeedbackPN jobData
  restoreAnyJobInfo SSpecialZonePayout jobData = AnyJobInfo <$> restoreJobInfo SSpecialZonePayout jobData
  restoreAnyJobInfo SProcessReminder jobData = AnyJobInfo <$> restoreJobInfo SProcessReminder jobData
  restoreAnyJobInfo SExpireSubscriptionPurchase jobData = AnyJobInfo <$> restoreJobInfo SExpireSubscriptionPurchase jobData
  restoreAnyJobInfo SReconciliation jobData = AnyJobInfo <$> restoreJobInfo SReconciliation jobData
  restoreAnyJobInfo SReconciliationScheduler jobData = AnyJobInfo <$> restoreJobInfo SReconciliationScheduler jobData
  restoreAnyJobInfo SReconciliationSweep jobData = AnyJobInfo <$> restoreJobInfo SReconciliationSweep jobData
  restoreAnyJobInfo SScheduledBatchPayout jobData = AnyJobInfo <$> restoreJobInfo SScheduledBatchPayout jobData
  restoreAnyJobInfo SPayoutStatusCheck jobData = AnyJobInfo <$> restoreJobInfo SPayoutStatusCheck jobData
  restoreAnyJobInfo SBulkPayoutStatusCheck jobData = AnyJobInfo <$> restoreJobInfo SBulkPayoutStatusCheck jobData
  restoreAnyJobInfo SWalletPayoutRetry jobData = AnyJobInfo <$> restoreJobInfo SWalletPayoutRetry jobData
  restoreAnyJobInfo SSettlementReportIngestion jobData = AnyJobInfo <$> restoreJobInfo SSettlementReportIngestion jobData
  restoreAnyJobInfo SPgSettlementIngestion jobData = AnyJobInfo <$> restoreJobInfo SPgSettlementIngestion jobData
  restoreAnyJobInfo SCheckPickupZoneArrival jobData = AnyJobInfo <$> restoreJobInfo SCheckPickupZoneArrival jobData
  restoreAnyJobInfo STriggerSpecialZoneNotify jobData = AnyJobInfo <$> restoreJobInfo STriggerSpecialZoneNotify jobData
  restoreAnyJobInfo SScheduledTDSDistribution jobData = AnyJobInfo <$> restoreJobInfo SScheduledTDSDistribution jobData
  restoreAnyJobInfo SIffcoTokioInsurance jobData = AnyJobInfo <$> restoreJobInfo SIffcoTokioInsurance jobData
  restoreAnyJobInfo SAggregatedCommissionInvoiceCreation jobData = AnyJobInfo <$> restoreJobInfo SAggregatedCommissionInvoiceCreation jobData
  restoreAnyJobInfo SSAPSubscriptionPurchaseDispatch jobData = AnyJobInfo <$> restoreJobInfo SSAPSubscriptionPurchaseDispatch jobData
  restoreAnyJobInfo SSAPPGSettlementDispatch jobData = AnyJobInfo <$> restoreJobInfo SSAPPGSettlementDispatch jobData
  restoreAnyJobInfo SSAPRideRevenueDispatch jobData = AnyJobInfo <$> restoreJobInfo SSAPRideRevenueDispatch jobData
  restoreAnyJobInfo SConnectAccountChargeDeduction jobData = AnyJobInfo <$> restoreJobInfo SConnectAccountChargeDeduction jobData
  restoreAnyJobInfo SBulkUserCohortMappingUpload jobData = AnyJobInfo <$> restoreJobInfo SBulkUserCohortMappingUpload jobData
  restoreAnyJobInfo SFleetAnalyticsRedisRecon jobData = AnyJobInfo <$> restoreJobInfo SFleetAnalyticsRedisRecon jobData
  restoreAnyJobInfo SFleetEngineRetry jobData = AnyJobInfo <$> restoreJobInfo SFleetEngineRetry jobData
  restoreAnyJobInfo SDeleteUnreferencedFarePolicies jobData = AnyJobInfo <$> restoreJobInfo SDeleteUnreferencedFarePolicies jobData
  restoreAnyJobInfo SGenerateInvoicePdf jobData = AnyJobInfo <$> restoreJobInfo SGenerateInvoicePdf jobData
  restoreAnyJobInfo SSendLegalPolicyNotification jobData = AnyJobInfo <$> restoreJobInfo SSendLegalPolicyNotification jobData
  restoreAnyJobInfo SMigratePendingDuesToWallet jobData = AnyJobInfo <$> restoreJobInfo SMigratePendingDuesToWallet jobData
  restoreAnyJobInfo SProcessEndRideFinance jobData = AnyJobInfo <$> restoreJobInfo SProcessEndRideFinance jobData
  restoreAnyJobInfo SWalletIntegrityCheck jobData = AnyJobInfo <$> restoreJobInfo SWalletIntegrityCheck jobData
  restoreAnyJobInfo SChargeWalletPenalty jobData = AnyJobInfo <$> restoreJobInfo SChargeWalletPenalty jobData
  restoreAnyJobInfo SJudgeBehaviour jobData = AnyJobInfo <$> restoreJobInfo SJudgeBehaviour jobData
  restoreAnyJobInfo SCancelUnassignedScheduledBooking jobData = AnyJobInfo <$> restoreJobInfo SCancelUnassignedScheduledBooking jobData
  restoreAnyJobInfo SCompleteStaleNudgeRide jobData = AnyJobInfo <$> restoreJobInfo SCompleteStaleNudgeRide jobData
  restoreAnyJobInfo SApplyPreferencePolicy jobData = AnyJobInfo <$> restoreJobInfo SApplyPreferencePolicy jobData
  restoreAnyJobInfo SBulkSetDriverActivity jobData = AnyJobInfo <$> restoreJobInfo SBulkSetDriverActivity jobData

instance JobInfoProcessor 'Daily

instance JobInfoProcessor 'Weekly

instance JobInfoProcessor 'Monthly

instance JobInfoProcessor 'Quarterly

instance JobInfoProcessor 'DailyUpdateTag

instance JobInfoProcessor 'WeeklyUpdateTag

instance JobInfoProcessor 'MonthlyUpdateTag

instance JobInfoProcessor 'QuarterlyUpdateTag

type instance JobContent 'Daily = LYT.KaalChakraJobData

type instance JobContent 'Weekly = LYT.KaalChakraJobData

type instance JobContent 'Monthly = LYT.KaalChakraJobData

type instance JobContent 'Quarterly = LYT.KaalChakraJobData

type instance JobContent 'DailyUpdateTag = LYT.UpdateKaalBasedTagsData

type instance JobContent 'WeeklyUpdateTag = LYT.UpdateKaalBasedTagsData

type instance JobContent 'MonthlyUpdateTag = LYT.UpdateKaalBasedTagsData

type instance JobContent 'QuarterlyUpdateTag = LYT.UpdateKaalBasedTagsData

data SendSearchRequestToDriverJobData = SendSearchRequestToDriverJobData
  { searchTryId :: Id DST.SearchTry,
    estimatedRideDistance :: Maybe Meters,
    -- | Generation token of the batch chain this job belongs to. A job whose epoch is behind
    -- the search try's current one has been superseded by an early batch advance and must
    -- terminate without rescheduling, so only one chain stays live. Nothing == epoch 0, which
    -- keeps jobs enqueued by older deployments valid.
    batchEpoch :: Maybe Int,
    topUpSize :: Maybe Int
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'SendSearchRequestToDriver

type instance JobContent 'SendSearchRequestToDriver = SendSearchRequestToDriverJobData

instance JobInfoProcessor 'SendScheduledSearchRequestToDriver

type instance JobContent 'SendScheduledSearchRequestToDriver = SendSearchRequestToDriverJobData

instance JobInfoProcessor 'SendScheduledSearchRequestToTopDrivers

type instance JobContent 'SendScheduledSearchRequestToTopDrivers = SendSearchRequestToDriverJobData

newtype UnblockDriverRequestJobData = UnblockDriverRequestJobData
  { driverId :: Id DP.Driver
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'UnblockDriver

type instance JobContent 'UnblockDriver = UnblockDriverRequestJobData

data UnblockAirportDriverRequestJobData = UnblockAirportDriverRequestJobData
  { driverId :: Id DP.Driver,
    specialZoneId :: Maybe Text
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'UnblockAirportDriver

type instance JobContent 'UnblockAirportDriver = UnblockAirportDriverRequestJobData

data FleetAlertJobData = FleetAlertJobData
  { fleetOwnerId :: Id DP.Driver,
    entityId :: Id DAR.DashboardAlert,
    appletId :: Maybe Text
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'FleetAlert

type instance JobContent 'FleetAlert = FleetAlertJobData

data ScheduledFCMSJobData = ScheduledFCMSJobData
  { driverIds :: [Id DP.Driver],
    message :: DMessage.RawMessage
  }
  deriving (Generic, Show, FromJSON, ToJSON)

instance JobInfoProcessor 'ScheduledFCMS

type instance JobContent 'ScheduledFCMS = ScheduledFCMSJobData

newtype UnblockSoftBlockedDriverRequestJobData = UnblockSoftBlockedDriverRequestJobData
  { driverId :: Id DP.Driver
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'UnblockSoftBlockedDriver

type instance JobContent 'UnblockSoftBlockedDriver = UnblockSoftBlockedDriverRequestJobData

data SoftBlockNotifyDriverRequestJobData = SoftBlockNotifyDriverRequestJobData
  { driverId :: Id DP.Driver,
    pendingNotificationRedisKey :: Text,
    entityData :: Notify.IssueBreachEntityData
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'SoftBlockNotifyDriver

type instance JobContent 'SoftBlockNotifyDriver = SoftBlockNotifyDriverRequestJobData

data SupplyDemandRequestJobData = SupplyDemandRequestJobData
  { scheduleTimeIntervalInMin :: Int,
    supplyDemandRatioTTLInSec :: Int,
    calculationDataIntervalInMin :: Int
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'SupplyDemand

type instance JobContent 'SupplyDemand = SupplyDemandRequestJobData

data CongestionChargeCalculationRequestJobData = CongestionChargeCalculationRequestJobData
  { scheduleTimeIntervalInMin :: Int,
    congestionChargeCalculationTTLInSec :: Int,
    calculationDataIntervalInMin :: Int,
    -- damping for the multiplier feedback loop: written = 1 + (avg - 1) * factor.
    -- Nothing/1.0 keeps today's undamped behavior; < 1.0 stops a spike from
    -- self-reinforcing cycle over cycle (last cycle's output is this cycle's input)
    congestionAvgDampingFactor :: Maybe Double
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'CongestionCharge

type instance JobContent 'CongestionCharge = CongestionChargeCalculationRequestJobData

type instance JobContent 'SendSearchRequestToDriver = SendSearchRequestToDriverJobData

data SendPDNNotificationToDriverJobData = SendPDNNotificationToDriverJobData
  { startTime :: UTCTime,
    endTime :: UTCTime,
    merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Maybe (Id DMOC.MerchantOperatingCity),
    retryCount :: Maybe Int,
    serviceName :: Maybe Plan.ServiceNames,
    shardNum :: Maybe Int
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'SendPDNNotificationToDriver

type instance JobContent 'SendPDNNotificationToDriver = SendPDNNotificationToDriverJobData

data MandateExecutionInfo = MandateExecutionInfo
  { startTime :: UTCTime,
    endTime :: UTCTime,
    merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Maybe (Id DMOC.MerchantOperatingCity),
    serviceName :: Maybe Plan.ServiceNames,
    shardNum :: Maybe Int
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'MandateExecution

type instance JobContent 'MandateExecution = MandateExecutionInfo

data RetryAutopayCollectionJobData = RetryAutopayCollectionJobData
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Maybe (Id DMOC.MerchantOperatingCity),
    startTime :: UTCTime,
    endTime :: UTCTime,
    serviceName :: Maybe Plan.ServiceNames,
    batchSize :: Maybe Int,
    lastDriverFeeId :: Maybe Text,
    dryRun :: Bool,
    maxFeesToConvert :: Maybe Int,
    convertedSoFar :: Maybe Int,
    includeNotificationAttempting :: Bool
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'RetryAutopayCollection

type instance JobContent 'RetryAutopayCollection = RetryAutopayCollectionJobData

data CalculateDriverFeesJobData = CalculateDriverFeesJobData
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Maybe (Id DMOC.MerchantOperatingCity),
    startTime :: UTCTime,
    endTime :: UTCTime,
    serviceName :: Maybe Plan.ServiceNames,
    scheduleNotification :: Maybe Bool,
    scheduleOverlay :: Maybe Bool,
    scheduleManualPaymentLink :: Maybe Bool,
    scheduleDriverFeeCalc :: Maybe Bool,
    createChildJobs :: Maybe Bool,
    recalculateManualReview :: Maybe Bool,
    shardNum :: Maybe Int
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'CalculateDriverFees

type instance JobContent 'CalculateDriverFees = CalculateDriverFeesJobData

data RetryDocumentVerificationJobData = RetryDocumentVerificationJobData
  { requestId :: Text
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'RetryDocumentVerification

type instance JobContent 'RetryDocumentVerification = RetryDocumentVerificationJobData

data OrderAndNotificationStatusUpdateJobData = OrderAndNotificationStatusUpdateJobData
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Maybe (Id DMOC.MerchantOperatingCity)
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'OrderAndNotificationStatusUpdate

type instance JobContent 'OrderAndNotificationStatusUpdate = OrderAndNotificationStatusUpdateJobData

data SendOverlayJobData = SendOverlayJobData
  { merchantId :: Id DM.Merchant,
    overlayKey :: Text,
    udf1 :: Maybe Text,
    condition :: OverlayCondition,
    rescheduleInterval :: Maybe Seconds,
    scheduledTime :: TimeOfDay,
    freeTrialDays :: Int,
    timeDiffFromUtc :: Seconds,
    driverPaymentCycleDuration :: NominalDiffTime,
    driverPaymentCycleStartTime :: NominalDiffTime,
    driverFeeOverlaySendingTimeLimitInDays :: Int,
    overlayBatchSize :: Int,
    serviceName :: Maybe Plan.ServiceNames,
    merchantOperatingCityId :: Maybe (Id DMOC.MerchantOperatingCity),
    vehicleCategory :: Maybe DVC.VehicleCategory,
    shardNum :: Maybe Int
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'SendOverlay

type instance JobContent 'SendOverlay = SendOverlayJobData

data BadDebtCalculationJobData = BadDebtCalculationJobData
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'BadDebtCalculation

type instance JobContent 'BadDebtCalculation = BadDebtCalculationJobData

data SendManualPaymentLinkJobData = SendManualPaymentLinkJobData
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    serviceName :: Plan.ServiceNames,
    startTime :: UTCTime,
    endTime :: UTCTime,
    channel :: MediaChannel,
    shardNum :: Maybe Int
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'SendManualPaymentLink

type instance JobContent 'SendManualPaymentLink = SendManualPaymentLinkJobData

data ScheduledRideNotificationsToDriverJobData = ScheduledRideNotificationsToDriverJobData
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    timeDiffEvent :: DRN.TimeDiffEvent,
    bookingStatus :: DB.BookingStatus,
    notificationType :: DRN.NotificationType,
    notificationKey :: Text,
    onlyIfOffline :: Bool,
    bookingId :: Id DB.Booking,
    driverId :: Id DP.Person,
    repeatInterval :: Maybe Seconds
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'ScheduledRideNotificationsToDriver

type instance JobContent 'ScheduledRideNotificationsToDriver = ScheduledRideNotificationsToDriverJobData

data ScheduleTagActionNotificationJobData = ScheduleTagActionNotificationJobData
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    notificationType :: DRN.NotificationType,
    notificationKey :: Text,
    driverId :: Id DP.Person
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'ScheduleTagActionNotification

type instance JobContent 'ScheduleTagActionNotification = ScheduleTagActionNotificationJobData

data CoinAutoWithdrawJobData = CoinAutoWithdrawJobData
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    toScheduleNext :: Bool,
    lastDriverId :: Maybe Text
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'CoinAutoWithdraw

type instance JobContent 'CoinAutoWithdraw = CoinAutoWithdrawJobData

data DriverReferralPayoutJobData = DriverReferralPayoutJobData
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    toScheduleNextPayout :: Bool,
    statusForRetry :: DS.PayoutStatus,
    schedulePayoutForDay :: Maybe Integer
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'DriverReferralPayout

type instance JobContent 'DriverReferralPayout = DriverReferralPayoutJobData

data ScheduledRideAssignedOnUpdateJobData = ScheduledRideAssignedOnUpdateJobData
  { bookingId :: Id DB.Booking,
    rideId :: Id SRide.Ride,
    driverId :: Id DP.Person
  }
  deriving (Generic, FromJSON, ToJSON)

instance JobInfoProcessor 'ScheduledRideAssignedOnUpdate

type instance JobContent 'ScheduledRideAssignedOnUpdate = ScheduledRideAssignedOnUpdateJobData

data CheckDriverPickupProgressJobData = CheckDriverPickupProgressJobData
  { bookingId :: Id DB.Booking,
    rideId :: Id SRide.Ride,
    driverId :: Id DP.Person
  }
  deriving (Generic, FromJSON, ToJSON)

instance JobInfoProcessor 'CheckDriverPickupProgress

type instance JobContent 'CheckDriverPickupProgress = CheckDriverPickupProgressJobData

-- | Ticks while a stand-by better-driver search is active for this booking.
data CheckBetterDriverSearchProximityJobData = CheckBetterDriverSearchProximityJobData
  { searchTryId :: Id DST.SearchTry,
    bookingId :: Id DB.Booking,
    rideId :: Id SRide.Ride,
    driverId :: Id DP.Person,
    merchantId :: Id DM.Merchant
  }
  deriving (Generic, FromJSON, ToJSON)

instance JobInfoProcessor 'CheckBetterDriverSearchProximity

type instance JobContent 'CheckBetterDriverSearchProximity = CheckBetterDriverSearchProximityJobData

data CheckExotelCallStatusAndNotifyBAPJobData = CheckExotelCallStatusAndNotifyBAPJobData
  { rideId :: Id DRide.Ride,
    merchantOperatingCityId :: Maybe (Id DMOC.MerchantOperatingCity)
  }
  deriving (Generic, FromJSON, ToJSON)

instance JobInfoProcessor 'CheckExotelCallStatusAndNotifyBAP

type instance JobContent 'CheckExotelCallStatusAndNotifyBAP = CheckExotelCallStatusAndNotifyBAPJobData

data SendWebhookToExternalJobData = SendWebhookToExternalJobData
  { webhookData :: AWebhook.WebhookJobInfo
  }
  deriving (Generic, FromJSON, ToJSON, Show)

instance JobInfoProcessor 'SendWebhookToExternal

type instance JobContent 'SendWebhookToExternal = SendWebhookToExternalJobData

data FleetEngineRetryOperation
  = FEOpCompleteTrip
  | FEOpCancelTrip
  | FEOpCreateTrip
  | FEOpDriverArrived
  | FEOpRideStarted
  | FEOpDropoffChanged
  | FEOpPickupChanged
  | FEOpStopsChanged
  | FEOpStopArrived
  | FEOpStopDeparted
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

data FleetEngineRetryJobData = FleetEngineRetryJobData
  { merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    operation :: FleetEngineRetryOperation,
    rideId :: Id SRide.Ride,
    mbLatLong :: Maybe LatLong,
    mbStops :: Maybe [LatLong],
    mbStopIndex :: Maybe Int,
    attemptCount :: Maybe Int
  }
  deriving (Generic, Show, FromJSON, ToJSON)

instance JobInfoProcessor 'FleetEngineRetry

type instance JobContent 'FleetEngineRetry = FleetEngineRetryJobData

data CheckDashCamInstallationStatusJobData = CheckDashCamInstallationStatusJobData
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'CheckDashCamInstallationStatus

type instance JobContent 'CheckDashCamInstallationStatus = CheckDashCamInstallationStatusJobData

newtype MediaFileDocumentCompleteJobData = MediaFileDocumentCompleteJobData
  { mediaFileId :: Id DMF.MediaFile
  }
  deriving (Generic, Show, Eq, ToJSON)

instance FromJSON MediaFileDocumentCompleteJobData where
  parseJSON = withObject "MediaFileDocumentCompleteJobData" $ \o ->
    MediaFileDocumentCompleteJobData
      <$> (o .: "mediaFileId" <|> o .: "mediaFileDocumentId")

instance JobInfoProcessor 'MediaFileDocumentComplete

type instance JobContent 'MediaFileDocumentComplete = MediaFileDocumentCompleteJobData

data SendFeedbackPNJobData = SendFeedbackPNJobData
  { driverId :: Id DP.Person,
    badgeKey :: Maybe Text,
    rating :: Int
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'SendFeedbackPN

type instance JobContent 'SendFeedbackPN = SendFeedbackPNJobData

data SpecialZonePayoutJobData = SpecialZonePayoutJobData
  { payoutRequestId :: Maybe (Id DPR.PayoutRequest),
    scheduledPayoutId :: Maybe (Id DSPayout.ScheduledPayout)
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'SpecialZonePayout

type instance JobContent 'SpecialZonePayout = SpecialZonePayoutJobData

data ProcessReminderJobData = ProcessReminderJobData
  { reminderId :: Id DR.Reminder,
    merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'ProcessReminder

type instance JobContent 'ProcessReminder = ProcessReminderJobData

newtype ExpireSubscriptionPurchaseJobData = ExpireSubscriptionPurchaseJobData
  { subscriptionPurchaseId :: Id DSP.SubscriptionPurchase
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'ExpireSubscriptionPurchase

type instance JobContent 'ExpireSubscriptionPurchase = ExpireSubscriptionPurchaseJobData

-- Reconciliation is driven by the finance-kernel framework in
-- Lib.Finance.Reconciliation. Job payload is the framework's own
-- RecipeJobInput — Text-typed merchant / opCity fields, the spec, the
-- date range, and the chunk-resume marker. The framework runner reads
-- these directly; app-side glue only translates the run outcome into
-- an ExecutionResult + enqueue-next call.
instance JobInfoProcessor 'Reconciliation

type instance JobContent 'Reconciliation = Lib.Finance.Reconciliation.Job.RecipeJobInput

-- | Per-chunk auto-schedule wrapper for a single recon spec. When this
-- fires it enqueues one 'Reconciliation' job for the latest closed chunk
-- (see 'ReconciliationScheduler' for the boundary math) and re-enqueues
-- itself one chunk duration later. Cadence and buffer come from the
-- recipe itself via 'reconciliationRegistry', so no timing fields live on
-- the job payload.
data ReconciliationSchedulerJobData = ReconciliationSchedulerJobData
  { spec :: Lib.Finance.Reconciliation.Types.ReconciliationSpec,
    scope :: Lib.Finance.Reconciliation.Types.MerchantScope
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

-- | The B2 sweep. Single-tier: this job both runs one sweep pass over
-- the OPEN pool for (spec, scope) and re-enqueues itself at the
-- recipe's 'sweepInterval'. No separate scheduler wrapper because a
-- failed sweep pass just gets retried on the next enqueue — nothing to
-- protect the way the chunk-side chain needed protecting.
data ReconciliationSweepJobData = ReconciliationSweepJobData
  { spec :: Lib.Finance.Reconciliation.Types.ReconciliationSpec,
    scope :: Lib.Finance.Reconciliation.Types.MerchantScope
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'ReconciliationScheduler

type instance JobContent 'ReconciliationScheduler = ReconciliationSchedulerJobData

instance JobInfoProcessor 'ReconciliationSweep

type instance JobContent 'ReconciliationSweep = ReconciliationSweepJobData

data ScheduledBatchPayoutJobData = ScheduledBatchPayoutJobData
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    payoutCategory :: DPayment.EntityName,
    vehicleCategory :: Maybe DVC.VehicleCategory
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'ScheduledBatchPayout

type instance JobContent 'ScheduledBatchPayout = ScheduledBatchPayoutJobData

instance JobInfoProcessor 'PayoutStatusCheck

type instance JobContent 'PayoutStatusCheck = PSC.PayoutStatusCheckJobData

-- | One city's bulk payout status-check job. The city is in the job data so 'createJobInWithCheck'
--   finds an existing job for it; what to call and when lives on the payout_batch rows.
data BulkPayoutStatusCheckJobData = BulkPayoutStatusCheckJobData
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'BulkPayoutStatusCheck

type instance JobContent 'BulkPayoutStatusCheck = BulkPayoutStatusCheckJobData

data WalletPayoutRetryJobData = WalletPayoutRetryJobData
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'WalletPayoutRetry

type instance JobContent 'WalletPayoutRetry = WalletPayoutRetryJobData

data ConnectAccountChargeDeductionJobData = ConnectAccountChargeDeductionJobData
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'ConnectAccountChargeDeduction

type instance JobContent 'ConnectAccountChargeDeduction = ConnectAccountChargeDeductionJobData

data SettlementReportIngestionJobData = SettlementReportIngestionJobData
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    juspayServiceName :: Maybe ServiceName
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'SettlementReportIngestion

type instance JobContent 'SettlementReportIngestion = SettlementReportIngestionJobData

data PgSettlementIngestionJobData = PgSettlementIngestionJobData
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    juspayServiceName :: Maybe ServiceName,
    settlementProvider :: Maybe SettlementService,
    startTime :: UTCTime,
    endTime :: UTCTime,
    scheduleNextJob :: Bool
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'PgSettlementIngestion

type instance JobContent 'PgSettlementIngestion = PgSettlementIngestionJobData

data CheckPickupZoneArrivalJobData = CheckPickupZoneArrivalJobData
  { requestId :: Text,
    driverId :: Id DP.Person,
    gateId :: Text,
    specialLocationId :: Text,
    vehicleType :: Text,
    merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'CheckPickupZoneArrival

type instance JobContent 'CheckPickupZoneArrival = CheckPickupZoneArrivalJobData

-- | Async payload for a dashboard /triggerNotify call. Carries everything
-- 'forceNotifyDriverDemand' needs so the heavy LTS-queue lookup + driver
-- filtering + FCM/GRPC fan-out runs in the allocator instead of blocking the
-- dashboard request. 'triggerRequestId' is stamped on every row this job creates
-- so the status endpoint can aggregate accept/reject/ignored/pending.
data TriggerSpecialZoneNotifyJobData = TriggerSpecialZoneNotifyJobData
  { triggerRequestId :: Text,
    gateId :: Text,
    vehicleType :: Text,
    driversToNotify :: Int, -- required-accepts target the retry loop tops up toward
    forceNotifyDriverIds :: Maybe [Text],
    isDemandHigh :: Maybe Bool,
    merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    retryIntervalSec :: Int, -- cadence between retry cycles (= gate's request-validity config)
    retryTill :: UTCTime -- absolute deadline; loop stops at the first cycle past this
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'TriggerSpecialZoneNotify

type instance JobContent 'TriggerSpecialZoneNotify = TriggerSpecialZoneNotifyJobData

data ScheduledTDSDistributionJobData = ScheduledTDSDistributionJobData
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    batchSize :: Maybe Int,
    -- | Set when started from the dashboard for one upload: send that batch's pending records, then stop.
    -- Unset: the daily sweep of legacy (non-batch) records.
    batchId :: Maybe (Id DTDB.TDSDistributionBatch)
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'ScheduledTDSDistribution

type instance JobContent 'ScheduledTDSDistribution = ScheduledTDSDistributionJobData

data IffcoTokioInsuranceJobData = IffcoTokioInsuranceJobData
  { merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    batchSize :: Int,
    offset :: Int,
    autoSchedule :: Bool
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'IffcoTokioInsurance

type instance JobContent 'IffcoTokioInsurance = IffcoTokioInsuranceJobData

data AggregatedCommissionInvoiceCreationJobData = AggregatedCommissionInvoiceCreationJobData
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    issuedToId :: Text,
    issuedToType :: BeckInvoice.IssuedToType,
    periodStart :: UTCTime,
    periodEnd :: UTCTime
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'AggregatedCommissionInvoiceCreation

type instance JobContent 'AggregatedCommissionInvoiceCreation = AggregatedCommissionInvoiceCreationJobData

data SAPSubscriptionPurchaseDispatchJobData = SAPSubscriptionPurchaseDispatchJobData
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    scheduledTime :: TimeOfDay,
    timeDiffFromUtc :: Seconds,
    maxApiRetries :: Int,
    startTime :: UTCTime,
    endTime :: UTCTime,
    scheduleNextJob :: Maybe Bool
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'SAPSubscriptionPurchaseDispatch

type instance JobContent 'SAPSubscriptionPurchaseDispatch = SAPSubscriptionPurchaseDispatchJobData

data SAPPGSettlementDispatchJobData = SAPPGSettlementDispatchJobData
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    scheduledTime :: TimeOfDay,
    timeDiffFromUtc :: Seconds,
    maxApiRetries :: Int,
    startTime :: UTCTime,
    endTime :: UTCTime,
    scheduleNextJob :: Maybe Bool
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'SAPPGSettlementDispatch

type instance JobContent 'SAPPGSettlementDispatch = SAPPGSettlementDispatchJobData

data SAPRideRevenueDispatchJobData = SAPRideRevenueDispatchJobData
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    scheduledTime :: TimeOfDay,
    timeDiffFromUtc :: Seconds,
    maxApiRetries :: Int,
    startTime :: UTCTime,
    endTime :: UTCTime,
    scheduleNextJob :: Maybe Bool
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'SAPRideRevenueDispatch

type instance JobContent 'SAPRideRevenueDispatch = SAPRideRevenueDispatchJobData

data BulkUserCohortMappingUploadJobData = BulkUserCohortMappingUploadJobData
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    s3FilePath :: Text,
    offset :: Int,
    batchSize :: Int,
    -- | Seconds to wait before the next chunk job (throttles DB load).
    rescheduleDelaySeconds :: Int,
    -- | Stable id returned to dashboard for log/correlation across chunk jobs.
    runId :: Text,
    -- | App-level attempt (Pattern B). Missing/Nothing treated as 1. Not scheduler curr_errors.
    attemptCount :: Maybe Int,
    -- | "Assign" | "Unassign". Nothing / unknown → Assign (legacy jobs).
    operationType :: Maybe Text
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'BulkUserCohortMappingUpload

type instance JobContent 'BulkUserCohortMappingUpload = BulkUserCohortMappingUploadJobData

data FleetAnalyticsRedisReconJobData = FleetAnalyticsRedisReconJobData
  { intervalSeconds :: Int,
    -- | Rows read per batch. Nothing uses 50.
    pageSize :: Maybe Int,
    -- | Last fleet_operator_id finished in this pass. Nothing starts a pass.
    cursor :: Maybe Text,
    -- | Recount operator associated/active/enabled and fleet active-driver, active-vehicle, and online keys.
    -- Absent or false skips those queries. The six running totals are always reconned.
    reconLiveCounters :: Bool
  }
  deriving (Generic, Show, Eq)

instance FromJSON FleetAnalyticsRedisReconJobData where
  parseJSON = withObject "FleetAnalyticsRedisReconJobData" $ \o -> do
    intervalSeconds <- o .: "intervalSeconds"
    pageSize <- o .:? "pageSize"
    cursor <- o .:? "cursor"
    reconLiveCounters <- o .:? "reconLiveCounters" .!= False
    pure FleetAnalyticsRedisReconJobData {..}

instance ToJSON FleetAnalyticsRedisReconJobData where
  toJSON FleetAnalyticsRedisReconJobData {..} =
    object
      [ "intervalSeconds" .= intervalSeconds,
        "pageSize" .= pageSize,
        "cursor" .= cursor,
        "reconLiveCounters" .= reconLiveCounters
      ]

instance JobInfoProcessor 'FleetAnalyticsRedisRecon

type instance JobContent 'FleetAnalyticsRedisRecon = FleetAnalyticsRedisReconJobData

-- | Fare policies whose FareProducts were replaced or removed. Deleted only if still unreferenced when the job runs.
newtype DeleteUnreferencedFarePoliciesJobData = DeleteUnreferencedFarePoliciesJobData
  { farePolicyIds :: [Id DFP.FarePolicy]
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'DeleteUnreferencedFarePolicies

type instance JobContent 'DeleteUnreferencedFarePolicies = DeleteUnreferencedFarePoliciesJobData

-- | Render + store a finance invoice's PDF in S3 off the ride-end / cancel path,
--   so ONDC on_status can attach a presigned link to it.
newtype GenerateInvoicePdfJobData = GenerateInvoicePdfJobData
  { invoiceId :: Text
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'GenerateInvoicePdf

type instance JobContent 'GenerateInvoicePdf = GenerateInvoicePdfJobData

data SendLegalPolicyNotificationJobData = SendLegalPolicyNotificationJobData
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    policyDocId :: Id DPCD.PolicyAndComplianceDocument,
    entityType :: Common.LegalEntityType,
    batchId :: Text,
    pageOffset :: Int
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'SendLegalPolicyNotification

type instance JobContent 'SendLegalPolicyNotification = SendLegalPolicyNotificationJobData

-- | One-time move of a city's unpaid subscription dues into the driver wallets (started from
--   Control Centre); re-schedules itself until nothing is left to move.
data MigratePendingDuesToWalletJobData = MigratePendingDuesToWalletJobData
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'MigratePendingDuesToWallet

type instance JobContent 'MigratePendingDuesToWallet = MigratePendingDuesToWalletJobData

-- | End-ride wallet postings (GST, fee accrual, airport fee), run as a retried job instead of a
--   fork in wallet-subscription cities so a crash after the ride completes can't lose them.
data ProcessEndRideFinanceJobData = ProcessEndRideFinanceJobData
  { rideId :: Id DRide.Ride,
    bookingId :: Id DB.Booking
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'ProcessEndRideFinance

type instance JobContent 'ProcessEndRideFinance = ProcessEndRideFinanceJobData

-- | Daily wallet integrity check of a wallet-subscription city for the fee window just closed.
data WalletIntegrityCheckJobData = WalletIntegrityCheckJobData
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    startTime :: UTCTime,
    endTime :: UTCTime
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'WalletIntegrityCheck

type instance JobContent 'WalletIntegrityCheck = WalletIntegrityCheckJobData

-- | A penalty the behaviour engine charges a driver (its CHARGE_FEE consequence) in a
--   wallet-subscription city: debited from the driver's wallet right away, as a retried job.
--   'walletPenaltyChargeId' is the ledger reference, so a retry never posts the penalty twice.
data ChargeWalletPenaltyJobData = ChargeWalletPenaltyJobData
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    driverId :: Id DP.Person,
    walletPenaltyAmount :: HighPrecMoney,
    walletPenaltyChargeId :: Text
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'ChargeWalletPenalty

type instance JobContent 'ChargeWalletPenalty = ChargeWalletPenaltyJobData

-- | One judge run for a driver (SharedLogic.BehaviourManagement.Judge): runs the rulebook of every
-- behaviour with an offence pending, never while the driver is on a ride.
data JudgeBehaviourJobData = JudgeBehaviourJobData
  { driverId :: Id DP.Person,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'JudgeBehaviour

type instance JobContent 'JudgeBehaviour = JudgeBehaviourJobData

newtype CancelUnassignedScheduledBookingJobData = CancelUnassignedScheduledBookingJobData
  { bookingId :: Id DB.Booking
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'CancelUnassignedScheduledBooking

type instance JobContent 'CancelUnassignedScheduledBooking = CancelUnassignedScheduledBookingJobData

data CompleteStaleNudgeRideJobData = CompleteStaleNudgeRideJobData
  { rideId :: Id DRide.Ride,
    driverId :: Id DP.Person
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'CompleteStaleNudgeRide

type instance JobContent 'CompleteStaleNudgeRide = CompleteStaleNudgeRideJobData

data ApplyPreferencePolicyJobData = ApplyPreferencePolicyJobData
  { fleetOwnerId :: Text,
    merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    afterDriverId :: Maybe (Id DP.Person),
    attempt :: Int
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'ApplyPreferencePolicy

type instance JobContent 'ApplyPreferencePolicy = ApplyPreferencePolicyJobData

-- | One slice of a bulk driver status change that Plasma asked for
-- (Domain.Action.Internal.BulkSetDriverActivity): each driver goes through the same
-- 'Domain.Action.UI.Driver.setActivity' the app calls.
data BulkSetDriverActivityJobData = BulkSetDriverActivityJobData
  { -- | Drivers of another merchant in 'driverIds' are skipped. Each driver keeps their own city
    -- (read from their Person row), as the app's login token gave it.
    merchantId :: Id DM.Merchant,
    driverIds :: [Id DP.Person],
    mode :: DCommon.DriverMode
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

instance JobInfoProcessor 'BulkSetDriverActivity

type instance JobContent 'BulkSetDriverActivity = BulkSetDriverActivityJobData
