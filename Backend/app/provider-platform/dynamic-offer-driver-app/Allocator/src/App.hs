{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# OPTIONS_GHC -Wno-orphans #-}

module App where

import qualified Control.Concurrent.MVar as MVar
import qualified Control.Exception as E
import Data.Singletons (SingI, fromSing)
import qualified Data.Text as T
import qualified Domain.Types.Merchant as Fields
import Environment (Flow, HandlerCfg, HandlerEnv, buildHandlerEnv)
import qualified Environment as Fields
import "dynamic-offer-driver-app" Environment (AppCfg (..))
import qualified EulerHS.Extra.IOProfile as EIOP
import EulerHS.Interpreters (runFlow)
import qualified EulerHS.Language as L
import qualified EulerHS.Runtime as R
import Kernel.Beam.Connection.Flow (prepareConnectionDriver)
import Kernel.Beam.Connection.Types (ConnectionConfigDriver (..))
import Kernel.Beam.Types (KafkaConn (..))
import qualified Kernel.Beam.Types as KBT
import Kernel.Exit
import Kernel.External.Payout.HdfcCbx.Manager (prepareHdfcCbxHttpManagers)
import Kernel.External.Verification.Interface.Idfy
import Kernel.Prelude
import qualified Kernel.Storage.Beam.MerchantOperatingCity as Beam
import Kernel.Storage.Esqueleto.Migration
import Kernel.Storage.Queries.SystemConfigs as QSC
import qualified Kernel.Tools.IOProfiler as IOP
import Kernel.Types.Beckn.City (initCityMaps)
import Kernel.Types.Error
import Kernel.Types.Flow (runFlowR)
import qualified Kernel.Types.Id as Fields
import Kernel.Utils.App (getPodName, handleLeft)
import Kernel.Utils.Common
import Kernel.Utils.Dhall
import qualified Kernel.Utils.FlowLogging as L
import Kernel.Utils.IOLogging (LoggerEnv (..))
import Kernel.Utils.Servant.SignatureAuth
import Lib.Scheduler
import Lib.Scheduler.InMemManagement (withInMemManagement)
import qualified Lib.Scheduler.JobStorageType.SchedulerType as QAllJ
import SharedLogic.Allocator
import SharedLogic.Allocator.Jobs.AggregatedCommissionInvoiceCreation.AggregatedCommissionInvoiceCreation (runAggregatedCommissionInvoiceCreationJob)
import SharedLogic.Allocator.Jobs.Cautio.InstallationStatus (installationStatus)
import SharedLogic.Allocator.Jobs.CheckBetterDriverSearchProximity (checkBetterDriverSearchProximity)
import SharedLogic.Allocator.Jobs.CongestionCharge.CongestionChargeAvg
import SharedLogic.Allocator.Jobs.Document.VerificationRetry
import SharedLogic.Allocator.Jobs.DriverFeeUpdates.BadDebtCalculationScheduler
import SharedLogic.Allocator.Jobs.DriverFeeUpdates.DriverFee
import SharedLogic.Allocator.Jobs.FCM.RunScheduledFCMS (runScheduledFCMS)
import SharedLogic.Allocator.Jobs.FCM.SoftBlockNotification
import SharedLogic.Allocator.Jobs.FarePolicy.DeleteUnreferencedFarePolicies (deleteUnreferencedFarePolicies)
import SharedLogic.Allocator.Jobs.FleetAlert.SendFleetAlert (sendFleetAlert)
import SharedLogic.Allocator.Jobs.FleetAnalytics.RedisRecon (runFleetAnalyticsRedisReconJob)
import SharedLogic.Allocator.Jobs.FleetEngine.Retry (fleetEngineRetryHandler)
import SharedLogic.Allocator.Jobs.IncentiveJourney.BulkUserCohortMappingUpload (runBulkUserCohortMappingUploadJob)
import SharedLogic.Allocator.Jobs.Insurance.IffcoTokioInsurance (triggerIffcoTokioInsuranceForOnRideDrivers)
import SharedLogic.Allocator.Jobs.Invoice.InvoicePdfMaterialisation (runGenerateInvoicePdfJob)
import SharedLogic.Allocator.Jobs.JudgeBehaviour (judgeBehaviour)
import SharedLogic.Allocator.Jobs.Mandate.Execution (startMandateExecutionForDriver)
import SharedLogic.Allocator.Jobs.Mandate.Notification (sendPDNNotificationToDriver)
import SharedLogic.Allocator.Jobs.Mandate.OrderAndNotificationStatusUpdate (notificationAndOrderStatusUpdate)
import SharedLogic.Allocator.Jobs.Mandate.RetryAutopayCollection (retryAutopayCollection)
import SharedLogic.Allocator.Jobs.NudgeRide.CompleteStaleNudgeRide (completeStaleNudgeRideJob)
import SharedLogic.Allocator.Jobs.Overlay.SendOverlay (sendOverlayToDriver)
import SharedLogic.Allocator.Jobs.Payout.BulkPayoutStatusCheck (runBulkPayoutStatusCheck)
import SharedLogic.Allocator.Jobs.Payout.CoinAutoWithdraw (coinAutoWithdrawJobHandler)
import SharedLogic.Allocator.Jobs.Payout.ConnectAccountCharge (sendConnectAccountCharge)
import SharedLogic.Allocator.Jobs.Payout.DriverReferralPayout (sendDriverReferralPayoutJobData)
import SharedLogic.Allocator.Jobs.Payout.PayoutStatusCheck (payoutStatusCheckJob)
import SharedLogic.Allocator.Jobs.Payout.ScheduledBatchPayout (sendScheduledBatchPayout)
import SharedLogic.Allocator.Jobs.Payout.SpecialZonePayout (sendSpecialZonePayout)
import SharedLogic.Allocator.Jobs.Payout.WalletPayoutRetry (runWalletPayoutRetry)
import SharedLogic.Allocator.Jobs.PickupProgress.CheckDriverPickupProgress (checkDriverPickupProgress)
import SharedLogic.Allocator.Jobs.Reconciliation.Reconciliation (runReconciliationJob)
import SharedLogic.Allocator.Jobs.Reconciliation.ReconciliationScheduler (runReconciliationSchedulerJob)
import SharedLogic.Allocator.Jobs.Reconciliation.ReconciliationSweep (runReconciliationSweepJob)
import SharedLogic.Allocator.Jobs.Reminder.ProcessReminder (processReminder)
import SharedLogic.Allocator.Jobs.ScheduledRides.CheckExotelCallStatusAndNotifyBAP (checkExotelCallStatusAndNotifyBAP)
import SharedLogic.Allocator.Jobs.ScheduledRides.ScheduledRideAssignedOnUpdate (sendScheduledRideAssignedOnUpdate)
import SharedLogic.Allocator.Jobs.ScheduledRides.ScheduledRideNotificationsToDriver (sendScheduledRideNotificationsToDriver, sendTagActionNotification)
import SharedLogic.Allocator.Jobs.SendFeedbackPN (sendFeedbackPN)
import SharedLogic.Allocator.Jobs.SendLegalPolicyNotification (handleSendLegalPolicyNotification)
import SharedLogic.Allocator.Jobs.SendSearchRequestToDrivers (cancelUnassignedScheduledBooking, sendScheduledSearchRequestToDrivers, sendScheduledSearchRequestToTopDrivers, sendSearchRequestToDrivers)
import SharedLogic.Allocator.Jobs.Settlement.SAPReportDispatch (runSAPPGSettlementDispatchJob, runSAPSubscriptionPurchaseDispatchJob)
import SharedLogic.Allocator.Jobs.Settlement.SAPRideRevenueDispatch (runSAPRideRevenueDispatchJob)
import SharedLogic.Allocator.Jobs.Settlement.SettlementReportIngestion (runPgSettlementIngestionJob, runSettlementReportIngestionJob)
import SharedLogic.Allocator.Jobs.SpecialZoneQueue.CheckPickupZoneArrival (checkPickupZoneArrival)
import SharedLogic.Allocator.Jobs.SpecialZoneQueue.TriggerSpecialZoneNotify (triggerSpecialZoneNotify)
import SharedLogic.Allocator.Jobs.Subscription.ExpireSubscriptionPurchase (expireSubscriptionPurchase)
import SharedLogic.Allocator.Jobs.SupplyDemand.SupplyDemandRatio
import SharedLogic.Allocator.Jobs.TDSDistribution.ScheduledTDSDistribution (scheduledTDSDistribution)
import SharedLogic.Allocator.Jobs.UnblockDriverUpdate.UnblockDriver
import SharedLogic.Allocator.Jobs.Wallet.ChargeWalletPenalty (chargeWalletPenaltyJob)
import SharedLogic.Allocator.Jobs.Wallet.MigratePendingDues (migratePendingDuesToWallet)
import SharedLogic.Allocator.Jobs.Wallet.ProcessEndRideFinance (processEndRideFinanceJob)
import SharedLogic.Allocator.Jobs.Wallet.WalletIntegrityCheck (walletIntegrityCheck)
import SharedLogic.Allocator.Jobs.Webhook.Webhook
import SharedLogic.KaalChakra.Chakras
import SharedLogic.MediaFileDocument (mediaFileDocumentComplete)
import Storage.Beam.SystemConfigs ()
import qualified Storage.CachedQueries.Merchant as Storage
import qualified Storage.CachedQueries.Merchant.MerchantServiceConfig as CQMSC
import qualified Tools.ActorInfo as ActorInfo
import "dynamic-offer-driver-app" Tools.Beam.UtilsTH (HasSchemaName (..), currentSchemaName)

instance HasSchemaName Beam.MerchantOperatingCityT where
  schemaName _ = T.pack currentSchemaName

putJobHandlerInListWrapper ::
  forall t (e :: t).
  (JobProcessor t, JobInfoProcessor e, SingI e) =>
  R.FlowRuntime ->
  HandlerEnv ->
  (Job e -> Flow ExecutionResult) ->
  JobHandlersList t ->
  JobHandlersList t
putJobHandlerInListWrapper flowRt env jobHandler =
  putJobHandlerInList $ \job@Job {id = jobId, jobInfo = JobInfo {jobType}} -> liftIO $ do
    optionsLocal <- MVar.newMVar mempty
    let flowRt' = flowRt {R._optionsLocal = optionsLocal}
    -- Per-job IO profile, only when IO_PROFILE_DIR is set (see Kernel.Tools.IOProfiler): one file per job,
    -- named by job id, closed once the job and every fork it started have finished. The variable is read
    -- once; sampling (IO_PROFILE_SAMPLE_EVERY) and the file cap (IO_PROFILE_MAX_FILES) apply to jobs too.
    -- The profile covers the job handler only, not the scheduler around it (job lock, getTasksById,
    -- registerExecutionResult and its reschedule/complete writes), hence "job-handler/" in the url.
    -- Every job being run holds up to ~5 MB of events until it ends, and a scheduler batch runs many jobs at
    -- once: for a perf run set IO_PROFILE_SAMPLE_EVERY so only one job in N is profiled.
    mbProfiler <-
      IOP.newIOProfilerFromEnv jobId.getId ("job-handler/" <> show (fromSing jobType)) $ \summary ->
        runFlowR flowRt' env $ logTagInfo "IO_PROFILE" summary
    case mbProfiler of
      -- Not profiled (the default): exactly the path without profiling, no env copy and no 'finally'.
      Nothing -> runFlowR flowRt' env $ ActorInfo.withJobIdActorInfoWrapper jobHandler job
      Just profiler -> do
        let env' = env {Fields.loggerEnv = env.loggerEnv {ioProfiler = Just profiler}}
        ( runFlowR flowRt' env' $ do
            L.setOptionLocal EIOP.IOProfileSinkKey (IOP.profilerSink profiler)
            ActorInfo.withJobIdActorInfoWrapper jobHandler job
          )
          `E.finally` IOP.markResponded profiler

allocatorHandle :: R.FlowRuntime -> HandlerEnv -> SchedulerHandle AllocatorJobType
allocatorHandle flowRt env =
  SchedulerHandle
    { getTasksById = QAllJ.getTasksById,
      getReadyTasks = QAllJ.getReadyTasks $ Just env.maxShards,
      getReadyTask = QAllJ.getReadyTask,
      markAsComplete = QAllJ.markAsComplete,
      markAsFailed = QAllJ.markAsFailed,
      updateErrorCountAndFail = QAllJ.updateErrorCountAndFail,
      reSchedule = QAllJ.reSchedule,
      updateFailureCount = QAllJ.updateFailureCount,
      reScheduleOnError = QAllJ.reScheduleOnError,
      jobHandlers =
        emptyJobHandlerList
          & putJobHandlerInListWrapper flowRt env sendSearchRequestToDrivers
          & putJobHandlerInListWrapper flowRt env sendScheduledSearchRequestToDrivers
          & putJobHandlerInListWrapper flowRt env sendScheduledSearchRequestToTopDrivers
          & putJobHandlerInListWrapper flowRt env cancelUnassignedScheduledBooking
          & putJobHandlerInListWrapper flowRt env unblockDriver
          & putJobHandlerInListWrapper flowRt env unblockAirportDriver
          & putJobHandlerInListWrapper flowRt env softBlockNotifyDriver
          & putJobHandlerInListWrapper flowRt env unblockSoftBlockedDriver
          & putJobHandlerInListWrapper flowRt env calculateSupplyDemand
          & putJobHandlerInListWrapper flowRt env calculateCongestionChargeAvgTaxi
          & putJobHandlerInListWrapper flowRt env calculateDriverFeeForDrivers
          & putJobHandlerInListWrapper flowRt env sendPDNNotificationToDriver
          & putJobHandlerInListWrapper flowRt env startMandateExecutionForDriver
          & putJobHandlerInListWrapper flowRt env notificationAndOrderStatusUpdate
          & putJobHandlerInListWrapper flowRt env retryAutopayCollection
          & putJobHandlerInListWrapper flowRt env sendOverlayToDriver
          & putJobHandlerInListWrapper flowRt env badDebtCalculation
          & putJobHandlerInListWrapper flowRt env sendManualPaymentLink
          & putJobHandlerInListWrapper flowRt env retryDocumentVerificationJob
          & putJobHandlerInListWrapper flowRt env sendDriverReferralPayoutJobData
          & putJobHandlerInListWrapper flowRt env coinAutoWithdrawJobHandler
          & putJobHandlerInListWrapper flowRt env sendScheduledRideNotificationsToDriver
          & putJobHandlerInListWrapper flowRt env sendTagActionNotification
          & putJobHandlerInListWrapper flowRt env sendScheduledRideAssignedOnUpdate
          & putJobHandlerInListWrapper flowRt env checkDriverPickupProgress
          & putJobHandlerInListWrapper flowRt env checkBetterDriverSearchProximity
          & putJobHandlerInListWrapper flowRt env checkExotelCallStatusAndNotifyBAP
          & putJobHandlerInListWrapper flowRt env sendFleetAlert
          & putJobHandlerInListWrapper flowRt env runDailyJob
          & putJobHandlerInListWrapper flowRt env runWeeklyJob
          & putJobHandlerInListWrapper flowRt env runMonthlyJob
          & putJobHandlerInListWrapper flowRt env runQuarterlyJob
          & putJobHandlerInListWrapper flowRt env runDailyUpdateTagJob
          & putJobHandlerInListWrapper flowRt env runWeeklyUpdateTagJob
          & putJobHandlerInListWrapper flowRt env runMonthlyUpdateTagJob
          & putJobHandlerInListWrapper flowRt env runQuarterlyUpdateTagJob
          & putJobHandlerInListWrapper flowRt env runScheduledFCMS
          & putJobHandlerInListWrapper flowRt env sendWebhookWithRetryToExternal
          & putJobHandlerInListWrapper flowRt env fleetEngineRetryHandler
          & putJobHandlerInListWrapper flowRt env installationStatus
          & putJobHandlerInListWrapper flowRt env mediaFileDocumentComplete
          & putJobHandlerInListWrapper flowRt env sendFeedbackPN
          & putJobHandlerInListWrapper flowRt env sendSpecialZonePayout
          & putJobHandlerInListWrapper flowRt env processReminder
          & putJobHandlerInListWrapper flowRt env expireSubscriptionPurchase
          & putJobHandlerInListWrapper flowRt env sendScheduledBatchPayout
          & putJobHandlerInListWrapper flowRt env payoutStatusCheckJob
          & putJobHandlerInListWrapper flowRt env runBulkPayoutStatusCheck
          & putJobHandlerInListWrapper flowRt env runWalletPayoutRetry
          & putJobHandlerInListWrapper flowRt env runReconciliationJob
          & putJobHandlerInListWrapper flowRt env runReconciliationSchedulerJob
          & putJobHandlerInListWrapper flowRt env runReconciliationSweepJob
          & putJobHandlerInListWrapper flowRt env runSettlementReportIngestionJob
          & putJobHandlerInListWrapper flowRt env runPgSettlementIngestionJob
          & putJobHandlerInListWrapper flowRt env runSAPSubscriptionPurchaseDispatchJob
          & putJobHandlerInListWrapper flowRt env runSAPPGSettlementDispatchJob
          & putJobHandlerInListWrapper flowRt env runSAPRideRevenueDispatchJob
          & putJobHandlerInListWrapper flowRt env checkPickupZoneArrival
          & putJobHandlerInListWrapper flowRt env triggerSpecialZoneNotify
          & putJobHandlerInListWrapper flowRt env scheduledTDSDistribution
          & putJobHandlerInListWrapper flowRt env triggerIffcoTokioInsuranceForOnRideDrivers
          & putJobHandlerInListWrapper flowRt env runAggregatedCommissionInvoiceCreationJob
          & putJobHandlerInListWrapper flowRt env sendConnectAccountCharge
          & putJobHandlerInListWrapper flowRt env runBulkUserCohortMappingUploadJob
          & putJobHandlerInListWrapper flowRt env runFleetAnalyticsRedisReconJob
          & putJobHandlerInListWrapper flowRt env deleteUnreferencedFarePolicies
          & putJobHandlerInListWrapper flowRt env runGenerateInvoicePdfJob
          & putJobHandlerInListWrapper flowRt env handleSendLegalPolicyNotification
          & putJobHandlerInListWrapper flowRt env migratePendingDuesToWallet
          & putJobHandlerInListWrapper flowRt env processEndRideFinanceJob
          & putJobHandlerInListWrapper flowRt env walletIntegrityCheck
          & putJobHandlerInListWrapper flowRt env chargeWalletPenaltyJob
          & putJobHandlerInListWrapper flowRt env judgeBehaviour
          & putJobHandlerInListWrapper flowRt env completeStaleNudgeRideJob
    }

runDriverOfferAllocator ::
  (HandlerCfg -> HandlerCfg) ->
  IO ()
runDriverOfferAllocator configModifier = do
  handlerCfg <- configModifier <$> readDhallConfigDefault "driver-offer-allocator"
  handlerEnv <- buildHandlerEnv handlerCfg
  hostname <- getPodName
  let loggerRt = L.getEulerLoggerRuntime hostname handlerCfg.appCfg.loggerConfig
  R.withFlowRuntime (Just loggerRt) $ \flowRt -> do
    runFlow
      flowRt
      ( ( prepareConnectionDriver
            ConnectionConfigDriver
              { esqDBCfg = handlerCfg.appCfg.esqDBCfg,
                esqDBReplicaCfg = handlerCfg.appCfg.esqDBReplicaCfg,
                hedisClusterCfgs = handlerCfg.appCfg.hedisClusterCfgs
              }
            handlerCfg.appCfg.kvConfigUpdateFrequency
        )
          >> L.setOption KafkaConn handlerEnv.kafkaProducerTools
      )
    -- R.withFlowRuntime (Just loggerRt) \flowRt -> do
    flowRt' <- runFlowR flowRt handlerEnv $ do
      withLogTag "Server startup" $ do
        migrateIfNeeded handlerCfg.appCfg.migrationPath handlerCfg.appCfg.autoMigrate handlerCfg.appCfg.esqDBCfg
          >>= handleLeft exitDBMigrationFailure "Couldn't migrate database: "
        logInfo "Setting up for signature auth..."
        kvConfigs <-
          findById "kv_configs" >>= pure . decodeFromText' @Tables
            >>= fromMaybeM (InternalError "Couldn't find kv_configs table for driver app")
        L.setOption KBT.Tables kvConfigs
        initCityMaps
        allProviders <-
          try Storage.loadAllProviders
            >>= handleLeft @SomeException exitLoadAllProvidersFailure "Exception thrown: "
        let allSubscriberIds = map ((.subscriberId.getShortId) &&& (.uniqueKeyId)) allProviders
        -- A bad HDFC config must not stop the allocator from starting; HDFC payouts fail later instead.
        hdfcCbxConfigsResult <- try CQMSC.findAllHdfcCbxPayoutConfigs
        hdfcCbxConfigs <- case hdfcCbxConfigsResult of
          Left (err :: SomeException) -> do
            logError $ "HDFC CBX payout configs could not be loaded at startup; HDFC payouts will fail until a restart: " <> show err
            pure []
          Right configs -> pure configs
        hdfcCbxManagers <- prepareHdfcCbxHttpManagers 60000 hdfcCbxConfigs
        flowRt' <-
          addAuthManagersToFlowRt
            flowRt
            $ catMaybes
              [ Just (Nothing, prepareAuthManagers flowRt handlerEnv allSubscriberIds),
                Just (Just 20000, prepareIdfyHttpManager 20000),
                -- Payout jobs run here, and HDFC CBX needs mTLS on every call.
                Just (Nothing, hdfcCbxManagers)
              ]

        logInfo ("Runtime created. Starting server at port " <> show (handlerCfg.schedulerConfig.port))
        pure flowRt'
    runSchedulerServiceWith (withInMemManagement flowRt' handlerEnv) handlerCfg.schedulerConfig handlerEnv.jobInfoMap handlerEnv.jobRetryOnExceptionMap handlerEnv.kvConfigUpdateFrequency handlerEnv.maxShards $ allocatorHandle flowRt' handlerEnv
