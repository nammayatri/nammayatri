{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# OPTIONS_GHC -Wno-orphans -Wno-deprecations #-}

module App where

import qualified Control.Concurrent.MVar as MVar
import Data.Singletons (SingI)
import qualified Data.Text as T
import qualified "rider-app" Domain.Types.BecknConfig as Fields
import qualified "rider-app" Domain.Types.Merchant as Fields
import Environment (Flow, HandlerCfg, HandlerEnv, buildHandlerEnv)
import qualified Environment as Fields
import "rider-app" Environment (AppCfg (..), AppEnv, buildAppEnv)
import qualified "rider-app" Environment as Fields
import EulerHS.Interpreters (runFlow)
import qualified EulerHS.Language as L
import qualified EulerHS.Runtime as R
import Kernel.Beam.Connection.Flow (prepareConnectionDriver)
import Kernel.Beam.Connection.Types (ConnectionConfigDriver (..))
import Kernel.Beam.Types (KafkaConn (..))
import qualified Kernel.Beam.Types as KBT
import Kernel.Exit
import Kernel.External.AadhaarVerification.Gridline.Config
import Kernel.External.Tokenize
import Kernel.Prelude
import qualified Kernel.Storage.Beam.MerchantOperatingCity as Beam
import Kernel.Storage.Esqueleto.Migration
import Kernel.Storage.Queries.SystemConfigs as QSC
import Kernel.Types.Beckn.City (initCityMaps)
import Kernel.Types.Error
import Kernel.Types.Flow (FlowR, runFlowR)
import Kernel.Utils.App (getPodName, handleLeft, handleLeftIO)
import Kernel.Utils.Common
import Kernel.Utils.Dhall
import qualified Kernel.Utils.FlowLogging as L
import Kernel.Utils.Servant.SignatureAuth (addAuthManagersToFlowRt, prepareAuthManagers)
import Lib.Scheduler
import Lib.Scheduler.InMemManagement (withInMemManagement)
import qualified Lib.Scheduler.JobStorageType.SchedulerType as QAllJ
import SharedLogic.JobScheduler
import "rider-app" SharedLogic.Scheduler.Jobs.BookingDepositExpiry
import "rider-app" SharedLogic.Scheduler.Jobs.CallPoliceApi
import SharedLogic.Scheduler.Jobs.Chakras
import "rider-app" SharedLogic.Scheduler.Jobs.CheckExotelCallStatusAndNotifyBPP
import "rider-app" SharedLogic.Scheduler.Jobs.CheckMultimodalConfirmFail
import "rider-app" SharedLogic.Scheduler.Jobs.CheckPNAndSendSMS
import "rider-app" SharedLogic.Scheduler.Jobs.CheckRefundStatus
import "rider-app" SharedLogic.Scheduler.Jobs.CrisRecon
import "rider-app" SharedLogic.Scheduler.Jobs.DailyPassStatusUpdate
import "rider-app" SharedLogic.Scheduler.Jobs.ExecuteCashRideCashbackPayout
import "rider-app" SharedLogic.Scheduler.Jobs.ExecutePaymentIntent
import "rider-app" SharedLogic.Scheduler.Jobs.FRFSSeatHoldReaper
import "rider-app" SharedLogic.Scheduler.Jobs.FinaliseShuttleSessions
import "rider-app" SharedLogic.Scheduler.Jobs.IssueSharedCabPassTickets
import "rider-app" SharedLogic.Scheduler.Jobs.MetroBusinessHour
import "rider-app" SharedLogic.Scheduler.Jobs.NyRegularInstance
import "rider-app" SharedLogic.Scheduler.Jobs.NyRegularMaster
import "rider-app" SharedLogic.Scheduler.Jobs.PartnerInvoiceDataExport
import "rider-app" SharedLogic.Scheduler.Jobs.PassExpiryReminderMaster
import "rider-app" SharedLogic.Scheduler.Jobs.PaymentOrderStatusCheck
import "rider-app" SharedLogic.Scheduler.Jobs.Payout.MetroIncentivePayout
import "rider-app" SharedLogic.Scheduler.Jobs.PayoutStatusCheck
import "rider-app" SharedLogic.Scheduler.Jobs.PostRideSafetyNotification
import "rider-app" SharedLogic.Scheduler.Jobs.ReconcileRewardInflight
import "rider-app" SharedLogic.Scheduler.Jobs.SafetyCSAlert
import "rider-app" SharedLogic.Scheduler.Jobs.SafetyIVR
import "rider-app" SharedLogic.Scheduler.Jobs.ScheduledRideNotificationsToRider
import "rider-app" SharedLogic.Scheduler.Jobs.ScheduledRidePopupToRider
import "rider-app" SharedLogic.Scheduler.Jobs.SendLegalPolicyNotification
import "rider-app" SharedLogic.Scheduler.Jobs.SendRideInvoiceEmail
import "rider-app" SharedLogic.Scheduler.Jobs.SettlementReportIngestion
import "rider-app" SharedLogic.Scheduler.Jobs.SharedCabAllocationTick
import "rider-app" SharedLogic.Scheduler.Jobs.SharedCabDegradedSweep
import "rider-app" SharedLogic.Scheduler.Jobs.SharedCabDemandNudge
import "rider-app" SharedLogic.Scheduler.Jobs.SharedCabSessionExpiry
import "rider-app" SharedLogic.Scheduler.Jobs.SilentReallocationExpiry
import "rider-app" SharedLogic.Scheduler.Jobs.UnblockCustomer
import "rider-app" SharedLogic.Scheduler.Jobs.UpdateCRISRDSBalance
import "rider-app" SharedLogic.Scheduler.Jobs.UpdateCrisUtsData
import Storage.Beam.SystemConfigs ()
import qualified Storage.CachedQueries.BecknConfig as QBecknConfig
import qualified Storage.CachedQueries.Merchant as QMerchant
import qualified Tools.ActorInfo as ActorInfo
import "rider-app" Tools.Beam.UtilsTH (HasSchemaName (..), currentSchemaName)
import "rider-app" Tools.HTTPManager (prepareCRISHttpManager)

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
  putJobHandlerInList $ \job -> liftIO $ do
    optionsLocal <- MVar.newMVar mempty
    runFlowR flowRt {R._optionsLocal = optionsLocal} env $
      ActorInfo.withJobIdActorInfoWrapper jobHandler job

-- | For a job that runs app-level flows (Environment.Flow of rider-app), on the AppEnv the scheduler builds
-- at startup instead of the scheduler's own HandlerEnv.
putAppJobHandlerInListWrapper ::
  forall t (e :: t).
  (JobProcessor t, JobInfoProcessor e, SingI e) =>
  R.FlowRuntime ->
  AppEnv ->
  (Job e -> FlowR AppEnv ExecutionResult) ->
  JobHandlersList t ->
  JobHandlersList t
putAppJobHandlerInListWrapper flowRt appEnv jobHandler =
  putJobHandlerInList $ \job -> liftIO $ do
    optionsLocal <- MVar.newMVar mempty
    runFlowR flowRt {R._optionsLocal = optionsLocal} appEnv $
      ActorInfo.withJobIdActorInfoWrapper jobHandler job

schedulerHandle :: R.FlowRuntime -> HandlerEnv -> AppEnv -> SchedulerHandle RiderJobType
schedulerHandle flowRt env appEnv =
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
          & putJobHandlerInListWrapper flowRt env checkPNAndSendSMS
          & putJobHandlerInListWrapper flowRt env sendScheduledRideNotificationsToRider
          & putJobHandlerInListWrapper flowRt env silentReallocationExpiry
          & putJobHandlerInListWrapper flowRt env sendRideInvoiceEmailJob
          & putJobHandlerInListWrapper flowRt env sendTagActionNotification
          & putJobHandlerInListWrapper flowRt env sendSafetyIVR
          & putJobHandlerInListWrapper flowRt env sendCallPoliceApi
          & putJobHandlerInListWrapper flowRt env checkExotelCallStatusAndNotifyBPP
          & putJobHandlerInListWrapper flowRt env sendSafetyCSAlert
          & putJobHandlerInListWrapper flowRt env sendCustomerRefund
          & putJobHandlerInListWrapper flowRt env sendScheduledRidePopupToRider
          & putJobHandlerInListWrapper flowRt env executePaymentIntentJob
          & putJobHandlerInListWrapper flowRt env executeCashRideCashbackPayoutJob
          & putJobHandlerInListWrapper flowRt env postRideSafetyNotification
          & putJobHandlerInListWrapper flowRt env runDailyJob
          & putJobHandlerInListWrapper flowRt env runWeeklyJob
          & putJobHandlerInListWrapper flowRt env runMonthlyJob
          & putJobHandlerInListWrapper flowRt env runQuarterlyJob
          & putJobHandlerInListWrapper flowRt env runDailyUpdateTagJob
          & putJobHandlerInListWrapper flowRt env runWeeklyUpdateTagJob
          & putJobHandlerInListWrapper flowRt env runMonthlyUpdateTagJob
          & putJobHandlerInListWrapper flowRt env runQuarterlyUpdateTagJob
          & putJobHandlerInListWrapper flowRt env updateCrisUtsDataJob
          & putJobHandlerInListWrapper flowRt env checkMultimodalConfirmFailJob
          & putJobHandlerInListWrapper flowRt env checkRefundStatusJob
          & putJobHandlerInListWrapper flowRt env payoutStatusCheckJob
          & putJobHandlerInListWrapper flowRt env crisReconJob
          & putJobHandlerInListWrapper flowRt env paymentOrderStatusCheckJob
          & putJobHandlerInListWrapper flowRt env updateMetroBusinessHour
          & putJobHandlerInListWrapper flowRt env runNyRegularMasterJob
          & putJobHandlerInListWrapper flowRt env runPassExpiryReminderMaster
          & putJobHandlerInListWrapper flowRt env runNyRegularInstanceJob
          & putJobHandlerInListWrapper flowRt env unblockCustomer
          & putJobHandlerInListWrapper flowRt env updateCRISRDSBalanceJob
          & putJobHandlerInListWrapper flowRt env frfsSeatHoldReaper
          & putJobHandlerInListWrapper flowRt env partnerInvoiceDataExportJob
          & putJobHandlerInListWrapper flowRt env dailyPassStatusUpdate
          & putJobHandlerInListWrapper flowRt env runSettlementReportIngestionJob
          & putJobHandlerInListWrapper flowRt env reconcileRewardInflight
          & putJobHandlerInListWrapper flowRt env bookingDepositExpiryJob
          & putJobHandlerInListWrapper flowRt env handleSendLegalPolicyNotification
          & putJobHandlerInListWrapper flowRt env sharedCabAllocationTick
          & putJobHandlerInListWrapper flowRt env sharedCabSessionExpiry
          & putJobHandlerInListWrapper flowRt env sharedCabDegradedSweep
          & putAppJobHandlerInListWrapper flowRt appEnv issueSharedCabPassTickets
          & putAppJobHandlerInListWrapper flowRt appEnv finaliseShuttleSessions
          & putJobHandlerInListWrapper flowRt env sharedCabDemandNudge
    }

runRiderAppScheduler ::
  (HandlerCfg -> HandlerCfg) ->
  IO ()
runRiderAppScheduler configModifier = do
  handlerCfg <- configModifier <$> readDhallConfigDefault "rider-app-scheduler"
  handlerEnv <- buildHandlerEnv handlerCfg
  hostname <- getPodName
  let loggerRt = L.getEulerLoggerRuntime hostname handlerCfg.appCfg.loggerConfig
  appEnv <-
    try (buildAppEnv handlerCfg.appCfg)
      >>= handleLeftIO @SomeException exitBuildingAppEnvFailure "Couldn't build AppEnv: "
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
        allBaps <-
          try QMerchant.loadAllBaps
            >>= handleLeft @SomeException exitLoadAllProvidersFailure "Exception thrown: "
        let allSubscriberIds = map ((.bapId) &&& (.bapUniqueKeyId)) allBaps
        -- Load FRFS BAPs
        frfsBap <-
          try QBecknConfig.findAll
            >>= handleLeft @SomeException exitLoadAllProvidersFailure "Exception thrown: "
        let allFRFSSubIds = map ((.subscriberId) &&& (.uniqueKeyId)) frfsBap
        flowRt' <-
          addAuthManagersToFlowRt
            flowRt
            $ catMaybes
              [ Just (Nothing, prepareAuthManagers flowRt appEnv allSubscriberIds),
                Just (Nothing, prepareAuthManagers flowRt appEnv allFRFSSubIds),
                Just (Just 150000, prepareGridlineHttpManager 150000),
                Just (Just 10000, prepareJourneyMonitoringHttpManager 10000),
                Just (Just 60000, prepareCRISHttpManager 60000)
              ]
        logInfo ("Runtime created. Starting server at port " <> show (handlerCfg.schedulerConfig.port))
        pure flowRt'
    runSchedulerServiceWith (withInMemManagement flowRt' handlerEnv) handlerCfg.schedulerConfig handlerEnv.jobInfoMap handlerEnv.jobRetryOnExceptionMap handlerEnv.kvConfigUpdateFrequency handlerEnv.maxShards $ schedulerHandle flowRt' handlerEnv appEnv

createCAC :: Environment.AppCfg -> IO ()
createCAC appCfg = do
  when appCfg.cacConfig.enableCac $ do
    cacStatus <- CM.initCACClient appCfg.cacConfig.host (fromIntegral appCfg.cacConfig.interval) appCfg.cacTenants appCfg.cacConfig.enablePolling
    case cacStatus of
      0 -> CM.startCACPolling appCfg.cacTenants
      _ -> do
        -- logError "CAC client failed to start"
        threadDelay 1000000
        B.bool (pure ()) (createCAC appCfg) appCfg.cacConfig.retryConnection
  when appCfg.superPositionConfig.enableSuperPosition $ do
    superPositionStatus <- CM.initSuperPositionClient appCfg.superPositionConfig.host (fromIntegral appCfg.superPositionConfig.interval) appCfg.superPositionConfig.tenants appCfg.superPositionConfig.enablePolling
    case superPositionStatus of
      0 -> CM.runSuperPositionPolling appCfg.superPositionConfig.tenants
      _ -> do
        -- logError "CAC super position client failed to start"
        threadDelay 1000000
        B.bool (pure ()) (createCAC appCfg) appCfg.cacConfig.retryConnection
