{-# OPTIONS_GHC -Wno-deprecations #-}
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

import qualified App.Server as App
import Client.Main as CM
import qualified Data.Bool as B
import qualified Data.Text as T
import Environment
import EulerHS.Interpreters (runFlow)
import qualified EulerHS.KVConnector.Metrics as KVCM
import qualified EulerHS.Language as L
import EulerHS.Prelude
import qualified EulerHS.Runtime as R
import Kernel.Beam.Connection.Flow (prepareConnectionRider, prepareDashboardDbForApp)
import Kernel.Beam.Connection.Types (ConnectionConfigRider (..))
import Kernel.Beam.Types (KafkaConn (..))
import qualified Kernel.Beam.Types as KBT
import Kernel.Exit
import Kernel.External.AadhaarVerification.Gridline.Config
import Kernel.External.Tokenize (prepareJourneyMonitoringHttpManager)
import qualified Kernel.Storage.Beam.MerchantOperatingCity as Beam
import Kernel.Storage.Esqueleto.Migration (migrateIfNeeded)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Storage.Queries.SystemConfigs
import qualified Kernel.Tools.Metrics.CoreMetrics.Types as Fields
import qualified Kernel.Tools.Metrics.Init as Metrics
import qualified Kernel.Types.App as App
import Kernel.Types.Beckn.City (initCityMaps)
import Kernel.Types.Error
import Kernel.Types.Flow
import Kernel.Utils.App
import Kernel.Utils.Common
import Kernel.Utils.Dhall (readDhallConfigDefault)
import qualified Kernel.Utils.FlowLogging as L
import Kernel.Utils.Servant.SignatureAuth
import qualified Network.HTTP.Client.TLS as HttpTLS
import Network.HTTP.Types (status408)
import Network.Wai
import Network.Wai.Handler.Warp
  ( defaultSettings,
    runSettings,
    setGracefulShutdownTimeout,
    setInstallShutdownHandler,
    setPort,
  )
import SharedLogic.FRFSSeller.Common (sellerAuthManagers)
import Storage.Beam.SystemConfigs ()
import qualified Storage.CachedQueries.BecknConfig as QBecknConfig
import qualified Storage.CachedQueries.Merchant as QMerchant
import System.Environment (lookupEnv)
import Tools.Beam.UtilsTH (HasSchemaName (..), currentSchemaName)
import qualified Tools.Fields as Fields
import Tools.HTTPManager (prepareCRISHttpManager)
import qualified "utils" Utils.Common.CrossCloudProxy as CCP
import "utils" Utils.Common.Events as UE
import qualified "utils" Utils.Common.RateLimit as RL
import qualified "utils" Utils.Common.RateLimit.Redis as RLR
import WhatsappBot.Adapter.Tracker (startWhatsAppTracker)

instance HasSchemaName Beam.MerchantOperatingCityT where
  schemaName _ = T.pack currentSchemaName

createCAC :: AppCfg -> IO ()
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

runRiderApp :: (AppCfg -> AppCfg) -> IO ()
runRiderApp configModifier = do
  appCfg <- configModifier <$> readDhallConfigDefault "rider-app"
  Metrics.serve (appCfg.metricsPort)
  runRiderApp' appCfg

runRiderApp' :: AppCfg -> IO ()
runRiderApp' appCfg = do
  hostname <- (T.pack <$>) <$> lookupEnv "POD_NAME"
  let loggerRt = L.getEulerLoggerRuntime hostname $ appCfg.loggerConfig
  appEnv <-
    try (buildAppEnv appCfg)
      >>= handleLeftIO @SomeException exitBuildingAppEnvFailure "Couldn't build AppEnv: "
  let settings =
        defaultSettings
          & setGracefulShutdownTimeout (Just $ getSeconds appCfg.graceTerminationPeriod)
          & setInstallShutdownHandler (handleShutdown appEnv.isShuttingDown (releaseAppEnv appEnv))
          & setPort (appCfg.port)
  R.withFlowRuntime (Just loggerRt) $ \flowRt -> do
    runFlow
      flowRt
      ( ( prepareConnectionRider
            ( ConnectionConfigRider
                { esqDBCfg = appCfg.esqDBCfg,
                  esqDBReplicaCfg = appCfg.esqDBReplicaCfg,
                  hedisClusterCfgs = appCfg.hedisClusterCfgs
                }
            )
            appCfg.kvConfigUpdateFrequency
        )
          -- Opt-in: only registers when the dhall config supplies it. Without it
          -- runInDashboardDb has nothing to resolve and is never entered.
          >> maybe
            (pure ())
            (\dashboardCfg -> prepareDashboardDbForApp dashboardCfg appCfg.esqDashboardDBReplicaCfg)
            appCfg.esqDashboardDBCfg
          >> L.setOption KafkaConn appEnv.kafkaProducerTools
          >> L.setOption KVCM.KVMetricCfg appEnv.coreMetrics.kvRedisMetricsContainer
      )
    flowRt' <- runFlowR flowRt appEnv $ do
      withLogTag "Server startup" $ do
        migrateIfNeeded appCfg.migrationPath appCfg.autoMigrate appCfg.esqDBCfg
          >>= handleLeft exitDBMigrationFailure "Couldn't migrate database: "
        logInfo "Setting up for signature auth..."
        kvConfigs <-
          findById "kv_configs" >>= pure . decodeFromText' @Tables
            >>= fromMaybeM (InternalError "Couldn't find kv_configs table for rider app")
        L.setOption KBT.Tables kvConfigs
        initCityMaps
        allBaps <-
          try QMerchant.loadAllBaps
            >>= handleLeft @SomeException exitLoadAllProvidersFailure "Exception thrown: "
        let allSubscriberIds = map ((.bapId) &&& (.bapUniqueKeyId)) allBaps
        _ <- liftIO $ createCAC appCfg
        -- Load FRFS BAPs
        frfsBap <-
          try QBecknConfig.findAll
            >>= handleLeft @SomeException exitLoadAllProvidersFailure "Exception thrown: "
        let allFRFSSubIds = map ((.subscriberId) &&& (.uniqueKeyId)) frfsBap
        sellerManagers <- sellerAuthManagers flowRt appEnv frfsBap
        -- sellerManagers go first: the union is left-biased and a seller's subscriber id is also its merchant's bapId.
        flowRt' <-
          addAuthManagersToFlowRt
            flowRt
            $ catMaybes
              [ Just (Nothing, sellerManagers),
                Just (Nothing, prepareAuthManagers flowRt appEnv allSubscriberIds),
                Just (Nothing, prepareAuthManagers flowRt appEnv allFRFSSubIds),
                Just (Just 150000, prepareGridlineHttpManager 150000),
                Just (Just 10000, prepareJourneyMonitoringHttpManager 10000),
                Just (Just 60000, prepareCRISHttpManager 60000)
              ]
        logInfo ("Runtime created. Starting server at port " <> show (appCfg.port))
        pure flowRt'
    let timeoutMiddleware = UE.timeoutEvent flowRt appEnv (responseLBS status408 [] "") appCfg.incomingAPIResponseTimeout
    proxyManager <- HttpTLS.newTlsManager
    -- Background WhatsApp ride tracker (per-pod, shutdown-aware; forks + returns).
    -- Always started: enable/disable is per-merchant via meta_config.enabled
    -- now, not a global dhall flag — the loop itself (WhatsappBot.Adapter.Tracker)
    -- already re-checks that column every tick and just no-ops when nothing
    -- is enabled, so a separate "should this process even start" switch was
    -- redundant with logic the loop already has to do anyway.
    runFlowR flowRt' appEnv startWhatsAppTracker
    rateLimitXffPosition <- RL.lookupClientIpPositionFromRight
    rateLimitMiddleware <-
      RL.rateLimitMiddleware
        RL.RateLimitBackend
          { fetchConfig = runFlowR flowRt' appEnv . findById,
            incrWithExpire = \key ttl -> runFlowR flowRt' appEnv . Redis.withNonCriticalRedis $ RLR.incrWithExpireAtomic key ttl,
            logInfoIO = runFlowR flowRt' appEnv . logInfo,
            logErrorIO = runFlowR flowRt' appEnv . logError,
            refreshSeconds = 10,
            clientIpPositionFromRight = rateLimitXffPosition
          }
    -- Before the rate limiter, so a forwarded request is checked by the user's real IP.
    forwardSecrets <- CCP.lookupForwardSecrets
    let forwardSigning = CCP.ForwardSigning forwardSecrets rateLimitXffPosition
    unless (CCP.canSignForwards forwardSigning) $
      runFlowR flowRt' appEnv $ logInfo "CROSS_CLOUD_FORWARD_SECRET is not set: logins are served on this cloud, not routed"
    logForwardFailure <- CCP.throttledLogger (runFlowR flowRt' appEnv . logError)
    let forwardedClientIp = CCP.forwardedClientIpMiddleware forwardSigning logForwardFailure
    runSettings settings $ timeoutMiddleware (forwardedClientIp (rateLimitMiddleware (App.run proxyManager forwardSigning (App.EnvR flowRt' appEnv))))
