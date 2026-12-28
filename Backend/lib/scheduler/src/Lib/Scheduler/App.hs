{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Lib.Scheduler.App
  ( runSchedulerService,
    runSchedulerServiceWith,
  )
where

import qualified Control.Monad.Catch as C
import qualified Database.Redis as Redis
import Kernel.Beam.Lib.UtilsTH
import Kernel.Prelude hiding (mask, throwIO)
import Kernel.Randomizer
import Kernel.Storage.Beam.SystemConfigs
import Kernel.Storage.Esqueleto.Config (prepareEsqDBEnv)
import Kernel.Storage.Hedis (connectHedisCluster, connectHedisClusterClouds, connectHedisMigrationSecondary, disconnectHedis)
import qualified Kernel.Storage.Hedis as Hedis
import qualified Kernel.Storage.InMem as IM
import Kernel.Streaming.Kafka.Producer.Types
import qualified Kernel.Tools.Metrics.CoreMetrics as Metrics
import qualified Kernel.Tools.Metrics.Init as Metrics
import Kernel.Types.CacheFlow
import Kernel.Types.Common (Seconds (..))
import Kernel.Types.Flow (runFlowR)
import qualified Kernel.Types.MonadGuid as G
import Kernel.Utils.App
import Kernel.Utils.Common (logError, threadDelaySec)
import Kernel.Utils.IOLogging (prepareLoggerEnv)
import Kernel.Utils.Servant.Server
import Kernel.Utils.Shutdown
import Lib.Scheduler.Environment
import Lib.Scheduler.Handler (SchedulerHandle, gracefulConsumerCleanup, handler)
import Lib.Scheduler.Metrics
import Lib.Scheduler.Types (JobProcessor)
import Servant (Application, Context (EmptyContext), ServerError (..), err503)
import System.Exit
import System.Posix.Process (exitImmediately)
import UnliftIO

runSchedulerService ::
  (JobProcessor t, FromJSON t, HasSchemaName SystemConfigsT) =>
  SchedulerConfig ->
  JobInfoMap ->
  JobInfoMap ->
  Int ->
  Int ->
  SchedulerHandle t ->
  IO ()
runSchedulerService = runSchedulerServiceWith identity

-- | Like 'runSchedulerService', but wraps the health server in a WAI middleware, so a
-- service can serve extra routes (e.g. in-memory cache management) on the same port.
runSchedulerServiceWith ::
  (JobProcessor t, FromJSON t, HasSchemaName SystemConfigsT) =>
  (Application -> Application) ->
  SchedulerConfig ->
  JobInfoMap ->
  JobInfoMap ->
  Int ->
  Int ->
  SchedulerHandle t ->
  IO ()
runSchedulerServiceWith waiMiddleware s@SchedulerConfig {..} jobInfoMap jobRetryOnExceptionMap kvConfigUpdateFrequency maxShards handle_ = do
  hostname <- getPodName
  version <- lookupDeploymentVersion
  loggerEnv <- prepareLoggerEnv loggerConfig hostname
  esqDBEnv <- prepareEsqDBEnv esqDBCfg loggerEnv
  esqDBReplicaEnv <- prepareEsqDBEnv esqDBReplicaCfg loggerEnv
  coreMetrics <- Metrics.registerCoreMetricsContainer
  kafkaProducerTools <- buildKafkaProducerTools kafkaProducerCfg secondaryKafkaProducerCfg
  let kafkaProducerForART = Just kafkaProducerTools
  hedisEnv <- connectHedisMigrationSecondary hedisMigrationStage hedisCfg (\k -> hedisPrefix <> ":" <> k)
  hedisNonCriticalEnv <- connectHedisMigrationSecondary hedisMigrationStage hedisNonCriticalCfg (\k -> hedisPrefix <> ":" <> k)
  hedisNonCriticalClusterEnv <-
    if cutOffHedisCluster
      then pure hedisNonCriticalEnv
      else connectHedisCluster hedisNonCriticalClusterCfg (\k -> hedisPrefix <> ":" <> k)
  (localHedisClusterEnv, peerHedisClusterEnvs) <- connectHedisClusterClouds hedisClusterCfgs (\k -> hedisPrefix <> ":" <> k)
  hedisClusterEnv <-
    if cutOffHedisCluster
      then disconnectHedis localHedisClusterEnv >> pure hedisEnv
      else pure localHedisClusterEnv
  metrics <- setupSchedulerMetrics
  isShuttingDown <- mkShutdown
  consumerId <- G.generateGUIDTextIO
  -- Stable per-pod consumer name so the PEL is reclaimable across restarts. Falls back to the
  -- random consumerId when POD_NAME is unset (e.g. local dev). Shared by all runner threads.
  let consumerName = version.getDeploymentVersion <> "-" <> fromMaybe consumerId hostname
  let requestId = Nothing
      sessionId = Nothing
      shouldLogRequestId = False
  let cacheConfig = CacheConfig {configsExpTime = 0}
  inMemEnv <- IM.setupInMemEnv inMemConfig (Just hedisClusterEnv)
  let url = Nothing
  let schedulerEnv = SchedulerEnv {cacheConfig, esqDBReplicaEnv, ..}
  when (tasksPerIteration <= 0) $ do
    hPutStrLn stderr ("tasksPerIteration should be greater than 0" :: Text)
    exitFailure
  Metrics.serve metricsPort
  let serverStartAction = handler handle_
  randSecDelayBeforeStart <- Seconds <$> getRandomInRange (0, loopIntervalSec.getSeconds)
  threadDelaySec randSecDelayBeforeStart -- to make runners start out_of_sync to reduce probability of picking same tasks.
  -- This thread runs the health server for the whole process. If it dies abnormally
  -- (e.g. the RTS throws HeapOverflow to the main thread), exit at once. Letting the
  -- exception propagate runs the caller's 'withFlowRuntime' cleanup, which empties the
  -- euler options and closes the DB/Redis pools under the still-running job threads:
  -- they all die with "ReplicaDb Config not found" and the pod stays up running nothing.
  -- 'C.try' (unlike UnliftIO's) also catches asynchronous exceptions, which is the point.
  -- One runtime for the whole process: the job loop, every health-check request and the
  -- shutdown cleanup all run on it. Passing 'runSchedulerM' as the per-request runner built
  -- a fresh runtime and a never-ending kv_configs thread on every probe, which leaked them.
  serverResult <-
    C.try
      ( withSchedulerRuntime s schedulerEnv $ \flowRt -> do
          let runOnRuntime :: forall q. SchedulerEnv -> SchedulerM q -> IO q
              runOnRuntime env' = runFlowR flowRt env'
          withAsync (runOnRuntime schedulerEnv serverStartAction) $ \schedulerAction ->
            runServerGeneric
              schedulerEnv
              (Proxy @HealthCheckAPI)
              (schedulerHealthCheck schedulerAction)
              waiMiddleware
              identity
              EmptyContext
              (const identity)
              ( \_ -> do
                  cancel schedulerAction
                  -- Best-effort: drain this pod's pending entries back onto the stream and remove its
                  -- consumer before exiting (bounded so it never blocks past the grace period). Ungraceful
                  -- crashes are covered by the surviving pods' reclaimer + sweeper.
                  eCleanup <- timeout (5 * 1000000) (C.try (runOnRuntime schedulerEnv (gracefulConsumerCleanup handle_)) :: IO (Either Kernel.Prelude.SomeException ()))
                  case eCleanup of
                    Just (Left e) -> hPutStrLn stderr ("GRACEFUL_CONSUMER_CLEANUP_FAILED: " <> show e :: Text)
                    _ -> pure ()
              )
              runOnRuntime
      ) ::
      IO (Either Kernel.Prelude.SomeException ())
  case serverResult of
    Right () -> pure ()
    Left e -> do
      hPutStrLn stderr ("SCHEDULER_MAIN_THREAD_DIED, exiting process: " <> show e :: Text)
      hFlush stdout
      hFlush stderr
      exitImmediately $ fromMaybe (ExitFailure 1) (fromException e)

-- | Health check for the scheduler/allocator service.
--
-- Verifies two liveness properties and only then returns HTTP 200:
--   1. The scheduler looper thread is still running (i.e. it has not
--      crashed or exited). @poll@ returns 'Nothing' while the async is
--      still running and @Just@ once it has finished (normally or with an
--      exception).
--   2. Redis is reachable (a @PING@ round-trips to @PONG@).
--
-- On any failure it throws @err503@ so the endpoint reports the service as
-- unhealthy (5xx) instead of a misleading 200.
schedulerHealthCheck :: Async () -> SchedulerM Text
schedulerHealthCheck schedulerAction = do
  -- (1) Looper thread liveness.
  mLooperResult <- poll schedulerAction
  whenJust mLooperResult $ \looperResult -> do
    logError $ "SCHEDULER_HEALTHCHECK_FAILED: looper thread is not running, result: " <> show looperResult
    C.throwM err503 {errBody = "Scheduler looper thread is not running"}
  -- (2) Redis connectivity.
  eRedis <- Kernel.Prelude.try $ Hedis.withCrossAppRedis $ Hedis.runHedis Redis.ping
  case eRedis of
    Right Redis.Pong -> pure "App is up"
    Right otherStatus -> do
      logError $ "SCHEDULER_HEALTHCHECK_FAILED: unexpected redis ping response: " <> show otherStatus
      C.throwM err503 {errBody = "Scheduler redis connectivity check failed"}
    Left (e :: SomeException) -> do
      logError $ "SCHEDULER_HEALTHCHECK_FAILED: redis ping failed: " <> show e
      C.throwM err503 {errBody = "Scheduler redis connectivity check failed"}

-- TODO: explore what is going on here
-- To which thread do signals come?
