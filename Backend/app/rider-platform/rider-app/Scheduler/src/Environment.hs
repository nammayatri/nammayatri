{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Environment
  ( HandlerCfg (..),
    HandlerEnv (..),
    SchedulerConfig (..),
    Flow,
    buildHandlerEnv,
    releaseHandlerEnv,
    withRiderAppRedisKeys,
  )
where

import qualified Data.HashMap.Strict as HM
import qualified Data.HashMap.Strict as HMS
import qualified Data.Map as M
import Data.String.Conversions (cs)
import Email.Types (EmailServiceConfig)
import "rider-app" Environment (AppCfg (..), SFTPConfig (..))
import Kernel.External.Encryption (EncTools)
import qualified Kernel.External.Encryption as Fields
import qualified Kernel.External.MasterCloudForward as MCF
import Kernel.External.Slack.Types (SlackConfig)
import Kernel.Prelude
import Kernel.Sms.Config (SmsConfig)
import Kernel.Storage.Clickhouse.Config
import Kernel.Storage.Esqueleto.Config
import Kernel.Storage.Hedis (HedisEnv, connectHedis, connectHedisCluster, connectHedisClusterClouds, connectHedisMigrationSecondary, connectHedisStandaloneClouds, disconnectHedis)
import Kernel.Storage.Hedis.AppPrefixes (riderAppPrefix)
import qualified Kernel.Storage.Hedis.Config as HedisConfig
import Kernel.Storage.InMem as IM
import Kernel.Streaming.Kafka.Producer.Types
import Kernel.Types.Base64 (Base64)
import Kernel.Types.CacheFlow as KTC
import Kernel.Types.Common
import Kernel.Types.Flow
import Kernel.Types.SlidingWindowLimiter
import Kernel.Types.Version (CloudType)
import Kernel.Utils.App (lookupCloudType, lookupDeploymentVersion)
import Kernel.Utils.Common
import Kernel.Utils.Dhall (FromDhall)
import Kernel.Utils.IOLogging
import Kernel.Utils.Servant.SignatureAuth
import qualified Lib.Finance.Core.Types as Finance
import Lib.Scheduler (SchedulerType)
import Lib.Scheduler.Environment (SchedulerConfig (..))
import Lib.SessionizerMetrics.Prometheus.Internal
import Lib.SessionizerMetrics.Types.Event hiding (id)
import Passetto.Client
import Passetto.Lib (mkPassettoContextAuto)
import SharedLogic.GoogleTranslate
import System.Environment (lookupEnv)
import Tools.Metrics
import Tools.Metrics.BAPMetrics.Types
import TransactionLogs.Types
import qualified UrlShortner.Common as UrlShortner

data HandlerCfg = HandlerCfg
  { schedulerConfig :: SchedulerConfig,
    appCfg :: AppCfg
  }
  deriving (Generic, FromDhall)

data HandlerEnv = HandlerEnv
  { signingKey :: Base64,
    signatureExpiry :: Seconds,
    httpClientOptions :: HttpClientOptions,
    shortDurationRetryCfg :: RetryCfg,
    longDurationRetryCfg :: RetryCfg,
    loggerEnv :: LoggerEnv,
    esqDBEnv :: EsqDBEnv,
    esqDBReplicaEnv :: EsqDBEnv,
    encTools :: EncTools,
    hedisEnv :: HedisEnv,
    kafkaProducerTools :: KafkaProducerTools,
    hedisNonCriticalEnv :: HedisEnv,
    hedisNonCriticalClusterEnv :: HedisEnv,
    hedisClusterEnv :: HedisEnv,
    peerHedisClusterEnvs :: [(CloudType, HedisEnv)],
    ltsHedisEnv :: HedisEnv,
    peerLTSHedisEnvs :: [(CloudType, HedisEnv)],
    ltsReplicaHedisEnv :: Maybe HedisEnv,
    cutOffHedisCluster :: Bool,
    hedisMigrationStage :: Bool,
    cacheConfig :: CacheConfig,
    cacheTranslationConfig :: CacheTranslationConfig,
    googleTranslateUrl :: BaseUrl,
    googleTranslateKey :: Text,
    coreMetrics :: CoreMetricsContainer,
    eventRequestCounter :: EventCounterMetric,
    eventStreamMap :: [EventStreamMap],
    maxShards :: Int,
    version :: DeploymentVersion,
    jobInfoMap :: M.Map Text Bool,
    jobRetryOnExceptionMap :: M.Map Text Bool,
    enableRedisLatencyLogging :: Bool,
    enablePrometheusMetricLogging :: Bool,
    enableAPILatencyLogging :: Bool,
    enableAPIPrometheusMetricLogging :: Bool,
    schedulerSetName :: Text,
    kvConfigUpdateFrequency :: Int,
    smsCfg :: SmsConfig,
    emailServiceConfig :: EmailServiceConfig,
    schedulerType :: SchedulerType,
    requestId :: Maybe Text,
    shouldLogRequestId :: Bool,
    sessionId :: Maybe Text,
    kafkaProducerForART :: Maybe KafkaProducerTools,
    internalEndPointHashMap :: HM.HashMap BaseUrl BaseUrl,
    passettoContext :: PassettoContext,
    serviceClickhouseEnv :: ClickhouseEnv,
    serviceClickhouseCfg :: ClickhouseCfg,
    selfBaseUrl :: BaseUrl,
    bapMetrics :: BAPMetricsContainer,
    ondcGatewayUrl :: BaseUrl,
    nyGatewayUrl :: BaseUrl,
    fabricGatewayBaseUrl :: BaseUrl,
    nwAddress :: BaseUrl,
    selfUIUrl :: BaseUrl,
    apiRateLimitOptions :: APIRateLimitOptions,
    searchRateLimitOptions :: APIRateLimitOptions,
    disableSignatureAuth :: Bool,
    authTokenCacheExpiry :: Seconds,
    ondcTokenHashMap :: HM.HashMap KeyConfig TokenConfig,
    searchRequestExpiry :: Maybe Seconds,
    dashboardClickhouseCfg :: ClickhouseCfg,
    hotSpotExpiry :: Seconds,
    dashboardClickhouseEnv :: ClickhouseEnv,
    kafkaClickhouseEnv :: ClickhouseEnv,
    kafkaClickhouseCfg :: ClickhouseCfg,
    searchLimitExceedNotificationTemplate :: Text,
    slackCfg :: SlackConfig,
    inMemEnv :: KTC.InMemEnv,
    url :: Maybe Text,
    googleSAPrivateKey :: String,
    urlShortnerConfig :: UrlShortner.UrlShortnerConfig,
    maxNotificationShards :: Int,
    noSignatureSubscribers :: [Text],
    isMetroTestTransaction :: Bool,
    blackListedJobs :: [Text],
    cloudType :: Maybe CloudType,
    sftpConfig :: SFTPConfig,
    masterCloudProxyConfig :: MCF.MasterCloudProxyConfig,
    actorInfo :: Finance.ActorInfo
  }
  deriving (Generic)

buildHandlerEnv :: HandlerCfg -> IO HandlerEnv
buildHandlerEnv HandlerCfg {..} = do
  let AppCfg {..} = appCfg
  hostname <- fmap cs <$> lookupEnv "POD_NAME" :: IO (Maybe Text)
  version <- lookupDeploymentVersion
  loggerEnv <- prepareLoggerEnv appCfg.loggerConfig hostname
  esqDBEnv <- prepareEsqDBEnv appCfg.esqDBCfg loggerEnv
  esqDBReplicaEnv <- prepareEsqDBEnv appCfg.esqDBReplicaCfg loggerEnv
  kafkaProducerTools <- buildKafkaProducerTools appCfg.kafkaProducerCfg appCfg.secondaryKafkaProducerCfg
  eventRequestCounter <- registerEventRequestCounterMetric
  passettoContext <- (uncurry mkPassettoContextAuto) encTools.service
  let requestId = Nothing
  shouldLogRequestId <- fromMaybe False . (>>= readMaybe) <$> lookupEnv "SHOULD_LOG_REQUEST_ID"
  let sessionId = Nothing
  let kafkaProducerForART = Just kafkaProducerTools
  hedisEnv <- connectHedisMigrationSecondary hedisMigrationStage appCfg.hedisCfg ("rider-app-scheduler:" <>)
  hedisNonCriticalEnv <- connectHedisMigrationSecondary hedisMigrationStage appCfg.hedisNonCriticalCfg ("ras:n_c:" <>)
  (localHedisClusterEnv, peerHedisClusterEnvs) <- connectHedisClusterClouds hedisClusterCfgs ("rider-app-scheduler:" <>)
  hedisClusterEnv <-
    if cutOffHedisCluster
      then disconnectHedis localHedisClusterEnv >> pure hedisEnv
      else pure localHedisClusterEnv
  hedisNonCriticalClusterEnv <-
    if cutOffHedisCluster
      then pure hedisNonCriticalEnv
      else connectHedisCluster hedisNonCriticalClusterCfg ("doa:n_c:" <>)
  let jobInfoMap :: (M.Map Text Bool) = M.mapKeys show jobInfoMapx
  let jobRetryOnExceptionMap :: (M.Map Text Bool) = M.mapKeys show jobRetryOnExceptionMapx
  let internalEndPointHashMap = HM.fromList $ M.toList internalEndPointMap
  coreMetrics <- registerCoreMetricsContainer
  serviceClickhouseEnv <- createConn riderClickhouseCfg
  bapMetrics <- registerBAPMetricsContainer metricsSearchDurationTimeout
  let ondcTokenHashMap = HMS.fromList $ M.toList ondcTokenMap
  dashboardClickhouseEnv <- createConn dashboardClickhouseCfg
  kafkaClickhouseEnv <- createConn kafkaClickhouseCfg
  let serviceClickhouseCfg = riderClickhouseCfg
  inMemEnv <- IM.setupInMemEnv inMemConfig (Just hedisClusterEnv)
  (ltsHedisEnv, peerLTSHedisEnvs) <- connectHedisStandaloneClouds ltsRedisCfgs identity
  ltsReplicaHedisEnv <- case ltsReplicaRedis of
    Nothing -> pure Nothing
    Just replicaCfg ->
      Kernel.Prelude.try (connectHedis replicaCfg identity) >>= \case
        Left (e :: SomeException) -> do
          putStrLn $ "ERROR: Failed to connect to LTS replica Redis: " ++ show e
          pure Nothing
        Right env -> pure (Just env)
  let url = Nothing
  cloudType <- Just <$> lookupCloudType
  let actorInfo = Finance.ActorInfo {actorType = Finance.UNKNOWN, actorId = requestId} -- to be modified in job handler
  return HandlerEnv {..}

releaseHandlerEnv :: HandlerEnv -> IO ()
releaseHandlerEnv HandlerEnv {..} = do
  releaseLoggerEnv loggerEnv
  disconnectHedis hedisEnv
  disconnectHedis hedisClusterEnv
  mapM_ (disconnectHedis . snd) peerHedisClusterEnvs
  disconnectHedis ltsHedisEnv
  mapM_ (disconnectHedis . snd) peerLTSHedisEnvs
  maybe (pure ()) disconnectHedis ltsReplicaHedisEnv

type Flow = FlowR HandlerEnv

withRiderAppRedisKeys :: HandlerEnv -> HandlerEnv
withRiderAppRedisKeys env =
  env{hedisEnv = withKeys riderAppPrefix env.hedisEnv,
      hedisClusterEnv = withKeys riderAppPrefix env.hedisClusterEnv,
      peerHedisClusterEnvs = map (second (withKeys riderAppPrefix)) env.peerHedisClusterEnvs,
      hedisNonCriticalEnv = withKeys riderAppNonCriticalPrefix env.hedisNonCriticalEnv,
      hedisNonCriticalClusterEnv = withKeys riderAppNonCriticalPrefix env.hedisNonCriticalClusterEnv
     }
  where
    withKeys modifier hedis = hedis {HedisConfig.keyModifier = modifier}
    riderAppNonCriticalPrefix = ("ab:n_c:" <>)

instance AuthenticatingEntity HandlerEnv where
  getSigningKey = (.signingKey)
  getSignatureExpiry = (.signatureExpiry)

instance MCF.HasMasterCloudForwarder HandlerEnv where
  masterCloudProxyConfig = (.masterCloudProxyConfig)
