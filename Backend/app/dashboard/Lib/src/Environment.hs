{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Environment where

import qualified Data.HashMap.Strict as HM
import qualified Data.Map.Strict as M
import Domain.Types.ServerName
import Kernel.External.Encryption (EncTools (..))
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config
import Kernel.Storage.Hedis (HedisCfg, HedisCloudCfg, HedisEnv, connectHedisCluster, connectHedisClusterClouds, connectHedisMigrationSecondary, disconnectHedis)
import qualified Kernel.Storage.InMem as IM
import qualified Kernel.Tools.Metrics.CoreMetrics as Metrics
import Kernel.Tools.Slack.Internal
import Kernel.Types.CacheFlow
import Kernel.Types.Common
import Kernel.Types.Flow
import Kernel.Types.SlidingWindowLimiter
import Kernel.Types.Version (CloudType)
import Kernel.Utils.App (getPodName, lookupDeploymentVersion)
import Kernel.Utils.Dhall (FromDhall)
import Kernel.Utils.IOLogging
import Kernel.Utils.Servant.Client
import Kernel.Utils.Shutdown
import Passetto.Client
import Passetto.Lib (mkPassettoContextAuto)
import System.Environment
import Tools.Auth.SessionPolicy (SessionRotationConfig)
import Tools.Metrics
import Tools.Streaming.Kafka.Environment

data AppCfg = AppCfg
  { esqDBCfg :: EsqDBConfig,
    esqDBReplicaCfg :: EsqDBConfig,
    hedisCfg :: HedisCfg,
    hedisClusterCfgs :: [HedisCloudCfg],
    hedisNonCriticalCfg :: HedisCfg,
    hedisNonCriticalClusterCfg :: HedisCfg,
    hedisMigrationStage :: Bool,
    cutOffHedisCluster :: Bool,
    port :: Int,
    migrationPath :: [FilePath],
    autoMigrate :: Bool,
    loggerConfig :: LoggerConfig,
    graceTerminationPeriod :: Seconds,
    apiRateLimitOptions :: APIRateLimitOptions,
    -- Per-operator limit on dashboard APIs authorized by 'Tools.Auth.ApiAuth'.
    dashboardApiRateLimitOptions :: APIRateLimitOptions,
    shareRideApiRateLimitOptions :: APIRateLimitOptions,
    httpClientOptions :: HttpClientOptions,
    shortDurationRetryCfg :: RetryCfg,
    longDurationRetryCfg :: RetryCfg,
    authTokenCacheExpiry :: Seconds,
    internalAuthAPIKey :: Text,
    registrationTokenExpiry :: Days,
    registrationTokenInactivityTimeout :: Maybe Seconds,
    -- | Sliding replacement of dashboard session tokens; None keeps a token for registrationTokenExpiry days.
    dashboardSessionRotation :: Maybe SessionRotationConfig,
    updateRestrictedBppRoles :: [Text],
    loginRateLimitOptions :: APIRateLimitOptions,
    encTools :: EncTools,
    exotelToken :: Text,
    dataServers :: [DataServer],
    merchantUserAccountNumber :: Int,
    enableRedisLatencyLogging :: Bool,
    enablePrometheusMetricLogging :: Bool,
    slackToken :: Text,
    slackChannel :: Text,
    internalEndPointMap :: M.Map BaseUrl BaseUrl,
    cacheConfig :: CacheConfig,
    kafkaProducerCfg :: KafkaProducerCfg,
    secondaryKafkaProducerCfg :: Maybe KafkaProducerCfg,
    kvConfigUpdateFrequency :: Int,
    passwordExpiryDays :: Maybe Int,
    enforceStrongPasswordPolicy :: Bool,
    inMemConfig :: InMemConfig,
    metricsPort :: Int,
    incomingAPIResponseTimeout :: Int,
    twoFaOtpTTLInSecs :: Maybe Int,
    twoFaMaxOtpVerifyAttempts :: Maybe Int,
    totpStepSize :: Maybe Int,
    totpClockSkew :: Maybe Int,
    twoFaIssuerName :: Text, -- Shown as the account name in Google Authenticator / Authy etc.

    -- | A dev stack's second factor: this code satisfies the authenticator or mobile-OTP step for every user, with no
    -- enrolment and no SMS. Nothing (every real environment) keeps the real second factor.
    twoFaFixedCode :: Maybe Text,
    -- Control Centre web address, used for links in dashboard emails (forgot password). Unset = no link emails.
    controlCentreUrl :: Maybe Text
  }
  deriving (Generic, FromDhall)

data AppEnv = AppEnv
  { esqDBEnv :: EsqDBEnv,
    esqDBReplicaEnv :: EsqDBEnv,
    hedisEnv :: HedisEnv,
    hedisNonCriticalEnv :: HedisEnv,
    hedisNonCriticalClusterEnv :: HedisEnv,
    hedisClusterEnv :: HedisEnv,
    peerHedisClusterEnvs :: [(CloudType, HedisEnv)],
    hedisMigrationStage :: Bool,
    cutOffHedisCluster :: Bool,
    port :: Int,
    loggerConfig :: LoggerConfig,
    loggerEnv :: LoggerEnv,
    graceTerminationPeriod :: Seconds,
    apiRateLimitOptions :: APIRateLimitOptions,
    dashboardApiRateLimitOptions :: APIRateLimitOptions,
    shareRideApiRateLimitOptions :: APIRateLimitOptions,
    httpClientOptions :: HttpClientOptions,
    shortDurationRetryCfg :: RetryCfg,
    longDurationRetryCfg :: RetryCfg,
    authTokenCacheExpiry :: Seconds,
    internalAuthAPIKey :: Text,
    registrationTokenExpiry :: Days,
    registrationTokenInactivityTimeout :: Maybe Seconds,
    -- | Sliding replacement of dashboard session tokens; None keeps a token for registrationTokenExpiry days.
    dashboardSessionRotation :: Maybe SessionRotationConfig,
    updateRestrictedBppRoles :: [Text],
    loginRateLimitOptions :: APIRateLimitOptions,
    encTools :: EncTools,
    coreMetrics :: Metrics.CoreMetricsContainer,
    isShuttingDown :: Shutdown,
    authTokenCacheKeyPrefix :: Text,
    exotelToken :: Text,
    dataServers :: [DataServer],
    merchantUserAccountNumber :: Int,
    version :: DeploymentVersion,
    enableRedisLatencyLogging :: Bool,
    enablePrometheusMetricLogging :: Bool,
    slackEnv :: SlackEnv,
    internalEndPointHashMap :: HM.HashMap BaseUrl BaseUrl,
    cacheConfig :: CacheConfig,
    kafkaProducerTools :: KafkaProducerTools,
    requestId :: Maybe Text,
    shouldLogRequestId :: Bool,
    sessionId :: Maybe Text,
    kafkaProducerForART :: Maybe KafkaProducerTools,
    passettoContext :: PassettoContext,
    passwordExpiryDays :: Maybe Int,
    enforceStrongPasswordPolicy :: Bool,
    inMemEnv :: InMemEnv,
    url :: Maybe Text,
    twoFaOtpTTLInSecs :: Maybe Int,
    twoFaMaxOtpVerifyAttempts :: Maybe Int,
    totpStepSize :: Maybe Int,
    totpClockSkew :: Maybe Int,
    twoFaIssuerName :: Text,
    twoFaFixedCode :: Maybe Text,
    controlCentreUrl :: Maybe Text
  }
  deriving (Generic)

buildAppEnv :: Text -> AppCfg -> IO AppEnv
buildAppEnv authTokenCacheKeyPrefix AppCfg {..} = do
  podName <- getPodName
  version <- lookupDeploymentVersion
  loggerEnv <- prepareLoggerEnv loggerConfig podName
  passettoContext <- (uncurry mkPassettoContextAuto) encTools.service
  esqDBEnv <- prepareEsqDBEnv esqDBCfg loggerEnv
  esqDBReplicaEnv <- prepareEsqDBEnv esqDBReplicaCfg loggerEnv
  coreMetrics <- registerCoreMetricsContainer
  slackEnv <- createSlackConfig slackToken slackChannel
  kafkaProducerTools <- buildKafkaProducerTools kafkaProducerCfg secondaryKafkaProducerCfg
  let modifierFunc = ("dashboard:" <>)
  let nonCriticalModifierFunc = ("dashboard:non-critical:" <>)
  let requestId = Nothing
  shouldLogRequestId <- fromMaybe False . (>>= readMaybe) <$> lookupEnv "SHOULD_LOG_REQUEST_ID"
  let sessionId = Nothing
  let kafkaProducerForART = Just kafkaProducerTools
  hedisEnv <- connectHedisMigrationSecondary hedisMigrationStage hedisCfg modifierFunc
  hedisNonCriticalEnv <- connectHedisMigrationSecondary hedisMigrationStage hedisNonCriticalCfg nonCriticalModifierFunc
  (localHedisClusterEnv, peerHedisClusterEnvs) <- connectHedisClusterClouds hedisClusterCfgs modifierFunc
  hedisClusterEnv <-
    if cutOffHedisCluster
      then disconnectHedis localHedisClusterEnv >> pure hedisEnv
      else pure localHedisClusterEnv
  hedisNonCriticalClusterEnv <-
    if cutOffHedisCluster
      then pure hedisNonCriticalEnv
      else connectHedisCluster hedisNonCriticalClusterCfg modifierFunc
  isShuttingDown <- mkShutdown
  let internalEndPointHashMap = HM.fromList $ M.toList internalEndPointMap
  inMemEnv <- IM.setupInMemEnv inMemConfig (Just hedisClusterEnv)
  let url = Nothing
  return $ AppEnv {..}

releaseAppEnv :: AppEnv -> IO ()
releaseAppEnv AppEnv {..} = do
  releaseLoggerEnv loggerEnv
  disconnectHedis hedisEnv
  disconnectHedis hedisClusterEnv
  mapM_ (disconnectHedis . snd) peerHedisClusterEnvs

type FlowHandler = FlowHandlerR AppEnv

type FlowServer api = FlowServerR AppEnv api

type Flow = FlowR AppEnv
