{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Environment where

import qualified Data.Map as M
import qualified Data.Text as T
import EulerHS.Prelude hiding (maybe)
import Kernel.Storage.Esqueleto.Config
import Kernel.Storage.Hedis
import Kernel.Storage.InMem as IM
import Kernel.Streaming.Kafka.Producer.Types
import Kernel.Tools.Metrics.CoreMetrics
import Kernel.Types.CacheFlow as CF
import Kernel.Types.Common hiding (id)
import Kernel.Types.Flow (FlowR)
import Kernel.Types.Version (CloudType)
import Kernel.Utils.App (lookupDeploymentVersion)
import Kernel.Utils.Dhall (FromDhall)
import Kernel.Utils.IOLogging
import Lib.Scheduler (SchedulerType)
import System.Environment (lookupEnv)

data ProducerType = Rider | Driver
  deriving (Generic, Read, Show)

data AppCfg = AppCfg
  { esqDBCfg :: EsqDBConfig,
    esqDBReplicaCfg :: EsqDBConfig,
    hedisCfg :: HedisCfg,
    hedisClusterCfgs :: [HedisCloudCfg],
    hedisNonCriticalCfg :: HedisCfg,
    hedisNonCriticalClusterCfg :: HedisCfg,
    hedisMigrationStage :: Bool,
    cutOffHedisCluster :: Bool,
    loggerConfig :: LoggerConfig,
    enableRedisLatencyLogging :: Bool,
    batchSize :: Int,
    waitTimeMilliSec :: Double,
    enablePrometheusMetricLogging :: Bool,
    streamName :: Text,
    producerTimestampKey :: Text,
    cacheConfig :: CF.CacheConfig,
    schedulerSetName :: Text,
    entryId :: Text,
    reviverInterval :: Minutes,
    reviveThreshold :: Seconds,
    maxShards :: Int,
    producersPerPod :: Int,
    metricsPort :: Int,
    schedulerType :: SchedulerType,
    kvConfigUpdateFrequency :: Int,
    runReviver :: Bool,
    runFavBusWatcher :: Bool,
    favBusWatcherIntervalSecs :: Int,
    favBusWatcherBatch :: Int,
    kafkaProducerCfg :: KafkaProducerCfg,
    secondaryKafkaProducerCfg :: Maybe KafkaProducerCfg,
    inMemConfig :: CF.InMemConfig,
    blackListedJobs :: [Text],
    defaultMaxRevivals :: Int,
    maxRevivalsByJobType :: M.Map Text Int
  }
  deriving (Generic, FromDhall)

data AppEnv = AppEnv
  { esqDBEnv :: EsqDBEnv,
    esqDBReplicaEnv :: EsqDBEnv,
    maxShards :: Int,
    producersPerPod :: Int,
    hedisEnv :: HedisEnv,
    hedisNonCriticalEnv :: HedisEnv,
    hedisNonCriticalClusterEnv :: HedisEnv,
    hedisClusterEnv :: HedisEnv,
    peerHedisClusterEnvs :: [(CloudType, HedisEnv)],
    cutOffHedisCluster :: Bool,
    hedisMigrationStage :: Bool,
    hostname :: Maybe Text,
    coreMetrics :: CoreMetricsContainer,
    loggerEnv :: LoggerEnv,
    enableRedisLatencyLogging :: Bool,
    enablePrometheusMetricLogging :: Bool,
    waitTimeMilliSec :: Double,
    loggerConfig :: LoggerConfig,
    batchSize :: Int,
    version :: DeploymentVersion,
    streamName :: Text,
    producerTimestampKey :: Text,
    cacheConfig :: CF.CacheConfig,
    schedulerSetName :: Text,
    entryId :: Text,
    schedulerType :: SchedulerType,
    reviverInterval :: Minutes,
    reviveThreshold :: Seconds,
    runReviver :: Bool,
    runFavBusWatcher :: Bool,
    favBusWatcherIntervalSecs :: Int,
    favBusWatcherBatch :: Int,
    kafkaProducerTools :: KafkaProducerTools,
    requestId :: Maybe Text,
    shouldLogRequestId :: Bool,
    sessionId :: Maybe Text,
    kafkaProducerForART :: Maybe KafkaProducerTools,
    inMemEnv :: CF.InMemEnv,
    url :: Maybe Text,
    blackListedJobs :: [Text],
    defaultMaxRevivals :: Int,
    maxRevivalsByJobType :: M.Map Text Int
  }
  deriving (Generic)

buildAppEnv :: AppCfg -> ProducerType -> IO AppEnv
buildAppEnv AppCfg {..} producerType = do
  let modifierFunc = (show producerType <>)
  hedisEnv <- connectHedisMigrationSecondary hedisMigrationStage hedisCfg modifierFunc
  version <- lookupDeploymentVersion
  hostname <- map T.pack <$> lookupEnv "POD_NAME"
  coreMetrics <- registerCoreMetricsContainer
  loggerEnv <- prepareLoggerEnv loggerConfig hostname
  kafkaProducerTools <- buildKafkaProducerTools kafkaProducerCfg secondaryKafkaProducerCfg
  hedisNonCriticalEnv <- connectHedisMigrationSecondary hedisMigrationStage hedisNonCriticalCfg modifierFunc
  let requestId = Nothing
  shouldLogRequestId <- fromMaybe False . (>>= readMaybe) <$> lookupEnv "SHOULD_LOG_REQUEST_ID"
  let sessionId = Nothing
  let kafkaProducerForART = Just kafkaProducerTools
  (localHedisClusterEnv, peerHedisClusterEnvs) <- connectHedisClusterClouds hedisClusterCfgs id
  hedisClusterEnv <-
    if cutOffHedisCluster
      then disconnectHedis localHedisClusterEnv >> pure hedisEnv
      else pure localHedisClusterEnv
  hedisNonCriticalClusterEnv <-
    if cutOffHedisCluster
      then pure hedisNonCriticalEnv
      else connectHedisCluster hedisNonCriticalClusterCfg id
  esqDBEnv <- prepareEsqDBEnv esqDBCfg loggerEnv
  esqDBReplicaEnv <- prepareEsqDBEnv esqDBReplicaCfg loggerEnv
  inMemEnv <- IM.setupInMemEnv inMemConfig (Just hedisClusterEnv)
  let url = Nothing
  pure $ AppEnv {..}

type FlowHandler = FlowHandlerR AppEnv

type Flow = FlowR AppEnv
