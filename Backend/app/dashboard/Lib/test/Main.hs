module Main (main) where

import Domain.Types.Person (Person)
import qualified EulerHS.Runtime as R
import Kernel.Prelude
import Kernel.Storage.Hedis.Config
import qualified Kernel.Storage.Hedis.Queries as Redis
import Kernel.Streaming.Kafka.Producer.Types (KafkaProducerTools)
import qualified Kernel.Tools.Metrics.CoreMetrics.Types as Metrics
import Kernel.Types.Flow
import Kernel.Types.Id
import Kernel.Types.Version (CloudType)
import Kernel.Utils.App (lookupDeploymentVersion)
import Kernel.Utils.Common
import Kernel.Utils.IOLogging (LoggerEnv, withLoggerEnv)
import System.Environment (lookupEnv)
import Test.Hspec
import qualified Tools.Auth.Common as Auth

data TestEnv = TestEnv
  { loggerConfig :: LoggerConfig,
    loggerEnv :: LoggerEnv,
    hedisEnv :: HedisEnv,
    hedisNonCriticalEnv :: HedisEnv,
    hedisNonCriticalClusterEnv :: HedisEnv,
    hedisClusterEnv :: HedisEnv,
    peerHedisClusterEnvs :: [(CloudType, HedisEnv)],
    hedisMigrationStage :: Bool,
    cutOffHedisCluster :: Bool,
    coreMetrics :: Metrics.CoreMetricsContainer,
    version :: Metrics.DeploymentVersion,
    enableRedisLatencyLogging :: Bool,
    enablePrometheusMetricLogging :: Bool,
    url :: Maybe Text,
    requestId :: Maybe Text,
    shouldLogRequestId :: Bool,
    sessionId :: Maybe Text,
    kafkaProducerForART :: Maybe KafkaProducerTools,
    authTokenCacheKeyPrefix :: Text
  }
  deriving (Generic)

type TestFlow = FlowR TestEnv

withTestEnv :: ((forall a. TestFlow a -> IO a) -> IO ()) -> IO ()
withTestEnv action = do
  mbPort <- lookupEnv "TEST_REDIS_PORT"
  let redisCfg = defaultHedisCfg {connectPort = fromMaybe defaultHedisCfg.connectPort (readMaybe =<< mbPort)}
  withHedisEnv redisCfg ("libDashboardTests:" <>) $ \hedisEnv ->
    withLoggerEnv defaultLoggerConfig Nothing $ \loggerEnv -> do
      coreMetrics <- Metrics.registerCoreMetricsContainer
      version <- lookupDeploymentVersion
      let env =
            TestEnv
              { loggerConfig = defaultLoggerConfig,
                hedisNonCriticalEnv = hedisEnv,
                hedisNonCriticalClusterEnv = hedisEnv,
                hedisClusterEnv = hedisEnv,
                peerHedisClusterEnvs = [],
                hedisMigrationStage = False,
                cutOffHedisCluster = False,
                enableRedisLatencyLogging = False,
                enablePrometheusMetricLogging = False,
                url = Nothing,
                requestId = Nothing,
                shouldLogRequestId = False,
                sessionId = Nothing,
                kafkaProducerForART = Nothing,
                authTokenCacheKeyPrefix = "auth:",
                ..
              }
      R.withFlowRuntime Nothing $ \flowRt -> action (runFlowR flowRt env)

personId :: Id Person
personId = Id "person-1"

-- What a later request finds in Redis for this token: the cached person, and the last activity.
cachedEntries :: Text -> TestFlow (Maybe (Id Person), Maybe UTCTime)
cachedEntries token = do
  authKey <- Auth.authTokenCacheKey token
  activityKey <- Auth.tokenActivityCacheKey token
  (,) <$> Redis.get authKey <*> Redis.get activityKey

recordActivity :: Text -> TestFlow ()
recordActivity token = do
  now <- getCurrentTime
  activityKey <- Auth.tokenActivityCacheKey token
  Redis.setExp activityKey now 600

-- Each step below is one Redis step of a request or a logout, run in the order that races.
main :: IO ()
main = withTestEnv $ \run -> hspec $ do
  describe "caching a token verified against the database" $ do
    it "caches a token that was not revoked" $ do
      entries <- run $ do
        token <- generateGUID
        Auth.cacheVerifiedToken token personId 600
        cachedEntries token
      fst entries `shouldBe` Just personId

    it "does not cache a token revoked after its database check (inactivity tracking off)" $ do
      entries <- run $ do
        token <- generateGUID
        Auth.cleanCachedToken token
        Auth.cacheVerifiedToken token personId 600
        cachedEntries token
      entries `shouldBe` (Nothing, Nothing)

    it "does not cache a token revoked after its database check (inactivity tracking on)" $ do
      entries <- run $ do
        token <- generateGUID
        Auth.cleanCachedToken token
        recordActivity token
        Auth.cacheVerifiedToken token personId 600
        cachedEntries token
      entries `shouldBe` (Nothing, Nothing)

    it "drops a token revoked after it was cached" $ do
      entries <- run $ do
        token <- generateGUID
        recordActivity token
        Auth.cacheVerifiedToken token personId 600
        Auth.cleanCachedToken token
        cachedEntries token
      entries `shouldBe` (Nothing, Nothing)

    it "keeps caching the person's other tokens when one is revoked" $ do
      entries <- run $ do
        revoked <- generateGUID
        other <- generateGUID
        Auth.cleanCachedToken revoked
        Auth.cacheVerifiedToken other personId 600
        cachedEntries other
      fst entries `shouldBe` Just personId
