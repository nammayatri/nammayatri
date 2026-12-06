module Main where

-- import Config.Config as Config
import Config.Env as Env
import qualified Constants as C
import Control.Concurrent (ThreadId, forkFinally, myThreadId, threadDelay, throwTo)
import Control.Concurrent.Async (async, cancel)
import qualified DBSync.DBSync as DBSync
import qualified Data.HashSet as HS
import qualified "unordered-containers" Data.HashSet as HashSet
import Data.Pool
import Data.Pool.Internal
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Database.Beam.Postgres
import qualified Euler.Events.Network as NW
import EulerHS.Interpreters (runFlow)
import qualified EulerHS.Interpreters as R
import qualified EulerHS.Language as L
import EulerHS.Logger.Types
import EulerHS.Prelude
import qualified EulerHS.Runtime as R
import qualified EulerHS.Types as ET
import qualified Event.Event as Event
import Kernel.Beam.Connection.Flow (prepareConnectionDriver)
import Kernel.Beam.Connection.Types (ConnectionConfigDriver (..))
import Kernel.Storage.Esqueleto.Config (EsqDBConfig (..))
import Kernel.Storage.Hedis.Config (HedisCloudCfg (..))
import Kernel.Streaming.Kafka.Producer.Types
import Kernel.Types.Flow
import Kernel.Types.Version (CloudType (..), localCloudType)
import Kernel.Utils.Dhall hiding (void)
import qualified Kernel.Utils.FlowLogging as L
import qualified System.Directory as SD
import System.Environment (lookupEnv)
import Types.DBSync as TDB
import Utils.Utils

main :: IO ()
main = do
  mainThread <- myThreadId
  appCfg <- (id :: AppCfg -> AppCfg) <$> readDhallConfigDefault "driver-drainer"
  hostname <- (T.pack <$>) <$> lookupEnv "POD_NAME"
  let connString = getConnectionString $ appCfg.esqDBCfg
  connectionPool <- createDbPool appCfg.esqDBCfg
  let loggerRt = L.getEulerLoggerRuntime hostname $ appCfg.loggerConfig
  kafkaProducerTools <- buildKafkaProducerTools' appCfg.kafkaProducerCfg appCfg.secondaryKafkaProducerCfg appCfg.kafkaProperties
  bracket (async NW.runMetricServer) cancel $ \_ -> do
    R.withFlowRuntime
      (Just loggerRt)
      ( \flowRt -> do
          putStrLn @String "Initializing DB and KV Connections..."
          runFlow
            flowRt
            ( prepareConnectionDriver
                ConnectionConfigDriver
                  { esqDBCfg = appCfg.esqDBCfg,
                    esqDBReplicaCfg = appCfg.esqDBReplicaCfg,
                    hedisClusterCfgs = [HedisCloudCfg {hedisCloud = fromMaybe UNAVAILABLE localCloudType, hedisCloudCfg = appCfg.hedisClusterCfg}]
                  }
                appCfg.kvConfigUpdateFrequency
            )

          dbSyncMetric <- Event.mkDBSyncMetric
          normalThreadCount <- Env.getThreadPerPodCount
          criticalThreadCount <- Env.getCriticalThreadPerPodCount
          let environment = Env (T.pack C.kvRedis) dbSyncMetric kafkaProducerTools appCfg.dontEnableForDb appCfg.dontEnableForKafka connectionPool appCfg.esqDBCfg
          R.runFlow flowRt (runReaderT DBSync.fetchAndSetKvConfigs environment)
          -- one thread per stream by default; set either env count to 0 to stop draining that stream
          spawnDrainerThread mainThread criticalThreadCount True flowRt environment
          spawnDrainerThread mainThread normalThreadCount False flowRt environment
          forever $ threadDelay 60000000
      )

-- | A drainer thread that dies (e.g. the DB went away and its connection
-- threw) is rethrown to the main thread, so the process exits and whatever
-- supervises it restarts it. Before, the main thread kept sleeping and the
-- process looked alive while nothing drained.
spawnDrainerThread :: ThreadId -> Int -> Bool -> R.FlowRuntime -> TDB.Env -> IO ()
spawnDrainerThread mainThread count isCritical flowRt env
  | count <= 0 = pure ()
  | otherwise = do
    void $ forkFinally (R.runFlow flowRt (runReaderT (DBSync.startDBSync isCritical) env)) (either (throwTo mainThread) (const (pure ())))
    spawnDrainerThread mainThread (count -1) isCritical flowRt env

getConnectionString :: EsqDBConfig -> ByteString
getConnectionString dbConfig =
  TE.encodeUtf8 $
    "host=" <> dbConfig.connectHost
      <> " dbname="
      <> dbConfig.connectDatabase
      <> " user="
      <> dbConfig.connectUser
      <> " password="
      <> dbConfig.connectPassword
      <> " port="
      <> show dbConfig.connectPort

createPoolConfig :: Int -> EsqDBConfig -> PoolConfig Connection
createPoolConfig noOfStripes dbConfig =
  let connectionString = getConnectionString dbConfig
      createConnection = connectPostgreSQL connectionString
   in PoolConfig
        { createResource = createConnection,
          freeResource = close,
          poolCacheTTL = 600,
          poolMaxResources = dbConfig.connectionPoolCount,
          poolNumStripes = Just $ max 1 noOfStripes
        }

createDbPool :: EsqDBConfig -> IO (Pool Connection)
createDbPool dbConfig = do
  noOfStripes <- Env.getThreadPerPodCount
  let poolConfig = createPoolConfig noOfStripes dbConfig
   in newPool poolConfig
