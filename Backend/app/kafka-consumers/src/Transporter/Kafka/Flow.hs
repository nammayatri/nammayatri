{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -Wwarn=deprecations #-}

-- TODO(streamly-migration): IsStream deprecated; migrate to
-- Streamly.Data.Stream.* + Streamly.Internal.Data.Stream.Concurrent.
-- Requires rewriting concurrency (S.parallel has no direct equivalent),
-- not a mechanical import swap.

-- | Kafka transport. Two entry points:
--
--   * runPerEvent — fire one Flow action per decoded message. Used by consumers
--     whose processor is shaped @event -> Flow ()@.
--
--   * runBatch — accumulate up to @kafkaReadBatchSize@ messages, dedupe by key,
--     fire one Flow action per batch. Used by consumers that push aggregates
--     downstream (e.g. LOCATION_UPDATE pipes a batch into Redis).
module Transporter.Kafka.Flow
  ( runPerEvent,
    runPerEventCommit,
    runPerEventCommitWithRetry,
    runBatch,
    getConfigNameFromConsumertype,
    newKafkaConsumer,
    newFleetAnalyticsKafkaConsumer,
    newRideEventsKafkaConsumer,
    newIjBehaviorTickKafkaConsumer,
  )
where

import Control.Error.Util
import qualified Data.Aeson as A
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as LBS
import Data.Function
import qualified Data.List as DL
import qualified Data.Text as T
import Environment
import qualified EulerHS.Runtime as L
import qualified Kafka.Consumer as Consumer
import Kernel.Prelude
import Kernel.Utils.Common hiding (id)
import qualified Streamly.Internal.Data.Fold as SF
import qualified Streamly.Internal.Data.Stream.IsStream as S
import Streamly.Internal.Data.Stream.Serial (SerialT)

------------------------------------------------------------
-- Per-event consumer
------------------------------------------------------------

-- | Drain messages one at a time. The handler receives the decoded value and
-- the message key as Text (drivers/persons/ride ids etc).
runPerEvent ::
  (FromJSON event) =>
  L.FlowRuntime ->
  AppEnv ->
  Consumer.KafkaConsumer ->
  (event -> Text -> Flow ()) ->
  IO ()
runPerEvent flowRt appEnv kafkaConsumer handler =
  readMessages kafkaConsumer
    & S.mapM (\(value, key, _cr) -> runFlowWithFreshLocalOptions flowRt appEnv $ withTaggedFlow key $ handler value key)
    & S.drain

-- | Same as runPerEvent, then commit that record's offset. A throw skips the commit,
-- so a restarted process reads the same record. Used by FLEET_ANALYTICS_REALTIME.
runPerEventCommit ::
  (FromJSON event) =>
  L.FlowRuntime ->
  AppEnv ->
  Consumer.KafkaConsumer ->
  (event -> Text -> Flow ()) ->
  IO ()
runPerEventCommit flowRt appEnv kafkaConsumer handler =
  readMessages kafkaConsumer
    & S.mapM
      ( \(value, key, cr) -> do
          runFlowWithFreshLocalOptions flowRt appEnv $ withTaggedFlow key $ handler value key
          mbRebalanceErr <- commitRecord kafkaConsumer cr
          whenJust mbRebalanceErr $ \commitErr ->
            runFlowWithFreshLocalOptions flowRt appEnv . withTaggedFlow key . logError $ "kafka.commit-skipped-on-rebalance err=" <> show commitErr
      )
    & S.drain

runPerEventCommitWithRetry ::
  (FromJSON event) =>
  Int ->
  L.FlowRuntime ->
  AppEnv ->
  Consumer.KafkaConsumer ->
  (event -> Text -> Flow ()) ->
  IO ()
runPerEventCommitWithRetry maxAttempts flowRt appEnv kafkaConsumer handler =
  runPerEventCommit flowRt appEnv kafkaConsumer (attempt 1)
  where
    attempt n value key = do
      result <- withTryCatch "kafka-handler" (handler value key)
      case result of
        Right () -> pure ()
        Left e
          | n >= maxAttempts ->
            logError $ "kafka.handler-dropped attempts=" <> show n <> " key=" <> key <> " err=" <> show e
          | otherwise -> do
            logWarning $ "kafka.handler-retry attempt=" <> show n <> " key=" <> key <> " err=" <> show e
            liftIO $ threadDelay ((2 ^ (n - 1)) * 1000000)
            attempt (n + 1) value key

------------------------------------------------------------
-- Batch consumer
------------------------------------------------------------

-- | Accumulate @kafkaReadBatchSize@ messages, dedupe by message key, hand the
-- list to the processor. Whole batch succeeds or fails together.
runBatch ::
  (FromJSON event) =>
  L.FlowRuntime ->
  AppEnv ->
  Consumer.KafkaConsumer ->
  Int -> -- batch size override; falls back to appEnv.kafkaReadBatchSize when 0
  ([(event, Text)] -> Flow ()) ->
  IO ()
runBatch flowRt appEnv kafkaConsumer batchSize handler = do
  let effectiveBatch = if batchSize > 0 then batchSize else appEnv.kafkaReadBatchSize
  readMessages kafkaConsumer
    & S.chunksOf effectiveBatch dedupByKey
    & S.mapM (runFlowWithFreshLocalOptions flowRt appEnv . withTaggedFlow "kafka-batch" . handler)
    & S.drain
  where
    dedupByKey = SF.foldt' step start extract
      where
        step !acc (!val, !key, _) = SF.Partial ((val, key) : acc)
        start = SF.Partial []
        extract = reverse . DL.nubBy ((==) `on` snd)

------------------------------------------------------------
-- Kafka helpers
------------------------------------------------------------

withTaggedFlow :: Text -> Flow a -> Flow a
withTaggedFlow tag action =
  withLogTag tag $ generateGUID >>= flip withLogTag action

readMessages ::
  (FromJSON message, ConvertUtf8 messageKey ByteString) =>
  Consumer.KafkaConsumer ->
  SerialT IO (message, messageKey, ConsumerRecordD)
readMessages kafkaConsumer = do
  let eitherRecords = S.bracket (pure kafkaConsumer) Consumer.closeConsumer pollMessageR
  let records = S.mapMaybe hush eitherRecords
  S.mapMaybe (removeMaybeFromTuple . decodeRecord) records
  where
    pollMessageR kc = S.repeatM (Consumer.pollMessage kc (Consumer.Timeout 500))
    decodeRecord =
      (A.decode . LBS.fromStrict <=< Consumer.crValue)
        &&& (pure . decodeUtf8 <=< Consumer.crKey)
        &&& id
    removeMaybeFromTuple (mbMessage, (mbMessageKey, cr)) =
      (\message messageKey -> (message, messageKey, cr)) <$> mbMessage <*> mbMessageKey

newKafkaConsumer :: AppEnv -> IO Consumer.KafkaConsumer
newKafkaConsumer = newKafkaConsumerWith mempty

-- | No saved offset starts at the beginning of the topic, so a crash before the
-- first successful commit is still replayed.
newFleetAnalyticsKafkaConsumer :: AppEnv -> IO Consumer.KafkaConsumer
newFleetAnalyticsKafkaConsumer = newKafkaConsumerWith (Consumer.offsetReset Consumer.Earliest)

newRideEventsKafkaConsumer :: AppEnv -> IO Consumer.KafkaConsumer
newRideEventsKafkaConsumer = newKafkaConsumerWith (Consumer.offsetReset Consumer.Earliest)

-- | Same Earliest offset policy as ride-events so a crash before the first
-- successful commit still replays BehaviourMetricTick messages.
newIjBehaviorTickKafkaConsumer :: AppEnv -> IO Consumer.KafkaConsumer
newIjBehaviorTickKafkaConsumer = newKafkaConsumerWith (Consumer.offsetReset Consumer.Earliest)

newKafkaConsumerWith :: Consumer.Subscription -> AppEnv -> IO Consumer.KafkaConsumer
newKafkaConsumerWith extraSub appEnv =
  either (error . ("Unable to open a kafka consumer: " <>) . show) id
    <$> Consumer.newConsumer
      (appEnv.kafkaConsumerCfg.consumerProperties)
      (Consumer.topics appEnv.kafkaConsumerCfg.topicNames <> extraSub)

commitRecord :: Consumer.KafkaConsumer -> ConsumerRecordD -> IO (Maybe Consumer.KafkaError)
commitRecord kafkaConsumer cr = do
  mbErr <- Consumer.commitOffsetMessage Consumer.OffsetCommit kafkaConsumer cr
  case mbErr of
    Nothing -> pure Nothing
    Just commitErr
      | isRebalanceError commitErr -> pure (Just commitErr)
      | otherwise -> ioError $ userError $ T.unpack $ "kafka offset commit failed: " <> show commitErr

isRebalanceError :: Consumer.KafkaError -> Bool
isRebalanceError = \case
  Consumer.KafkaResponseError respErr ->
    respErr
      `elem` [ Consumer.RdKafkaRespErrIllegalGeneration,
               Consumer.RdKafkaRespErrUnknownMemberId,
               Consumer.RdKafkaRespErrRebalanceInProgress
             ]
  _ -> False

------------------------------------------------------------
-- Consumer-type → Dhall config name
------------------------------------------------------------

getConfigNameFromConsumertype :: ConsumerType -> IO String
getConfigNameFromConsumertype = \case
  BROADCAST_MESSAGE -> pure "broadcast-message"
  LOCATION_UPDATE -> pure "location-update"
  FLEET_COMMUNICATION_DISPATCH -> pure "fleet-communication-dispatch"
  RIDE_EVENTS_CONSUMER -> pure "ride-events-consumer"
  FLEET_ANALYTICS_REALTIME -> pure "fleet-analytics-realtime"
  IJ_BEHAVIOR_TICK_CONSUMER -> pure "ij-behavior-tick-consumer"
