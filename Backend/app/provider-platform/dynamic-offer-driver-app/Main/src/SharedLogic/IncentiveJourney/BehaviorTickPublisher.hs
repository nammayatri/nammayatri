{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version.
-}

-- | Publisher for BehaviourMetricTick. Each configured sink (Redis Stream, Kafka) is published
-- independently; a failure on one never affects the other. Same dual-sink pattern as
-- SharedLogic.RideEvents.Publisher. Call via SharedLogic.IncentiveJourney.publishBehaviorMetricTick
-- (forked from HTTP). Do not check assignments here — consumer no-ops when none.
module SharedLogic.IncentiveJourney.BehaviorTickPublisher
  ( publishBehaviorMetricTick,
    publishBehaviorMetricTickDetailed,
    publishBehaviorMetricTickDetailedAt,
  )
where

import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as BSL
import Data.Hashable (hash)
import qualified Data.Text.Encoding as TE
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import Environment
  ( RideEventsKafkaCfg,
    RideEventsPublisherCfg,
    RideEventsRedisCfg,
    kafkaConfig,
    kafkaTopic,
    redisConfig,
    shardCount,
    streamPrefix,
  )
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Storage.Hedis.Config (HedisFlow)
import Kernel.Streaming.Kafka.Producer (produceMessage)
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import qualified Kernel.Tools.Metrics.CoreMetrics as Metrics
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.IncentiveJourney.BehaviorMetric as BM

-- | Best-effort publish after BT Redis bump. Never throws; never loads bag / writes stats.
publishBehaviorMetricTick ::
  ( HedisFlow m r,
    HasKafkaProducer r,
    HasField "ijBehaviorTickPublisherCfg" r (Maybe RideEventsPublisherCfg),
    Metrics.CoreMetrics m
  ) =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Text ->
  m ()
publishBehaviorMetricTick personId merchantId merchantOpCityId actionType =
  publishBehaviorMetricTickDetailed personId merchantId merchantOpCityId actionType Nothing Nothing Nothing

publishBehaviorMetricTickDetailed ::
  ( HedisFlow m r,
    HasKafkaProducer r,
    HasField "ijBehaviorTickPublisherCfg" r (Maybe RideEventsPublisherCfg),
    Metrics.CoreMetrics m
  ) =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Text ->
  Maybe [Text] ->
  Maybe Text ->
  Maybe Int ->
  m ()
publishBehaviorMetricTickDetailed personId merchantId merchantOpCityId actionType mbCjmIds mbMetric mbDelta =
  publishBehaviorMetricTickDetailedAt personId merchantId merchantOpCityId actionType mbCjmIds mbMetric mbDelta Nothing

-- | Same as publishBehaviorMetricTickDetailed but allows a fixed occurredAt (e.g. online-minute
-- segment midpoint) so stats sync attributes inside/outside + periodKey to the credited slice.
publishBehaviorMetricTickDetailedAt ::
  ( HedisFlow m r,
    HasKafkaProducer r,
    HasField "ijBehaviorTickPublisherCfg" r (Maybe RideEventsPublisherCfg),
    Metrics.CoreMetrics m
  ) =>
  Id DP.Person ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Text ->
  Maybe [Text] ->
  Maybe Text ->
  Maybe Int ->
  Maybe UTCTime ->
  m ()
publishBehaviorMetricTickDetailedAt personId merchantId merchantOpCityId actionType mbCjmIds mbMetric mbDelta mbOccurredAt = do
  mbCfg <- asks (.ijBehaviorTickPublisherCfg)
  whenJust mbCfg $ \cfg -> do
    now <- getCurrentTime
    let tick =
          BM.BehaviorMetricTick
            { personId = personId.getId,
              merchantId = merchantId.getId,
              merchantOperatingCityId = merchantOpCityId.getId,
              actionType = actionType,
              occurredAt = fromMaybe now mbOccurredAt,
              cjmIds = mbCjmIds,
              metricName = mbMetric,
              delta = mbDelta
            }
    whenJust cfg.redisConfig $ publishToRedis personId.getId actionType tick
    whenJust cfg.kafkaConfig $ publishToKafka personId.getId actionType tick

publishToRedis ::
  (HedisFlow m r, Metrics.CoreMetrics m) =>
  Text ->
  Text ->
  BM.BehaviorMetricTick ->
  RideEventsRedisCfg ->
  m ()
publishToRedis personIdT actionType tick cfg
  | cfg.shardCount <= 0 = do
    logError $
      "ij-behavior-tick.publish-skipped invalid shardCount="
        <> show cfg.shardCount
        <> " personId="
        <> personIdT
    Metrics.incrementGenericMetrics "ij_behavior_tick_publish_failed"
  | otherwise = do
    result <- try @_ @SomeException $ do
      let shardId = hash personIdT `mod` cfg.shardCount
          streamName = cfg.streamPrefix <> show shardId
          payload = BSL.toStrict (A.encode tick)
      void $ Hedis.xAdd streamName "*" [("payload", payload)]
      logInfo $
        "ij-behavior-tick.published personId="
          <> personIdT
          <> " actionType="
          <> actionType
          <> " stream="
          <> streamName
    case result of
      Right () -> Metrics.incrementGenericMetrics "ij_behavior_tick_published"
      Left e -> do
        logError $
          "ij-behavior-tick.publish-failed personId="
            <> personIdT
            <> " actionType="
            <> actionType
            <> " err="
            <> show e
        Metrics.incrementGenericMetrics "ij_behavior_tick_publish_failed"

publishToKafka ::
  (HedisFlow m r, HasKafkaProducer r, Metrics.CoreMetrics m) =>
  Text ->
  Text ->
  BM.BehaviorMetricTick ->
  RideEventsKafkaCfg ->
  m ()
publishToKafka personIdT actionType tick cfg = do
  result <- try @_ @SomeException $ do
    produceMessage (cfg.kafkaTopic, Just (TE.encodeUtf8 personIdT)) tick
    logInfo $
      "ij-behavior-tick.kafka-published personId="
        <> personIdT
        <> " actionType="
        <> actionType
        <> " topic="
        <> cfg.kafkaTopic
  case result of
    Right () -> Metrics.incrementGenericMetrics "ij_behavior_tick_kafka_published"
    Left e -> do
      logError $
        "ij-behavior-tick.kafka-publish-failed personId="
          <> personIdT
          <> " actionType="
          <> actionType
          <> " err="
          <> show e
      Metrics.incrementGenericMetrics "ij_behavior_tick_kafka_publish_failed"
