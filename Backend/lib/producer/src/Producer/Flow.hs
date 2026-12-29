{-# OPTIONS_GHC -Wno-orphans #-}

module Producer.Flow where

import qualified Data.Aeson as Ae
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BSL
import Data.List (partition)
import qualified Data.Map as M
import Data.Singletons
import qualified Data.Text.Encoding as TE
import qualified Data.Time as T hiding (getCurrentTime)
import qualified Data.UUID as UU
import Environment
import Kernel.Beam.Functions (createWithKVScheduler, updateWithKVScheduler)
import Kernel.Prelude
import Kernel.Storage.Hedis.AppPrefixes (riderAppPrefix)
import qualified Kernel.Storage.Hedis.Config as HedisConfig
import qualified Kernel.Storage.Hedis.Queries as Hedis
import Kernel.Tools.Metrics.CoreMetrics (addSchedulerProducerStageCount)
import Kernel.Types.CacheFlow
import Kernel.Types.Error
-- import qualified EulerHS.Language as L
import Kernel.Types.Flow ()
import Kernel.Types.Id
import Kernel.Types.MonadGuid
import qualified Kernel.Types.Time as Fields
import Kernel.Utils.Common (Forkable (fork), GuidLike (generateGUID), Milliseconds (Milliseconds), MonadTime (getCurrentTime), fromMaybeM, getCurrentTimestamp, logDebug, logError, threadDelayMilliSec, withTryCatch)
import Kernel.Utils.DatastoreLatencyCalculator
import Kernel.Utils.Time ()
import Lib.Scheduler.JobStorageType.DB.Queries (getPendingStuckJobs)
import qualified Lib.Scheduler.JobStorageType.DB.Table as BeamST hiding (Id)
import Lib.Scheduler.Metrics (ReviverJobStatus (..), ReviverStage (..), addReviverStageCount, incrementReviverJobCounter)
import Lib.Scheduler.Types as ST
import Producer.SchedulerJob ()
import qualified Sequelize as Se
import SharedLogic.Allocator
import "rider-app" SharedLogic.FavouriteBusLive.Types (LiveRoute (..))
import "rider-app" SharedLogic.FavouriteBusLive.Watcher (resetStalledGauge, reviveStalledRoutes)
import "rider-app" SharedLogic.JobScheduler (FavouriteBusRouteTickJobData (..), RiderJobType (..))

producerLockKey :: Text
producerLockKey = "Producer:Lock:key"

reviverLockKey :: Text
reviverLockKey = "Reviver:Lock:Key"

favBusWatcherLockKey :: Text
favBusWatcherLockKey = "FavBusWatcher:Lock:Key"

myShardKey :: Text
myShardKey = "MyShard:Key"

getMyShardKey :: Flow Text
getMyShardKey = do
  maxShards <- asks (.maxShards)
  myShardId <- (`mod` maxShards) . fromIntegral <$> Hedis.incr Hedis.ApproxCounter myShardKey
  return $ show myShardId

getShardedKey :: Text -> Text -> Text
getShardedKey key shardId = key <> "{" <> shardId <> "}"

runProducer :: Flow ()
runProducer = do
  myShardId <- getMyShardKey
  Hedis.whenWithLockRedis (getShardedKey producerLockKey myShardId) 10 $ do
    someErr <-
      withTryCatch "produceMessages:producerFlow" $ do
        (_, diff) <- withTimeGeneric "producer" $ do
          producerTimestampKeyPrefix <- asks (.producerTimestampKey)
          let producerTimestampKey = getShardedKey producerTimestampKeyPrefix myShardId
          startTime <- getTime producerTimestampKey
          endTime <- getCurrentTimestamp
          setName <- asks (.schedulerSetName)
          let myShardSetKey = getShardedKey setName myShardId
          currentJobs <- Hedis.withNonCriticalCrossAppRedis $ Hedis.zRangeByScoreByCount myShardSetKey startTime endTime 0 10000 -- 10,000 limit is good enough for a poor pod
          logDebug $ "Job chunks produced to be inserted into stream : " <> show currentJobs
          addSchedulerProducerStageCount "picked_from_set" (length currentJobs)
          result <- insertIntoStream currentJobs
          Hedis.set producerTimestampKey endTime
          logDebug $ "Jobs inserted into stream with timeStamp :" <> show result
          Hedis.withNonCriticalCrossAppRedis $ Hedis.zRemRangeByScore myShardSetKey startTime endTime
        waitTimeMilliSec <- asks (.waitTimeMilliSec)
        threadDelayMilliSec . Milliseconds $ max 0 (fromEnum (waitTimeMilliSec - fromIntegral diff) :: Int)
    case someErr of
      Left err -> logError $ show err
      Right _ -> pure ()

runReviver :: ProducerType -> Flow ()
runReviver producerType = do
  addReviverStageCount ReviverTick 1
  reviverInterval <- asks (.reviverInterval)
  T.UTCTime _ todaysDiffTime <- getCurrentTime
  let secondsTillNow = T.diffTimeToPicoseconds todaysDiffTime `div` 1000000000000
      minutesTillNow = secondsTillNow `div` 60
      shouldRunReviver = minutesTillNow `mod` (fromIntegral reviverInterval.getMinutes) == 0
  when shouldRunReviver $ do
    someErr <- withTryCatch "runReviver:reviverFlow" $ do
      gotLock <- Hedis.tryLockRedis reviverLockKey 300
      if gotLock
        then do
          addReviverStageCount ReviverLockAcquired 1
          finally (runReviver' producerType) (Hedis.unlockRedis reviverLockKey)
        else addReviverStageCount ReviverLockMissed 1
    case someErr of
      Left err -> do
        logError $ "reviver pass failed: " <> show err
        addReviverStageCount ReviverPassFailed 1
      Right _ -> pure ()
  threadDelayMilliSec 60000

runFavBusWatcher :: Flow ()
runFavBusWatcher = do
  intervalSecs <- asks (.favBusWatcherIntervalSecs)
  batch <- asks (.favBusWatcherBatch)
  someErr <- withTryCatch "runFavBusWatcher" $ do
    gotLock <- Hedis.tryLockRedis favBusWatcherLockKey intervalSecs
    if gotLock then withRiderAppKeys $ reviveStalledRoutes (fromIntegral batch) reviveRouteTick else resetStalledGauge
  case someErr of
    Left err -> logError $ "fav bus watcher pass failed: " <> show err
    Right _ -> pure ()
  threadDelayMilliSec . Milliseconds $ intervalSecs * 1000

withRiderAppKeys :: Flow a -> Flow a
withRiderAppKeys = local (\env -> env {hedisEnv = withKeys env.hedisEnv, hedisClusterEnv = withKeys env.hedisClusterEnv})
  where
    withKeys hedis = hedis {HedisConfig.keyModifier = riderAppPrefix}

reviveRouteTick :: LiveRoute -> Text -> Flow ()
reviveRouteTick route chainId = do
  now <- getCurrentTime
  uuid <- generateGUIDText
  maxShards <- asks (.maxShards)
  let jobId :: Id AnyJob = Id uuid
      jobShard :: Int = fromIntegral ((\(a, b, c, d) -> a + b + c + d) (UU.toWords (fromJust $ UU.fromText uuid))) `mod` maxShards
      job :: Job 'FavouriteBusRouteTick =
        Job
          { id = jobId,
            parentJobId = jobId,
            scheduledAt = now,
            jobInfo = JobInfo {jobType = sing, jobData = FavouriteBusRouteTickJobData {merchantOperatingCityId = route.cityId, integratedBppConfigId = route.integratedBppConfigId, routeCode = route.routeCode, shard = route.shard, chainId}},
            shardId = jobShard,
            maxErrors = 5,
            createdAt = now,
            updatedAt = now,
            currErrors = 0,
            revivalCount = 0,
            status = Pending,
            merchantId = route.merchantId,
            merchantOperatingCityId = Just route.cityId
          }
  streamName <- asks (.streamName)
  entryId <- asks (.entryId)
  eqId <- generateGUID
  void $ Hedis.withNonCriticalCrossAppRedis $ Hedis.xAdd streamName entryId [(TE.encodeUtf8 eqId, BSL.toStrict (Ae.encode (AnyJob job)))]

countJobTypes :: (JobProcessor t) => ReviverJobStatus -> [AnyJob t] -> Flow ()
countJobTypes reviverStatus jobs =
  forM_ jobs $ \(AnyJob Job {..}) ->
    incrementReviverJobCounter (show (fromSing $ jobType jobInfo)) reviverStatus

mkRunningJobKey :: Text -> Text
mkRunningJobKey jobId = "RunnningJob:" <> jobId

getJobTypeText :: (JobProcessor t) => AnyJob t -> Text
getJobTypeText (AnyJob Job {..}) = show (fromSing $ jobType jobInfo)

failJobsBeyondMaxRevivals :: (JobProcessor t) => [AnyJob t] -> Flow [AnyJob t]
failJobsBeyondMaxRevivals jobs = do
  defaultMaxRevivals <- asks (.defaultMaxRevivals)
  maxRevivalsByJobType <- asks (.maxRevivalsByJobType)
  let maxRevivals job = M.findWithDefault defaultMaxRevivals (getJobTypeText job) maxRevivalsByJobType
      isExhausted job@(AnyJob x) = x.revivalCount >= maxRevivals job
      (exhaustedJobs, jobsToRevive) = partition isExhausted jobs
  forM_ exhaustedJobs $ \job@(AnyJob x) -> do
    logError $ "REVIVAL_LIMIT_EXCEEDED jobId=" <> x.id.getId <> " parentJobId=" <> x.parentJobId.getId <> " jobType=" <> getJobTypeText job <> " revivals=" <> show x.revivalCount <> "/" <> show (maxRevivals job)
    updateStatusOfJobs Failed [x.id]
    Hedis.withCrossAppRedis $ Hedis.unlockRedis (mkRunningJobKey x.id.getId)
  countJobTypes ReviverRevivalExhausted exhaustedJobs
  pure jobsToRevive

runReviver' :: ProducerType -> Flow ()
runReviver' producerType = do
  logDebug "Reviver is Running "
  case producerType of
    Driver -> do
      pendingJobs :: [AnyJob AllocatorJobType] <- getFirst100PendingStuckJobs
      countJobTypes ReviverStuckPending pendingJobs
      let jobsIds = map @_ @(Id AnyJob, Id AnyJob) (\(AnyJob Job {..}) -> (id, parentJobId)) pendingJobs
      filteredPendingJobs <- filterM (\(AnyJob Job {..}) -> Hedis.withCrossAppRedis $ Hedis.tryLockRedis (mkRunningJobKey id.getId) 65) pendingJobs
      logDebug $ "Total number of pendingJobs in DB : " <> show (length filteredPendingJobs) <> " Pending (JobsIDs, ParentJobIds) : " <> show jobsIds
      jobsToRevive <- failJobsBeyondMaxRevivals filteredPendingJobs
      newJobsToExecute <-
        forM jobsToRevive $ \(AnyJob x) -> do
          updateStatusOfJobs Revived [x.id]
          now <- getCurrentTime
          uuid <- generateGUIDText
          maxShards <- asks (.maxShards)
          let newid :: (Id AnyJob) = Id uuid
          (AnyJobInfo jobInfo) :: AnyJobInfo AllocatorJobType <- fromMaybeM (InvalidRequest "driver side jobInfo could not be parsed") (restoreAnyJobInfoMain $ storeJobInfo x.jobInfo)
          let shardId :: Int = fromIntegral ((\(a, b, c, d) -> a + b + c + d) (UU.toWords (fromJust $ UU.fromText uuid))) `mod` maxShards
          let newJob =
                Job
                  { id = newid,
                    parentJobId = x.parentJobId,
                    revivalCount = x.revivalCount + 1,
                    scheduledAt = now,
                    jobInfo = jobInfo,
                    shardId = shardId,
                    maxErrors = x.maxErrors,
                    createdAt = now,
                    updatedAt = now,
                    currErrors = 0,
                    status = Pending,
                    merchantId = ST.merchantId x,
                    merchantOperatingCityId = ST.merchantOperatingCityId x
                  }
          createWithKVScheduler $ AnyJob newJob
          -- Release the reviver lock on the old job id here (before the stream insert). The handler locks the
          -- revived job on parentJobId (== old id for root jobs); holding this key would make whenWithLockRedis
          -- skip execution, so the revived job would never run.
          Hedis.withCrossAppRedis $ Hedis.unlockRedis (mkRunningJobKey x.id.getId)
          logDebug $ "Driver side Job Revived and inserted into DB with parentJobId : " <> show x.id <> " JobId : " <> show newid
          pure (AnyJob newJob)
      countJobTypes ReviverRevived newJobsToExecute
      let newJobsToExecute_ = map (BSL.toStrict . Ae.encode) newJobsToExecute
      logDebug $ "Job produced to be inserted into stream of reviver: " <> show newJobsToExecute_
      result <- insertIntoStream newJobsToExecute_
      logDebug $ "Job Revived and inserted into stream with timestamp" <> show result
    Rider -> do
      pendingJobs :: [AnyJob RiderJobType] <- getFirst100PendingStuckJobs
      countJobTypes ReviverStuckPending pendingJobs
      let jobsIds = map @_ @(Id AnyJob, Id AnyJob) (\(AnyJob Job {..}) -> (id, parentJobId)) pendingJobs
      filteredPendingJobs <- filterM (\(AnyJob Job {..}) -> Hedis.withCrossAppRedis $ Hedis.tryLockRedis (mkRunningJobKey id.getId) 65) pendingJobs
      logDebug $ "Total number of pendingJobs in DB : " <> show (length filteredPendingJobs) <> " Pending (JobsIDs, ParentJobIds) : " <> show jobsIds
      jobsToRevive <- failJobsBeyondMaxRevivals filteredPendingJobs
      newJobsToExecute <-
        forM jobsToRevive $ \(AnyJob x) -> do
          updateStatusOfJobs Revived [x.id]
          now <- getCurrentTime
          uuid <- generateGUIDText
          maxShards <- asks (.maxShards)
          let newid :: (Id AnyJob) = Id uuid
          (AnyJobInfo jobInfo) :: AnyJobInfo RiderJobType <- fromMaybeM (InvalidRequest "rider side jobInfo could not be parsed") (restoreAnyJobInfoMain $ storeJobInfo x.jobInfo)
          let shardId :: Int = fromIntegral ((\(a, b, c, d) -> a + b + c + d) (UU.toWords (fromJust $ UU.fromText uuid))) `mod` maxShards
          let newJob =
                Job
                  { id = newid,
                    parentJobId = x.parentJobId,
                    revivalCount = x.revivalCount + 1,
                    scheduledAt = now,
                    jobInfo = jobInfo,
                    shardId = shardId,
                    maxErrors = x.maxErrors,
                    createdAt = now,
                    updatedAt = now,
                    currErrors = 0,
                    status = Pending,
                    merchantId = ST.merchantId x,
                    merchantOperatingCityId = ST.merchantOperatingCityId x
                  }
          createWithKVScheduler $ AnyJob newJob
          -- Release the reviver lock on the old job id here (before the stream insert). The handler locks the
          -- revived job on parentJobId (== old id for root jobs); holding this key would make whenWithLockRedis
          -- skip execution, so the revived job would never run.
          Hedis.withCrossAppRedis $ Hedis.unlockRedis (mkRunningJobKey x.id.getId)
          logDebug $ "Rider sideJob Revived and inserted into DB with parentJobId : " <> show x.id <> " JobId : " <> show newid
          pure (AnyJob newJob)
      countJobTypes ReviverRevived newJobsToExecute
      let newJobsToExecute_ = map (BSL.toStrict . Ae.encode) newJobsToExecute
      logDebug $ "Job produced to be inserted into stream of reviver: " <> show newJobsToExecute_
      result <- insertIntoStream newJobsToExecute_
      logDebug $ "Job Revived and inserted into stream with timestamp" <> show result

insertIntoStream :: [B.ByteString] -> Flow ()
insertIntoStream jobs = do
  streamName <- asks (.streamName)
  entryId <- asks (.entryId)
  forM_ jobs $ \job -> fork "putting into stream" $ do
    eqId <- generateGUID
    let eqIdByteString = TE.encodeUtf8 eqId
    let job_ = job
    let fieldValue = [(eqIdByteString, job_)]
    -- These XADDs are forked and the caller does not wait for them, yet it goes
    -- on to advance the producer watermark and zRemRangeByScore the source
    -- range. A failure here therefore drops the job permanently, so count it
    -- rather than letting it disappear silently.
    res <- try @_ @SomeException $ Hedis.withNonCriticalCrossAppRedis $ Hedis.xAdd streamName entryId fieldValue
    case res of
      Right _ -> addSchedulerProducerStageCount "inserted_to_stream" 1
      Left err -> do
        logError $ "failed to insert job into stream: " <> show err
        addSchedulerProducerStageCount "stream_insert_failed" 1

splitIntoBatches :: Int -> [a] -> [[a]]
splitIntoBatches _ [] = []
splitIntoBatches batchSize xs =
  let (batch, rest) = splitAt batchSize xs
   in batch : splitIntoBatches batchSize rest

getTime :: (CacheFlow m r) => Text -> m Double
getTime producerTimestampKey = do
  begTime <- getCurrentTimestamp
  Hedis.safeGet producerTimestampKey <&> \case
    Just lastTime -> lastTime
    Nothing -> begTime

getFirst100PendingStuckJobs :: (JobProcessor t, HasField "blackListedJobs" AppEnv [Text]) => Flow [AnyJob t]
getFirst100PendingStuckJobs = do
  reviveThreshold <- asks (.reviveThreshold)
  currentTime <- getCurrentTime
  let toTime = T.addUTCTime ((-1) * fromIntegral reviveThreshold) currentTime
  let fromTime = T.addUTCTime ((-1) * (86400 + fromIntegral reviveThreshold)) currentTime
  pendingJobs <- getPendingStuckJobs fromTime toTime (Just 300) (Just 0)
  blacklist <- asks (.blackListedJobs)
  return $ filter (\(AnyJob Job {..}) -> (show $ fromSing jobInfo.jobType) `notElem` blacklist) pendingJobs

updateStatusOfJobs :: JobStatus -> [Id AnyJob] -> Flow ()
updateStatusOfJobs newStatus jobIds = do
  now <- getCurrentTime
  updateWithKVScheduler
    [ Se.Set BeamST.status newStatus,
      Se.Set BeamST.updatedAt (T.utcToLocalTime T.utc now)
    ]
    [Se.Is BeamST.id $ Se.In $ getId <$> jobIds]
