{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# LANGUAGE AllowAmbiguousTypes #-}

module Lib.Scheduler.JobStorageType.SchedulerType where

import qualified Data.ByteString as BS
import qualified Data.Map as M
import Data.Singletons
import Kernel.Beam.Functions (FromTType'')
import Kernel.Prelude
import Kernel.Tools.Metrics.CoreMetrics.Types
import Kernel.Types.Id
import Kernel.Utils.Common
import Kernel.Utils.Time ()
import Lib.Scheduler.Environment
import qualified Lib.Scheduler.JobStorageType.DB.Queries as DBQ
import qualified Lib.Scheduler.JobStorageType.DB.Table as BeamST
import qualified Lib.Scheduler.JobStorageType.Redis.Queries as RQ
import Lib.Scheduler.Types

createJob ::
  forall t (e :: t) m r.
  (JobFlow t e, JobCreator r m) =>
  Maybe (Id (MerchantType t)) ->
  Maybe (Id (MerchantOperatingCityType t)) ->
  JobContent e ->
  m ()
createJob merchantId merchantOperatingCityId jobData = do
  maxShards <- asks (.maxShards)
  schedulerType <- asks (.schedulerType)
  uuid <- generateGUIDText
  let jobType = show $ fromSing (sing :: Sing e)
  case schedulerType of
    RedisBased -> do
      longRunning <- isLongRunning jobType
      logDebug $ "LONG RUNNING " <> show longRunning
      if longRunning
        then do
          DBQ.createJob @t @e merchantId merchantOperatingCityId uuid maxShards jobData
          RQ.createJob @t @e merchantId merchantOperatingCityId uuid maxShards jobData
        else do
          RQ.createJob @t @e merchantId merchantOperatingCityId uuid maxShards jobData
    DbBased -> do
      logDebug "DB BASED JOB "
      DBQ.createJob @t @e merchantId merchantOperatingCityId uuid maxShards jobData

createJobIn ::
  forall t (e :: t) m r.
  (JobFlow t e, JobCreator r m) =>
  Maybe (Id (MerchantType t)) ->
  Maybe (Id (MerchantOperatingCityType t)) ->
  NominalDiffTime ->
  JobContent e ->
  m ()
createJobIn merchantId merchantOperatingCityId inTime jobData = do
  maxShards <- asks (.maxShards)
  schedulerType <- asks (.schedulerType)
  uuid <- generateGUIDText
  let jobType = show $ fromSing (sing :: Sing e)
  case schedulerType of
    RedisBased -> do
      longRunning <- isLongRunning jobType
      logDebug $ "LONG RUNNING " <> show longRunning <> " " <> show (jobType)
      if longRunning
        then do
          logDebug $ "CREATE JOB IN DB" <> show (jobType)
          DBQ.createJobIn @t @e merchantId merchantOperatingCityId uuid inTime maxShards jobData
          RQ.createJobIn @t @e merchantId merchantOperatingCityId uuid inTime maxShards jobData
        else do
          logDebug $ "CREATE JOB IN REDIS" <> show (jobType)
          RQ.createJobIn @t @e merchantId merchantOperatingCityId uuid inTime maxShards jobData
    DbBased -> do
      logDebug $ "CREATE JOB IN DB_BASED_SCHEDULER" <> show (jobType)
      DBQ.createJobIn @t @e merchantId merchantOperatingCityId uuid inTime maxShards jobData

-- | 'createJobIn' for a caller that has to know whether the job is stored: it throws when the write failed.
-- A long-running job is written to the DB first, so after a throw that copy may exist and run later.
createJobInOrThrow ::
  forall t (e :: t) m r.
  (JobFlow t e, JobCreator r m) =>
  Maybe (Id (MerchantType t)) ->
  Maybe (Id (MerchantOperatingCityType t)) ->
  NominalDiffTime ->
  JobContent e ->
  m ()
createJobInOrThrow merchantId merchantOperatingCityId inTime jobData = do
  maxShards <- asks (.maxShards)
  schedulerType <- asks (.schedulerType)
  uuid <- generateGUIDText
  let createInDb = DBQ.createJobIn @t @e merchantId merchantOperatingCityId uuid inTime maxShards jobData
  case schedulerType of
    RedisBased -> do
      whenM (isLongRunning . show $ fromSing (sing :: Sing e)) createInDb
      RQ.createJobInOrThrow @t @e merchantId merchantOperatingCityId uuid inTime maxShards jobData
    DbBased -> createInDb

createJobInWithCheck ::
  forall t (e :: t) m r.
  (JobFlow t e, JobCreator r m, FromTType'' BeamST.SchedulerJob (AnyJob t), ToJSON (JobContent e)) =>
  Maybe (Id (MerchantType t)) ->
  Maybe (Id (MerchantOperatingCityType t)) ->
  NominalDiffTime ->
  UTCTime ->
  UTCTime ->
  Text ->
  Maybe Int ->
  JobContent e ->
  m ()
createJobInWithCheck merchantId merchantOperatingCityId inTime minScheduleTime maxScheduleTime jobType upperLimit jobData = do
  jobs <- DBQ.getJobByTypeTimeAndData @t @e jobType minScheduleTime maxScheduleTime jobData
  case upperLimit of
    Just uL -> do
      if length jobs >= uL
        then pure ()
        else createJobIn @_ @e merchantId merchantOperatingCityId inTime jobData
    Nothing ->
      createJobIn @_ @e merchantId merchantOperatingCityId inTime jobData

isLongRunning :: (HasJobInfoMap r, JobMonad r m) => Text -> m Bool
isLongRunning jType = do
  jobInfoMap <- asks (.jobInfoMap)
  logDebug $ "jobInfoMap : " <> show jobInfoMap
  let jobInfoMapping = jobInfoMap
  pure $ fromMaybe False (M.lookup jType jobInfoMapping)

createJobByTime ::
  forall t (e :: t) m r.
  (JobFlow t e, JobCreator r m) =>
  Maybe (Id (MerchantType t)) ->
  Maybe (Id (MerchantOperatingCityType t)) ->
  UTCTime ->
  JobContent e ->
  m ()
createJobByTime merchantId merchantOperatingCityId byTime jobData = do
  maxShards <- asks (.maxShards)
  schedulerType <- asks (.schedulerType)
  uuid <- generateGUIDText
  let jobType = show $ fromSing (sing :: Sing e)
  case schedulerType of
    RedisBased -> do
      longRunning <- isLongRunning jobType
      logDebug $ "LONG RUNNING " <> show longRunning
      if longRunning
        then do
          DBQ.createJobByTime @t @e merchantId merchantOperatingCityId uuid byTime maxShards jobData
          RQ.createJobByTime @t @e merchantId merchantOperatingCityId uuid byTime maxShards jobData
        else do
          RQ.createJobByTime @t @e merchantId merchantOperatingCityId uuid byTime maxShards jobData
    DbBased -> do
      logDebug "DB BASED JOB "
      DBQ.createJobByTime @t @e merchantId merchantOperatingCityId uuid byTime maxShards jobData

findAll :: forall t m r. (FromTType'' BeamST.SchedulerJob (AnyJob t), JobExecutor r m, JobProcessor t) => m [AnyJob t]
findAll = do
  schedulerType <- asks (.schedulerType)
  case schedulerType of
    RedisBased -> RQ.findAll
    DbBased -> DBQ.findAll

findById :: forall t m r. (FromTType'' BeamST.SchedulerJob (AnyJob t), JobExecutor r m, JobProcessor t) => Id AnyJob -> m (Maybe (AnyJob t))
findById id = do
  schedulerType <- asks (.schedulerType)
  case schedulerType of
    RedisBased -> RQ.findById id
    DbBased -> DBQ.findById id

getTasksById :: forall t m r. (FromTType'' BeamST.SchedulerJob (AnyJob t), JobExecutor r m, JobProcessor t) => [Id AnyJob] -> m [AnyJob t]
getTasksById jobs = do
  schedulerType <- asks (.schedulerType)
  case schedulerType of
    RedisBased -> RQ.getTasksById jobs
    DbBased -> DBQ.getTasksById jobs

getJobByTypeAndScheduleTime :: forall t m r. (FromTType'' BeamST.SchedulerJob (AnyJob t), JobMonad r m, JobProcessor t, HasJobInfoMap r) => Text -> Maybe Text -> UTCTime -> UTCTime -> m [AnyJob t]
getJobByTypeAndScheduleTime jobType mbMerchantOperatingCityId minScheduleTime maxScheduleTime = do
  schedulerType <- asks (.schedulerType)
  case schedulerType of
    RedisBased -> do
      longRunning <- isLongRunning jobType
      logDebug $ "LONG RUNNING " <> show longRunning <> " getJobByTypeAndScheduleTime: " <> show jobType <> " merchantOperatingCityId: " <> show mbMerchantOperatingCityId <> " minScheduleTime: " <> show minScheduleTime <> " maxScheduleTime: " <> show maxScheduleTime
      if longRunning
        then do
          DBQ.getJobByTypeAndScheduleTime jobType mbMerchantOperatingCityId minScheduleTime maxScheduleTime
        else do
          RQ.getJobByTypeAndScheduleTime jobType mbMerchantOperatingCityId minScheduleTime maxScheduleTime
    DbBased -> DBQ.getJobByTypeAndScheduleTime jobType mbMerchantOperatingCityId minScheduleTime maxScheduleTime

getReadyTasks ::
  forall t m r.
  (FromTType'' BeamST.SchedulerJob (AnyJob t), JobExecutor r m, JobProcessor t, HasField "version" r DeploymentVersion) =>
  Maybe Int ->
  m [(AnyJob t, BS.ByteString)]
getReadyTasks mbMaxShards = do
  schedulerType <- asks (.schedulerType)
  case schedulerType of
    RedisBased -> RQ.getReadyTasks mbMaxShards
    DbBased -> DBQ.getReadyTasks mbMaxShards

getReadyTask ::
  forall t m r.
  ( FromTType'' BeamST.SchedulerJob (AnyJob t),
    JobExecutor r m,
    JobProcessor t,
    HasField "consumerId" r Text,
    HasField "consumerName" r Text,
    HasField "version" r DeploymentVersion,
    MonadThrow m,
    Log m,
    HasField "block" r Integer,
    HasField "readCount" r Integer
  ) =>
  m [(AnyJob t, BS.ByteString)]
getReadyTask = do
  schedulerType <- asks (.schedulerType)
  case schedulerType of
    RedisBased -> RQ.getReadyTask
    DbBased -> DBQ.getReadyTask

-- Returns how many queued Redis copies were removed. Copies the producer has
-- already moved onto the stream are not reachable, so callers must still guard
-- execution of a deleted job.
deleteJob :: forall m r. (JobCreator r m) => Text -> Id AnyJob -> UTCTime -> m Int
deleteJob jobType id scheduledAt = do
  schedulerType <- asks (.schedulerType)
  case schedulerType of
    RedisBased -> do
      whenM (isLongRunning jobType) $ DBQ.deleteById id
      RQ.removeQueuedCopies id scheduledAt
    DbBased -> DBQ.deleteById id $> 0

updateStatus :: forall m r. (JobExecutor r m, HasField "jobInfoMap" r (M.Map Text Bool)) => Text -> JobStatus -> Id AnyJob -> m ()
updateStatus jobType status id = do
  schedulerType <- asks (.schedulerType)
  case schedulerType of
    RedisBased -> do
      bool
        ( RQ.updateStatus status id
        )
        ( do
            DBQ.updateStatus status id
            RQ.updateStatus status id
        )
        =<< isLongRunning jobType
    DbBased -> DBQ.updateStatus status id

markAsComplete :: forall m r. (JobExecutor r m, HasField "jobInfoMap" r (M.Map Text Bool)) => Text -> Id AnyJob -> m ()
markAsComplete jobType id = do
  schedulerType <- asks (.schedulerType)
  case schedulerType of
    RedisBased -> do
      bool
        ( RQ.markAsComplete id
        )
        ( do
            DBQ.markAsComplete id
            RQ.markAsComplete id
        )
        =<< isLongRunning jobType
    DbBased -> DBQ.markAsComplete id

markAsFailed :: forall m r. (JobExecutor r m, HasField "jobInfoMap" r (M.Map Text Bool)) => Text -> Id AnyJob -> m ()
markAsFailed jobType id = do
  schedulerType <- asks (.schedulerType)
  case schedulerType of
    RedisBased -> do
      bool
        ( RQ.markAsFailed id
        )
        ( do
            DBQ.markAsFailed id
            RQ.markAsFailed id
        )
        =<< isLongRunning jobType
    DbBased -> DBQ.markAsFailed id

updateErrorCountAndFail :: forall m r. (JobExecutor r m, HasField "jobInfoMap" r (M.Map Text Bool), Forkable m, CoreMetrics m) => Text -> Id AnyJob -> Int -> m ()
updateErrorCountAndFail jobType id errorCount = do
  fork "" $ incrementSchedulerFailureCounter ("Scheduler_" <> show jobType)
  schedulerType <- asks (.schedulerType)
  case schedulerType of
    RedisBased -> do
      bool
        ( RQ.updateErrorCountAndFail id errorCount
        )
        ( do
            DBQ.updateErrorCountAndFail id errorCount
            RQ.updateErrorCountAndFail id errorCount
        )
        =<< isLongRunning jobType
    DbBased -> DBQ.updateErrorCountAndFail id errorCount

reSchedule :: forall m r t. (JobExecutor r m, HasField "jobInfoMap" r (M.Map Text Bool)) => Text -> AnyJob t -> UTCTime -> m ()
reSchedule jobType (AnyJob x) time = do
  let id = x.id
      job = AnyJob x {revivalCount = 0}
  schedulerType <- asks (.schedulerType)
  case schedulerType of
    RedisBased -> do
      bool
        ( RQ.reSchedule job time
        )
        ( do
            DBQ.reSchedule id time
            RQ.reSchedule job time
        )
        =<< isLongRunning jobType
    DbBased -> DBQ.reSchedule id time

updateFailureCount :: forall m r. (JobExecutor r m, HasField "jobInfoMap" r (M.Map Text Bool)) => Text -> Id AnyJob -> Int -> m ()
updateFailureCount jobType id failureCount = do
  schedulerType <- asks (.schedulerType)
  case schedulerType of
    RedisBased -> do
      bool
        ( RQ.updateFailureCount id failureCount
        )
        ( do
            DBQ.updateFailureCount id failureCount
            RQ.updateFailureCount id failureCount
        )
        =<< isLongRunning jobType
    DbBased -> DBQ.updateFailureCount id failureCount

reScheduleOnError :: forall m r t. (JobExecutor r m, HasField "jobInfoMap" r (M.Map Text Bool)) => Text -> AnyJob t -> Int -> UTCTime -> m ()
reScheduleOnError jobType job@(AnyJob x) newCountValue time = do
  let id = x.id
  schedulerType <- asks (.schedulerType)
  case schedulerType of
    RedisBased -> do
      bool
        ( RQ.reScheduleOnError job newCountValue time
        )
        ( do
            DBQ.reScheduleOnError id newCountValue time
            RQ.reScheduleOnError job newCountValue time
        )
        =<< isLongRunning jobType
    DbBased -> DBQ.reScheduleOnError id newCountValue time
