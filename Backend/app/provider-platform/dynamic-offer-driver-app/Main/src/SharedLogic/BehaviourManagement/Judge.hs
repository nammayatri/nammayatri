{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The judge: after a rider complaint or a low rating (an offence in a behaviour's events
-- window), runs that behaviour's rulebook, but never while the driver is on a ride. An offence marks its
-- behaviour pending for the driver; one 'JudgeBehaviour' job per driver then runs every
-- pending behaviour, at ride end or 5 minutes after the offence when the driver is free.
-- The pending set and the "job scheduled" flag live in the master-cloud Redis cell, so the
-- ride-end hook and the job can run in either cloud.
module SharedLogic.BehaviourManagement.Judge
  ( markJudgePending,
    scheduleJudgeIfPending,
    readJudgePending,
    claimJudgePending,
    clearJudgeScheduled,
    judgeRunOrder,
    judgeCooldownTags,
  )
where

import qualified Domain.Types.DriverInformation as DI
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Scheduler.Environment (JobCreator)
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import qualified Lib.Yudhishthira.Types as LYT
import SharedLogic.Allocator (AllocatorJobType (..), JudgeBehaviourJobData (..))
import qualified SharedLogic.BehaviourManagement.Packs as Packs
import qualified Storage.Queries.DriverInformation as QDI

-- | Wait between an offence reported while the driver is free (or a ride end with offences
-- pending) and the judge run. Hard-coded on purpose (no config).
judgeDelay :: NominalDiffTime
judgeDelay = 5 * 60

-- | A pending set expires this long after its last offence; a driver not judged by then is
-- judged on the next offence (the offences stay in the events window). It must outlast the ride
-- an offence was reported on (no job is created until that ride ends), so it covers long rental
-- and intercity rides, and a driver whose ride was cancelled until his next ride end.
judgePendingTtlSeconds :: Int
judgePendingTtlSeconds = 24 * 60 * 60

-- | Life of the "job scheduled" flag: longer than 'judgeDelay' plus scheduler lag, so new
-- offences join the waiting job instead of creating a second one.
judgeScheduledTtlSeconds :: Int
judgeScheduledTtlSeconds = 15 * 60

-- | Redis set of the driver's pending behaviours, each stored as the domain's 'show' text.
judgePendingKey :: Id DP.Person -> Text
judgePendingKey driverId = "judge-pending:" <> driverId.getId

judgeScheduledKey :: Id DP.Person -> Text
judgeScheduledKey driverId = "judge-scheduled:" <> driverId.getId

-- | The behaviours the judge runs, most severe first. While an overlay is on screen the driver
-- app discards new ones, so the first overlay of a run is the one the driver sees: the most
-- severe behaviour's. Only these are judged: any other domain is never marked pending, and one
-- found in the set is removed. A new behaviour must be added here (and to the cooldown-tag table).
judgeRunOrder :: [LYT.LogicDomain]
judgeRunOrder =
  [ LYT.DRUNK_DRIVE_BEHAVIOR,
    LYT.VEHICLE_UNSAFE_BEHAVIOR,
    LYT.UNHYGIENIC_VEHICLE_BEHAVIOR,
    LYT.ISSUE_BREACH_BEHAVIOR,
    LYT.TOLL_ISSUE_BEHAVIOR,
    LYT.AC_RESTRICTION_BEHAVIOR,
    LYT.RATING_BEHAVIOR
  ]

-- Cooldown tags are hard-coded per behaviour on purpose. The cooldown key is
-- bt:cooldown:<EntityType>:<entityId>:<tag> and has no behaviour in it, so a tag
-- shared by two behaviours would let one behaviour's cooldown suppress the
-- other's rungs (e.g. an extra-fare cooldown acting as a cancellation cooldown).
-- Keep every tag unique to its behaviour, and add the same tags to the CC
-- catalog (cooldownTags) and to Visibility.blockReasonTags.
judgeCooldownTagTable :: [(LYT.LogicDomain, [Text])]
judgeCooldownTagTable =
  [ (LYT.AC_RESTRICTION_BEHAVIOR, []),
    (LYT.TOLL_ISSUE_BEHAVIOR, []),
    (LYT.ISSUE_BREACH_BEHAVIOR, ["ExtraFareDaily", "ExtraFareWeekly", "ExtraFareEvents"]),
    (LYT.UNHYGIENIC_VEHICLE_BEHAVIOR, []),
    (LYT.VEHICLE_UNSAFE_BEHAVIOR, []),
    (LYT.DRUNK_DRIVE_BEHAVIOR, []),
    (LYT.RATING_BEHAVIOR, ["LOW_RATING_BLOCK"])
  ]

-- | The cooldown tags the judge passes to a behaviour's rules; none for a domain not in the table.
judgeCooldownTags :: LYT.LogicDomain -> [Text]
judgeCooldownTags domain = fromMaybe [] $ lookup domain judgeCooldownTagTable

-- | Marks a behaviour pending for the driver after an offence (a '1' in its events window) and,
-- if the driver is free, schedules the judge in 5 minutes; on a ride, the ride end schedules it.
-- Only the judge's own behaviours ('judgeRunOrder') are marked; one with no events window is not
-- marked either (the judge would only skip it).
-- Never throws (errors are logged); callers fork it.
markJudgePending ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, JobCreator r m) =>
  Id DP.Person ->
  Id DMOC.MerchantOperatingCity ->
  LYT.LogicDomain ->
  m ()
markJudgePending driverId merchantOpCityId domain
  | domain `notElem` judgeRunOrder =
    logWarning $ "Judge: " <> show domain <> " not marked pending for driver " <> driverId.getId <> " because it is not one of the judge's behaviours (judgeRunOrder)"
  | isNothing (Packs.findEventsSupport domain) =
    logDebug $ "Judge: " <> show domain <> " not marked pending for driver " <> driverId.getId <> " because its pack has no events window (eventsSupport)"
  | otherwise = do
    result <- try @_ @SomeException $ do
      -- sAddExp logs and swallows its own Redis errors; the job then finds the set empty.
      Redis.runInMasterCloudRedisCellWithCrossAppRedis $
        Redis.sAddExp (judgePendingKey driverId) [show domain :: Text] judgePendingTtlSeconds
      mbDriverInfo <- QDI.findById driverId
      case mbDriverInfo of
        Nothing -> logError $ "Judge: offence for " <> show domain <> " left pending without a job because driver information was not found for driver " <> driverId.getId
        Just driverInfo
          | driverInfo.onRide -> logInfo $ "Judge: " <> show domain <> " pending for driver " <> driverId.getId <> "; on a ride, so the ride end schedules the judge"
          | otherwise -> scheduleJudge driverId merchantOpCityId
    case result of
      Right () -> pure ()
      Left err -> logError $ "Judge: marking " <> show domain <> " pending failed for driver " <> driverId.getId <> ": " <> show err

-- | Ride-end hook: schedules the judge in 5 minutes if the driver has offences pending. One Redis
-- read, no DB query. Never throws (errors are logged).
scheduleJudgeIfPending ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, JobCreator r m) =>
  Id DP.Person ->
  Id DMOC.MerchantOperatingCity ->
  m ()
scheduleJudgeIfPending driverId merchantOpCityId = do
  result <- try @_ @SomeException $ do
    pending <- readJudgePending driverId
    unless (null pending) $ scheduleJudge driverId merchantOpCityId
  case result of
    Right () -> pure ()
    Left err -> logError $ "Judge: ride-end check of pending offences failed for driver " <> driverId.getId <> ": " <> show err

-- | Creates the driver's judge job unless one is already due (coalescing flag). The job is
-- created outside the master-cell wrapper: the wrapper also swaps the Redis connection the
-- scheduler writes jobs to, which would put the job in the master cloud's scheduler set.
scheduleJudge ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, JobCreator r m) =>
  Id DP.Person ->
  Id DMOC.MerchantOperatingCity ->
  m ()
scheduleJudge driverId merchantOpCityId = do
  flagSet <-
    Redis.runInMasterCloudRedisCellWithCrossAppRedis $
      Redis.setNxExpire (judgeScheduledKey driverId) judgeScheduledTtlSeconds ("1" :: Text)
  if flagSet
    then do
      created <-
        try @_ @SomeException $
          createJobIn @_ @'JudgeBehaviour Nothing (Just merchantOpCityId) judgeDelay $
            JudgeBehaviourJobData {driverId = driverId, merchantOperatingCityId = merchantOpCityId}
      case created of
        Right () -> logInfo $ "Judge: job scheduled in " <> show judgeDelay <> " for driver " <> driverId.getId
        Left err -> do
          logError $ "Judge: job creation failed for driver " <> driverId.getId <> "; clearing the job-scheduled flag so the next ride end or offence can schedule one: " <> show err
          -- Without this the flag would block every new job for up to 15 min with none due. A failed
          -- delete is logged on its own and leaves the flag to expire; the original error is rethrown.
          cleared <- try @_ @SomeException $ Redis.runInMasterCloudRedisCellWithCrossAppRedis $ Redis.del (judgeScheduledKey driverId)
          case cleared of
            Right () -> pure ()
            Left delErr -> logError $ "Judge: could not clear the job-scheduled flag for driver " <> driverId.getId <> " (it expires within 15 min): " <> show delErr
          throwM err
    else logInfo $ "Judge: no new job for driver " <> driverId.getId <> " because the job-scheduled flag is already set (a job is due) or could not be written"

-- | The driver's pending set as stored (domain 'show' text).
readJudgePending :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DP.Person -> m [Text]
readJudgePending driverId =
  Redis.runInMasterCloudRedisCellWithCrossAppRedis $ Redis.sMembers @Text (judgePendingKey driverId)

-- | Takes one member out of the pending set. True only if this call removed it, so two runs for
-- one driver never judge the same behaviour. A Redis error counts as not taken.
claimJudgePending :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DP.Person -> Text -> m Bool
claimJudgePending driverId member =
  (== 1) <$> Redis.runInMasterCloudRedisCellWithCrossAppRedis (Redis.srem (judgePendingKey driverId) [member])

-- | Clears the "job scheduled" flag at the start of a run, so an offence during the run can
-- schedule the next one.
clearJudgeScheduled :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DP.Person -> m ()
clearJudgeScheduled driverId =
  Redis.runInMasterCloudRedisCellWithCrossAppRedis $ Redis.del (judgeScheduledKey driverId)
