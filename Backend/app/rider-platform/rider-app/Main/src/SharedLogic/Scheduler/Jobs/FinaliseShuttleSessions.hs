-- | Corporate shuttle: the job after the cancellation windows. Each run, per city:
--
-- * finalises every session whose window has closed (tomorrow's morning once morningCutoff has passed today, today's
--   evening once eveningCutoff has): its plan is recomputed for the riders still coming and every rider's trip recorded;
-- * does not issue tickets: ops load the recomputed feed into GIMS, then the control centre's Fetch from GIMS issues them
--   (postShuttleInterestSessionAssign), so no ticket is issued on routes GIMS served before the new ones were approved.
--
-- Morning and evening are processed apart. Runs on the rider-app environment (ticket booking is an app-level flow).
module SharedLogic.Scheduler.Jobs.FinaliseShuttleSessions
  ( finaliseShuttleSessions,
  )
where

import Data.Containers.ListUtils (nubOrd)
import qualified Data.Time as DT
import qualified Domain.Action.Dashboard.AppManagement.ShuttleInterest as DShuttleSession
import qualified Domain.Types.ShuttleTrip as DShuttleTrip
import qualified Environment
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Scheduler
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import SharedLogic.JobScheduler
import qualified SharedLogic.SharedCabPass as SharedCabPass
import qualified SharedLogic.SharedCabPassRules as Rules
import Storage.Beam.SchedulerJob ()

finaliseShuttleSessions :: Job 'FinaliseShuttleSessions -> Environment.Flow ExecutionResult
finaliseShuttleSessions Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) $ do
  let jobData = jobInfo.jobData
      cityId = jobData.merchantOperatingCityId
      cfg = jobData.config
  timeDiff <- SharedCabPass.cityTimeDiff cityId
  now <- getCurrentTime
  let today = Rules.localDay timeDiff now
      tomorrow = DT.addDays 1 today
      timeNow = DT.timeToTimeOfDay (DT.utctDayTime (addUTCTime (fromIntegral timeDiff.getSeconds) now))
      closed = [(tomorrow, DShuttleTrip.MORNING) | timeNow >= cfg.morningCutoff] <> [(today, DShuttleTrip.EVENING) | timeNow >= cfg.eveningCutoff]
      -- the city's local time of day today, as UTC
      cutoffAt t = addUTCTime (negate (fromIntegral timeDiff.getSeconds)) (DT.UTCTime today (DT.timeOfDayToTime t))
  -- the windows this run works to, for the control centre (its countdown)
  DShuttleSession.saveCutoff cityId tomorrow DShuttleTrip.MORNING (cutoffAt cfg.morningCutoff)
  DShuttleSession.saveCutoff cityId today DShuttleTrip.EVENING (cutoffAt cfg.eveningCutoff)
  -- the demo window: one chosen date and session, closing at its own time
  let target = (,,) <$> cfg.targetDate <*> cfg.targetSession <*> cfg.targetCutoff
      targetClosed = [(d, s) | Just (d, s, c) <- [target], now >= c]
  forM_ target $ \(d, s, c) -> DShuttleSession.saveCutoff cityId d s c
  -- one session failing (e.g. the city's plan still being worked out) must not stop the others or the chain
  forM_ (nubOrd (closed <> targetClosed)) $ \(date, session) -> step "finalise" date session (DShuttleSession.finaliseSession cityId date session)
  -- tickets are not issued here: only when ops load the recomputed routes into GIMS and ask for them (the control centre's
  -- Fetch from GIMS), so a ticket is never issued on routes GIMS served before the new ones were approved
  scheduleNext jobData
  pure Complete
  where
    step name date session action =
      withTryCatch "FinaliseShuttleSessions:step" action >>= \case
        Right () -> pure ()
        Left err -> logError $ "FinaliseShuttleSessions: " <> name <> " " <> show date <> " " <> show session <> " failed: " <> show err

-- | One next run per city per interval, however many times this run is triggered.
scheduleNext :: FinaliseShuttleSessionsJobData -> Environment.Flow ()
scheduleNext jobData = do
  let interval = max 60 jobData.config.intervalSeconds
      lockKey = "FinaliseShuttleSessions:nextRun:" <> jobData.merchantOperatingCityId.getId
  claimed <- Hedis.tryLockRedis lockKey (interval - 30)
  when claimed $
    withTryCatch "FinaliseShuttleSessions:scheduleNext" (createJobIn @_ @'FinaliseShuttleSessions (Just jobData.merchantId) (Just jobData.merchantOperatingCityId) (fromIntegral interval) jobData) >>= \case
      Right () -> pure ()
      Left err -> do
        void $ Hedis.del lockKey
        throwM err
