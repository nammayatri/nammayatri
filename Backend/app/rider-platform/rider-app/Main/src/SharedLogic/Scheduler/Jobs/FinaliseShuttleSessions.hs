-- | Corporate shuttle: the job that fixes each session's plan. Each run, per city:
--
-- * puts everyone riding a session whose cancellation window is still open on their base route (shuttle_trip, SCHEDULED);
-- * finalises every session whose window has closed: showRideBeforeSec (the city's rider_config.corporateShuttleConfig) before
--   its first shuttle leaves. FR and DR are computed from the base in GIMS for the riders still coming, for ops to confirm one
--   in the control centre. Nobody can cancel or move after it;
-- * confirms a closed session nobody confirmed by confirmBeforeSec before its first shuttle on the feed's default plan;
-- * sends a confirmed session's trips to the driver platform again until they are all its runs;
-- * does not issue tickets.
--
-- Morning and evening are processed apart. Runs on the rider-app environment (ticket booking is an app-level flow).
module SharedLogic.Scheduler.Jobs.FinaliseShuttleSessions
  ( finaliseShuttleSessions,
  )
where

import Data.Containers.ListUtils (nubOrd)
import qualified Data.Time as DT
import qualified Domain.Action.Dashboard.AppManagement.ShuttleInterest as DShuttleSession
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.ShuttleTrip as DShuttleTrip
import qualified Environment
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Scheduler
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import qualified SharedLogic.CorporateShuttle.Config as SShuttleConfig
import qualified SharedLogic.CorporateShuttle.TripRules as TripRules
import SharedLogic.JobScheduler
import qualified SharedLogic.SharedCabPass as SharedCabPass
import qualified SharedLogic.SharedCabPassRules as Rules
import Storage.Beam.SchedulerJob ()

finaliseShuttleSessions :: Job 'FinaliseShuttleSessions -> Environment.Flow ExecutionResult
finaliseShuttleSessions Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) $ do
  let jobData = jobInfo.jobData
      cityId = jobData.merchantOperatingCityId
      cfg = jobData.config
  now <- getCurrentTime
  -- the sessions' windows by the city's config; a city whose config or plan is not ready yet is tried again on the next run
  windows <-
    withTryCatch "FinaliseShuttleSessions:windows" (sessionWindows cityId now) >>= \case
      Right sessions -> pure sessions
      Left err -> do
        logError $ "FinaliseShuttleSessions: could not work out the sessions' windows: " <> show err
        pure []
  -- the test windows: one date and session each, closing at its own time, which the city's config never moves or closes
  testWindow <- DShuttleSession.currentTestWindow cityId
  let jobTarget = (,,) <$> cfg.targetDate <*> cfg.targetSession <*> cfg.targetCutoff
      targets = catMaybes [testWindow, jobTarget]
      daily = [(d, s, closesAt) | (d, s, closesAt, _) <- windows, (d, s) `notElem` [(td, ts) | (td, ts, _) <- targets]]
  -- when each window closes, for the control centre's countdown and for cancelling
  forM_ (maybeToList jobTarget <> daily) $ \(d, s, c) -> DShuttleSession.saveCutoff cityId d s c
  forM_ windows $ \(d, s, _, confirmBy) -> DShuttleSession.saveConfirmBy cityId d s confirmBy
  let allWindows = targets <> daily
      open = nubOrd [(d, s) | (d, s, c) <- allWindows, now < c]
      closed = nubOrd [(d, s) | (d, s, c) <- allWindows, now >= c]
  -- one session failing (e.g. the city's plan still being worked out) must not stop the others or the chain
  forM_ open $ \(date, session) -> step "schedule" date session (DShuttleSession.scheduleSession cityId date session)
  forM_ closed $ \(date, session) -> step "finalise" date session (DShuttleSession.finaliseSession cityId date session)
  forM_ [(d, s) | (d, s, _, confirmBy) <- windows, now >= confirmBy] $ \(date, session) -> step "confirm" date session (DShuttleSession.confirmDefaultPlan cityId date session)
  -- a confirmed session whose trips did not all reach the driver platform as runs is sent again
  forM_ closed $ \(date, session) -> step "runs" date session (DShuttleSession.sendRunsIfUnsent cityId date session)
  -- stops planned for riders' own locations that GIMS now serves are approved (and the riders told)
  withTryCatch "FinaliseShuttleSessions:approveStops" (DShuttleSession.approveServedStops cityId) >>= \case
    Right () -> pure ()
    Left err -> logError $ "FinaliseShuttleSessions: approving stops failed: " <> show err
  scheduleNext jobData
  pure Complete
  where
    step name date session action =
      withTryCatch "FinaliseShuttleSessions:step" action >>= \case
        Right () -> pure ()
        Left err -> logError $ "FinaliseShuttleSessions: " <> name <> " " <> show date <> " " <> show session <> " failed: " <> show err

-- | The sessions not yet departed, from today to tomorrow or as far as showRideBeforeSec reaches, with when each one's
-- cancellation window closes (showRideBeforeSec before its first departure) and when it is confirmed if ops have not.
sessionWindows :: Id DMOC.MerchantOperatingCity -> UTCTime -> Environment.Flow [(DT.Day, DShuttleTrip.ShuttleSession, UTCTime, UTCTime)]
sessionWindows cityId now = do
  shuttleCfg :: DRC.CorporateShuttleConfig <- SShuttleConfig.getShuttleConfig cityId
  timeDiff <- SharedCabPass.cityTimeDiff cityId
  let today = Rules.localDay timeDiff now
      days = max 1 (ceiling (fromIntegral shuttleCfg.showRideBeforeSec / (24 * 3600 :: Double))) :: Integer
  firsts <- DShuttleSession.sessionFirstDepartures cityId [DT.addDays n today | n <- [0 .. days]]
  pure [(d, s, TripRules.planFixAt shuttleCfg departure, TripRules.confirmBy shuttleCfg departure) | (d, s, departure) <- firsts, now < departure]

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
