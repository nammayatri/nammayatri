-- | Corporate shuttle: the job that fixes each session's plan. Each run, per city:
--
-- * fixes every session whose first shuttle leaves within showRideBeforeSec (the city's
--   rider_config.corporateShuttleConfig): its plan is recomputed for the riders still coming and every rider's trip
--   recorded, so each rider's trip shows as an upcoming ride from showRideBeforeSec before they board;
-- * does not issue tickets: once each trip's change window has closed and ops load the fixed feed into GIMS, the control
--   centre's Fetch from GIMS issues them (postShuttleInterestSessionAssign), so no ticket is issued on a trip the rider
--   can still cancel or move, or on routes GIMS served before the new ones were approved.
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
  -- the sessions due by the city's config; a city whose config or plan is not ready yet is tried again on the next run
  due <-
    withTryCatch "FinaliseShuttleSessions:due" (dueSessions cityId now) >>= \case
      Right sessions -> pure sessions
      Left err -> do
        logError $ "FinaliseShuttleSessions: could not work out the sessions to fix: " <> show err
        pure []
  -- the demo window: one chosen date and session, fixed at its own time
  let target = (,,) <$> cfg.targetDate <*> cfg.targetSession <*> cfg.targetCutoff
      targetDue = [(d, s) | Just (d, s, c) <- [target], now >= c]
  forM_ target $ \(d, s, c) -> DShuttleSession.saveCutoff cityId d s c
  -- one session failing (e.g. the city's plan still being worked out) must not stop the others or the chain
  forM_ (nubOrd (due <> targetDue)) $ \(date, session) -> step "finalise" date session (DShuttleSession.finaliseSession cityId date session)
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

-- | The sessions of today and the days showRideBeforeSec reaches whose plan is due to be fixed (showRideBeforeSec before
-- their first departure), not yet departed. Saves each one's fix time for the control centre (its countdown).
dueSessions :: Id DMOC.MerchantOperatingCity -> UTCTime -> Environment.Flow [(DT.Day, DShuttleTrip.ShuttleSession)]
dueSessions cityId now = do
  shuttleCfg :: DRC.CorporateShuttleConfig <- SShuttleConfig.getShuttleConfig cityId
  timeDiff <- SharedCabPass.cityTimeDiff cityId
  let today = Rules.localDay timeDiff now
      days = ceiling (fromIntegral shuttleCfg.showRideBeforeSec / (24 * 3600 :: Double)) :: Integer
  firsts <- DShuttleSession.sessionFirstDepartures cityId [DT.addDays n today | n <- [0 .. days]]
  forM_ firsts $ \(d, s, departure) -> DShuttleSession.saveCutoff cityId d s (TripRules.planFixAt shuttleCfg departure)
  pure [(d, s) | (d, s, departure) <- firsts, TripRules.planFixAt shuttleCfg departure <= now, now < departure]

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
