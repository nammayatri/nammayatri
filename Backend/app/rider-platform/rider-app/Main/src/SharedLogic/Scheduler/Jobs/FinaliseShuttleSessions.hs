-- | Corporate shuttle: the job that finalises each session. Each run, per city, for the sessions of today and tomorrow
-- whose first shuttle has not left:
--
-- * finalises a session once finaliseBeforeSec (the city's rider_config.corporateShuttleConfig) before its first departure:
--   the riders enrolled that day get their seats on the GIMS routes and the runs go to the driver platform
--   (Sessions.finaliseSession); ops can finalise earlier from the control centre;
-- * sends a finalised session's trips to the driver platform again until they are all its runs;
-- * cancels the seats of yesterday's and today's sessions no shuttle came for (Trips.cancelUnservedSeats);
-- * cancels the seats a rider's discontinue did not get to (Sessions.finishDiscontinues).
--
-- Morning and evening are processed apart. Runs on the rider-app environment (ticket booking is an app-level flow).
module SharedLogic.Scheduler.Jobs.FinaliseShuttleSessions
  ( finaliseShuttleSessions,
  )
where

import qualified Data.Time as DT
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
import qualified SharedLogic.CorporateShuttle.Sessions as DShuttleSession
import qualified SharedLogic.CorporateShuttle.TripRules as TripRules
import qualified SharedLogic.CorporateShuttle.Trips as Trips
import SharedLogic.JobScheduler
import Storage.Beam.SchedulerJob ()

finaliseShuttleSessions :: Job 'FinaliseShuttleSessions -> Environment.Flow ExecutionResult
finaliseShuttleSessions Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) $ do
  let jobData = jobInfo.jobData
      cityId = jobData.merchantOperatingCityId
  now <- getCurrentTime
  -- the sessions ahead, by the city's config and the GIMS routes; a city whose config or routes are not ready yet is tried again on the next run
  ahead <-
    withTryCatch "FinaliseShuttleSessions:sessions" (sessionsAhead cityId now) >>= \case
      Right sessions -> pure sessions
      Left err -> do
        logError $ "FinaliseShuttleSessions: could not work out the sessions ahead: " <> show err
        pure []
  -- one session failing (e.g. no base saved from GIMS yet) must not stop the others or the chain
  forM_ [(d, s) | (d, s, due, _) <- ahead, now >= due] $ \(date, session) -> step "finalise" date session (void (DShuttleSession.finaliseSession cityId date session))
  forM_ [(d, s) | (d, s, _, _) <- ahead] $ \(date, session) -> step "runs" date session (DShuttleSession.sendRunsIfUnsent cityId date session)
  -- manual sessions too: their seats can go unserved the same
  withTryCatch "FinaliseShuttleSessions:unserved" (cancelUnserved cityId now) >>= \case
    Right () -> pure ()
    Left err -> logError $ "FinaliseShuttleSessions: could not cancel unserved seats: " <> show err
  withTryCatch "FinaliseShuttleSessions:discontinues" (DShuttleSession.finishDiscontinues cityId) >>= \case
    Right () -> pure ()
    Left err -> logError $ "FinaliseShuttleSessions: could not finish the discontinues: " <> show err
  scheduleNext jobData
  pure Complete
  where
    step name date session action =
      withTryCatch "FinaliseShuttleSessions:step" action >>= \case
        Right () -> pure ()
        Left err -> logError $ "FinaliseShuttleSessions: " <> name <> " " <> show date <> " " <> show session <> " failed: " <> show err

-- | The sessions of today and tomorrow whose first shuttle has not left, each with when it is finalised by itself and
-- when it departs.
sessionsAhead :: Id DMOC.MerchantOperatingCity -> UTCTime -> Environment.Flow [(DT.Day, DShuttleTrip.ShuttleSession, UTCTime, UTCTime)]
sessionsAhead cityId now = do
  shuttleCfg :: DRC.CorporateShuttleConfig <- SShuttleConfig.getShuttleConfig cityId
  timeDiff <- SShuttleConfig.cityTimeDiff cityId
  let today = TripRules.localDay timeDiff now
  firsts <- DShuttleSession.sessionFirstDepartures cityId [today, DT.addDays 1 today]
  pure [(d, s, TripRules.finaliseAt shuttleCfg departure, departure) | (d, s, departure) <- firsts, now < departure]

-- | Seats no shuttle came for, in each session of yesterday and today; one session failing does not stop the others.
cancelUnserved :: Id DMOC.MerchantOperatingCity -> UTCTime -> Environment.Flow ()
cancelUnserved cityId now = do
  timeDiff <- SShuttleConfig.cityTimeDiff cityId
  let today = TripRules.localDay timeDiff now
  forM_ [(d, s) | d <- [DT.addDays (-1) today, today], s <- [DShuttleTrip.MORNING, DShuttleTrip.EVENING]] $ \(date, session) ->
    withTryCatch "FinaliseShuttleSessions:cancelUnserved" (Trips.cancelUnservedSeats cityId date session) >>= \case
      Right () -> pure ()
      Left err -> logError $ "FinaliseShuttleSessions: unserved seats of " <> show date <> " " <> show session <> " not cancelled: " <> show err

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
