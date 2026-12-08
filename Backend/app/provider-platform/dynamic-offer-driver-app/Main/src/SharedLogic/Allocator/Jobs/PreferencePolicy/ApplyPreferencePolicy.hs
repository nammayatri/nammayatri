module SharedLogic.Allocator.Jobs.PreferencePolicy.ApplyPreferencePolicy (applyPreferencePolicyJob) where

import Control.Applicative ((<|>))
import qualified Domain.Types.DriverPreferencePolicy as DDPP
import qualified Domain.Types.FleetConfig as Fields
import qualified Domain.Types.FleetDriverAssociation as Fields
import qualified Domain.Types.Person as Fields
import qualified Domain.Types.TransporterConfig as Fields
import Kernel.External.Types (SchedulerFlow)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.IncentiveJourney.Domain.Types.CohortJourneyMapping as Fields
import qualified Lib.IncentiveJourney.MgCampaign as Mg
import qualified Lib.IncentiveJourney.Storage.Queries.CohortJourneyMappingExtra as QCJMExtra
import qualified Lib.IncentiveJourney.Storage.Queries.UserCohortMappingExtra as QUCM
import qualified Lib.IncentiveJourney.Streak as Streak
import qualified Lib.IncentiveJourney.Window as Window
import Lib.Scheduler
import qualified Lib.Scheduler.JobStorageType.SchedulerType as JC
import SharedLogic.Allocator (AllocatorJobType (..), ApplyPreferencePolicyJobData (..), PolicySource (..))
import qualified SharedLogic.DriverPreferencePolicy as DPP
import qualified SharedLogic.IncentiveJourney.CampaignControlsCache as CampaignControlsCache
import Storage.Beam.IncentiveJourney ()
import Storage.Beam.SchedulerJob ()
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.FleetConfig as QFC
import qualified Storage.Queries.FleetDriverAssociationExtra as QFDA
import qualified Storage.Queries.Person as QPerson
import Tools.Error

applyPreferencePolicyJob ::
  (DPP.PolicyFlow m r, SchedulerFlow r, HasField "blackListedJobs" r [Text]) =>
  Job 'ApplyPreferencePolicy ->
  m ExecutionResult
applyPreferencePolicyJob Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) $ do
  let jobData = jobInfo.jobData
      pageSize = 50
      logTag = "ApplyPreferencePolicy " <> show jobData.source
      requeue =
        JC.createJobIn @_ @'ApplyPreferencePolicy (Just jobData.merchantId) (Just jobData.merchantOperatingCityId)
      applyToDriver lockedRules driverId = DPP.withDriverTierLock driverId $ do
        driver <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
        fleetPolicy <- DPP.getFleetPolicyForDriver driver driver.merchantOperatingCityId
        let governs = case jobData.source of
              Fleet fleetOwnerId -> fmap (.fleetOwnerId) fleetPolicy.fleetAssociation == Just fleetOwnerId
              -- Only while this campaign's locks are the driver's: its window is open and no other campaign wins.
              -- Cash ride stays the fleet's ('DPP.campaignOverFleet'), so it is never in a member's policy.
              Campaign _ -> fleetPolicy.campaignMember && all (`elem` fleetPolicy.policy.rules) campaignLocks
            campaignLocks = filter ((/= DDPP.CashRide) . (.preference)) lockedRules
        when governs $ void $ DPP.applyFleetPolicy False fleetPolicy driver
      -- (stored rules, window open now, next window start and delay, page of drivers)
      loadSource = case jobData.source of
        Fleet fleetOwnerId -> do
          fleetConfig <- QFC.findByPrimaryKey (Id fleetOwnerId)
          let page = QFDA.findActiveDriverIdsByFleetOwnerIdAfter fleetOwnerId jobData.afterDriverId pageSize
          pure (maybe [] (.rules) (fleetConfig >>= (.preferencePolicy)), True, Nothing, page)
        Campaign cjmId -> do
          -- Another pod may have saved it; drivers' campaign policy is read through this cache. Once per chain.
          when (isNothing jobData.afterDriverId) $ CampaignControlsCache.refreshCampaignControls (Id cjmId)
          mbControls <- CampaignControlsCache.getCampaignControls (Id cjmId)
          mbCjm <- QCJMExtra.findCohortJourneyMappingById (Id cjmId)
          config <- getOneConfig (TransporterConfigDimensions jobData.merchantOperatingCityId.getId) Nothing
          now <- getLocalCurrentTime (maybe 0 (.timeDiffFromUtc) config)
          utcNow <- getCurrentTime
          let afterUserId = cast <$> jobData.afterDriverId
              page = map cast <$> QUCM.findActiveUserIdsByCohortMappingIdAfter (Id cjmId) utcNow afterUserId pageSize
          pure $ case (mbCjm, mbControls) of
            (Just cjm, Just controls)
              | controls.enabled ->
                let start = controls.campaignStartDate
                    end = Streak.computeStreakEndDate start cjm.streakRange controls.journeyType
                    enableIn = controls.preferencePolicyEnableIn
                    isOpen = start <= now && now < end && Mg.isControlFeatureActive enableIn now controls.timeBounds
                    -- Rerun 30 s into the next window (its start is exclusive); nothing is restored when one ends.
                    nextPeak = do
                      guard (enableIn == Mg.TimeBound)
                      controls.timeBounds >>= Window.nextPeakStart (max now (addUTCTime (-1) start))
                    opensAt = mfilter (< end) (nextPeak <|> (start <$ guard (now < start)))
                    rules = maybe [] (.rules) (controls.preferencePolicy >>= DDPP.decodeStoredPolicy)
                 in (rules, isOpen, (\t -> (t, diffUTCTime t now + 30)) <$> opensAt, page)
            _ -> ([], False, Nothing, page)
      -- One run per window start, however many chains (saves) end before it.
      armNextWindow nextWindow = whenJust nextWindow $ \(opensAt, delay) ->
        let windowKey = DPP.freshChainKey jobData.source <> ":Window-" <> show opensAt
         in whenM (Redis.tryLockRedis windowKey (ceiling delay + 60)) $
              requeue delay jobData {afterDriverId = Nothing, attempt = 1}
      runPage = do
        -- A save from now on starts its own chain from the first page.
        when (isNothing jobData.afterDriverId && jobData.attempt == 1) $
          Redis.unlockRedis (DPP.freshChainKey jobData.source)
        (storedRules, isOpen, nextWindow, driverPage) <- loadSource
        let lockedRules = filter (\rule -> rule.mode == DDPP.Locked) storedRules
        if not (any (isJust . (.value)) lockedRules)
          then pure ([], [], Nothing)
          else do
            driverIds <- if isOpen then driverPage else pure []
            results <- forM driverIds $ withTryCatch "ApplyPreferencePolicy:driver" . applyToDriver lockedRules
            pure ([driverId.getId | (driverId, Left _) <- zip driverIds results], driverIds, nextWindow)
  withTryCatch "ApplyPreferencePolicy" runPage >>= \case
    Left err -> do
      logError $ logTag <> " attempt " <> show jobData.attempt <> " failed: " <> show err
      -- After the last attempt the window chain must still go on.
      if jobData.attempt < 3
        then requeue 5 jobData {attempt = jobData.attempt + 1}
        else
          withTryCatch "ApplyPreferencePolicy:nextWindow" loadSource
            >>= either (const (pure ())) (\(_, _, nextWindow, _) -> armNextWindow nextWindow)
    Right (failedIds, driverIds, nextWindow) -> do
      logInfo $ logTag <> ": " <> show (length driverIds) <> " drivers, failed " <> show failedIds
      if not (null failedIds) && jobData.attempt < 3
        then requeue 5 jobData {attempt = jobData.attempt + 1}
        else case lastMay driverIds of
          Just lastDriverId
            | length driverIds == pageSize ->
              requeue 2 jobData {afterDriverId = Just lastDriverId, attempt = 1}
          _ -> armNextWindow nextWindow
  pure Complete
