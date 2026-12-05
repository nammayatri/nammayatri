-- | Applies a fleet's or a campaign's Locked preference values to its drivers, one page per run: after a policy save,
-- and for a campaign again each time its perk opens.
module SharedLogic.Allocator.Jobs.PreferencePolicy.ApplyPreferencePolicy (applyPreferencePolicyJob) where

import Data.Either (lefts)
import qualified Domain.Types.DriverPreferencePolicy as DDPP
import qualified Domain.Types.FleetConfig as Fields
import qualified Domain.Types.FleetDriverAssociation as Fields
import qualified Domain.Types.Person as Fields
import Kernel.External.Types (SchedulerFlow)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.IncentiveJourney.Storage.Queries.UserCohortMappingExtra as QUCM
import Lib.Scheduler
import qualified Lib.Scheduler.JobStorageType.SchedulerType as JC
import SharedLogic.Allocator (AllocatorJobType (..), ApplyPreferencePolicyJobData (..), PolicySource (..))
import qualified SharedLogic.DriverPreferencePolicy as DPP
import qualified SharedLogic.IncentiveJourney.CampaignControlsCache as CampaignControlsCache
import Storage.Beam.SchedulerJob ()
import qualified Storage.Queries.FleetConfig as QFC
import qualified Storage.Queries.FleetDriverAssociationExtra as QFDA
import qualified Storage.Queries.Person as QPerson
import Tools.Error

pageSize :: Int
pageSize = 50

maxAttempts :: Int
maxAttempts = 3

-- | A failed page is queued again by the job itself (same page, attempt + 1): the scheduler's own retry would end the
-- page chain on a Redis-based allocator.
applyPreferencePolicyJob ::
  (DPP.ContextFlow m r, DPP.ApplyFlow m r, SchedulerFlow r, HasField "blackListedJobs" r [Text]) =>
  Job 'ApplyPreferencePolicy ->
  m ExecutionResult
applyPreferencePolicyJob Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) $ do
  let jobData = jobInfo.jobData
  withTryCatch "ApplyPreferencePolicy" (runPage jobData) >>= \case
    Right () -> pure ()
    Left err -> do
      logError $ "ApplyPreferencePolicy " <> show jobData.source <> " attempt " <> show jobData.attempt <> " failed: " <> show err
      when (jobData.attempt < maxAttempts) $
        JC.createJobIn @_ @'ApplyPreferencePolicy (Just jobData.merchantId) (Just jobData.merchantOperatingCityId) 5 jobData {attempt = jobData.attempt + 1}
  pure Complete

runPage ::
  (DPP.ContextFlow m r, DPP.ApplyFlow m r, SchedulerFlow r, HasField "blackListedJobs" r [Text]) =>
  ApplyPreferencePolicyJobData ->
  m ()
runPage jobData = do
  mbPolicy <- case jobData.source of
    Fleet fleetOwnerId -> (>>= (.preferencePolicy)) <$> QFC.findByPrimaryKey (Id fleetOwnerId)
    Campaign cjmId -> do
      -- On every pod, so the drivers' campaign context below sees a save made elsewhere.
      CampaignControlsCache.refreshCampaignControls (Id cjmId)
      (>>= DDPP.decodeStoredPolicy) . (>>= (.preferencePolicy)) <$> CampaignControlsCache.getCampaignControls (Id cjmId)
  let rules = maybe [] (filter ((== DDPP.Locked) . (.mode)) . (.rules)) mbPolicy
  stale <- superseded
  unless (stale || not (any (isJust . (.value)) rules)) $ do
    driverIds <- case jobData.source of
      Fleet fleetOwnerId -> QFDA.findActiveDriverIdsByFleetOwnerIdAfter fleetOwnerId jobData.afterDriverId pageSize
      Campaign cjmId -> do
        now <- getCurrentTime
        map cast <$> QUCM.findActiveUserIdsByCohortMappingIdAfter (Id cjmId) now (cast <$> jobData.afterDriverId) pageSize
    results <- forM driverIds $ \driverId -> withTryCatch "ApplyPreferencePolicy:driver" (applyToDriver mbPolicy rules driverId)
    let failed = length (lefts results)
    logInfo $ "ApplyPreferencePolicy " <> show jobData.source <> ": " <> show (length driverIds) <> " drivers, " <> show (length (filter (either (const False) identity) results)) <> " changed, " <> show failed <> " failed"
    -- Retried as a whole page (the apply is idempotent); after the last attempt the run moves on.
    when (failed > 0 && jobData.attempt < maxAttempts) $ throwError (InternalError $ show failed <> " driver(s) failed")
    case (lastMay driverIds, jobData.source) of
      (Just lastDriverId, _) | length driverIds == pageSize -> queue 2 jobData {afterDriverId = Just lastDriverId, attempt = 1}
      (_, Campaign cjmId) -> DPP.nextCampaignRun False (Id cjmId) >>= mapM_ (\(_, delay) -> queue delay jobData {afterDriverId = Nothing, attempt = 1})
      _ -> pure ()
  where
    queue delay = JC.createJobIn @_ @'ApplyPreferencePolicy (Just jobData.merchantId) (Just jobData.merchantOperatingCityId) delay
    superseded = maybe False (> jobData.generation) <$> Redis.get (DPP.policyGenerationKey jobData.source)
    applyToDriver mbPolicy rules driverId = do
      driver <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
      context <- DPP.readDriverFleetContext driverId driver.merchantOperatingCityId
      DPP.applyRules (not <$> superseded) driver $ case jobData.source of
        Fleet fleetOwnerId | fmap (.fleetOwnerId) context.association == Just fleetOwnerId -> DPP.rulesInCharge context rules
        -- Only while this campaign's perk governs the driver.
        Campaign _ | context.campaignMember && context.campaignPolicy == mbPolicy -> rules
        _ -> []
