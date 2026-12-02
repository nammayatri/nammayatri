-- | Applies a fleet's Locked preference values to its active drivers after a policy save, one page per run.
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
import Lib.Scheduler
import qualified Lib.Scheduler.JobStorageType.SchedulerType as JC
import SharedLogic.Allocator (AllocatorJobType (..), ApplyPreferencePolicyJobData (..))
import qualified SharedLogic.DriverPreferencePolicy as DPP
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
      logError $ "ApplyPreferencePolicy fleet " <> jobData.fleetOwnerId <> " attempt " <> show jobData.attempt <> " failed: " <> show err
      when (jobData.attempt < maxAttempts) $
        JC.createJobIn @_ @'ApplyPreferencePolicy (Just jobData.merchantId) (Just jobData.merchantOperatingCityId) 5 jobData {attempt = jobData.attempt + 1}
  pure Complete

runPage ::
  (DPP.ContextFlow m r, DPP.ApplyFlow m r, SchedulerFlow r, HasField "blackListedJobs" r [Text]) =>
  ApplyPreferencePolicyJobData ->
  m ()
runPage jobData = do
  rules <- maybe [] (filter ((== DDPP.Locked) . (.mode)) . (.rules)) . (>>= (.preferencePolicy)) <$> QFC.findByPrimaryKey (Id jobData.fleetOwnerId)
  stale <- superseded
  unless (stale || not (any (isJust . (.value)) rules)) $ do
    driverIds <- QFDA.findActiveDriverIdsByFleetOwnerIdAfter jobData.fleetOwnerId jobData.afterDriverId pageSize
    results <- forM driverIds $ \driverId -> withTryCatch "ApplyPreferencePolicy:driver" (applyToDriver rules driverId)
    let failed = length (lefts results)
    logInfo $ "ApplyPreferencePolicy fleet " <> jobData.fleetOwnerId <> ": " <> show (length driverIds) <> " drivers, " <> show (length (filter (either (const False) identity) results)) <> " changed, " <> show failed <> " failed"
    -- Retried as a whole page (the apply is idempotent); after the last attempt the run moves on.
    when (failed > 0 && jobData.attempt < maxAttempts) $ throwError (InternalError $ show failed <> " driver(s) failed")
    whenJust (lastMay driverIds) $ \lastDriverId ->
      when (length driverIds == pageSize) $
        JC.createJobIn @_ @'ApplyPreferencePolicy (Just jobData.merchantId) (Just jobData.merchantOperatingCityId) 2 jobData {afterDriverId = Just lastDriverId, attempt = 1}
  where
    superseded = maybe False (> jobData.generation) <$> Redis.get (DPP.fleetPolicyGenerationKey jobData.fleetOwnerId)
    applyToDriver rules driverId = do
      driver <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
      context <- DPP.readDriverFleetContext driverId driver.merchantOperatingCityId
      if fmap (.fleetOwnerId) context.association /= Just jobData.fleetOwnerId
        then pure False
        else DPP.applyRules (not <$> superseded) driver (DPP.rulesInCharge context rules)
