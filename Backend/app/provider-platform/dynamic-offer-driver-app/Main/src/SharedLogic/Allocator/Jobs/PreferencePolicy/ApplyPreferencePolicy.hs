module SharedLogic.Allocator.Jobs.PreferencePolicy.ApplyPreferencePolicy (applyPreferencePolicyJob) where

import Data.Either (lefts)
import Data.IORef (newIORef, readIORef, writeIORef)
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
import qualified SharedLogic.VehicleServiceTier as SVST
import Storage.Beam.SchedulerJob ()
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
      requeue delay next = JC.createJobIn @_ @'ApplyPreferencePolicy (Just jobData.merchantId) (Just jobData.merchantOperatingCityId) delay next
      superseded = DPP.isNewerPolicySaved jobData.fleetOwnerId jobData.generation
      applyToDriver driverId = do
        applied <- liftIO (newIORef False)
        Redis.withWaitAndLockRedisWithTimeout (SVST.selectedServiceTiersLockKey driverId) 5 10 50000 $ do
          unlessM superseded $ do
            driver <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
            fleetPolicy <- DPP.getFleetPolicyForDriver driverId driver.merchantOperatingCityId
            when (fmap (.fleetOwnerId) fleetPolicy.fleetAssociation == Just jobData.fleetOwnerId) $
              void $ DPP.applyFleetPolicy False fleetPolicy driver
          liftIO (writeIORef applied True)
        unlessM (liftIO (readIORef applied)) $ throwError (InternalError $ "Driver lock busy: " <> driverId.getId)
      runPage = do
        storedRules <- maybe [] (.rules) . (>>= (.preferencePolicy)) <$> QFC.findByPrimaryKey (Id jobData.fleetOwnerId)
        stale <- superseded
        if stale || not (any (\rule -> rule.mode == DDPP.Locked && isJust rule.value) storedRules)
          then pure (0, [])
          else do
            driverIds <- QFDA.findActiveDriverIdsByFleetOwnerIdAfter jobData.fleetOwnerId jobData.afterDriverId pageSize
            results <- forM driverIds $ withTryCatch "ApplyPreferencePolicy:driver" . applyToDriver
            pure (length (lefts results), driverIds)
  withTryCatch "ApplyPreferencePolicy" runPage >>= \case
    Left err -> do
      logError $ "ApplyPreferencePolicy fleet " <> jobData.fleetOwnerId <> " attempt " <> show jobData.attempt <> " failed: " <> show err
      when (jobData.attempt < 3) $ requeue 5 jobData {attempt = jobData.attempt + 1}
    Right (failed, driverIds) -> do
      logInfo $ "ApplyPreferencePolicy fleet " <> jobData.fleetOwnerId <> ": " <> show (length driverIds) <> " drivers, " <> show failed <> " failed"
      if failed > 0 && jobData.attempt < 3
        then requeue 5 jobData {attempt = jobData.attempt + 1}
        else whenJust (lastMay driverIds) $ \lastDriverId ->
          when (length driverIds == pageSize) $ requeue 2 jobData {afterDriverId = Just lastDriverId, attempt = 1}
  pure Complete
