-- | Runs one slice of a bulk driver status change queued by
-- 'Domain.Action.Internal.BulkSetDriverActivity.bulkSetDriverActivity'.
module SharedLogic.Allocator.Jobs.BulkSetDriverActivity (bulkSetDriverActivityJob) where

import qualified Domain.Action.UI.Driver as DDriver
import qualified Domain.Types.Common as DCommon
import qualified Domain.Types.DriverInformation as DDriverInfo
import qualified Domain.Types.Person as DP
import Domain.Types.TranslationKeys (DriverPushKey (..))
import qualified Kernel.External.Notification.FCM.Types as FCM
import Kernel.Prelude
import qualified Kernel.Storage.Clickhouse.Config as CH
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.Core.Types as Finance
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import Lib.Scheduler
import SharedLogic.Allocator (AllocatorJobType (..), BulkSetDriverActivityJobData (..))
import SharedLogic.ClientFeatures (ClientFeature (..), supportsClientFeature)
import SharedLogic.DriverOnboarding.OnboardingFlags.Types (OnboardingFlow)
import qualified Storage.Queries.DriverInformation as QDriverInformation
import qualified Storage.Queries.Person as QPerson
import Tools.ActorInfo (withPersonIdActorInfo)
import Tools.Error
import Tools.Notifications (buildMerchantPNContentWithFallback, sendNotificationToDriver)

data Outcome
  = -- | Set, and the app was told to start location updates.
    UpdatedPushed
  | -- | Set, but the app can't take the push (no 'BACKEND_SET_ONLINE'), or the mode was OFFLINE.
    -- Such an app still needs the old @UPDATE_STORAGE@ push to start location updates.
    UpdatedNotPushed
  | AlreadySet
  | OtherMerchant
  | Refused
  deriving (Eq)

-- | Same constraints as 'DDriver.setActivity', which does the work for each driver.
bulkSetDriverActivityJob ::
  ( BeamFlow m r,
    OnboardingFlow m r,
    Forkable m,
    CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
    HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
    Redis.HedisLTSFlowEnv r,
    Finance.HasActorInfo m r,
    HasKafkaProducer r
  ) =>
  Job 'BulkSetDriverActivity ->
  m ExecutionResult
bulkSetDriverActivityJob Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) $ do
  let jobData = jobInfo.jobData
      isActive = jobData.mode /= DCommon.OFFLINE
      setOne driverId = do
        person <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
        -- A list for one merchant must not change another merchant's drivers.
        if person.merchantId /= jobData.merchantId || person.role /= DP.DRIVER
          then pure OtherMerchant
          else do
            driverInfo <- QDriverInformation.findById (cast driverId) >>= fromMaybeM DriverInfoNotFound
            -- Already in the asked status: nothing for setActivity to change, and the app already
            -- has it (it set it, or an earlier push did), so no push either.
            if driverInfo.active == isActive && driverInfo.mode == Just jobData.mode
              then pure AlreadySet
              else do
                -- Merchant and city from the driver's own row, as the app's login token gave them;
                -- the actor is the driver, as on the app's call.
                void $
                  withPersonIdActorInfo driverId $
                    DDriver.setActivity (driverId, person.merchantId, person.merchantOperatingCityId) isActive (Just jobData.mode)
                if isActive && supportsClientFeature BACKEND_SET_ONLINE person
                  then UpdatedPushed <$ pushSetOnline person
                  else pure UpdatedNotPushed
      -- The status is already saved; a failed push is logged, not counted as a refusal. The FCM call
      -- itself is forked inside 'sendNotificationToDriver', so the job does not wait for Firebase.
      pushSetOnline person = do
        result <- withTryCatch "BulkSetDriverActivity:push" $ do
          content <-
            buildMerchantPNContentWithFallback person.merchantOperatingCityId person.language DriverPush_BulkOnline_SetOnline [] ("You're online", "You were set online. Keep the app open to get rides.")
          sendNotificationToDriver person.merchantOperatingCityId FCM.SHOW (Just FCM.HIGH) FCM.DRIVER_SET_ONLINE content person person.deviceToken
        case result of
          Left err -> logError $ "BulkSetDriverActivity: driver " <> person.id.getId <> " set online, push failed: " <> show err
          Right () -> pure ()
  -- One driver at a time: the pace comes from how the slices are spread in time, and one
  -- driver's refusal (unsubscribed, blocked, ...) never stops the rest of the slice.
  outcomes <- forM jobData.driverIds $ \driverId ->
    withTryCatch "BulkSetDriverActivity:driver" (setOne driverId) >>= \case
      Right outcome -> pure outcome
      Left err -> do
        logInfo $ "BulkSetDriverActivity: driver " <> driverId.getId <> " not set to " <> show jobData.mode <> ": " <> show err
        pure Refused
  let count outcome = length (filter (== outcome) outcomes)
  logInfo $
    "BulkSetDriverActivity " <> show jobData.mode <> ": " <> show (length outcomes) <> " drivers, "
      <> show (count UpdatedPushed)
      <> " updated and pushed, "
      <> show (count UpdatedNotPushed)
      <> " updated without push, "
      <> show (count AlreadySet)
      <> " already set, "
      <> show (count OtherMerchant)
      <> " not a driver of merchant "
      <> jobData.merchantId.getId
      <> ", "
      <> show (count Refused)
      <> " refused"
  pure Complete
