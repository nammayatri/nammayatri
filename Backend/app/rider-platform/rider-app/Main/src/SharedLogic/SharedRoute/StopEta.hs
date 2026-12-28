-- | ETA pushes to shuttle riders waiting at their stop (ride_related_notification_config PICKUP_ETA rows).
module SharedLogic.SharedRoute.StopEta
  ( EtaSettings (..),
    getEtaSettings,
    startStopEtaJob,
    maxRunSec,
    checkIntervalSec,
    stopEtas,
    upToLast,
    thresholdDue,
    thresholdSec,
    etaMinutes,
    fillEta,
  )
where

import qualified Data.Text as T
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideRelatedNotificationConfig as DRN
import Domain.Types.Trip (TripCategory)
import Environment
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import qualified Lib.ShuttleRoutePlanner.RoutePlanner as RP
import qualified SharedLogic.CorporateShuttle.Config as ShuttleConfig
import qualified SharedLogic.CorporateShuttle.Planning as Planning
import SharedLogic.JobScheduler
import qualified SharedLogic.ScheduledNotifications as SN
import Storage.Beam.SchedulerJob ()
import Storage.ConfigPilot.Config.RideRelatedNotificationConfig (RideRelatedNotificationConfigDimensions (..))

data EtaSettings = EtaSettings
  { notifications :: [DRN.RideRelatedNotificationConfig],
    stopWaitSec :: Int -- wait at each stop
  }

-- | The trip category's PICKUP_ETA rows; none, no ETA notifications.
getEtaSettings :: Id DMOC.MerchantOperatingCity -> Maybe TripCategory -> Flow (Maybe EtaSettings)
getEtaSettings cityId tripCategory =
  withTryCatch "PickupEta:config" readSettings >>= \case
    Left err -> do
      logError $ "pickup ETA: config not readable: " <> show err
      pure Nothing
    Right settings -> pure settings
  where
    readSettings = do
      rows <- SN.forTripCategory tripCategory <$> getConfig (RideRelatedNotificationConfigDimensions {merchantOperatingCityId = cityId.getId, timeDiffEvent = Just DRN.PICKUP_ETA}) Nothing
      case filter ((> 0) . thresholdSec) rows of
        [] -> pure Nothing
        notifications -> do
          mbShuttleCfg <- ShuttleConfig.findShuttleConfig cityId
          pure $ Just EtaSettings {notifications, stopWaitSec = maybe (round (RP.defaultPlannerConfig).stopSecs) Planning.stopWaitSeconds mbShuttleCfg}

-- | Starts the run's ETA job once, when its driver is activated.
startStopEtaJob :: DRB.Booking -> Id DRide.BPPRide -> Flow ()
startStopEtaJob seat bppRideId =
  getEtaSettings seat.merchantOperatingCityId seat.tripCategory >>= \case
    Nothing -> pure ()
    Just _ -> do
      let lockKey = "PickupEta:Started:" <> bppRideId.getId
      started <- Redis.tryLockRedis lockKey maxRunSec
      when started $ do
        now <- getCurrentTime
        created <-
          withTryCatch "PickupEta:createJob" $
            createJobIn @_ @'SendPickupEtaNotification (Just seat.merchantId) (Just seat.merchantOperatingCityId) 2 $
              SendPickupEtaNotificationJobData
                { merchantId = seat.merchantId,
                  merchantOperatingCityId = seat.merchantOperatingCityId,
                  bppRideId,
                  startedAt = now
                }

        -- no job made: free the lock so the run's next activation callback can start it
        case created of
          Left err -> do
            Redis.unlockRedis lockKey
            logError $ "pickup ETA: job not created for run ride " <> bppRideId.getId <> ": " <> show err
          Right () -> pure ()

maxRunSec :: Int
maxRunSec = 5 * 3600

-- | How often the job checks the ETAs.
checkIntervalSec :: Int
checkIntervalSec = 60

-- | Prefix Sum over leg etas plus a penalty for stops.
stopEtas :: Int -> [Int] -> [Int]
stopEtas waitSec legs = zipWith (+) (scanl1 (+) legs) (map (* waitSec) [0 ..])

-- | The list up to its last element that passes;
upToLast :: (a -> Bool) -> [a] -> [a]
upToLast keep = reverse . dropWhile (not . keep) . reverse

-- | The lowest threshold (in seconds) the ETA is within, if lower than the last one pushed.
thresholdDue :: [Int] -> Maybe Int -> Int -> Maybe Int
thresholdDue thresholdsSec lastPushed etaSec =
  case filter (etaSec <=) thresholdsSec of
    [] -> Nothing
    crossed ->
      let lowest = minimum crossed
       in if maybe True (lowest <) lastPushed then Just lowest else Nothing

thresholdSec :: DRN.RideRelatedNotificationConfig -> Int
thresholdSec row = round row.timeDiff

-- | ETA in whole minutes, rounded up.
etaMinutes :: Int -> Int
etaMinutes etaSec = max 1 ((etaSec + 59) `div` 60)

-- | A notification's title and body with the ETA in minutes in place of {#eta#}.
fillEta :: Int -> (Text, Text) -> (Text, Text)
fillEta etaSec (title, body) = (fill title, fill body)
  where
    fill = T.replace "{#eta#}" (show (etaMinutes etaSec))
