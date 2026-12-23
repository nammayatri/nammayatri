-- | ETA pushes to shuttle riders waiting at their stop (corporateShuttleConfig.etaNotifications).
module SharedLogic.SharedRoute.StopEta
  ( EtaSettings (..),
    getEtaSettings,
    startStopEtaJob,
    maxRunSec,
    stopEtas,
    upToLast,
    thresholdDue,
    etaMinutes,
  )
where

import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RiderConfig as DRC
import Environment
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import qualified Lib.ShuttleRoutePlanner.RoutePlanner as RP
import qualified SharedLogic.CorporateShuttle.Config as ShuttleConfig
import qualified SharedLogic.CorporateShuttle.Planning as Planning
import SharedLogic.JobScheduler
import Storage.Beam.SchedulerJob ()

data EtaSettings = EtaSettings
  { thresholdsMinutes :: [Int],
    intervalSec :: Int,
    stopWaitSec :: Int -- wait at each stop
  }

getEtaSettings :: Id DMOC.MerchantOperatingCity -> Flow (Maybe EtaSettings)
getEtaSettings cityId =
  withTryCatch "PickupEta:config" (ShuttleConfig.findShuttleConfig cityId) >>= \case
    Left err -> do
      logError $ "pickup ETA: city config not readable: " <> show err
      pure Nothing
    Right mbCfg -> pure $ do
      cfg <- mbCfg
      eta <- cfg.etaNotifications
      if null eta.thresholdsMinutes
        then Nothing
        else
          Just
            EtaSettings
              { thresholdsMinutes = eta.thresholdsMinutes,
                intervalSec = fromMaybe 60 eta.checkIntervalSec,
                stopWaitSec = round (Planning.plannerConfigOf cfg).stopSecs
              }

-- | Starts the run's ETA job once, when its driver is activated.
startStopEtaJob :: DRB.Booking -> Id DRide.BPPRide -> Flow ()
startStopEtaJob seat bppRideId =
  getEtaSettings seat.merchantOperatingCityId >>= \case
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

-- | Prefix Sum over leg etas plus a penalty for stops.
stopEtas :: Int -> [Int] -> [Int]
stopEtas waitSec legs = zipWith (+) (scanl1 (+) legs) (map (* waitSec) [0 ..])

-- | The list up to its last element that passes;
upToLast :: (a -> Bool) -> [a] -> [a]
upToLast keep = reverse . dropWhile (not . keep) . reverse

-- | The lowest threshold the ETA is within, if lower than the last one pushed.
thresholdDue :: [Int] -> Maybe Int -> Int -> Maybe Int
thresholdDue thresholdsMinutes lastPushed etaSec =
  case filter (\t -> etaSec <= t * 60) thresholdsMinutes of
    [] -> Nothing
    crossed ->
      let lowest = minimum crossed
       in if maybe True (lowest <) lastPushed then Just lowest else Nothing

-- | ETA in whole minutes, rounded up.
etaMinutes :: Int -> Int
etaMinutes etaSec = max 1 ((etaSec + 59) `div` 60)
