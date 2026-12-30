-- | Sends waiting riders their pickup ETA as it crosses each threshold. One job per BPP ride: a shuttle run or a scheduled ride.
module SharedLogic.Scheduler.Jobs.SendPickupEtaNotification
  ( sendPickupEtaNotification,
  )
where

import qualified Data.List.NonEmpty as NE
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.Location as DL
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideRelatedNotificationConfig as DRN
import qualified Environment
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Scheduler
import qualified SharedLogic.CallBPP as CallBPP
import SharedLogic.JobScheduler
import SharedLogic.PickupEtaNotification
import qualified SharedLogic.Scheduler.Jobs.ScheduledRideNotificationsToRider as SRN
import Storage.Beam.SchedulerJob ()
import qualified Tools.Maps as Maps

sendPickupEtaNotification :: Job 'SendPickupEtaNotification -> Environment.Flow ExecutionResult
sendPickupEtaNotification Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) $ do
  let jobData = jobInfo.jobData
  now <- getCurrentTime
  let withinLifetime = diffUTCTime now jobData.startedAt < fromIntegral maxRunSec
      nextCheck = ReSchedule (addUTCTime (fromIntegral checkIntervalSec) now) -- rerun every minute, so we get almost live eta updates.
      -- a failed read is retried on the next check, not left to end the job
  withTryCatch "PickupEta:rides" (ridesOf jobData.bppRideId) >>= \case
    Left err -> do
      logError $ "pickup ETA: rides not readable for ride " <> jobData.bppRideId.getId <> ": " <> show err
      pure $ if withinLifetime then nextCheck else Complete
    Right riders -> do
      let waiting = filter (isWaiting . snd) riders
          notReached = filter (isNothing . (.driverArrivalTime) . snd) waiting -- to stop the job
      case NE.nonEmpty waiting of
        Just waitingRiders
          | not (null notReached),
            withinLifetime -> do
            withTryCatch "PickupEta:config" (getEtaNotifications jobData.merchantOperatingCityId (fst (NE.head waitingRiders)).tripCategory) >>= \case
              -- a failed read is retried on the next check; only no rows ends the job
              Left err -> do
                logError $ "pickup ETA: config not readable for ride " <> jobData.bppRideId.getId <> ": " <> show err
                pure nextCheck
              Right [] -> pure Complete
              Right notifications -> do
                safely jobData "check" (checkEtas jobData notifications now riders waitingRiders)
                pure nextCheck
        _ -> pure Complete

-- actual fx
checkEtas :: SendPickupEtaNotificationJobData -> [DRN.RideRelatedNotificationConfig] -> UTCTime -> [(DRB.Booking, DRide.Ride)] -> NonEmpty (DRB.Booking, DRide.Ride) -> Environment.Flow ()
checkEtas jobData notifications now riders waitingRiders = do
  let waiting = NE.toList waitingRiders
  location <- CallBPP.callGetDriverLocation (listToMaybe (mapMaybe ((.trackingUrl) . snd) waiting))
  if diffUTCTime now location.lastUpdate > fromIntegral (max 120 (2 * checkIntervalSec))
    then logError $ "pickup ETA: driver location is stale for ride " <> jobData.bppRideId.getId
    else
      pickupRoute waitingRiders riders >>= \case
        Nothing -> logError $ "pickup ETA: no stop matches a waiting rider, ride " <> jobData.bppRideId.getId
        Just route ->
          legDurations jobData location.currPoint route.stops >>= \case
            Nothing -> logError $ "pickup ETA: maps gave no drive for a leg, ride " <> jobData.bppRideId.getId
            Just legs ->
              forM_ (zip (NE.toList route.stops) (stopEtas route.stopWaitSec legs)) $ \(stop, etaSec) -> do
                let pickedUpHere (booking, _) = boardsAt stop booking
                    driverNotArrived (_, ride) = isNothing ride.driverArrivalTime
                    ridersHere = filter (\r -> pickedUpHere r && driverNotArrived r) waiting -- filter which etaSec belongs to this pickup
                forM_ ridersHere $ \rider ->
                  safely jobData "notification" (pushIfDue jobData notifications rider etaSec)

-- | Drive times in seconds: driver to the first stop, then stop to stop, from one route call through all the stops.
legDurations :: SendPickupEtaNotificationJobData -> LatLong -> NonEmpty DL.Location -> Environment.Flow (Maybe [Int])
legDurations jobData currentLocation pickupStops = do
  let waypoints = NE.cons currentLocation ((\stop -> LatLong stop.lat stop.lon) <$> pickupStops) -- [driver, A, B ,C ...., Final Pickup]
  routes <-
    Maps.getRoutesForScheduledRides jobData.merchantId jobData.merchantOperatingCityId (Just jobData.bppRideId.getId) $
      Maps.GetRoutesReq {waypoints, mode = Just Maps.CAR, calcPoints = False}
  pure $ do
    legs <- listToMaybe routes >>= (.legDurations)
    -- one leg per stop
    if length legs == length pickupStops then Just (map (.getSeconds) legs) else Nothing -- stops doesnt contain driver location

-- | Sends the rider the rows of the threshold their ETA just crossed.
pushIfDue :: SendPickupEtaNotificationJobData -> [DRN.RideRelatedNotificationConfig] -> (DRB.Booking, DRide.Ride) -> Int -> Environment.Flow ()
pushIfDue jobData notifications (booking, ride) etaSec = do
  let key = "PickupEta:Pushed:" <> jobData.bppRideId.getId <> ":" <> booking.id.getId
  lastPushed <- Redis.safeGet key
  whenJust (thresholdDue (map thresholdSec notifications) lastPushed etaSec) $ \threshold -> do
    -- one failed row does not stop the others, nor the threshold being marked sent
    forM_ (filter ((== threshold) . thresholdSec) notifications) $ \(row :: DRN.RideRelatedNotificationConfig) ->
      safely jobData "notification" $
        SRN.sendCommunicationToCustomer
          SRN.SendCommunicationToCustomerReq
            { notificationType = row.notificationType,
              notificationKey = row.notificationKey,
              maybeAppId = Nothing,
              rideId = Just ride.id,
              messageTransformer = \_ texts -> pure (fillEta etaSec texts),
              merchantId = booking.merchantId,
              merchantOperatingCityId = booking.merchantOperatingCityId,
              configInExperimentVersions = booking.configInExperimentVersions,
              personId = booking.riderId
            }
    Redis.setExp key threshold maxRunSec
    logInfo $ "pickup ETA: notified booking " <> booking.id.getId <> " eta " <> show etaSec <> "s (threshold " <> show threshold <> "s)"

-- | Runs a step, logging instead of failing the job when it throws.
safely :: SendPickupEtaNotificationJobData -> Text -> Environment.Flow () -> Environment.Flow ()
safely jobData step action =
  withTryCatch ("PickupEta:" <> step) action >>= \case
    Left err -> logError $ "pickup ETA: " <> step <> " failed for ride " <> jobData.bppRideId.getId <> ": " <> show err
    Right () -> pure ()
