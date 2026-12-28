-- | Pushes waiting riders their pickup ETA as it crosses each threshold. One job per ride (for now, shuttle runs).
module SharedLogic.Scheduler.Jobs.SendPickupEtaNotification
  ( sendPickupEtaNotification,
  )
where

import qualified Data.List.NonEmpty as NE
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.Location as DL
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideRelatedNotificationConfig as DRN
import qualified Domain.Types.RideStatus as DRide
import qualified Environment
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Scheduler
import qualified SharedLogic.CallBPP as CallBPP
import SharedLogic.JobScheduler
import qualified SharedLogic.Scheduler.Jobs.ScheduledRideNotificationsToRider as SRN
import qualified SharedLogic.SharedRoute.Seats as Seats
import SharedLogic.SharedRoute.StopEta
import Storage.Beam.SchedulerJob ()
import qualified Tools.Maps as Maps

sendPickupEtaNotification :: Job 'SendPickupEtaNotification -> Environment.Flow ExecutionResult
sendPickupEtaNotification Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) $ do
  let jobData = jobInfo.jobData
  now <- getCurrentTime
  let withinLifetime = diffUTCTime now jobData.startedAt < fromIntegral maxRunSec
      nextCheck = ReSchedule (addUTCTime (fromIntegral checkIntervalSec) now) -- rerun every minute, so we get almost live eta updates.
      -- a failed read is retried on the next check, not left to end the job
  withTryCatch "PickupEta:seats" (Seats.ridesOnRun jobData.bppRideId) >>= \case
    Left err -> do
      logError $ "pickup ETA: seats not readable for run ride " <> jobData.bppRideId.getId <> ": " <> show err
      pure $ if withinLifetime then nextCheck else Complete
    Right rides -> do
      let seatRides = filter (not . Seats.seatEnded . (.status) . snd) rides
          -- seats still waiting or on board
          seats = [(seat, ride) | (ride, seat) <- seatRides, Seats.seatWaiting ride || ride.status == DRide.INPROGRESS]
          waiting = filter (Seats.seatWaiting . snd) seats
          notReached = filter (isNothing . (.driverArrivalTime) . snd) waiting -- to stop the job
      case NE.nonEmpty waiting of
        Just waitingSeats
          | not (null notReached),
            withinLifetime ->
            getEtaSettings jobData.merchantOperatingCityId (fst (NE.head waitingSeats)).tripCategory >>= \case
              Nothing -> pure Complete
              Just settings -> do
                Seats.safely "stops ETA" (checkEtas jobData settings now seats waitingSeats)
                pure nextCheck
        _ -> pure Complete

-- actual fx
checkEtas :: SendPickupEtaNotificationJobData -> EtaSettings -> UTCTime -> [(DRB.Booking, DRide.Ride)] -> NonEmpty (DRB.Booking, DRide.Ride) -> Environment.Flow ()
checkEtas jobData settings now seats waitingSeats = do
  let waiting = NE.toList waitingSeats
  location <- CallBPP.callGetDriverLocation (listToMaybe (mapMaybe ((.trackingUrl) . snd) waiting))
  if diffUTCTime now location.lastUpdate > fromIntegral (max 120 (2 * checkIntervalSec))
    then logError $ "pickup ETA: driver location is stale for run ride " <> jobData.bppRideId.getId
    else do
      stops <- Seats.runStops (fst (NE.head waitingSeats))

      let unmatched = [seat.id.getId | (seat, _) <- waiting, not (any (`Seats.seatBoardsAt` seat) stops)] -- should not happen: every seat's pickup is one of its run's stops
      unless (null unmatched) $
        logError $ "pickup ETA: pickup of seats " <> show unmatched <> " is not a stop of run ride " <> jobData.bppRideId.getId

      let boardsAt stop = any (Seats.seatBoardsAt stop . fst) waiting -- remove everything after last pickup.
          ahead stop = boardsAt stop || any (Seats.seatAlightsAt stop . fst) seats
      case NE.nonEmpty (upToLast boardsAt (filter ahead stops)) of
        Nothing -> logError $ "pickup ETA: no stop of the run matches a waiting rider, run ride " <> jobData.bppRideId.getId
        Just route ->
          legDurations jobData location.currPoint route >>= \case
            Nothing -> logError $ "pickup ETA: maps gave no drive for a leg, run ride " <> jobData.bppRideId.getId
            Just legs ->
              forM_ (zip (NE.toList route) (stopEtas settings.stopWaitSec legs)) $ \(stop, etaSec) -> do
                let pickedUpHere (seat, _) = Seats.seatBoardsAt stop seat
                    driverNotArrived (_, ride) = isNothing ride.driverArrivalTime
                    seatsHere = filter (\s -> pickedUpHere s && driverNotArrived s) waiting -- filter which etaSec belongs to this pickup
                forM_ seatsHere $ \seat ->
                  Seats.safely "stops ETA push" (pushIfDue jobData settings seat etaSec)

-- | Drive times in seconds: driver to the first stop, then stop to stop, from one route call through all the stops.
legDurations :: SendPickupEtaNotificationJobData -> LatLong -> NonEmpty DL.Location -> Environment.Flow (Maybe [Int])
legDurations jobData currentLocation stops = do
  let waypoints = NE.cons currentLocation ((\stop -> LatLong stop.lat stop.lon) <$> stops) -- [driver, A, B ,C ...., Final Pickup]
  routes <-
    Maps.getRoutesForScheduledRides jobData.merchantId jobData.merchantOperatingCityId (Just jobData.bppRideId.getId) $
      Maps.GetRoutesReq {waypoints, mode = Just Maps.CAR, calcPoints = False}
  pure $ do
    legs <- listToMaybe routes >>= (.legDurations)
    -- one leg per stop
    if length legs == length stops then Just (map (.getSeconds) legs) else Nothing -- stops doesnt contain driver location

-- | Sends the rider the rows of the threshold their ETA just crossed.
pushIfDue :: SendPickupEtaNotificationJobData -> EtaSettings -> (DRB.Booking, DRide.Ride) -> Int -> Environment.Flow ()
pushIfDue jobData settings (booking, ride) etaSec = do
  let key = "PickupEta:Pushed:" <> jobData.bppRideId.getId <> ":" <> booking.id.getId
  lastPushed <- Redis.safeGet key
  whenJust (thresholdDue (map thresholdSec settings.notifications) lastPushed etaSec) $ \threshold -> do
    -- one failed row does not stop the others, nor the threshold being marked sent
    forM_ (filter ((== threshold) . thresholdSec) settings.notifications) $ \(row :: DRN.RideRelatedNotificationConfig) ->
      Seats.safely "stops ETA notification" $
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
    logInfo $ "pickup ETA: pushed seat " <> booking.id.getId <> " eta " <> show etaSec <> "s (threshold " <> show threshold <> "s)"
