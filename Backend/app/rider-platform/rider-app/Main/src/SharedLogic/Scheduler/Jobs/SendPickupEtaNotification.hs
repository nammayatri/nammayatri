-- | Pushes waiting riders their pickup ETA as it crosses each threshold. One job per ride (for now, shuttle runs).
module SharedLogic.Scheduler.Jobs.SendPickupEtaNotification
  ( sendPickupEtaNotification,
  )
where

import qualified Data.List.NonEmpty as NE
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.Location as DL
import qualified Domain.Types.Ride as DRide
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
import qualified SharedLogic.SharedRoute.Seats as Seats
import SharedLogic.SharedRoute.StopEta
import Storage.Beam.SchedulerJob ()
import qualified Tools.Maps as Maps
import qualified Tools.Notifications as Notify

sendPickupEtaNotification :: Job 'SendPickupEtaNotification -> Environment.Flow ExecutionResult
sendPickupEtaNotification Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) $ do
  let jobData = jobInfo.jobData
  now <- getCurrentTime
  mbSettings <- getEtaSettings jobData.merchantOperatingCityId
  seatRides <- filter (not . Seats.seatEnded . (.status) . snd) <$> Seats.ridesOnRun jobData.bppRideId
  -- seats still waiting or on board
  let seats = [(seat, ride) | (ride, seat) <- seatRides, Seats.seatWaiting ride || ride.status == DRide.INPROGRESS]
      waiting = filter (Seats.seatWaiting . snd) seats
      notReached = filter (isNothing . (.driverArrivalTime) . snd) waiting -- to stop the job
  case (mbSettings, NE.nonEmpty waiting) of
    (Just settings, Just waitingSeats) | not (null notReached),
                                         diffUTCTime now jobData.startedAt < fromIntegral maxRunSec -> do
      Seats.safely "stops ETA" (checkEtas jobData settings now seats waitingSeats)
      pure $ ReSchedule (addUTCTime (fromIntegral settings.intervalSec) now) -- rerun after n minutes, so we get almost live eta updates.
    _ -> pure Complete

-- actual fx
checkEtas :: SendPickupEtaNotificationJobData -> EtaSettings -> UTCTime -> [(DRB.Booking, DRide.Ride)] -> NonEmpty (DRB.Booking, DRide.Ride) -> Environment.Flow ()
checkEtas jobData settings now seats waitingSeats = do
  let waiting = NE.toList waitingSeats
  location <- CallBPP.callGetDriverLocation (listToMaybe (mapMaybe ((.trackingUrl) . snd) waiting))
  if diffUTCTime now location.lastUpdate > fromIntegral (max 120 (2 * settings.intervalSec))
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
                    bookings = map fst (filter (\s -> pickedUpHere s && driverNotArrived s) waiting) -- filter which etaSec belongs to this pickup
                forM_ bookings $ \booking ->
                  Seats.safely "stops ETA push" (pushIfDue jobData settings booking etaSec)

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

-- | Pushes the rider when their ETA crosses a new, lower threshold.
pushIfDue :: SendPickupEtaNotificationJobData -> EtaSettings -> DRB.Booking -> Int -> Environment.Flow ()
pushIfDue jobData settings booking etaSec = do
  let key = "PickupEta:Pushed:" <> jobData.bppRideId.getId <> ":" <> booking.id.getId
  lastPushed <- Redis.safeGet key
  whenJust (thresholdDue settings.thresholdsMinutes lastPushed etaSec) $ \threshold -> do
    Notify.notifyShuttleArrivingInMinutes booking (etaMinutes etaSec) -- convert to minutes, round up.
    Redis.setExp key threshold maxRunSec
    logInfo $ "pickup ETA: pushed seat " <> booking.id.getId <> " eta " <> show etaSec <> "s (threshold " <> show threshold <> " min)"
