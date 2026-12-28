-- | ETA notifications to riders waiting for their pickup, on shuttle runs and scheduled rides.
module SharedLogic.PickupEtaNotification
  ( PickupRoute (..),
    getEtaNotifications,
    startPickupEtaJob,
    ridesOf,
    isWaiting,
    boardsAt,
    pickupRoute,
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

import qualified Data.List.NonEmpty as NE
import qualified Data.Text as T
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.Location as DL
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideRelatedNotificationConfig as DRN
import qualified Domain.Types.RideStatus as DRide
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
import qualified SharedLogic.SharedRoute.Seats as Seats
import Storage.Beam.SchedulerJob ()
import Storage.ConfigPilot.Config.RideRelatedNotificationConfig (RideRelatedNotificationConfigDimensions (..))

-- | The stops the driver drives through to reach the waiting riders.
data PickupRoute = PickupRoute
  { stops :: NonEmpty DL.Location, -- in order, ending at the last pickup
    stopWaitSec :: Int -- wait at each stop on the way
  }

-- | The trip category's PICKUP_ETA rows (a row's timeDiff is its threshold); none, no ETA notifications.
getEtaNotifications :: Id DMOC.MerchantOperatingCity -> Maybe TripCategory -> Flow [DRN.RideRelatedNotificationConfig]
getEtaNotifications cityId tripCategory =
  filter ((> 0) . thresholdSec) . SN.forTripCategory tripCategory
    <$> getConfig (RideRelatedNotificationConfigDimensions {merchantOperatingCityId = cityId.getId, timeDiffEvent = Just DRN.PICKUP_ETA}) Nothing

-- | Starts the ride's ETA job once, when its driver is activated (a shuttle run's ride is shared by its seats).
startPickupEtaJob :: DRB.Booking -> Id DRide.BPPRide -> Flow ()
startPickupEtaJob booking bppRideId = do
  notifications <- getEtaNotifications booking.merchantOperatingCityId booking.tripCategory
  unless (null notifications) $ do
    let lockKey = "PickupEta:Started:" <> bppRideId.getId
    started <- Redis.tryLockRedis lockKey maxRunSec
    when started $ do
      now <- getCurrentTime
      created <-
        withTryCatch "PickupEta:createJob" $
          createJobIn @_ @'SendPickupEtaNotification (Just booking.merchantId) (Just booking.merchantOperatingCityId) 2 $
            SendPickupEtaNotificationJobData
              { merchantId = booking.merchantId,
                merchantOperatingCityId = booking.merchantOperatingCityId,
                bppRideId,
                startedAt = now
              }
      -- no job made: free the lock so the ride's next activation callback can start it
      case created of
        Left err -> do
          Redis.unlockRedis lockKey
          logError $ "pickup ETA: job not created for ride " <> bppRideId.getId <> ": " <> show err
        Right () -> pure ()

ridesOf :: Id DRide.BPPRide -> Flow [(DRB.Booking, DRide.Ride)]
ridesOf bppRideId = map (\(ride, booking) -> (booking, ride)) <$> Seats.ridesOnRun bppRideId

isWaiting :: DRide.Ride -> Bool
isWaiting = Seats.seatWaiting

boardsAt :: DL.Location -> DRB.Booking -> Bool
boardsAt = Seats.seatBoardsAt

-- | The route to the waiting riders: a shuttle run's remaining stops, or a scheduled ride's pickup. The only place that
-- tells the two apart.
pickupRoute :: NonEmpty (DRB.Booking, DRide.Ride) -> [(DRB.Booking, DRide.Ride)] -> Flow (Maybe PickupRoute)
pickupRoute waiting riders
  | Seats.isSeat firstRider = do
    runStops <- Seats.runStops firstRider
    let unmatched = [seat.id.getId | (seat, _) <- NE.toList waiting, not (any (`boardsAt` seat) runStops)] -- should not happen: every seat's pickup is one of its run's stops
    unless (null unmatched) $
      logError $ "pickup ETA: pickup of seats " <> show unmatched <> " is not a stop of their run"
    let boardsHere stop = any (boardsAt stop . fst) waiting
        -- riders still waiting or on board: a stop where one of them gets off is on the way
        active = filter (\(_, ride) -> isWaiting ride || ride.status == DRide.INPROGRESS) riders
        ahead stop = boardsHere stop || any (Seats.seatAlightsAt stop . fst) active
    waitSec <- maybe (round (RP.defaultPlannerConfig).stopSecs) Planning.stopWaitSeconds <$> ShuttleConfig.findShuttleConfig firstRider.merchantOperatingCityId
    pure $ (\route -> PickupRoute {stops = route, stopWaitSec = waitSec}) <$> NE.nonEmpty (upToLast boardsHere (filter ahead runStops)) -- remove everything after last pickup.
  | otherwise = pure $ Just PickupRoute {stops = firstRider.fromLocation :| [], stopWaitSec = 0}
  where
    firstRider = fst (NE.head waiting)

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
