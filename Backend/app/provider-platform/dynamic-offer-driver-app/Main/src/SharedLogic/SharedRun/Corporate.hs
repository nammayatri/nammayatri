{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Corporate-shuttle runs and their employees. A run is made here by the materialiser (no BAP behind its booking);
-- once a driver has it, the rider app puts the trip's employees for that date on its ride as a ride run (their
-- shuttle_trip rows), and from then on the run's passengers are that ride run's: listed, confirmed at pickup and told
-- of the run's events through the rider app's ride-run endpoints.
module SharedLogic.SharedRun.Corporate
  ( corporateRunBapId,
    isCorporateRun,
    sendRunAssigned,
    queueRunAssigned,
    queueRunEvent,
    queueRunMessage,
    retryOrGiveUp,
  )
where

import Control.Applicative ((<|>))
import qualified Data.HashMap.Strict as HM
import qualified Data.Time as Time
import qualified Domain.Types.Booking as DRB
import Domain.Types.Location (LocationAddress (..))
import qualified Domain.Types.Location as DLoc
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.Trip as DTC
import qualified Domain.Types.Vehicle as DVeh
import Kernel.External.Encryption (decrypt)
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Scheduler.Environment (JobCreator)
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import Lib.Scheduler.Types (ExecutionResult (..))
import SharedLogic.Allocator (AllocatorJobType (..), CorporateRunAssignedJobData (..), CorporateRunEventJobData (..))
import qualified SharedLogic.CallBAPInternal as CallBAPInternal
import Tools.Metrics (CoreMetrics)

-- | The run's own "BAP": there is none, so the id says so wherever a booking's BAP is read.
corporateRunBapId :: Text
corporateRunBapId = "shared-run"

isCorporateRun :: DRB.Booking -> Bool
isCorporateRun booking = DTC.isSharedRouteTrip booking.tripCategory && booking.bapId == corporateRunBapId

-- | A driver took the run: the allocator tells the rider app (SharedLogic.Allocator.Jobs.SharedRun.CorporateRunAssigned),
-- retrying until it has linked the run. Never fails the assignment.
queueRunAssigned :: JobCreator r m => DRB.Booking -> DRide.Ride -> m ()
queueRunAssigned booking ride =
  when (isCorporateRun booking) $
    createJobIn @_ @'CorporateRunAssigned (Just booking.providerId) (Just booking.merchantOperatingCityId) 0 $
      CorporateRunAssignedJobData {bookingId = booking.id, rideId = ride.id}

-- | Tells the rider app the run has this driver and ride, so it puts the trip's employees on it (anchor booking and
-- ride, then the trip's CONFIRMED employees). Throws when the rider app did not link it, for the job to try again; a
-- repeated call links nobody twice.
sendRunAssigned ::
  ( MonadFlow m,
    EncFlow m r,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasField "appBackendBapInternal" r CallBAPInternal.AppBackendBapInternal,
    HasRequestId r
  ) =>
  Seconds ->
  -- the run's merchant's subscriber id
  Text ->
  DRB.Booking ->
  DRide.Ride ->
  DP.Person ->
  DVeh.Vehicle ->
  m ()
sendRunAssigned timeDiffFromUtc bppSubscriberId booking ride driver vehicle = do
  bap <- asks (.appBackendBapInternal)
  mobile <- maybe (pure "") decrypt driver.mobileNumber
  case booking.tripId of
    Nothing -> logError $ "corporate run " <> booking.id.getId <> " has no trip id; its employees cannot be linked"
    Just tripId -> do
      let req =
            CallBAPInternal.CorporateRunAssignedReq
              { bppBookingId = booking.id.getId,
                bppRideId = ride.id.getId,
                tripId,
                serviceDate = Time.utctDay (Time.addUTCTime (fromIntegral timeDiffFromUtc) booking.startTime),
                startTime = booking.startTime,
                routeCode = booking.routeCode,
                runPickup = point booking.fromLocation,
                runDrop = maybe (point booking.fromLocation) point booking.toLocation,
                driverName = driver.firstName <> maybe "" (" " <>) driver.lastName,
                driverMobileNumber = mobile,
                driverMobileCountryCode = driver.mobileCountryCode,
                vehicleNumber = vehicle.registrationNo,
                vehicleModel = vehicle.model,
                vehicleColor = Just vehicle.color,
                vehicleVariant = show vehicle.variant,
                vehicleServiceTierType = show booking.vehicleServiceTier,
                trackingUrl = Just (showBaseUrl ride.trackingUrl),
                awaitingActivation = Just (ride.status == DRide.UPCOMING),
                bppSubscriberId = Just bppSubscriberId
              }
      linked <- CallBAPInternal.corporateRunAssigned bap.apiKey bap.url req
      logInfo $ "corporate run " <> booking.id.getId <> " (ride " <> ride.id.getId <> "): " <> show (length linked.bookingIds) <> " employees on it"
  where
    point loc =
      CallBAPInternal.CorporateRunPoint
        { lat = loc.lat,
          lon = loc.lon,
          address = fromMaybe "" (loc.address.fullAddress <|> loc.address.area <|> loc.address.street)
        }

-- | Queues one event of a corporate run's ride for the rider app (the rider app's CorporateRunEvent name: ACTIVATED, STARTED,
-- DRIVER_ARRIVED, STOP_ARRIVED, STOP_DEPARTED, COMPLETED, CANCELLED, DRIVER_DROPPED). The allocator delivers it
-- (SharedLogic.Allocator.Jobs.SharedRun.CorporateRunEvent), retrying a failed call. Other bookings: nothing.
-- ACTIVATED: the driver activated the run at its pickup (its ride UPCOMING -> NEW, now trackable).
queueRunEvent :: JobCreator r m => DRB.Booking -> Maybe (Id DRide.Ride) -> Text -> Maybe (Double, Double) -> Maybe Text -> m ()
queueRunEvent booking rideId event mbStop cancelledBy = queueRunEvent' booking rideId event mbStop cancelledBy Nothing

-- | An event of the run's ride that carries text for its employees: NEW_MESSAGE (the driver's chat message, broadcast
-- to everyone on the run) or SAFETY_ALERT (the reason code, for those on board).
queueRunMessage :: JobCreator r m => DRB.Booking -> Id DRide.Ride -> Text -> Text -> m ()
queueRunMessage booking rideId event text = queueRunEvent' booking (Just rideId) event Nothing Nothing (Just text)

queueRunEvent' :: JobCreator r m => DRB.Booking -> Maybe (Id DRide.Ride) -> Text -> Maybe (Double, Double) -> Maybe Text -> Maybe Text -> m ()
queueRunEvent' booking rideId event mbStop cancelledBy message =
  when (isCorporateRun booking) $
    createJobIn @_ @'CorporateRunEvent (Just booking.providerId) (Just booking.merchantOperatingCityId) 0 $
      CorporateRunEventJobData
        { bookingId = booking.id,
          rideId,
          event,
          stopLat = fst <$> mbStop,
          stopLon = snd <$> mbStop,
          cancelledBy,
          message
        }

-- | After a failed delivery to the rider app (it was down, or the run is not linked there yet), a corporate-run job
-- goes again in 30 s, until 3 h after it was made; then it is given up and logged. Rescheduled by the job itself, so it
-- does not depend on the scheduler's retry-on-exception setting, and never comes back at once.
retryOrGiveUp :: (MonadFlow m) => Text -> UTCTime -> SomeException -> m ExecutionResult
retryOrGiveUp what jobCreatedAt err = do
  now <- getCurrentTime
  if diffUTCTime now jobCreatedAt < 3 * 3600
    then do
      logWarning $ what <> ": the rider app did not take it, trying again in 30 s: " <> show err
      pure $ ReSchedule (addUTCTime 30 now)
    else do
      logError $ "CORPORATE_RUN_DELIVERY_GIVEN_UP " <> what <> ": still failing 3 h after it was queued: " <> show err
      pure $ Terminate (show err)
