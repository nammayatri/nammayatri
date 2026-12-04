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
    notifyRunAssigned,
    queueRunEvent,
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
import SharedLogic.Allocator (AllocatorJobType (..), CorporateRunEventJobData (..))
import qualified SharedLogic.CallBAPInternal as CallBAPInternal
import Tools.Metrics (CoreMetrics)

-- | The run's own "BAP": there is none, so the id says so wherever a booking's BAP is read.
corporateRunBapId :: Text
corporateRunBapId = "shared-run"

isCorporateRun :: DRB.Booking -> Bool
isCorporateRun booking = DTC.isSharedRouteTrip booking.tripCategory && booking.bapId == corporateRunBapId

-- | Tells the rider app the run has this driver and ride, so it puts the trip's employees on it. Never fails the
-- assignment: a run the rider app could not link is logged, and its employees are not on it until the next assignment.
notifyRunAssigned ::
  ( MonadFlow m,
    EncFlow m r,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasField "appBackendBapInternal" r CallBAPInternal.AppBackendBapInternal,
    HasRequestId r
  ) =>
  Seconds ->
  DRB.Booking ->
  DRide.Ride ->
  DP.Person ->
  DVeh.Vehicle ->
  m ()
notifyRunAssigned timeDiffFromUtc booking ride driver vehicle = do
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
                awaitingActivation = Just (ride.status == DRide.UPCOMING)
              }
      res <- withTryCatch "corporateRunAssigned" $ CallBAPInternal.corporateRunAssigned bap.apiKey bap.url req
      case res of
        Right linked -> logInfo $ "corporate run " <> booking.id.getId <> " (ride " <> ride.id.getId <> "): " <> show (length linked.bookingIds) <> " employees on it"
        Left err -> logError $ "corporate run " <> booking.id.getId <> " (ride " <> ride.id.getId <> "): the rider app did not link its employees: " <> show err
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
queueRunEvent booking rideId event mbStop cancelledBy =
  when (isCorporateRun booking) $
    createJobIn @_ @'CorporateRunEvent (Just booking.providerId) (Just booking.merchantOperatingCityId) 0 $
      CorporateRunEventJobData
        { bookingId = booking.id,
          rideId,
          event,
          stopLat = fst <$> mbStop,
          stopLon = snd <$> mbStop,
          cancelledBy
        }
