{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The seats of a shared-route run (corporate shuttle). A run is one booking and one ride on the driver platform; here
-- every rider on it holds a booking of their own (trip category SharedRoute) that names the run as its BPP booking
-- (the run's key, see 'Domain.Types.SharedRoute.sharedRunKey'), and a ride of their own on the run's BPP ride. Nothing
-- marks a seat beyond that: every Beckn callback and internal event of the run is applied to each seat it concerns
-- ('Domain.Action.Beckn.OnUpdate', 'Domain.Action.Internal.StopEvents', ...), with these helpers.
--
-- A seat's own stops are its booking's pickup and drop; the run's stops are kept once per run, mapped in
-- location_mapping under the run's key (the booking's fulfillment id, see 'runKey'). A stop's code rides in its Location's address extras,
-- on the run's stops and on the seats' pickups and drops alike, so a seat is matched to a stop by code (by distance
-- when a code is missing).
module SharedLogic.SharedRoute.Seats
  ( isSeat,
    runKey,
    runBookingId,
    seatEnded,
    seatsOfRun,
    activeSeats,
    fellowSeats,
    seatsAtFirstStop,
    seatsBoardingAt,
    seatRide,
    ridesOnRun,
    onBoard,
    runStops,
    stopCodeOf,
    seatPickup,
    seatDrop,
    seatBoardsAt,
    seatAlightsAt,
    boardSeat,
    dropSeat,
    noShowSeat,
    leaveRun,
    notifySeatArrival,
    safely,
  )
where

import qualified BecknV2.OnDemand.Settlement as Settlement
import Control.Applicative ((<|>))
import qualified Domain.Action.Beckn.Common as Common
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingCancellationReason as DBCR
import qualified Domain.Types.BookingStatus as DRB
import qualified Domain.Types.Location as DL
import qualified Domain.Types.LocationAddress as DLA
import qualified Domain.Types.LocationMapping as DLM
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import qualified Domain.Types.Trip as Trip
import Environment
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import qualified Storage.CachedQueries.Person.PersonFlowStatus as QPFS
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.LocationMapping as QLM
import qualified Storage.Queries.Ride as QRide
import qualified Tools.Notifications as Notify

-- | A booking that is a seat on a shared-route run.
isSeat :: DRB.Booking -> Bool
isSeat booking = Trip.hasSharedRouteTrip booking.tripCategory

-- | The run the seat is on: 'Domain.Types.SharedRoute.sharedRunKey' of its route, trip and date. It is the BPP's quote
-- for the run, so the seat's fulfillment id from its booking on (and its BPP booking id once the BPP has acknowledged it);
-- the seat's item (bppEstimateId) is the trip. The run's stops are mapped under it.
runKey :: DRB.Booking -> Text
runKey seat = fromMaybe seat.bppEstimateId seat.fulfillmentId

-- | The run as the BPP booking the seats name: the acknowledged BPP booking id, else the run key it will be.
runBookingId :: DRB.Booking -> Id DRB.BPPBooking
runBookingId seat = fromMaybe (Id (runKey seat)) seat.bppBookingId

-- | A seat that is no longer on its run: cancelled, dropped, or moved to another run.
seatEnded :: DRB.BookingStatus -> Bool
seatEnded status = status `elem` [DRB.CANCELLED, DRB.COMPLETED, DRB.REALLOCATED, DRB.RESCHEDULED]

-- | Every seat of the run, whatever its state: the bookings naming the run's BPP booking.
seatsOfRun :: Id DRB.BPPBooking -> Flow [DRB.Booking]
seatsOfRun = QRB.findAllByBPPBookingId

-- | The seats still on the run: not cancelled, dropped, or moved to another run.
activeSeats :: Id DRB.BPPBooking -> Flow [DRB.Booking]
activeSeats bppBookingId = filter (not . seatEnded . (.status)) <$> seatsOfRun bppBookingId

-- | The seats still on this seat's run (this one among them).
fellowSeats :: DRB.Booking -> Flow [DRB.Booking]
fellowSeats = activeSeats . runBookingId

-- | The seats boarding at the run's first stop: the ones the run's way to its pickup, and its start, concern (the others
-- are reached through the run's stop events).
seatsAtFirstStop :: DRB.Booking -> Flow [DRB.Booking]
seatsAtFirstStop seat = do
  mbFirstStop <- listToMaybe <$> runStops seat
  filter (\s -> maybe False (`seatBoardsAt` s) mbFirstStop) <$> fellowSeats seat

-- | The seat's ride on this ride of the run (the run may have had a driver before, each with a ride).
seatRide :: DRB.Booking -> Id DRide.BPPRide -> Flow (Maybe DRide.Ride)
seatRide seat bppRideId = listToMaybe . filter ((== bppRideId) . (.bppRideId)) <$> QRide.findAllByRBId seat.id

-- | Every ride on the run's BPP ride with its seat: the seats that were given this driver.
ridesOnRun :: Id DRide.BPPRide -> Flow [(DRide.Ride, DRB.Booking)]
ridesOnRun bppRideId = do
  rides <- QRide.findAllByBPPRideId bppRideId
  catMaybes <$> forM rides (\ride -> fmap (ride,) <$> QRB.findById ride.bookingId)

-- | The seats on board the run's ride now: those whose ride on it is in progress.
onBoard :: Id DRide.BPPRide -> Flow [DRB.Booking]
onBoard bppRideId = map snd . filter ((== DRide.INPROGRESS) . (.status) . fst) <$> ridesOnRun bppRideId

-- | The run's stops in driving order, from the one copy kept under the run's key.
runStops :: DRB.Booking -> Flow [DL.Location]
runStops seat = do
  mappings <- QLM.getLatestStopsByEntityId' (runKey seat)
  catMaybes <$> forM mappings (QL.findById . DLM.locationId)

-- | A stop's code: the rider platform and the driver platform both keep it in the Location's address extras.
stopCodeOf :: DL.Location -> Maybe Text
stopCodeOf location = DLA.extras location.address

seatPickup :: DRB.Booking -> DL.Location
seatPickup seat = seat.fromLocation

seatDrop :: DRB.Booking -> Maybe DL.Location
seatDrop seat = case seat.bookingDetails of
  DRB.SharedRouteDetails details -> Just details.toLocation
  _ -> Nothing

-- | The seat gets in at this stop of the run.
seatBoardsAt :: DL.Location -> DRB.Booking -> Bool
seatBoardsAt stop seat = sameStop stop (seatPickup seat)

-- | The seat gets off at this stop of the run.
seatAlightsAt :: DL.Location -> DRB.Booking -> Bool
seatAlightsAt stop seat = maybe False (sameStop stop) (seatDrop seat)

-- | By code when both carry one; else within 30 m (the points come from the same plan, the tolerance only absorbs
-- coordinate rounding on the way through the driver platform and back).
sameStop :: DL.Location -> DL.Location -> Bool
sameStop a = matchesStop (stopCodeOf a) (LatLong a.lat a.lon)

matchesStop :: Maybe Text -> LatLong -> DL.Location -> Bool
matchesStop code point location = case (code, stopCodeOf location) of
  (Just a, Just b) -> a == b
  _ -> getHighPrecMeters (distanceBetweenInMeters point (LatLong location.lat location.lon)) <= 30

-- | The seats of this seat's run boarding at the stop with this code (or at this point, when a code is missing): what
-- the location service's stop detection names.
seatsBoardingAt :: DRB.Booking -> Maybe Text -> LatLong -> Flow [DRB.Booking]
seatsBoardingAt seat code point = filter (matchesStop code point . seatPickup) <$> fellowSeats seat

-- | The rider got in: their ride is in progress from now, as a ride is from its start.
boardSeat :: DRB.Booking -> DRide.Ride -> Flow ()
boardSeat seat ride = do
  now <- getCurrentTime
  let boarded = ride {DRide.status = DRide.INPROGRESS, DRide.rideStartTime = Just now}
  QRide.updateMultiple ride.id boarded
  QPFS.clearCache seat.riderId
  safely "notify boarded" $ Notify.notifyOnRideStarted seat boarded

-- | The rider got off: their ride and booking are complete, at the fare the seat was booked at.
dropSeat :: DRB.Booking -> DRide.Ride -> Flow ()
dropSeat seat ride = do
  now <- getCurrentTime
  let dropped = ride {DRide.status = DRide.COMPLETED, DRide.rideStartTime = ride.rideStartTime <|> Just now, DRide.rideEndTime = Just now, DRide.fare = Just seat.estimatedFare, DRide.totalFare = Just seat.estimatedTotalFare}
  QRide.updateMultiple ride.id dropped
  QRB.updateStatus seat.riderId seat.id DRB.COMPLETED
  QPFS.clearCache seat.riderId
  safely "notify dropped" $ Notify.notifyOnRideCompleted seat dropped [] 0

-- | The rider did not get in (the driver gave up on them at the stop, or the run ended without them): the seat is
-- cancelled, by whoever gave up, as any booking is.
noShowSeat :: DRB.Booking -> Maybe DRide.Ride -> DBCR.CancellationSource -> Flow ()
noShowSeat seat mbRide source =
  Common.cancellationTransaction seat mbRide source Nothing Nothing Nothing Nothing Nothing False False (Settlement.settlementFromTags Nothing)

-- | The seat leaves its run without a word to the rider (the caller tells them in its own terms: the plan moved them,
-- or they cancelled): its rides on the run are cancelled and the booking with them, as a booking that never got its
-- driver is closed. Nothing goes to the BPP: the run goes on without this seat, which it no longer lists.
leaveRun :: DRB.Booking -> Flow ()
leaveRun seat = do
  rides <- QRide.findAllByRBId seat.id
  forM_ (filter ((`notElem` [DRide.CANCELLED, DRide.COMPLETED]) . (.status)) rides) $ \ride -> QRide.updateStatus ride.id DRide.CANCELLED
  unless (seat.status `elem` [DRB.CANCELLED, DRB.COMPLETED]) $ QRB.updateStatus seat.riderId seat.id DRB.CANCELLED
  QPFS.clearCache seat.riderId

-- | The run is reaching, or has reached, the seat's pickup: the rider is told as on any ride.
notifySeatArrival :: DRB.Booking -> DRide.Ride -> DRide.DriverArrivalStatus -> Flow ()
notifySeatArrival seat ride status = do
  when (status == DRide.DRIVER_REACHED && isNothing ride.driverArrivalTime) $ do
    now <- getCurrentTime
    QRide.updateDriverArrival ride.id (Just now)
  QPFS.clearCache seat.riderId
  Common.updateAndNotifyDriverArrivalStatus seat ride status

-- | One seat failing must never fail the run's event for the others (or the driver's call that triggered it).
safely :: Text -> Flow () -> Flow ()
safely tag action =
  withTryCatch ("sharedRouteSeat:" <> tag) action >>= \case
    Left err -> logError $ "shared-route seat " <> tag <> " failed: " <> show err
    Right () -> pure ()
