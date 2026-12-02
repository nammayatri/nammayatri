{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | A shared ride-hailing run: one BPP booking + ride carrying several passengers, each with their own BAP booking and
-- ride. Exactly one BAP booking (the anchor, held by an ops account) carries the BPP booking id, so every Beckn message
-- for the run lands on it. Passenger bookings have no BPP booking id; their rides share the run's 'bppRideId' and
-- 'trackingUrl'. No column marks any of this: the anchor is the run's ride whose booking holds the BPP booking id.
module SharedLogic.RideRun
  ( RunMember (..),
    Run (..),
    loadRun,
    loadRunForBooking,
    isPassengerBooking,
    resolveBppBookingId,
    activePassengers,
    boardsAt,
    alightsAt,
    samePoint,
    passengerPickup,
    passengerDrop,
  )
where

import Data.List (partition)
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingStatus as DRB
import qualified Domain.Types.Location as DL
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.Ride as QRide

data RunMember = RunMember
  { ride :: DRide.Ride,
    booking :: DRB.Booking
  }

data Run = Run
  { anchor :: RunMember,
    passengers :: [RunMember]
  }

-- | The run a BPP ride belongs to, if it has passengers attached. A normal ride (one BAP ride for the BPP ride) is
-- not a run, so callers keep their normal path for it.
loadRun :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DRide.BPPRide -> m (Maybe Run)
loadRun bppRideId = do
  rides <- QRide.findAllByBPPRideId bppRideId
  if length rides < 2
    then pure Nothing
    else do
      members <- forM rides $ \ride -> do
        booking <- QRB.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
        pure RunMember {ride, booking}
      let (anchors, passengers) = partition (isJust . (.booking.bppBookingId)) members
      case anchors of
        [anchor] -> pure $ Just Run {anchor, passengers}
        [] -> do
          logError $ "Ride run " <> bppRideId.getId <> " has no anchor booking (no booking holds the BPP booking id)"
          pure Nothing
        _ -> do
          logError $ "Ride run " <> bppRideId.getId <> " has " <> show (length anchors) <> " bookings holding the BPP booking id"
          pure Nothing

-- | The run of a passenger booking: its ride's BPP ride id leads to the anchor. Nothing for a booking without a ride
-- (a normal booking before driver assignment) and for normal rides.
loadRunForBooking :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DRB.Booking -> m (Maybe Run)
loadRunForBooking booking =
  QRide.findOneByBookingId booking.id >>= \case
    Nothing -> pure Nothing
    Just ride -> loadRun ride.bppRideId

-- | A passenger of a run: no BPP booking id of its own, but a ride on a run. Bookings before on_init also lack the BPP
-- booking id, but they have no ride yet, so they never match.
isPassengerBooking :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DRB.Booking -> m Bool
isPassengerBooking booking
  | isJust booking.bppBookingId = pure False
  | otherwise = isJust <$> loadRunForBooking booking

-- | The BPP booking id to use for a per-passenger call to the BPP (rating, payment status): the booking's own, or the
-- anchor's for a passenger. Never use it to forward a passenger's cancel: that would cancel the whole run.
resolveBppBookingId :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DRB.Booking -> m (Id DRB.BPPBooking)
resolveBppBookingId booking = case booking.bppBookingId of
  Just bppBookingId -> pure bppBookingId
  Nothing -> do
    mbRun <- loadRunForBooking booking
    (mbRun >>= (.anchor.booking.bppBookingId)) & fromMaybeM (BookingFieldNotPresent "bppBookingId")

-- | Passengers still on the run (not cancelled, not dropped).
activePassengers :: Run -> [RunMember]
activePassengers run =
  filter (\m -> m.booking.status `notElem` [DRB.CANCELLED, DRB.COMPLETED, DRB.REALLOCATED] && m.ride.status `notElem` [DRide.CANCELLED, DRide.COMPLETED]) run.passengers

passengerPickup :: RunMember -> LatLong
passengerPickup m = toLatLong m.booking.fromLocation

passengerDrop :: RunMember -> Maybe LatLong
passengerDrop m = toLatLong <$> bookingDrop m.booking

bookingDrop :: DRB.Booking -> Maybe DL.Location
bookingDrop booking = case booking.bookingDetails of
  DRB.OneWayDetails d -> Just d.toLocation
  DRB.DriverOfferDetails d -> Just d.toLocation
  DRB.OneWaySpecialZoneDetails d -> Just d.toLocation
  DRB.RentalDetails d -> d.stopLocation
  _ -> Nothing

toLatLong :: DL.Location -> LatLong
toLatLong loc = LatLong {lat = loc.lat, lon = loc.lon}

-- | The run's stops are built from the passengers' own points, so they match exactly; the tolerance only absorbs
-- coordinate rounding on the way through the BPP and back.
samePoint :: LatLong -> LatLong -> Bool
samePoint a b = getHighPrecMeters (distanceBetweenInMeters a b) <= 30

boardsAt :: LatLong -> RunMember -> Bool
boardsAt point m = samePoint point (passengerPickup m)

alightsAt :: LatLong -> RunMember -> Bool
alightsAt point m = maybe False (samePoint point) (passengerDrop m)
