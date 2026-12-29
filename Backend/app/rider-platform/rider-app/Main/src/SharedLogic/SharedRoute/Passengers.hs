{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Who is on a shared-route run: every seat's ride on the run's one BPP ride, with where each rider boards and alights.
-- Kept apart from SharedLogic.SharedRoute.Seats, which reaches Domain.Types.Booking.API, so the booking API can list a
-- seat's fellow riders without an import cycle.
module SharedLogic.SharedRoute.Passengers
  ( seatEnded,
    runSeatFor,
    isOnDemandSeat,
    keepMatchingClosesAt,
    matchingClosesAt,
    countCoRiders,
    unlessRun,
    stopCodeOf,
    placeCode,
    sameStop,
    matchesStop,
    seatPickup,
    seatDrop,
    ridesOnRun,
    runPassengers,
    runProgress,
  )
where

import qualified API.Types.UI.SharedCabInternal as API
import Data.Maybe (listToMaybe)
import qualified Data.Text as T
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingStatus as DRB
import qualified Domain.Types.Location as DL
import qualified Domain.Types.LocationAddress as DLA
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import qualified Domain.Types.RiderPreferredOption as DRPO
import qualified Domain.Types.StopInformation as DSI
import qualified Domain.Types.Trip as Trip
import qualified EulerHS.Language as L
import EulerHS.Prelude hiding (id)
import Kernel.External.Encryption (decrypt)
import Kernel.External.Maps.Types (LatLong (..))
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Getter (OwnershipCheckEnabledKey (..))
import qualified Safety.Domain.Types.SafetySettings as Fields
import Safety.Storage.BeamFlow (BeamFlow)
import qualified Safety.Storage.Queries.SafetySettingsExtra as QSafety
import qualified SharedLogic.Person as SLP
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.PersonExtra as QPersonExtra
import qualified Storage.Queries.QueriesExtra.BookingLite as QBookingLite
import qualified Storage.Queries.QueriesExtra.SearchRequestLite as QSRLite
import qualified Storage.Queries.Ride as QRide

-- | A seat that is no longer on its run: cancelled, dropped, or moved to another run.
seatEnded :: DRB.BookingStatus -> Bool
seatEnded status = status `elem` [DRB.CANCELLED, DRB.COMPLETED, DRB.REALLOCATED, DRB.RESCHEDULED]

-- | A seat standing for a shared-route run in a message of the run's own. A run is one BPP booking with a booking per
-- seat here, and its messages come two ways: a seat's (its confirm, its init), whose transaction is the seat's own
-- search and names it; and the run's (its assignment, its stop events), whose transaction is the run's, which no seat
-- has. For those, any seat the message fits stands for the run, and the seat delivery (SharedLogic.SharedRoute.Seats)
-- then reaches every seat it concerns.
runSeatFor :: (CacheFlow m r, EsqDBFlow m r) => Id DRB.BPPBooking -> (DRB.Booking -> Bool) -> m (Maybe DRB.Booking)
runSeatFor bppBookingId fits = find (\seat -> Trip.hasSharedRouteTrip seat.tripCategory && fits seat) <$> QRB.findAllByBPPBookingId bppBookingId

matchingClosesAtKey :: Id DRB.BPPBooking -> Text
matchingClosesAtKey bppBookingId = "SharedRide:MatchingClosesAt:" <> bppBookingId.getId

keepMatchingClosesAt :: (MonadFlow m, CacheFlow m r) => Id DRB.BPPBooking -> UTCTime -> m ()
keepMatchingClosesAt bppBookingId closesAt = do
  now <- getCurrentTime
  earliest <- maybe closesAt (min closesAt) <$> matchingClosesAt bppBookingId
  Redis.setExp (matchingClosesAtKey bppBookingId) earliest (max 0 (ceiling (diffUTCTime earliest now)) + 600)

matchingClosesAt :: CacheFlow m r => Id DRB.BPPBooking -> m (Maybe UTCTime)
matchingClosesAt bppBookingId = Redis.safeGet (matchingClosesAtKey bppBookingId)

countCoRiders :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DRB.Booking -> Id DRB.BPPBooking -> m Int
countCoRiders bookingId bppBookingId = length . filter isCoRider <$> withoutOwnershipCheck (QBookingLite.findAllByBPPBookingIdLite bppBookingId)
  where
    isCoRider seat = seat.id /= bookingId && seat.status /= DRB.NEW && not (seatEnded seat.status)

isOnDemandSeat :: (CacheFlow m r, EsqDBFlow m r) => DRB.Booking -> m Bool
isOnDemandSeat booking
  | Trip.hasSharedRouteTrip booking.tripCategory && not booking.isScheduled = maybe False ((/= DRPO.SharedRoute) . (.riderPreferredOption)) <$> QSRLite.findByIdLite (Id booking.transactionId)
  | otherwise = pure False

-- | An internal callback of the driver platform about "the rider" of a ride, which on a shared-route run means nobody:
-- its many riders ride at their booked fare, board at the route's stops, and are not rated as one. A run gets the
-- stand-in answer, logged; any other booking gets the action.
unlessRun :: (MonadFlow m, HasField "tripCategory" booking (Maybe Trip.TripCategory)) => Text -> booking -> a -> m a -> m a
unlessRun what booking standIn act
  | Trip.hasSharedRouteTrip booking.tripCategory = do
    logInfo $ what <> ": not asked of a rider on a shared-route run"
    pure standIn
  | otherwise = act

-- | A stop's code: the rider platform and the driver platform both keep it in the Location's address extras.
stopCodeOf :: DL.Location -> Maybe Text
stopCodeOf location = DLA.extras location.address

-- | By code when both carry one; else within 30 m (the points come from the same plan, the tolerance only absorbs
-- coordinate rounding on the way through the driver platform and back).
sameStop :: DL.Location -> DL.Location -> Bool
sameStop a = matchesStop (stopCodeOf a) (LatLong a.lat a.lon)

matchesStop :: Maybe Text -> LatLong -> DL.Location -> Bool
matchesStop code point location = case (code, stopCodeOf location) of
  (Just a, Just b) | not (any isPlaceCode [a, b]) -> a == b
  _ -> getHighPrecMeters (distanceBetweenInMeters point (LatLong location.lat location.lon)) <= 30

placeCode :: LatLong -> Text
placeCode point = placeCodePrefix <> show (round (point.lat * 1e5) :: Integer) <> "_" <> show (round (point.lon * 1e5) :: Integer)

isPlaceCode :: Text -> Bool
isPlaceCode = T.isPrefixOf placeCodePrefix

placeCodePrefix :: Text
placeCodePrefix = "OD_"

seatPickup :: DRB.Booking -> DL.Location
seatPickup seat = seat.fromLocation

seatDrop :: DRB.Booking -> Maybe DL.Location
seatDrop seat = case seat.bookingDetails of
  DRB.OneWayDetails details -> Just details.toLocation
  _ -> Nothing

-- | Every ride on the run's BPP ride with its seat: the seats that were given this driver. They are other riders'
-- bookings, read on the run's behalf (a seat's fellow riders, the driver's passenger list), so a rider's request reads
-- them with its ownership check off, as Storage.Queries.RideExtra reads a ride's booking.
ridesOnRun :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DRide.BPPRide -> m [(DRide.Ride, DRB.Booking)]
ridesOnRun bppRideId = withoutOwnershipCheck $ do
  rides <- QRide.findAllByBPPRideId bppRideId
  catMaybes <$> forM rides (\ride -> fmap (ride,) <$> QRB.findById ride.bookingId)

withoutOwnershipCheck :: MonadFlow m => m a -> m a
withoutOwnershipCheck readSeats = do
  checkWasOn <- L.getOptionLocal OwnershipCheckEnabledKey
  L.setOptionLocal OwnershipCheckEnabledKey False
  seats <- readSeats
  L.setOptionLocal OwnershipCheckEnabledKey (fromMaybe True checkWasOn)
  pure seats

-- | A shared-route run's stop progress, numbered as the booking lists the run's stops: the rows carry the driver
-- platform's numbers, which have gaps once a stop has left the run.
runProgress :: DRB.Booking -> [DSI.StopInformation] -> [DSI.StopInformation]
runProgress booking progress = case booking.bookingDetails of
  DRB.OneWayDetails details -> [row {DSI.stopOrder = position} | (position, stop) <- zip [0 ..] details.stops, row <- progress, row.stopId == stop.id]
  _ -> progress

-- | The passengers on this ride of the run, cancelled seats left out: what the driver platform's passenger list and a
-- seat's fellow riders (Domain.Types.Booking.API) both show. Each comes with the rider's choice to share their number
-- with the driver (the rider app's safety setting, the one an ordinary ride sends the driver platform at confirm), so
-- the driver platform shows the number only to a driver the rider agreed to.
runPassengers :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, EncFlow m r, BeamFlow m r) => Id DRide.BPPRide -> m [API.SharedRunPassenger]
runPassengers bppRideId = do
  seats <- filter onRun <$> ridesOnRun bppRideId
  onDemand <- withoutOwnershipCheck $ maybe (pure False) (isOnDemandSeat . snd) (listToMaybe seats)
  persons <- QPersonExtra.findAllByIds (map ((.riderId) . snd) seats)
  forM seats $ \(ride, seat) -> do
    let mbPerson = find ((== seat.riderId) . (.id)) persons
    mobileNumber <- maybe (pure Nothing) (mapM decrypt . DP.mobileNumber) mbPerson
    consentToShareMobileNumber <-
      (.consentToShareMobileNumber)
        <$> QSafety.findSafetySettingsWithFallback (cast seat.riderId) (QSafety.getDefaultSafetySettings (cast seat.riderId) (SLP.riderPersonToSafetySettingsPersonDefaults <$> mbPerson))
    pure
      API.SharedRunPassenger
        { ticketBookingId = seat.id.getId,
          firstName = fromMaybe "Rider" (mbPerson >>= (.firstName) >>= listToMaybe . T.words),
          seats = 1,
          boardStopCode = fromMaybe "" (runStopCode onDemand seat (seatPickup seat)),
          dropStopCode = fromMaybe "" (seatDrop seat >>= runStopCode onDemand seat),
          boarded = ride.status == DRide.INPROGRESS,
          dropped = ride.status == DRide.COMPLETED,
          fare = seat.estimatedFare.amount,
          mobileNumber,
          mobileCountryCode = mbPerson >>= (.mobileCountryCode),
          consentToShareMobileNumber
        }
  where
    -- the seats on this ride of the run that did not leave it (a dropped seat stays, as dropped)
    onRun (ride, seat) = ride.status /= DRide.CANCELLED && (seat.status == DRB.COMPLETED || not (seatEnded seat.status))

runStopCode :: Bool -> DRB.Booking -> DL.Location -> Maybe Text
runStopCode onDemand seat location = case seat.bookingDetails of
  DRB.OneWayDetails details | onDemand -> listToMaybe (sortOn distanceTo details.stops) >>= stopCodeOf
  _ -> stopCodeOf location
  where
    distanceTo stop = distanceBetweenInMeters (LatLong location.lat location.lon) (LatLong stop.lat stop.lon)
