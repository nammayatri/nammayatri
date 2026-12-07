-- | What a passenger of a shared ride-hailing run sees about the whole run (see "SharedLogic.RideRun"): every stop in
-- the order the vehicle makes it, and who is picked up or dropped there. Any booking that is not a run passenger (a
-- normal ride, or the run's anchor) gets no stops, so the rider app keeps its normal screen for it.
module Domain.Action.UI.RideRunOverview
  ( getRideRunOverview,
    buildRunStops,
  )
where

import qualified API.Types.UI.RideRunOverview as API
import qualified Data.List as List
import qualified Data.Text as T
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingStatus as DRB
import qualified Domain.Types.Location as DL
import qualified Domain.Types.LocationAddress as DLA
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import qualified Environment
import EulerHS.Prelude hiding (id)
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import SharedLogic.RideRun
import Storage.Beam.SystemConfigs ()
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.Person as QP

getRideRunOverview :: (Maybe (Id DP.Person), Id DM.Merchant) -> Id DRB.Booking -> Environment.Flow API.RideRunOverviewRes
getRideRunOverview (mbPersonId, _) bookingId = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  booking <- QRB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
  unless (booking.riderId == personId) $ throwError AccessDenied
  -- a booking holding its own BPP booking id is a normal ride or the anchor: never a passenger, so no lookup at all
  mbRun <- if isJust booking.bppBookingId then pure Nothing else loadRunForBooking booking
  case mbRun of
    Nothing -> pure API.RideRunOverviewRes {stops = []}
    Just run -> do
      names <- forM run.passengers $ \m -> do
        mbPerson <- QP.findById m.booking.riderId
        pure (m.booking.id, mbPerson >>= firstName)
      pure API.RideRunOverviewRes {stops = buildRunStops personId names run}
  where
    firstName person = person.firstName >>= nonBlank . T.strip
    nonBlank t = if T.null t then Nothing else Just t

-- | The run's stops in order, each with the passengers picked up or dropped there; a stop nobody uses is left out.
--
-- The order comes from the anchor ride: its pickup, its intermediate stops, its drop (a run booked through search
-- carries every passenger's point as a stop). A corporate run's anchor has no intermediate stops: there the passengers'
-- own points go between the anchor's pickup and drop in the order of their stop times (each passenger booking's start
-- time), which is the order the driver platform was given.
buildRunStops :: Id DP.Person -> [(Id DRB.Booking, Maybe Text)] -> Run -> [API.RideRunStop]
buildRunStops personId names run =
  [ mkStop loc entries
    | (i, loc) <- indexed,
      let entries = [e | (j, e) <- placed, j == i],
      not (null entries)
  ]
  where
    anchorRide = run.anchor.ride
    members = sortOn (.booking.startTime) run.passengers
    anchorPoints = anchorRide.fromLocation : anchorRide.stops <> maybeToList anchorRide.toLocation
    points
      | not (null anchorRide.stops) = anchorPoints
      | otherwise =
        let ends = anchorRide.fromLocation : maybeToList anchorRide.toLocation
            onEnds loc = any (samePoint (latLong loc) . latLong) ends
            between = dedupe [loc | m <- members, loc <- m.booking.fromLocation : maybeToList (dropLocation m), not (onEnds loc)]
         in anchorRide.fromLocation : between <> maybeToList anchorRide.toLocation
    indexed = zip [0 :: Int ..] points

    placed = concatMap place members
    place m =
      let pickupAt = stopIndex 0 (passengerPickup m)
       in (pickupAt, entry API.PICKUP m) : [(stopIndex (pickupAt + 1) d, entry API.DROP m) | d <- maybeToList (passengerDrop m)]

    -- the first stop from the given position at the passenger's point; the nearest one when none is (coordinates that
    -- went through another service)
    stopIndex from point =
      let candidates = case filter ((>= from) . fst) indexed of
            [] -> indexed
            cs -> cs
       in case find (samePoint point . latLong . snd) candidates of
            Just (i, _) -> i
            Nothing -> maybe 0 fst (minimumByDistance point candidates)

    entry action m =
      let left = m.booking.status `elem` [DRB.CANCELLED, DRB.REALLOCATED] || m.ride.status == DRide.CANCELLED
          done = case action of
            API.PICKUP -> m.ride.status `elem` [DRide.INPROGRESS, DRide.COMPLETED]
            API.DROP -> m.ride.status == DRide.COMPLETED
          status
            | left = API.CANCELLED
            | done = API.DONE
            | otherwise = API.PENDING
       in API.RideRunStopPassenger
            { name = join (List.lookup m.booking.id names),
              action,
              status,
              doneAt = if status == API.DONE then (if action == API.PICKUP then m.ride.rideStartTime else m.ride.rideEndTime) else Nothing,
              isYou = m.booking.riderId == personId
            }

    mkStop loc entries =
      API.RideRunStop
        { lat = loc.lat,
          lon = loc.lon,
          placeName = loc.address.title <|> loc.address.area <|> loc.address.street <|> loc.address.building,
          address = fullAddress loc,
          reached = all ((/= API.PENDING) . (.status)) entries,
          passengers = entries
        }

    dropLocation m = m.ride.toLocation
    latLong :: DL.Location -> LatLong
    latLong loc = LatLong {lat = loc.lat, lon = loc.lon}
    dedupe = reverse . foldl' (\acc loc -> if any (samePoint (latLong loc) . latLong) acc then acc else loc : acc) []
    minimumByDistance point = foldr (closer point) Nothing
    closer point c@(_, loc) acc = case acc of
      Just (_, best) | distanceBetweenInMeters point (latLong best) <= distanceBetweenInMeters point (latLong loc) -> acc
      _ -> Just c

fullAddress :: DL.Location -> Maybe Text
fullAddress loc =
  let a :: DLA.LocationAddress
      a = loc.address
   in case catMaybes [a.door, a.building, a.street, a.area, a.city] of
        [] -> Nothing
        parts -> Just (T.intercalate ", " parts)
