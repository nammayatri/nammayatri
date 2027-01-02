-- | Corporate shuttle: trips as GIMS serves them (their stops in order, with times), and which trip each rider is on.
-- GIMS knows the routes but not the people; the plan knows the people. A rider's stop is fixed: they keep the trip they were
-- planned on while it still stops there, and when ops moved their stop to another trip in the GTFS editor they follow it.
-- Pure: the callers read GIMS and write the tables.
module SharedLogic.CorporateShuttle.TripStops
  ( TripStop (..),
    ShuttleTripStops (..),
    RiderPlace (..),
    RiderLeg (..),
    OfficeOf,
    legAt,
    placeRiders,
    officeMinutes,
    slotOf,
  )
where

import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import qualified Domain.Types.ServiceTierType as DVST
import Kernel.Prelude

-- | A trip's call at a stop, minutes after the service day's midnight.
data TripStop = TripStop {code :: Text, name :: Text, lat :: Double, lon :: Double, minutes :: Int, office :: Bool}
  deriving (Generic, Show, Eq, ToJSON, FromJSON)

-- | A trip and its stops in driving order. slot: minutes after midnight it is due at the office (toOffice) or leaves it.
-- vehicleServiceTier: the vehicle its route runs with (the route decides it); Nothing in a plan kept before routes had
-- one, or as GIMS serves it (the planner fills it in from the route).
data ShuttleTripStops = ShuttleTripStops {tripId :: Text, routeCode :: Text, company :: Text, toOffice :: Bool, slot :: Int, calls :: [TripStop], vehicleServiceTier :: Maybe DVST.ServiceTierType}
  deriving (Generic, Show, Eq, ToJSON, FromJSON)

-- | Where the plan has a rider: their fixed stop and the trip they were planned on.
data RiderPlace = RiderPlace {rider :: Text, plannedTrip :: Text, stop :: Text}
  deriving (Generic, Show, Eq, ToJSON, FromJSON)

-- | A rider's leg on a trip: the trip, their stop and the office.
data RiderLeg = RiderLeg {trip :: ShuttleTripStops, atStop :: TripStop, atOffice :: TripStop}
  deriving (Generic, Show, Eq)

-- | Where a rider's office is (their company's), by rider: on a trip with riders of more companies, each has an office call.
type OfficeOf = Text -> Maybe (Double, Double)

-- | The leg from the stop to the office after it (morning), or from the office to the stop after it (evening): at the
-- rider's own office (officeAt) when known, else the office call nearest the stop in driving order.
legAt :: Maybe (Double, Double) -> Text -> ShuttleTripStops -> Maybe RiderLeg
legAt officeAt stopCode t = listToMaybe [RiderLeg t s o | (i, s) <- numbered, not s.office, s.code == stopCode, (_, o) <- take 1 (theirs [x | x@(j, _) <- offices, if t.toOffice then j > i else j < i])]
  where
    numbered = zip [0 :: Int ..] t.calls
    offices = (if t.toOffice then identity else reverse) (filter ((.office) . snd) numbered)
    theirs found = maybe found (\(atLat, atLon) -> sortOn (\(_, o) -> (o.lat - atLat) ^ (2 :: Int) + (o.lon - atLon) ^ (2 :: Int)) found) officeAt

-- | When the trip is at the office: it arrives at the last office call (morning), leaves from the first (evening).
officeMinutes :: ShuttleTripStops -> Maybe Int
officeMinutes t = (.minutes) <$> listToMaybe ((if t.toOffice then reverse else identity) (filter (.office) t.calls))

-- | The slot of a trip at the office at this time (minutes after midnight): the half hour it is within ten minutes of (slots
-- are planned on the half hour, and small edits of stop times keep the trips of a slot together), else its own time.
slotOf :: Int -> Int
slotOf m = if abs (near - m) <= 10 then near else m
  where
    near = 30 * ((m + 15) `div` 30)

-- | Every rider's leg on the trips as they are now, and the riders no trip can take. A rider stays on the trip they were
-- planned on while it stops at their stop; else they go to another trip of the same company and way that does, with a seat
-- left (seatsOf: a trip's seats): the one whose slot is nearest theirs.
placeRiders :: OfficeOf -> (ShuttleTripStops -> Int) -> [(Text, (Text, Bool, Int))] -> [ShuttleTripStops] -> [RiderPlace] -> (Map.Map Text RiderLeg, [RiderPlace])
placeRiders officeOf seatsOf plannedTrips trips places = (placed, reverse unplaced)
  where
    byId = Map.fromList [(t.tripId, t) | t <- trips]
    -- the company, way and slot of a trip the plan had, also when GIMS no longer has the trip
    kindOf = Map.fromList plannedTrips
    stays = [(p, leg) | p <- places, Just leg <- [Map.lookup p.plannedTrip byId >>= legAt (officeOf p.rider) p.stop]]
    staying = Map.fromList [(p.rider, leg) | (p, leg) <- stays]
    load0 = Map.fromListWith (+) [(leg.trip.tripId, 1 :: Int) | leg <- Map.elems staying]
    (placed, _, unplaced) = foldl' move (staying, load0, []) (filter (\p -> Map.notMember p.rider staying) places)
    move (done, load, off) p =
      let wanted = Map.lookup p.plannedTrip kindOf
          options = sortOn (\leg -> maybe 0 (\(_, _, slot) -> abs (leg.trip.slot - slot)) wanted) [leg | t <- trips, Just (company, toOffice, _) <- [wanted], t.company == company, t.toOffice == toOffice, Map.findWithDefault 0 t.tripId load < seatsOf t, Just leg <- [legAt (officeOf p.rider) p.stop t]]
       in case options of
            leg : _ -> (Map.insert p.rider leg done, Map.insertWith (+) leg.trip.tripId 1 load, off)
            [] -> (done, load, p : off)
