-- | A rider's recurring trip (docs/backend/design/recurring-trips.md): the standing order and its legs, read with their
-- places, and every change to it. Product-neutral: the corporate shuttle plans and rides these, another programme would
-- too. The rows are recurring_trip and recurring_trip_leg; places are location rows.
module SharedLogic.RecurringTrip.Store
  ( Trip (..),
    Leg (..),
    Place (..),
    LegInput (..),
    StopInput (..),
    legInputOf,
    load,
    loadMany,
    cityRows,
    approvedInCity,
    approvedOfProgram,
    riderTrips,
    riderApproved,
    riderRequest,
    endedByOps,
    legIn,
    ownPlace,
    hubPlace,
    legPoint,
    chosenStop,
    minutesOf,
    ridesWeekday,
    pausedOn,
    startedOn,
    inForceOn,
    request,
    approve,
    reject,
    reconsider,
    commit,
    pause,
    resume,
    end,
    endByOps,
    setDays,
    setVehiclePreference,
    setLegTime,
    dropLegs,
    setStop,
    setBasePlacement,
    setOpsPlacement,
    clearOpsPlacements,
  )
where

import Control.Applicative ((<|>))
import Data.Containers.ListUtils (nubOrd)
import Data.List (sort, sortOn)
import Data.Ord (Down (..))
import Data.Time (Day, DayOfWeek, TimeOfDay (..), dayOfWeek)
import qualified Domain.Types.Location as DL
import Domain.Types.LocationAddress (LocationAddress (..))
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.PassOrganization as DPassOrganization
import qualified Domain.Types.Person as DP
import qualified Domain.Types.RecurringTrip as DRT
import qualified Domain.Types.RecurringTripLeg as DRTL
import qualified Domain.Types.ServiceTierType as DVST
import qualified Domain.Utils as DU
import Environment
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.RecurringTrip as QRT
import qualified Storage.Queries.RecurringTripLeg as QRTL
import Tools.Error

-- | A place a leg goes from or to: where it is and its address.
data Place = Place {lat :: Double, lon :: Double, address :: Text}
  deriving (Generic, Show, Eq, ToJSON, FromJSON)

-- | One leg with its places.
data Leg = Leg {leg :: DRTL.RecurringTripLeg, origin :: Place, destination :: Place}
  deriving (Generic, Show)

-- | A recurring trip with its legs, in the order the rider gave them.
data Trip = Trip {trip :: DRT.RecurringTrip, legs :: [Leg]}
  deriving (Generic, Show)

-- | The stop a leg rides from on the rider's side, as the rider chose it in GIMS or the planner gave it.
data StopInput = StopInput {code :: Text, name :: Text, lat :: Double, lon :: Double, source :: DRTL.StopSource}
  deriving (Generic, Show, Eq)

-- | A leg as the rider asks for it.
data LegInput = LegInput
  { direction :: Maybe DRTL.LegDirection,
    origin :: Place,
    destination :: Place,
    departAt :: TimeOfDay,
    placeSource :: Maybe DRTL.PlaceSource,
    placeAccuracyMeters :: Maybe Double,
    stop :: Maybe StopInput
  }
  deriving (Generic, Show)

-- Reads ------------------------------------------------------------------------------------------------------------------

load :: DRT.RecurringTrip -> Flow Trip
load t = do
  rows <- QRTL.findAllByRecurringTripId t.id
  legs <- forM (sortOn (\l -> (maybe (2 :: Int) (\case DRTL.TO_HUB -> 0; DRTL.FROM_HUB -> 1) l.direction, l.createdAt)) rows) $ \l -> Leg l <$> placeAt l.originLocationId <*> placeAt l.destinationLocationId
  pure Trip {trip = t, legs}
  where
    placeAt locationId = do
      location <- QL.findById locationId >>= fromMaybeM (InternalError ("recurring trip " <> t.id.getId <> ": no location " <> locationId.getId))
      pure Place {lat = location.lat, lon = location.lon, address = fromMaybe "" location.address.title}

-- | Trips with their legs, read sixteen at a time.
loadMany :: [DRT.RecurringTrip] -> Flow [Trip]
loadMany rows = concat <$> mapM (DU.mapConcurrently load) (chunks rows)
  where
    chunks xs = case splitAt 16 xs of
      ([], _) -> []
      (c, rest) -> c : chunks rest

-- | The city's rows, newest first, a page at a time (no limit: all of them).
cityRows :: Id DMOC.MerchantOperatingCity -> Maybe Int -> Maybe Int -> Flow [DRT.RecurringTrip]
cityRows cityId mbLimit mbOffset = QRT.findAllByMerchantOperatingCityId mbLimit mbOffset cityId

-- | The trips in force in the city: approved, with their legs.
approvedInCity :: Id DMOC.MerchantOperatingCity -> Flow [Trip]
approvedInCity cityId = cityRows cityId Nothing Nothing >>= loadMany . filter ((== DRT.APPROVED) . (.status))

-- | The trips in force of a programme.
approvedOfProgram :: Id DPassOrganization.PassOrganization -> Flow [Trip]
approvedOfProgram programId = QRT.findAllByProgramId Nothing Nothing (Just programId) >>= loadMany . filter ((== DRT.APPROVED) . (.status))

-- | Every version of the rider's trip, newest first.
riderTrips :: Id DP.Person -> Flow [Trip]
riderTrips riderId = QRT.findAllByRiderId riderId >>= loadMany . sortOn (Down . (.createdAt))

-- | The rider's trip in force.
riderApproved :: Id DP.Person -> Flow (Maybe Trip)
riderApproved riderId = find ((== DRT.APPROVED) . (.trip.status)) <$> riderTrips riderId

-- | The rider's open request, among their versions (newest first): the newest waiting for ops or rejected, when it is
-- later than the version in force.
riderRequest :: [Trip] -> Maybe Trip
riderRequest versions =
  listToMaybe [t | t <- versions, t.trip.status `elem` [DRT.REQUESTED, DRT.REJECTED], maybe True ((< t.trip.createdAt) . (.trip.createdAt)) approved]
  where
    approved = find ((== DRT.APPROVED) . (.trip.status)) versions

-- | The rider's trip ops ended (endByOps), among their versions (newest first), when nothing came after it: to ops it is a
-- rejection. One the rider ended has no note.
endedByOps :: [Trip] -> Maybe Trip
endedByOps versions = listToMaybe [t | t <- take 1 versions, t.trip.status == DRT.ENDED, isJust t.trip.reviewNote]

legIn :: DRTL.LegDirection -> Trip -> Maybe Leg
legIn direction t = find ((== Just direction) . (.leg.direction)) t.legs

-- | The rider's own end of a leg: where they board going to the hub, where they get off coming from it.
ownPlace :: Leg -> Place
ownPlace l = if l.leg.direction == Just DRTL.FROM_HUB then l.destination else l.origin

-- | The programme's end (the office), for a leg that has one.
hubPlace :: Leg -> Maybe Place
hubPlace l = case l.leg.direction of
  Just DRTL.TO_HUB -> Just l.destination
  Just DRTL.FROM_HUB -> Just l.origin
  Nothing -> Nothing

-- | The stop the rider chose in GIMS (CHOSEN): its code and place. A PLANNED stop is the planner's answer, never its
-- input: planning from it would count the walk from the stop as none and let the stop drift further every plan.
chosenStop :: Leg -> Maybe (Text, LatLong)
chosenStop l = do
  guard (l.leg.stopSource == Just DRTL.CHOSEN)
  (,) <$> l.leg.stopCode <*> (LatLong <$> l.leg.stopLat <*> l.leg.stopLon)

-- | Where the leg is planned from on the rider's side: the stop they chose when they chose one, else their own place.
legPoint :: Leg -> LatLong
legPoint l = maybe (let p = ownPlace l in LatLong p.lat p.lon) snd (chosenStop l)

minutesOf :: TimeOfDay -> Int
minutesOf t = todHour t * 60 + todMin t

ridesWeekday :: Day -> DRT.RecurringTrip -> Bool
ridesWeekday date t = dayOfWeek date `elem` t.daysOfWeek

-- | Paused on this (local) date: from pausedFrom through pausedUntil, or from pausedFrom on when no end was given.
pausedOn :: Day -> DRT.RecurringTrip -> Bool
pausedOn date t = maybe False (\from -> from <= date && maybe True (date <=) t.pausedUntil) t.pausedFrom

-- | The rider committed and rides by this date: activeFrom on or before it, and activeUntil (if any) not before it.
startedOn :: Day -> DRT.RecurringTrip -> Bool
startedOn date t = maybe False (<= date) t.activeFrom && maybe True (date <=) t.activeUntil

-- | Approved, riding that weekday, and not paused.
inForceOn :: Day -> DRT.RecurringTrip -> Bool
inForceOn date t = t.status == DRT.APPROVED && ridesWeekday date t && not (pausedOn date t)

-- | A leg as it is, as the input of a new request (its stop with its source, so the planner's stop stays the planner's).
legInputOf :: Leg -> LegInput
legInputOf l =
  LegInput
    { direction = l.leg.direction,
      origin = l.origin,
      destination = l.destination,
      departAt = l.leg.departAt,
      placeSource = l.leg.placeSource,
      placeAccuracyMeters = l.leg.placeAccuracyMeters,
      stop = (\code -> StopInput {code, name = fromMaybe code l.leg.stopName, lat = fromMaybe 0 l.leg.stopLat, lon = fromMaybe 0 l.leg.stopLon, source = fromMaybe DRTL.CHOSEN l.leg.stopSource}) <$> l.leg.stopCode
    }

-- Writes -----------------------------------------------------------------------------------------------------------------

-- | What ops review on a trip: its legs (places, time, stop), days and vehicle. Two versions with the same key are the
-- same request. A stop is compared by its code whoever set it: the planner's stop sent back is the same stop.
data Key = Key [(Maybe DRTL.LegDirection, (Double, Double), (Double, Double), TimeOfDay, Maybe Text)] [Int] (Maybe DVST.ServiceTierType)
  deriving (Eq)

keyOf :: Trip -> Key
keyOf t = Key (sort [(l.leg.direction, (l.origin.lat, l.origin.lon), (l.destination.lat, l.destination.lon), l.leg.departAt, l.leg.stopCode) | l <- t.legs]) (sort (nubOrd (map fromEnum t.trip.daysOfWeek))) t.trip.vehiclePreference

inputKey :: [LegInput] -> [DayOfWeek] -> Maybe DVST.ServiceTierType -> Key
inputKey legs days vehicle = Key (sort [(l.direction, (l.origin.lat, l.origin.lon), (l.destination.lat, l.destination.lon), l.departAt, (.code) <$> l.stop) | l <- legs]) (sort (nubOrd (map fromEnum days))) vehicle

-- | The rider's request: their first trip, or a change to the one in force, which stays in force until ops approve the
-- change. A request waiting for ops or rejected is replaced by the new one. Sending the version in force again withdraws
-- the pending change; sending the pending request again changes nothing. Gives the version the request left current:
-- the new request, or the one in force when it was a withdrawal.
request :: DP.Person -> Maybe (Id DPassOrganization.PassOrganization) -> [LegInput] -> [DayOfWeek] -> Maybe DVST.ServiceTierType -> Flow Trip
request person programId legsIn days vehicle = do
  versions <- riderTrips person.id
  now <- getCurrentTime
  let approved = find ((== DRT.APPROVED) . (.trip.status)) versions
      pending = riderRequest versions
      key = inputKey legsIn days vehicle
      supersede t = QRT.updateByPrimaryKey t.trip {DRT.status = DRT.SUPERSEDED, DRT.updatedAt = now}
  case (approved, pending) of
    (Just a, _) | keyOf a == key -> do
      -- withdrawing the change: the version in force is the request again
      forM_ pending supersede
      pure a
    (_, Just p) | keyOf p == key && p.trip.status == DRT.REQUESTED -> pure p
    _ -> do
      forM_ pending supersede
      tripId <- generateGUID
      legRows <- forM legsIn $ \li -> do
        origin <- newLocation person now li.origin
        destination <- newLocation person now li.destination
        legId <- generateGUID
        -- a leg at the same place as the version in force keeps where ops and the base put it
        let kept = mfilter (\l -> ownPlace l == li.origin || ownPlace l == li.destination) (approved >>= maybe (const Nothing) legIn li.direction)
            -- the planner's stop stays the planner's: sent back unchanged, or not sent (the place is the same); the stop ops
            -- made stays with ops' placement at it
            keptStop = mfilter (\l -> (l.leg.stopSource == Just DRTL.PLANNED && maybe True ((== l.leg.stopCode) . Just . (.code)) li.stop) || (isJust l.leg.opsStopCode && l.leg.stopCode == l.leg.opsStopCode)) kept
        pure
          DRTL.RecurringTripLeg
            { id = Id legId,
              recurringTripId = Id tripId,
              direction = li.direction,
              originLocationId = origin.id,
              destinationLocationId = destination.id,
              departAt = li.departAt,
              placeSource = li.placeSource,
              placeAccuracyMeters = li.placeAccuracyMeters,
              stopCode = (keptStop >>= (.leg.stopCode)) <|> ((.code) <$> li.stop),
              stopName = (keptStop >>= (.leg.stopName)) <|> ((.name) <$> li.stop),
              stopLat = (keptStop >>= (.leg.stopLat)) <|> ((.lat) <$> li.stop),
              stopLon = (keptStop >>= (.leg.stopLon)) <|> ((.lon) <$> li.stop),
              stopSource = (keptStop >>= (.leg.stopSource)) <|> ((.source) <$> li.stop),
              baseRouteCode = kept >>= (.leg.baseRouteCode),
              baseTripId = kept >>= (.leg.baseTripId),
              baseStopCode = kept >>= (.leg.baseStopCode),
              opsRouteCode = kept >>= (.leg.opsRouteCode),
              opsStopCode = kept >>= (.leg.opsStopCode),
              merchantId = person.merchantId,
              merchantOperatingCityId = person.merchantOperatingCityId,
              createdAt = now,
              updatedAt = now
            }
      let row =
            DRT.RecurringTrip
              { id = Id tripId,
                riderId = person.id,
                programId,
                daysOfWeek = nubOrd days,
                vehiclePreference = vehicle,
                status = DRT.REQUESTED,
                replaces = (.trip.id) <$> approved,
                reviewNote = Nothing,
                reviewedAt = Nothing,
                committedAt = Nothing,
                activeFrom = Nothing,
                activeUntil = Nothing,
                pausedFrom = Nothing,
                pausedUntil = Nothing,
                merchantId = person.merchantId,
                merchantOperatingCityId = person.merchantOperatingCityId,
                createdAt = now,
                updatedAt = now
              }
      QRT.create row
      QRTL.createMany legRows
      load row

newLocation :: DP.Person -> UTCTime -> Place -> Flow DL.Location
newLocation person now place = do
  locationId <- generateGUID
  let location =
        DL.Location
          { id = locationId,
            lat = place.lat,
            lon = place.lon,
            address = LocationAddress {street = Nothing, door = Nothing, city = Nothing, state = Nothing, country = Nothing, building = Nothing, areaCode = Nothing, area = Nothing, ward = Nothing, placeId = Nothing, instructions = Nothing, title = Just place.address, extras = Nothing},
            createdAt = now,
            updatedAt = now,
            merchantId = Just person.merchantId,
            merchantOperatingCityId = Just person.merchantOperatingCityId
          }
  QL.create location
  pure location

-- | Ops approve a request: it is the version in force from now on; the one it replaces is superseded and hands over the
-- rider's commitment and pause, and where each leg at the same place rides now (ops or the base may have moved it since).
approve :: Trip -> Maybe Text -> Flow Trip
approve t note = do
  now <- getCurrentTime
  versions <- riderTrips t.trip.riderId
  let old = find (\v -> v.trip.status == DRT.APPROVED && v.trip.id /= t.trip.id) versions
  forM_ old $ \o -> QRT.updateByPrimaryKey o.trip {DRT.status = DRT.SUPERSEDED, DRT.updatedAt = now}
  let row =
        t.trip
          { DRT.status = DRT.APPROVED,
            DRT.reviewNote = note,
            DRT.reviewedAt = Just now,
            DRT.committedAt = t.trip.committedAt <|> (old >>= (.trip.committedAt)),
            DRT.activeFrom = t.trip.activeFrom <|> (old >>= (.trip.activeFrom)),
            DRT.activeUntil = t.trip.activeUntil <|> (old >>= (.trip.activeUntil)),
            DRT.pausedFrom = old >>= (.trip.pausedFrom),
            DRT.pausedUntil = old >>= (.trip.pausedUntil),
            DRT.updatedAt = now
          }
  forM_ t.legs $ \l -> whenJust (old >>= find (\o -> o.leg.direction == l.leg.direction && ownPlace o == ownPlace l) . (.legs)) $ \o -> do
    setBasePlacement l ((,,) <$> o.leg.baseRouteCode <*> o.leg.baseTripId <*> o.leg.baseStopCode)
    setOpsPlacement l ((,) <$> o.leg.opsRouteCode <*> o.leg.opsStopCode)
  QRT.updateByPrimaryKey row
  pure t {trip = row}

reject :: Trip -> Text -> Flow ()
reject t note = do
  now <- getCurrentTime
  QRT.updateByPrimaryKey t.trip {DRT.status = DRT.REJECTED, DRT.reviewNote = Just note, DRT.reviewedAt = Just now, DRT.updatedAt = now}

-- | A rejection (or an end by ops) taken back: the trip waits for ops again.
reconsider :: Trip -> Flow ()
reconsider t = do
  now <- getCurrentTime
  QRT.updateByPrimaryKey t.trip {DRT.status = DRT.REQUESTED, DRT.reviewNote = Nothing, DRT.reviewedAt = Nothing, DRT.updatedAt = now}

-- | The rider accepts the offer and rides from the date; a stop (a pause with no end) ends with it.
commit :: Trip -> Day -> Flow ()
commit t from = do
  now <- getCurrentTime
  let stopped = isJust t.trip.pausedFrom && isNothing t.trip.pausedUntil
  QRT.updateByPrimaryKey t.trip {DRT.committedAt = Just now, DRT.activeFrom = Just from, DRT.pausedFrom = if stopped then Nothing else t.trip.pausedFrom, DRT.updatedAt = now}

-- | Paused from a date through another, or stopped (no end) until resumed. Stopping ends the commitment: committing
-- again sets a new start.
pause :: Trip -> Day -> Maybe Day -> Flow ()
pause t from mbUntil = do
  now <- getCurrentTime
  let stopping = isNothing mbUntil
  QRT.updateByPrimaryKey t.trip {DRT.pausedFrom = Just from, DRT.pausedUntil = mbUntil, DRT.committedAt = if stopping then Nothing else t.trip.committedAt, DRT.activeFrom = if stopping then Nothing else t.trip.activeFrom, DRT.updatedAt = now}

resume :: Trip -> Flow ()
resume t = do
  now <- getCurrentTime
  QRT.updateByPrimaryKey t.trip {DRT.pausedFrom = Nothing, DRT.pausedUntil = Nothing, DRT.updatedAt = now}

end :: Trip -> Flow ()
end t = do
  now <- getCurrentTime
  QRT.updateByPrimaryKey t.trip {DRT.status = DRT.ENDED, DRT.updatedAt = now}

-- | Ops take a rider off the programme: their trip in force ends, with the note the rider sees (as a rejection's).
endByOps :: Trip -> Text -> Flow ()
endByOps t note = do
  now <- getCurrentTime
  QRT.updateByPrimaryKey t.trip {DRT.status = DRT.ENDED, DRT.reviewNote = Just note, DRT.reviewedAt = Just now, DRT.updatedAt = now}

setDays :: Trip -> [DayOfWeek] -> Flow ()
setDays t days = do
  now <- getCurrentTime
  QRT.updateByPrimaryKey t.trip {DRT.daysOfWeek = nubOrd days, DRT.updatedAt = now}

setVehiclePreference :: Trip -> Maybe DVST.ServiceTierType -> Flow ()
setVehiclePreference t vehicle = do
  now <- getCurrentTime
  QRT.updateByPrimaryKey t.trip {DRT.vehiclePreference = vehicle, DRT.updatedAt = now}

setLegTime :: Leg -> TimeOfDay -> Flow ()
setLegTime l time = QRTL.updateDepartAtById time l.leg.id

-- | The legs whose direction is not kept go.
dropLegs :: Trip -> [DRTL.LegDirection] -> Flow ()
dropLegs t kept = forM_ [l | l <- t.legs, maybe False (`notElem` kept) l.leg.direction] $ \l -> QRTL.deleteById l.leg.id

setStop :: Leg -> Maybe StopInput -> Flow ()
setStop l stop = QRTL.updateStopById ((.code) <$> stop) ((.name) <$> stop) ((.lat) <$> stop) ((.lon) <$> stop) ((.source) <$> stop) l.leg.id

-- | Where the saved base puts the leg: route, trip and stop as GIMS serves them; Nothing: not on the base.
setBasePlacement :: Leg -> Maybe (Text, Text, Text) -> Flow ()
setBasePlacement l place = QRTL.updateBasePlacementById ((\(r, _, _) -> r) <$> place) ((\(_, tid, _) -> tid) <$> place) ((\(_, _, s) -> s) <$> place) l.leg.id

-- | Where ops put the leg by hand: route and stop; Nothing: the planner places it.
setOpsPlacement :: Leg -> Maybe (Text, Text) -> Flow ()
setOpsPlacement l place = QRTL.updateOpsPlacementById (fst <$> place) (snd <$> place) l.leg.id

clearOpsPlacements :: Trip -> Flow ()
clearOpsPlacements t = forM_ t.legs $ \l -> setOpsPlacement l Nothing
