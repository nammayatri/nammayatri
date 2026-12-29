{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Corporate shuttle trips (Domain.Types.ShuttleTrip): one employee's trip on one date and session, kept as the rows a
-- ride is kept in. A trip is a search request, a quote and a booking of the employee's, trip category SharedRoute; the
-- booking is a seat on the run of the trip (SharedLogic.SharedRoute.Seats): the run is one booking and ride on the
-- driver platform, and the seat gets a ride of its own on it once a driver takes the run.
--
-- Where each part of the trip is kept:
--
--   * the employee: the search's rider; the city and merchant: its city and merchant
--   * their stop and the office: the search's pickup and drop (stop to office in the morning, office to stop in the
--     evening), location rows whose title is the stop's name and whose address extras hold its code; the stop codes
--     also as the search's origin and destination stop codes, in the same order; the route: the search's route code
--   * the session and the slot the employee rides at: the search's start time (the slot on the date; a trip with no
--     route yet is at the session's start). Mornings are before noon local time, evenings from noon
--   * the trip: the quote's item (the booking's bppEstimateId); the run (sharedRunKey of route, trip and date, the
--     driver platform's quote and booking for it): the quote's BPP quote id, the booking's fulfillment id, and its BPP
--     booking id once the driver platform has acknowledged the seat
--   * when the employee boards and gets off: the booking's start time and estimated duration
--   * status: the booking's (NEW: scheduled, waiting for the session's plan; CONFIRMED and on: confirmed, the seat is
--     the driver's run's; CANCELLED: cancelled). A re-planned seat the driver platform already holds is cancelled and
--     the trip gets a fresh quote and booking: a trip is read through its latest live booking
--   * the plan it was confirmed on: by its trip id, MANUAL-… or <trip>-D<yyyymmdd>-<FR|DR> ('planTagOf')
--   * the driver platform's ride carrying them: the seat's ride
--   * a no-show (ops marked they did not turn up at their stop): the seat cancelled as any booking is, with the reason
--     NO_SHOW on its cancellation; the trip reads NO_SHOW from it
--
-- The runs on the driver platform are made through the Beckn flow of any static-offer ride: a seat's init carries the
-- run (tag group SHARED_RUN_INFO, 'Domain.Types.SharedRoute.SharedRunSpec'), the first seat's init makes the run and
-- the later seats bind to it; the run's stops are kept once here under the run's key for the riders' booking status.
module SharedLogic.CorporateShuttle.Trips
  ( findByPersonIdAndServiceDateAndSession,
    findAllByMerchantOperatingCityIdAndServiceDateAndSession,
    create,
    updateByPrimaryKey,
    updateByPrimaryKeyAs,
    Replacement (..),
    loadRows,
    TripRow (..),
    Seat (..),
    SentRuns (..),
    sendConfirmedTrips,
    sendManualTrips,
    sendTripsByIds,
    dropSessionRuns,
    cancelSeatOrRun,
    tellRunSeatLeft,
    seatsOnRuns,
    tellRunsSeatsLeft,
    markNoShows,
    cancelUnservedSeats,
    findAllOpenByPersonId,
    findAllSeatsAhead,
    boardingTime,
    openTripsAhead,
    crewKey,
    sessionCrew,
    saveCrew,
    sessionVehicles,
    saveVehicles,
    routeEntry,
    cancelledEntry,
    riderEntry,
    sessionEntries,
    saveEntries,
    confirmedWithoutRun,
    tripsWithRuns,
    manualPlan,
    dayAndSession,
    sessionWindow,
    seatFareOf,
    seatBookingIdOf,
  )
where

import qualified Beckn.ACL.Cancel as ACLCancel
import qualified Beckn.ACL.Init as ACLInit
import qualified BecknV2.OnDemand.Enums as Enums
import Data.Char (isDigit)
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Either (lefts)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import qualified Data.Text as T
import Data.Time (Day, diffDays, utctDay)
import qualified Domain.Action.Beckn.Common as Common
import qualified Domain.Action.Beckn.OnSearch as OnSearch
import qualified Domain.Action.UI.Cancel as DCancel
import qualified Domain.Action.UI.Search as DSearch
import qualified Domain.SharedLogic.Cancel as SharedCancel
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingCancellationReason as SBCR
import qualified Domain.Types.BookingStatus as DRB
import qualified Domain.Types.CancellationReason as SCR
import Domain.Types.Extra.CancellationReason (CancellationReasonCode (..))
import qualified Domain.Types.Location as DL
import Domain.Types.LocationAddress (LocationAddress (..))
import qualified Domain.Types.LocationMapping as DLM
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Quote as DQuote
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import qualified Domain.Types.RiderPreferredOption as DRPO
import qualified Domain.Types.SearchRequest as DSR
import qualified Domain.Types.ServiceTierType as DVST
import Domain.Types.SharedRoute (SharedRunSpec (..), SharedRunStop (..), runReplacedCancellationReason, seatLeftCancellationReason, sharedRunKey)
import qualified Domain.Types.ShuttleTrip as DShuttleTrip
import qualified Domain.Types.Trip as Trip
import qualified Domain.Types.VehicleCategory as DVC
import qualified Domain.Types.VehicleVariant as DV
import qualified Domain.Utils as DU
import Environment
import Kernel.Beam.Functions (updateOneWithKV)
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import Kernel.Utils.Error.BaseError.HTTPError.BecknAPIError (BecknAPICallError (..))
import qualified Sequelize as Se
import qualified SharedLogic.CallBPP as CallBPP
import qualified SharedLogic.Confirm as SConfirm
import qualified SharedLogic.CorporateShuttle.Config as SShuttleConfig
import qualified SharedLogic.CorporateShuttle.TripRules as TripRules
import qualified SharedLogic.LocationMapping as SLM
import qualified SharedLogic.Reschedule as SReschedule
import qualified SharedLogic.Settlement as Settlement
import qualified SharedLogic.SharedRoute.Seats as Seats
import qualified Storage.Beam.SearchRequest as BeamSR
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Person.PersonFlowStatus as QPFS
import qualified Storage.CachedQueries.ValueAddNP as CQVAN
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.BookingCancellationReason as QBCR
import qualified Storage.Queries.BookingPartiesLink as QBPL
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.LocationMapping as QLM
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Quote as QQuote
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.SearchRequest as QSR
import Tools.Error
import qualified Tools.Notifications as Notify

-- Reads -----------------------------------------------------------------------------------------------------------------

findByPersonIdAndServiceDateAndSession :: Id DP.Person -> Day -> DShuttleTrip.ShuttleSession -> Flow (Maybe DShuttleTrip.ShuttleTrip)
findByPersonIdAndServiceDateAndSession personId serviceDate session = do
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  timeDiff <- SShuttleConfig.cityTimeDiff person.merchantOperatingCityId
  let (from, to) = sessionWindow timeDiff serviceDate session
  rows <- QSR.findAllSharedRouteByRiderIdInWindow personId from to >>= loadRows timeDiff
  -- one trip per employee, date and session; were there two, the one written last
  pure (listToMaybe (map (.trip) (sortOn (Down . (.trip.updatedAt)) rows)))

findAllByMerchantOperatingCityIdAndServiceDateAndSession :: Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Flow [DShuttleTrip.ShuttleTrip]
findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId serviceDate session = map (.trip) <$> sessionRows cityId serviceDate session

sessionRows :: Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Flow [TripRow]
sessionRows cityId serviceDate session = do
  timeDiff <- SShuttleConfig.cityTimeDiff cityId
  let (from, to) = sessionWindow timeDiff serviceDate session
  QSR.findAllSharedRouteByCityInWindow cityId from to >>= currentSearches from to >>= loadRows timeDiff

-- | The searches as they are now. A city listing reads Postgres only (the city is not a KV secondary key), so a search
-- changed a moment ago (a confirmed plan's route and stops, a rescheduled trip) comes back as it was until the drainer
-- writes it: each is read again by id, from the KV store, and one whose time has left the window is dropped.
currentSearches :: UTCTime -> UTCTime -> [DSR.SearchRequest] -> Flow [DSR.SearchRequest]
currentSearches from to searches = do
  fresh <- zipWith fromMaybe searches <$> searchesByIds (map (.id) searches)
  pure [sr | sr <- fresh, sr.startTime >= from, sr.startTime < to]

-- | Searches by id: the primary key, read from the KV store first, so a search written a moment ago is read too.
searchesByIds :: [Id DSR.SearchRequest] -> Flow [Maybe DSR.SearchRequest]
searchesByIds ids = concat <$> mapM (DU.mapConcurrently QSR.findById) (chunksOf16 ids)

-- | The trip's rows: its search, and its current seat (quote and booking) when it has one.
data TripRow = TripRow
  { trip :: DShuttleTrip.ShuttleTrip,
    search :: DSR.SearchRequest,
    seat :: Maybe Seat
  }

data Seat = Seat
  { quote :: DQuote.Quote,
    booking :: DRB.Booking
  }

chunksOf16 :: [a] -> [[a]]
chunksOf16 xs = case splitAt 16 xs of
  ([], _) -> []
  (c, rest) -> c : chunksOf16 rest

-- | The search's current seat: its latest booking still live, else its latest booking (a re-planned seat the driver
-- platform held is cancelled and replaced, so a search can have had several).
currentSeat :: DSR.SearchRequest -> Flow (Maybe Seat)
currentSeat sr = do
  quotes <- QQuote.findAllBySRId sr.id
  seats <- fmap catMaybes . forM quotes $ \quote -> fmap (Seat quote) <$> QRB.findByQuoteId (Just quote.id)
  let live = filter (not . Seats.seatEnded . (.booking.status)) seats
  pure (listToMaybe (sortOn (Down . (.booking.createdAt)) (if null live then seats else live)))

-- | The fare of the trip's seat, as the driver platform priced it in its on_init (the seat's own leg at the run's
-- occupancy); none before that (the seat is made at 0) or once the seat ended.
-- | The trip's current seat booking, while it has one that has not ended: what the app opens the ride by (rideBooking/{id}).
seatBookingIdOf :: DShuttleTrip.ShuttleTrip -> Flow (Maybe (Id DRB.Booking))
seatBookingIdOf trip =
  QSR.findById (cast trip.id) >>= \case
    Nothing -> pure Nothing
    Just sr -> do
      mbSeat <- currentSeat sr
      pure $ do
        Seat {booking} <- mbSeat
        guard (not (Seats.seatEnded booking.status))
        pure booking.id

seatFareOf :: DShuttleTrip.ShuttleTrip -> Flow (Maybe Price)
seatFareOf trip =
  QSR.findById (cast trip.id) >>= \case
    Nothing -> pure Nothing
    Just sr -> do
      mbSeat <- currentSeat sr
      pure $ do
        Seat {booking} <- mbSeat
        guard (not (Seats.seatEnded booking.status) && booking.estimatedFare.amount > 0)
        pure booking.estimatedFare

loadRows :: Seconds -> [DSR.SearchRequest] -> Flow [TripRow]
loadRows timeDiff searches = do
  -- each search's seat and ride are read at the same time (16 at once): one after another a session's riders took longer
  -- than a dashboard request may run
  let seatOf sr = do
        mbSeat <- currentSeat sr
        mbRide <- case mbSeat of
          Nothing -> pure Nothing
          Just seat -> listToMaybe . sortOn (Down . (.createdAt)) . filter ((/= DRide.CANCELLED) . (.status)) <$> QRide.findAllByRBId seat.booking.id
        -- a cancelled seat's reason: a no-show ops marked reads NO_SHOW
        noShow <- case mbSeat of
          Just seat | seat.booking.status == DRB.CANCELLED -> maybe False ((== Just Seats.noShowReason) . (.reasonCode)) <$> QBCR.findByRideBookingId seat.booking.id
          _ -> pure False
        pure (sr, mbSeat, mbRide, noShow)
  seats <- concat <$> mapM (DU.mapConcurrently seatOf) (chunksOf16 searches)
  unless (length seats == length searches) $ throwError (InternalError "corporate shuttle: some trips' seats could not be read")
  pure [TripRow {trip = toTrip timeDiff sr mbSeat mbRide noShow, search = sr, seat = mbSeat} | (sr, mbSeat, mbRide, noShow) <- seats]

toTrip :: Seconds -> DSR.SearchRequest -> Maybe Seat -> Maybe DRide.Ride -> Bool -> DShuttleTrip.ShuttleTrip
toTrip timeDiff sr mbSeat mbRide noShow =
  DShuttleTrip.ShuttleTrip
    { id = cast sr.id,
      personId = sr.riderId,
      serviceDate = day,
      session = session,
      status = status,
      stopCode = stopCode,
      stopName = stopLocation >>= (.address.title),
      stopLat = fst <$> (stopLocation >>= coordinates),
      stopLon = snd <$> (stopLocation >>= coordinates),
      stopTime = fst <$> stopAndOfficeTimes,
      officeStopCode = officeStopCode,
      officeName = officeLocation >>= (.address.title),
      officeLat = fst <$> (officeLocation >>= coordinates),
      officeLon = snd <$> (officeLocation >>= coordinates),
      officeTime = snd <$> stopAndOfficeTimes,
      timeSlot = if hasLeg then Just (hhmm (localMinutes timeDiff day sr.startTime)) else Nothing,
      routeId = sr.routeCode,
      tripId = tripId,
      vehicleServiceTier = (.quote.vehicleServiceTierType) <$> mbSeat,
      chosenPlan = chosenPlan,
      bppRideId = (.bppRideId.getId) <$> mbRide,
      merchantId = sr.merchantId,
      merchantOperatingCityId = sr.merchantOperatingCityId,
      createdAt = sr.createdAt,
      updatedAt = maybe sr.createdAt (.booking.updatedAt) mbSeat
    }
  where
    (day, session) = dayAndSession timeDiff sr.startTime
    booked = maybe DShuttleTrip.SCHEDULED (statusOf . (.booking.status)) mbSeat
    status
      | booked == DShuttleTrip.CANCELLED && noShow = DShuttleTrip.NO_SHOW
      | otherwise = booked
    hasLeg = isJust sr.routeCode
    tripId = mfilter (not . T.null) ((.quote.itemId) <$> mbSeat)
    (stopLoc, officeLoc, stopCode, officeStopCode) = case session of
      DShuttleTrip.MORNING -> (Just sr.fromLocation, sr.toLocation, sr.originStopCode, sr.destinationStopCode)
      DShuttleTrip.EVENING -> (sr.toLocation, Just sr.fromLocation, sr.destinationStopCode, sr.originStopCode)
    -- a stop or office is read only while the trip has its code (a trip with no route has neither)
    stopLocation = stopCode >> stopLoc
    officeLocation = officeStopCode >> officeLoc
    -- when the employee boards (their stop in the morning, the office in the evening) and gets off, from the seat
    stopAndOfficeTimes = do
      guard hasLeg
      seat <- mbSeat
      let board = localMinutes timeDiff day seat.booking.startTime
          alight = board + maybe 0 ((`div` 60) . (.getSeconds)) seat.booking.estimatedDuration
      pure $ case session of
        DShuttleTrip.MORNING -> (hhmm board, hhmm alight)
        DShuttleTrip.EVENING -> (hhmm alight, hhmm board)
    chosenPlan
      | maybe False (manualPlanPrefix `T.isPrefixOf`) tripId = Just manualPlan
      | status == DShuttleTrip.CONFIRMED = tripId >>= planTagOf
      | otherwise = Nothing

statusOf :: DRB.BookingStatus -> DShuttleTrip.ShuttleTripStatus
statusOf = \case
  DRB.NEW -> DShuttleTrip.SCHEDULED
  DRB.CANCELLED -> DShuttleTrip.CANCELLED
  DRB.REALLOCATED -> DShuttleTrip.CANCELLED
  DRB.RESCHEDULED -> DShuttleTrip.CANCELLED
  _ -> DShuttleTrip.CONFIRMED

-- | A location's latitude and longitude, unless it is the 0,0 placeholder of a stop or office with no position.
coordinates :: DL.Location -> Maybe (Double, Double)
coordinates location = if location.lat == 0 && location.lon == 0 then Nothing else Just (location.lat, location.lon)

-- | The plan (FR or DR) a session trip was confirmed on, from its id: <trip>-D<yyyymmdd>-<plan>, with -R<n> after it once
-- its run was sent again.
planTagOf :: Text -> Maybe Text
planTagOf tripId = case reverse (T.splitOn "-" tripId) of
  run : rest | "R" `T.isPrefixOf` run, T.length run > 1, T.all isDigit (T.drop 1 run) -> tagged rest
  parts -> tagged parts
  where
    tagged = \case
      tag : stamp : _ | tag `elem` ["FR", "DR"], "D" `T.isPrefixOf` stamp, T.length stamp == 9 -> Just tag
      _ -> Nothing

-- | The session's confirmed trips whose seat no run holds yet (the driver platform has not acknowledged it): 0 once every
-- run is made. The finalise job sends them again while there are any.
confirmedWithoutRun :: Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Flow Int
confirmedWithoutRun cityId date session = length . filter unsent <$> sessionRows cityId date session
  where
    unsent row = row.trip.status == DShuttleTrip.CONFIRMED && maybe True (isNothing . (.booking.bppBookingId)) row.seat

-- | The trips of a session whose run the driver platform holds (a seat on it is acknowledged), by trip id.
tripsWithRuns :: Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Flow [Text]
tripsWithRuns cityId date session = nubOrd . mapMaybe (\row -> row.trip.tripId <* (row.seat >>= (.booking.bppBookingId))) <$> sessionRows cityId date session

-- | The plan of a session whose routes ops typed in; its trip ids say so.
manualPlan :: Text
manualPlan = "MANUAL"

manualPlanPrefix :: Text
manualPlanPrefix = manualPlan <> "-"

-- Times -----------------------------------------------------------------------------------------------------------------

-- | A session is the half of the local day it is named after.
sessionWindow :: Seconds -> Day -> DShuttleTrip.ShuttleSession -> (UTCTime, UTCTime)
sessionWindow timeDiff day session = (atMinute from, atMinute to)
  where
    (from, to) = sessionMinutes session
    atMinute minutes = TripRules.departureAt timeDiff day (minutes * 60)

sessionMinutes :: DShuttleTrip.ShuttleSession -> (Int, Int)
sessionMinutes = \case
  DShuttleTrip.MORNING -> (0, 720)
  DShuttleTrip.EVENING -> (720, 1440)

dayAndSession :: Seconds -> UTCTime -> (Day, DShuttleTrip.ShuttleSession)
dayAndSession timeDiff t = (day, if localMinutes timeDiff day t < 720 then DShuttleTrip.MORNING else DShuttleTrip.EVENING)
  where
    day = TripRules.localDay timeDiff t

-- | Minutes after local midnight of the day (past 1440 when the time is the next day).
localMinutes :: Seconds -> Day -> UTCTime -> Int
localMinutes timeDiff day t = round (realToFrac (diffUTCTime t (TripRules.localMidnightUtc timeDiff day)) / 60 :: Double)

-- | HH:MM on the clock.
hhmm :: Int -> Text
hhmm minutes = pad (m `div` 60) <> ":" <> pad (m `mod` 60)
  where
    m = minutes `mod` 1440
    pad n = (if n < 10 then "0" else "") <> show n

-- | Minutes after midnight of an HH:MM time.
hhmmMinutes :: Text -> Maybe Int
hhmmMinutes clock = case T.splitOn ":" (T.strip clock) of
  [hh, mm] -> do
    hours <- readMaybe (toString hh)
    minutes <- readMaybe (toString mm)
    if hours >= 0 && minutes >= 0 && minutes < 60 then Just (hours * 60 + minutes) else Nothing
  _ -> Nothing

-- | When the employee boards and gets off, by the trip's HH:MM times (a time earlier on the clock than the boarding is
-- the next day, as is an evening boarding past midnight). With no times: at the session's start, for no time.
seatTimes :: Seconds -> DShuttleTrip.ShuttleTrip -> (UTCTime, Maybe Seconds)
seatTimes timeDiff trip = case boardAt of
  Nothing -> (clockAt (fst (sessionMinutes trip.session)), Nothing)
  Just board -> (clockAt board, (\alight -> Seconds (60 * ((if alight < board then alight + 1440 else alight) - board))) <$> alightAt)
  where
    clockAt minutes = TripRules.departureAt timeDiff trip.serviceDate (minutes * 60)
    stopAt = trip.stopTime >>= hhmmMinutes
    officeAt = trip.officeTime >>= hhmmMinutes
    (boardAt, alightAt) = case trip.session of
      DShuttleTrip.MORNING -> (stopAt, officeAt)
      DShuttleTrip.EVENING -> (TripRules.eveningMinutes <$> officeAt, stopAt)

-- | The search's start time: the trip's slot on its date, in its session's half of the day; the session's start when
-- the trip has no slot (or a slot outside its session, which the session rule could not read back).
slotTime :: Seconds -> DShuttleTrip.ShuttleTrip -> UTCTime
slotTime timeDiff trip = TripRules.departureAt timeDiff trip.serviceDate (minutes * 60)
  where
    (from, to) = sessionMinutes trip.session
    minutes = case trip.timeSlot >>= hhmmMinutes of
      Just slot | isJust trip.routeId && slot >= from && slot < to -> slot
      _ -> from

-- Writes ----------------------------------------------------------------------------------------------------------------

data Ctx = Ctx
  { timeDiff :: Seconds,
    moc :: DMOC.MerchantOperatingCity,
    merchant :: DM.Merchant,
    vehicles :: SShuttleConfig.Vehicles,
    -- | how a seat the driver platform holds is replaced when the trip moves to another run
    replacement :: Replacement
  }

-- | Why a held seat is replaced: the plan or ops moved the rider (the old seat is swapped out, cancelled naming its
-- replacement; Moved by ops also when only the stop changed), or the rider rescheduled (the old seat ends RESCHEDULED, as
-- a rescheduled scheduled ride does).
data Replacement = Swapped | Moved | Rescheduled
  deriving (Eq, Show)

tripContext :: DShuttleTrip.ShuttleTrip -> Flow Ctx
tripContext trip = do
  timeDiff <- SShuttleConfig.cityTimeDiff trip.merchantOperatingCityId
  moc <- CQMOC.findById trip.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound trip.merchantOperatingCityId.getId)
  merchant <- CQM.findById trip.merchantId >>= fromMaybeM (MerchantNotFound trip.merchantId.getId)
  vehicles <- SShuttleConfig.getVehicles trip.merchantOperatingCityId
  pure Ctx {replacement = Swapped, ..}

-- | A new trip: its search with its pickup and drop, and its quote and booking.
create :: DShuttleTrip.ShuttleTrip -> Flow ()
create trip = do
  ctx <- tripContext trip
  now <- getCurrentTime
  let (pickupPoint, dropPoint) = tripEnds trip
  pickup <- newLocation trip now pickupPoint
  dropOff <- newLocation trip now dropPoint
  sr <- searchRequestOf ctx trip pickup dropOff
  QSR.createDSReq sr
  newSeat ctx trip sr Nothing

-- | The trip as it is now: its search's route, codes, slot and locations, and its seat, which is replaced when the
-- driver platform already holds it on another run (or no longer in the plan).
updateByPrimaryKey :: DShuttleTrip.ShuttleTrip -> Flow ()
updateByPrimaryKey = updateByPrimaryKeyAs Swapped

-- | updateByPrimaryKey saying why a seat the driver platform holds is replaced, when it is.
updateByPrimaryKeyAs :: Replacement -> DShuttleTrip.ShuttleTrip -> Flow ()
updateByPrimaryKeyAs replacement trip =
  QSR.findById (cast trip.id) >>= \case
    Nothing -> logError $ "corporate shuttle: no search request for trip " <> trip.id.getId <> "; not updated"
    Just sr -> do
      ctx <- (\c -> c {replacement}) <$> tripContext trip
      now <- getCurrentTime
      let (pickupPoint, dropPoint) = tripEnds trip
      refreshLocation now sr.fromLocation pickupPoint
      whenJust sr.toLocation $ \dropOff -> refreshLocation now dropOff dropPoint
      let startTime = slotTime ctx.timeDiff trip
          validTill = snd (sessionWindow ctx.timeDiff trip.serviceDate trip.session)
          (originStopCode, destinationStopCode) = tripStopCodes trip
      updateOneWithKV
        [ Se.Set BeamSR.startTime startTime,
          Se.Set BeamSR.validTill validTill,
          Se.Set BeamSR.routeCode trip.routeId,
          Se.Set BeamSR.originStopCode originStopCode,
          Se.Set BeamSR.destinationStopCode destinationStopCode
        ]
        [Se.Is BeamSR.id $ Se.Eq sr.id.getId]
      let sr' = sr {DSR.startTime = startTime, DSR.validTill = validTill, DSR.routeCode = trip.routeId, DSR.originStopCode = originStopCode, DSR.destinationStopCode = destinationStopCode}
      currentSeat sr >>= reseat ctx trip sr'

-- | The trip's seat as the trip says now. A seat the driver platform holds (its init acknowledged) cannot change run
-- or leave the plan in place: it leaves its run and, unless the trip is cancelled, a fresh quote and booking take its
-- place, for the next send. A cancelled seat is replaced too when the trip comes back. Any other seat is updated.
reseat :: Ctx -> DShuttleTrip.ShuttleTrip -> DSR.SearchRequest -> Maybe Seat -> Flow ()
reseat ctx trip sr = \case
  -- a no-show's seat was cancelled for it ('markNoShows'): it stays so
  _ | trip.status == DShuttleTrip.NO_SHOW -> logInfo $ "corporate shuttle: trip " <> trip.id.getId <> " is a no-show; its seat is left as it is"
  Nothing -> newSeat ctx trip sr Nothing
  Just Seat {quote, booking}
    | booking.status == DRB.COMPLETED -> logInfo $ "corporate shuttle: trip " <> trip.id.getId <> " rode already; not changed"
    -- a seat that ended (its run dropped to be sent again, or the trip cancelled and back) is named as superseded by
    -- the new one, so the rider's app moves from it to the new seat
    | Seats.seatEnded booking.status -> unless (trip.status == DShuttleTrip.CANCELLED) $ newSeat ctx trip sr (Just booking)
    -- the driver platform holds the seat: cancelled by the rider when they cancelled the trip, else superseded by the
    -- seat on the trip's new run (another run, or the same run with another vehicle or stop), as a booking swapped for another
    -- is. A run is made with one vehicle: the new seat joins a run of the trip's vehicle, or its init is refused until
    -- the run is dropped and sent again
    | isJust booking.bppBookingId && (Seats.runKey booking /= key || booking.vehicleServiceTierType /= tier || stopChanged || trip.status /= DShuttleTrip.CONFIRMED) ->
      if trip.status == DShuttleTrip.CANCELLED
        then QRide.findActiveByRBId booking.id >>= \mbRide -> Seats.cancelSeat booking mbRide SBCR.ByUser
        else newSeat ctx trip sr (Just booking)
    | otherwise -> do
      now <- getCurrentTime
      when (quote.itemId /= item || bppQuoteIdOf quote /= key || quote.validTill /= validTill || quote.vehicleServiceTierType /= tier) $
        QQuote.updateByPrimaryKey quote {DQuote.itemId = item, DQuote.quoteDetails = seatQuoteDetails key, DQuote.validTill = validTill, DQuote.vehicleServiceTierType = tier, DQuote.updatedAt = now}
      when (booking.fulfillmentId /= Just key || booking.bppEstimateId /= item || booking.startTime /= boardAt || booking.estimatedDuration /= duration || booking.vehicleServiceTierType /= tier) $
        QRB.updateRunSeat booking.id key item boardAt duration booking.estimatedFare tier
      if trip.status == DShuttleTrip.CANCELLED
        then QRide.findActiveByRBId booking.id >>= \mbRide -> Seats.cancelSeat booking mbRide SBCR.ByUser
        else when (statusOf booking.status /= trip.status) $ QRB.updateStatus booking.riderId booking.id (bookingStatusOf trip.status)
  where
    key = runKeyOf trip
    -- the search is as it was before this write
    (pickupPoint, dropPoint) = tripEnds trip
    changedFrom location = maybe False ((/= Seats.stopCodeOf location) . Just . (.pointCode))
    stopChanged = ctx.replacement == Moved && (changedFrom sr.fromLocation pickupPoint || maybe False (`changedFrom` dropPoint) sr.toLocation)
    item = fromMaybe "" trip.tripId
    tier = seatTierOf ctx.vehicles trip
    (boardAt, duration) = seatTimes ctx.timeDiff trip
    validTill = snd (sessionWindow ctx.timeDiff trip.serviceDate trip.session)

bookingStatusOf :: DShuttleTrip.ShuttleTripStatus -> DRB.BookingStatus
bookingStatusOf = \case
  DShuttleTrip.SCHEDULED -> DRB.NEW
  DShuttleTrip.CONFIRMED -> DRB.CONFIRMED
  DShuttleTrip.CANCELLED -> DRB.CANCELLED
  DShuttleTrip.NO_SHOW -> DRB.CANCELLED

-- | The run of the trip, when it has one: 'sharedRunKey' of its route, trip and date; empty without a route or trip.
runKeyOf :: DShuttleTrip.ShuttleTrip -> Text
runKeyOf trip = maybe "" (\(routeCode, tripId) -> sharedRunKey routeCode tripId trip.serviceDate) ((,) <$> trip.routeId <*> trip.tripId)

bppQuoteIdOf :: DQuote.Quote -> Text
bppQuoteIdOf quote = case quote.quoteDetails of
  DQuote.OneWayDetails details -> details.quoteId
  _ -> ""

-- | The seat's offer: the run (the driver platform's quote), at no distance to a driver (the run comes to the stop).
seatQuoteDetails :: Text -> DQuote.QuoteDetails
seatQuoteDetails key = DQuote.OneWayDetails DQuote.OneWayQuoteDetails {distanceToNearestDriver = convertMetersToDistance Meter (Meters 0), quoteId = key}

-- | The vehicle a seat is sold as, and the run made with (its SharedRoute fare product on the driver platform): the one
-- the trip's route runs with (the route decides it; a rider's own preference is a hint for ops). A trip with no route
-- yet has no run: its seat is kept on the smallest of the city's shuttle vehicles until its route gives it one.
seatTierOf :: SShuttleConfig.Vehicles -> DShuttleTrip.ShuttleTrip -> DVST.ServiceTierType
seatTierOf vehicles trip = fromMaybe (SShuttleConfig.smallestVehicle vehicles) trip.vehicleServiceTier

-- | The Beckn vehicle category of a seat's tier: an auto, else a cab.
becknCategoryOf :: DVST.ServiceTierType -> Enums.VehicleCategory
becknCategoryOf tier = case DV.castServiceTierToVehicleCategory tier of
  DVC.AUTO_CATEGORY -> Enums.AUTO_RICKSHAW
  _ -> Enums.CAB

-- | The trip's quote and booking, built as an on_search quote and a confirm's booking are built (Domain.Action.Beckn.OnSearch,
-- SharedLogic.Confirm), the booking in the trip's status: NEW until the session's plan is confirmed. The fare is the
-- driver platform's to quote: it prices the seat's own leg in the on_init (SharedLogic.SharedRoute.Run.priceSeat),
-- as any quote's; until then 0.
newSeat :: Ctx -> DShuttleTrip.ShuttleTrip -> DSR.SearchRequest -> Maybe DRB.Booking -> Flow ()
newSeat Ctx {..} trip sr mbReplaced = do
  now <- getCurrentTime
  deploymentVersion <- asks (.version)
  bppSubscriberId <- ownDriverPlatformSubscriberId merchant
  let key = runKeyOf trip
      tier = seatTierOf vehicles trip
      fare = mkPrice Nothing 0
      validTill = snd (sessionWindow timeDiff trip.serviceDate trip.session)
      provider =
        OnSearch.ProviderInfo
          { providerId = bppSubscriberId,
            name = "",
            url = merchant.driverOfferBaseUrl {baseUrlPath = baseUrlPath merchant.driverOfferBaseUrl <> "/beckn/" <> T.unpack merchant.driverOfferMerchantId},
            mobileNumber = "",
            ridesCompleted = 0
          }
      -- the seat's offer: the run (the driver platform's quote) at no distance to a driver (the run comes to the stop)
      quoteInfo =
        OnSearch.QuoteInfo
          { vehicleVariant = DV.castServiceTierToVariant tier,
            estimatedFare = fare,
            discount = Nothing,
            estimatedTotalFare = fare,
            estimatedPickupDuration = Nothing,
            quoteDetails = OnSearch.OneWayDetails OnSearch.OneWayQuoteDetails {distanceToNearestDriver = 0, quoteId = key},
            itemId = fromMaybe "" trip.tripId,
            descriptions = [],
            specialLocationTag = Nothing,
            validTill,
            serviceTierName = Nothing,
            serviceTierType = Just tier,
            serviceTierShortDesc = Nothing,
            isCustomerPrefferedSearchRoute = Nothing,
            isBlockedRoute = Nothing,
            tollChargesInfo = Nothing,
            bookingDeposit = Nothing,
            vehicleServiceTierAirConditioned = Nothing,
            isAirConditioned = Nothing,
            driverCancellationNotAllowed = Nothing,
            vehicleServiceTierSeatingCapacity = Nothing,
            vehicleServiceTierLuggageCapacity = Nothing,
            luggageFitEnabled = Nothing,
            specialLocationName = Nothing,
            specialLocationSupportNumber = Nothing,
            fareSettlementType = Nothing,
            quoteBreakupList = [],
            fareBreakups = Nothing,
            riderTaxRates = Nothing,
            tripCategory = Trip.SharedRoute Trip.OnDemandStaticOffer,
            vehicleCategory = becknCategoryOf tier,
            vehicleIconUrl = Nothing,
            area = Nothing,
            navigationInstruction = Nothing
          }
  quote <- OnSearch.buildQuote sr.id provider now sr deploymentVersion quoteInfo
  exophone <- SConfirm.findRandomExophone trip.merchantOperatingCityId
  dropOff <- sr.toLocation & fromMaybeM (InternalError $ "corporate shuttle: search " <> sr.id.getId <> " has no drop")
  (built, parties) <- SConfirm.buildBooking merchant trip.personId sr key quote sr.fromLocation (Just dropOff) exophone now Nothing Nothing Nothing True Nothing [] Nothing Nothing False Nothing Nothing Nothing
  let (boardAt, duration) = seatTimes timeDiff trip
      booking0 = built {DRB.startTime = boardAt, DRB.estimatedDuration = duration, DRB.status = bookingStatusOf trip.status}
      -- the seat this one replaces hands over what a replacement keeps (SharedLogic.Reschedule), and is superseded by it
      booking = maybe booking0 (`SReschedule.forReplacementOf` booking0) mbReplaced
  -- the quote is written only once its booking can be: a write that fails before (no exophone, no drop) must not leave a
  -- quote without a booking, which every later read of the seat goes through
  QQuote.createQuote' quote
  QRB.createBooking booking
  QBPL.createMany parties
  -- a seat the driver platform still holds ends here, superseded; one that ended already (its run was dropped to be
  -- sent again, Trips.dropSessionRuns, or the rider cancelled and the trip is back) is only named as superseded
  let supersede replaced
        | Seats.seatEnded replaced.status = QRB.updateSupersededByBookingId replaced.id (Just booking.id)
        | otherwise = Seats.supersedeSeat replaced booking.id
  whenJust mbReplaced $ \replaced -> case replacement of
    -- the plan moved the rider: to another run, or the same run sent again
    Swapped -> supersede replaced
    Moved -> supersede replaced
    -- the rider moved: the driver platform still holds the old seat on its run, so it leaves there too (one passenger
    -- off, or the run cancelled when it was the last). The seat ends here first, so the run's on_cancel, when one
    -- follows, finds it ended already.
    Rescheduled -> do
      mbReplacedRide <- QRide.findActiveByRBId replaced.id
      Seats.rescheduleSeat replaced booking
      whenJust replaced.bppBookingId $ \runId -> void $ tellRunSeatLeft moc replaced mbReplacedRide runId []

-- | The merchant's own driver platform as Beckn knows it: "<host>/beckn/<driverOfferMerchantId>", the bpp_id its
-- on_search gives a normal quote and the id value_add_np lists. A seat is made without an on_search, so the id is read
-- from value_add_np; the bare merchant id would make the seat look like another network's (no tracking, no BPP details).
ownDriverPlatformSubscriberId :: DM.Merchant -> Flow Text
ownDriverPlatformSubscriberId merchant =
  CQVAN.getValueAddNPList
    >>= fromMaybeM (InternalError $ "corporate shuttle: no value_add_np subscriber for driver platform " <> merchant.driverOfferMerchantId)
      . find (("/" <> merchant.driverOfferMerchantId) `T.isSuffixOf`)

-- | The trip's search, built as the rider's own search is (Domain.Action.UI.Search.buildSearchRequest): the trip's id,
-- its route and stop codes, its slot as the start, no client. It lives for its session, not a search's minutes.
searchRequestOf :: Ctx -> DShuttleTrip.ShuttleTrip -> DL.Location -> DL.Location -> Flow DSR.SearchRequest
searchRequestOf Ctx {..} trip pickup dropOff = do
  person <- QPerson.findById trip.personId >>= fromMaybeM (PersonNotFound trip.personId.getId)
  let (originStopCode, destinationStopCode) = tripStopCodes trip
      -- the seat's leg as the crow flies between its ends (0 while it has no leg); the driver platform prices it on the
      -- road in the seat's on_init
      distance = mkDistanceWithDefault (Just Meter) Nothing (distanceBetweenInMeters (LatLong pickup.lat pickup.lon) (LatLong dropOff.lat dropOff.lon))
  sr <- DSearch.buildSearchRequest (cast trip.id) Nothing person pickup moc (Just dropOff) Nothing (Just distance) (slotTime timeDiff trip) Nothing False Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing DRPO.SharedRoute Meter Nothing False Nothing (Just False) [] Nothing [] Nothing Nothing trip.routeId destinationStopCode originStopCode Nothing False False Nothing [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing
  pure sr {DSR.validTill = snd (sessionWindow timeDiff trip.serviceDate trip.session), DSR.createdAt = trip.createdAt}

-- | A point the trip's search goes from or to: the employee's stop or the office, while the trip has its code (Nothing:
-- the trip has none, no route). Its position is kept as a location at 0,0 when the trip has none for it.
data TripPoint = TripPoint
  { pointCode :: Text,
    pointLat :: Maybe Double,
    pointLon :: Maybe Double,
    pointName :: Maybe Text
  }

-- | The trip's pickup and drop: stop to office in the morning, office to stop in the evening.
tripEnds :: DShuttleTrip.ShuttleTrip -> (Maybe TripPoint, Maybe TripPoint)
tripEnds trip = case trip.session of
  DShuttleTrip.MORNING -> (stopPoint, officePoint)
  DShuttleTrip.EVENING -> (officePoint, stopPoint)
  where
    stopPoint = (\code -> TripPoint code trip.stopLat trip.stopLon trip.stopName) <$> trip.stopCode
    officePoint = (\code -> TripPoint code trip.officeLat trip.officeLon trip.officeName) <$> trip.officeStopCode

-- | The search's origin and destination stop codes, in the order of 'tripEnds'.
tripStopCodes :: DShuttleTrip.ShuttleTrip -> (Maybe Text, Maybe Text)
tripStopCodes trip = case trip.session of
  DShuttleTrip.MORNING -> (trip.stopCode, trip.officeStopCode)
  DShuttleTrip.EVENING -> (trip.officeStopCode, trip.stopCode)

-- | A location row for one end of a new trip's search: the point, or a placeholder at 0,0 when the trip has none yet
-- (it is never read while the trip has no stop code, and is set when the trip gets its leg).
newLocation :: DShuttleTrip.ShuttleTrip -> UTCTime -> Maybe TripPoint -> Flow DL.Location
newLocation trip now point = do
  locationId <- generateGUID
  pure
    DL.Location
      { id = locationId,
        lat = fromMaybe 0 (point >>= (.pointLat)),
        lon = fromMaybe 0 (point >>= (.pointLon)),
        address = pointAddress ((.pointCode) <$> point) (point >>= (.pointName)),
        createdAt = now,
        updatedAt = now,
        merchantId = Just trip.merchantId,
        merchantOperatingCityId = Just trip.merchantOperatingCityId
      }

-- | One end of a trip's search set to the trip's point, when it has one and the location says otherwise.
refreshLocation :: UTCTime -> DL.Location -> Maybe TripPoint -> Flow ()
refreshLocation now location = \case
  Nothing -> pure ()
  Just point -> do
    let targetLat = fromMaybe 0 point.pointLat
        targetLon = fromMaybe 0 point.pointLon
        targetAddress = pointAddress (Just point.pointCode) point.pointName
    unless (location.lat == targetLat && location.lon == targetLon && location.address == targetAddress) $
      -- built whole rather than updated: Domain.Types.Location has another record with these field names
      QL.updateByPrimaryKey
        DL.Location
          { id = location.id,
            lat = targetLat,
            lon = targetLon,
            address = targetAddress,
            createdAt = location.createdAt,
            updatedAt = now,
            merchantId = location.merchantId,
            merchantOperatingCityId = location.merchantOperatingCityId
          }

-- | A stop's address: its name, and its code in the extras (where a seat is matched to the run's stops, Seats.stopCodeOf).
pointAddress :: Maybe Text -> Maybe Text -> LocationAddress
pointAddress code name = LocationAddress {street = Nothing, door = Nothing, city = Nothing, state = Nothing, country = Nothing, building = Nothing, areaCode = Nothing, area = name, ward = Nothing, placeId = Nothing, instructions = Nothing, title = name, extras = code}

-- The runs on the driver platform -------------------------------------------------------------------------------------

-- | What sending a session's trips made: runs made now (their first seat's init sent), runs the driver platform already
-- held a seat of, and what failed.
data SentRuns = SentRuns
  { created :: Int,
    existing :: Int,
    failures :: [Text]
  }

-- | The reason on a seat's cancellation when ops marked the rider a no-show.
-- | Ops mark riders of a date and session as no-shows: each one's confirmed seat is cancelled as any booking is, the
-- customer at fault with the reason NO_SHOW; the trip reads NO_SHOW from it. The run goes on without them.
markNoShows :: Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> [Id DP.Person] -> Flow ()
markNoShows _ _ _ [] = pure ()
markNoShows cityId date session personIds = do
  rows <- sessionRows cityId date session
  forM_ [row | row <- rows, row.trip.personId `elem` personIds, row.trip.status == DShuttleTrip.CONFIRMED] $ \row ->
    whenJust row.seat $ \seat -> do
      mbRide <- QRide.findActiveByRBId seat.booking.id
      Seats.noShowSeat seat.booking mbRide SBCR.ByMerchant

-- | The session's seats still open well after their boarding time ('TripRules.seatLapsed') with no driver ever assigned are
-- cancelled: left open they stay among the rider's active bookings for good. Only here, and without the cancel push (the
-- trip is hours gone). A seat with a ride is left to the ride's own end: each is read again under the lock a driver's
-- assignment takes, so a late driver's seat is not cancelled.
cancelUnservedSeats :: Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Flow ()
cancelUnservedSeats cityId date session = do
  now <- getCurrentTime
  timeDiff <- SShuttleConfig.cityTimeDiff cityId
  rows <- sessionRows cityId date session
  let sessionEnd = snd (sessionWindow timeDiff date session)
      -- seatTimes gives a duration only with a boarding time
      boardAt row booking = guard (isJust row.trip.routeId && isJust booking.estimatedDuration) $> boardingTime timeDiff row.trip booking
      unserved row booking = booking.status `elem` [DRB.NEW, DRB.CONFIRMED] && TripRules.seatLapsed now sessionEnd (boardAt row booking)
  cancelled <- forM [(row, seat.booking) | row <- rows, Just seat <- [row.seat], unserved row seat.booking] $ \(row, asked) ->
    Common.withSeatRideLock asked $ do
      booking <- fromMaybe asked <$> QRB.findById asked.id
      mbRide <- QRide.findActiveByRBId booking.id
      let cancels = unserved row booking && isNothing mbRide
      when cancels $ do
        QRB.updateStatus booking.riderId booking.id DRB.CANCELLED
        QPFS.clearCache booking.riderId
      pure cancels
  when (or cancelled) $ logInfo $ "corporate shuttle " <> show date <> " " <> show session <> ": " <> show (length (filter identity cancelled)) <> " seats no shuttle came for cancelled"

-- | How far ahead a rider's trips are read: a month.
openTripsAhead :: NominalDiffTime
openTripsAhead = 30 * 24 * 3600

-- | The rider's trips from now on (openTripsAhead), for a form change to place them afresh.
findAllOpenByPersonId :: Id DP.Person -> UTCTime -> Flow [DShuttleTrip.ShuttleTrip]
findAllOpenByPersonId personId now = do
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  timeDiff <- SShuttleConfig.cityTimeDiff person.merchantOperatingCityId
  rows <- QSR.findAllSharedRouteByRiderIdInWindow personId now (addUTCTime openTripsAhead now) >>= loadRows timeDiff
  pure (map (.trip) rows)

-- | The rider's trips from now on (openTripsAhead) with their seats, and those whose slot has begun but that board later:
-- after midnight, the evening before's too.
findAllSeatsAhead :: Id DP.Person -> UTCTime -> Flow [TripRow]
findAllSeatsAhead personId now = do
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  timeDiff <- SShuttleConfig.cityTimeDiff person.merchantOperatingCityId
  rows <- QSR.findAllSharedRouteByRiderIdInWindow personId (addUTCTime (-24 * 3600) now) (addUTCTime openTripsAhead now) >>= loadRows timeDiff
  pure [row | row <- rows, row.search.startTime >= now || maybe False (\seat -> boardingTime timeDiff row.trip seat.booking > now) row.seat]

-- | When a trip's seat boards ('TripRules.boardingFrom').
boardingTime :: Seconds -> DShuttleTrip.ShuttleTrip -> DRB.Booking -> UTCTime
boardingTime timeDiff trip booking = TripRules.boardingFrom (fst (sessionWindow timeDiff trip.serviceDate trip.session)) booking.startTime

-- | The drivers ops named for trips of a date and session (trip id -> driver mobile number): each such trip's run is
-- handed to that driver when it is sent, instead of being searched for. What else ops chose for that session only is kept
-- with them, each under a prefix of its own: the vehicles of its routes before it is finalised (vehicleEntry and the base
-- route code -> service tier), its routes as ops changed or made them (routeEntry and the base route code), the trips ops
-- cancelled (cancelledEntry and the base trip id) and the riders ops added (riderEntry and the person id).
crewKey :: Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Text
crewKey cityId date session = "CorporateShuttle:Crew:" <> cityId.getId <> ":" <> show date <> ":" <> show session

sessionCrew :: Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Flow (Map.Map Text Text)
sessionCrew cityId date session = Map.filterWithKey (\k _ -> not (any (`T.isPrefixOf` k) [vehicleEntry, routeEntry, cancelledEntry, riderEntry])) <$> crewEntries cityId date session

vehicleEntry, routeEntry, cancelledEntry, riderEntry :: Text
vehicleEntry = "vehicle:"
routeEntry = "route:"
cancelledEntry = "cancelled:"
riderEntry = "rider:"

crewEntries :: Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Flow (Map.Map Text Text)
crewEntries cityId date session = fromMaybe Map.empty <$> Redis.safeGet (crewKey cityId date session)

-- | Kept until three days after the service date.
setCrewEntries :: Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Map.Map Text Text -> Flow ()
setCrewEntries cityId date session entries = do
  now <- getCurrentTime
  Redis.setExp (crewKey cityId date session) entries ((3 + max 0 (fromInteger (diffDays date (utctDay now)))) * 24 * 3600)

-- | What is kept under a prefix (vehicleEntry, routeEntry, ...), by what follows it.
sessionEntries :: Text -> Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Flow (Map.Map Text Text)
sessionEntries prefix cityId date session = do
  entries <- crewEntries cityId date session
  pure (Map.fromList [(name, v) | (k, v) <- Map.toList entries, Just name <- [T.stripPrefix prefix k]])

-- | Nothing: the entry goes.
saveEntries :: Text -> Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Map.Map Text (Maybe Text) -> Flow ()
saveEntries prefix cityId date session changed = unless (Map.null changed) $ do
  old <- crewEntries cityId date session
  setCrewEntries cityId date session (Map.foldrWithKey (\name v -> Map.alter (const v) (prefix <> name)) old changed)

-- | The vehicles ops chose for an open session's routes, by base route code.
sessionVehicles :: Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Flow (Map.Map Text DVST.ServiceTierType)
sessionVehicles cityId date session = Map.mapMaybe (readMaybe . T.unpack) <$> sessionEntries vehicleEntry cityId date session

-- | Nothing: the route's own vehicle again.
saveVehicles :: Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Map.Map Text (Maybe DVST.ServiceTierType) -> Flow ()
saveVehicles cityId date session = saveEntries vehicleEntry cityId date session . Map.map (fmap show)

saveCrew :: Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Map.Map Text Text -> Flow ()
saveCrew cityId date session crew = unless (Map.null crew) $ do
  old <- crewEntries cityId date session
  setCrewEntries cityId date session (Map.union crew old)

-- | A confirmed session's trips, sent to the driver platform to become runs (each with its riders' stops in stop_time
-- order and the office at office_time: office last in the morning, first in the evening): every confirmed seat the
-- driver platform has not acknowledged yet gets its init. Idempotent there, so sending a session again binds only
-- what is missing. Gives whether every trip is a run now.
sendConfirmedTrips :: Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Flow Bool
sendConfirmedTrips cityId date session = do
  rows <- filter ((== DShuttleTrip.CONFIRMED) . (.trip.status)) <$> sessionRows cityId date session
  if null rows
    then do
      logInfo $ "corporate shuttle " <> show date <> " " <> show session <> ": no confirmed trip to send"
      pure True
    else do
      crew <- sessionCrew cityId date session
      res <- sendRuns cityId date session crew rows
      logInfo $ "corporate shuttle " <> show date <> " " <> show session <> ": " <> show (length rows) <> " trips sent, " <> show res.created <> " runs created, " <> show res.existing <> " already there"
      unless (null res.failures) $ logError $ "corporate shuttle " <> show date <> " " <> show session <> ": runs not made: " <> show res.failures
      pure (null res.failures)

-- | Manual mode (control centre): the session's manual trips sent as runs, each handed to the driver ops named (by mobile
-- number) instead of being searched for. The trips are the rows just written, in the same request, read by their ids:
-- a city listing reads the database, which they reach only later.
sendManualTrips :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> [Id DShuttleTrip.ShuttleTrip] -> [(Text, Text)] -> Flow SentRuns
sendManualTrips moc date session tripIds drivers = do
  let driverOf = Map.fromList drivers
  timeDiff <- SShuttleConfig.cityTimeDiff moc.id
  searches <- catMaybes <$> searchesByIds (map cast tripIds)
  rows <- filter (\row -> row.trip.status == DShuttleTrip.CONFIRMED && maybe False (`Map.member` driverOf) row.trip.tripId) <$> loadRows timeDiff searches
  res <- sendRuns moc.id date session driverOf rows
  logInfo $ "corporate shuttle " <> show date <> " " <> show session <> " (manual): " <> show (length rows) <> " trips sent, " <> show res.created <> " runs created, " <> show res.existing <> " already there, failures " <> show res.failures
  pure res

-- | These trips of a date and session (the rows just written, read by their ids, as 'sendManualTrips' reads them), the
-- confirmed ones sent as runs; a trip ops named a driver for ('crewKey') is handed to that driver.
sendTripsByIds :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> [Id DShuttleTrip.ShuttleTrip] -> Flow SentRuns
sendTripsByIds moc date session tripIds = do
  timeDiff <- SShuttleConfig.cityTimeDiff moc.id
  crew <- sessionCrew moc.id date session
  searches <- catMaybes <$> searchesByIds (map cast (nubOrd tripIds))
  rows <- filter ((== DShuttleTrip.CONFIRMED) . (.trip.status)) <$> loadRows timeDiff searches
  res <- sendRuns moc.id date session crew rows
  logInfo $ "corporate shuttle " <> show date <> " " <> show session <> ": " <> show (length rows) <> " trips sent again, " <> show res.created <> " runs created, " <> show res.existing <> " already there, failures " <> show res.failures
  pure res

sendRuns :: Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Map.Map Text Text -> [TripRow] -> Flow SentRuns
sendRuns cityId date session driverOf rows = do
  moc <- CQMOC.findById cityId >>= fromMaybeM (MerchantOperatingCityNotFound cityId.getId)
  merchant <- CQM.findById moc.merchantId >>= fromMaybeM (MerchantNotFound moc.merchantId.getId)
  timeDiff <- SShuttleConfig.cityTimeDiff cityId
  let byTrip = Map.toList (Map.fromListWith (flip (<>)) [((routeCode, tripId), [row]) | row <- rows, Just routeCode <- [row.trip.routeId], Just tripId <- [row.trip.tripId]])
      -- not sent, and not counted as failures: logged so a trip or stop missing from the runs can be traced
      droppedStops = [(tripId, row.trip.personId.getId) | ((_, tripId), riders) <- byTrip, row <- riders, isNothing (riderStop row.trip)]
  unless (null droppedStops) $
    logError $ "corporate shuttle " <> show date <> " " <> show session <> ": riders whose stop is left out of their trip's run (no stop lat, lon or time), as (trip, person): " <> show droppedStops
  results <- forM byTrip $ \((routeCode, tripId), riders) ->
    case runSpecOf timeDiff date session routeCode tripId (Map.lookup tripId driverOf) (map (.trip) riders) of
      Nothing -> pure (Left (tripId <> ": no route, office or stop with lat, lon and time"))
      Just spec ->
        withTryCatch "corporateShuttle:sendRun" (sendRun moc merchant spec riders) >>= \case
          Left err -> pure (Left (tripId <> ": " <> show err))
          Right made -> pure (Right made)
  pure SentRuns {created = length (filter (== Right True) results), existing = length (filter (== Right False) results), failures = lefts results}
  where
    -- the run's stops kept here for the riders, then an init per seat the driver platform has not acknowledged; whether
    -- the run is new to it (no seat acknowledged before)
    sendRun moc merchant spec riders = do
      let key = sharedRunKey spec.routeCode spec.tripId spec.serviceDate
          seats = [seat.booking | row <- riders, Just seat <- [row.seat], not (Seats.seatEnded seat.booking.status)]
      -- under "run:" + the run key: the run key alone is the driver platform's booking id, with its own stops under it
      when (all (isNothing . (.bppBookingId)) seats) $ saveRunStops moc ("run:" <> key) spec
      let joining = [b | b <- seats, isNothing b.bppBookingId]
      forM_ joining $ \booking -> sendSeatInit moc merchant booking spec
      -- a rider joined the run at a stop it did not have (or no longer had): the driver platform took this list of stops
      -- with their init (SharedLogic.SharedRoute.Run.addMissingStops), so it is the run's here too
      whenJust (listToMaybe joining) $ \booking -> do
        codes <- mapMaybe Seats.stopCodeOf <$> Seats.runStops booking
        unless (all ((`elem` codes) . (.code)) spec.stops) $ do
          saveRunStops moc ("run:" <> key) spec
          tellRunChanged [b | b <- seats, isJust b.bppBookingId]
      pure (all (isNothing . (.bppBookingId)) seats)

-- | A trip of the session as a run: its riders' stops in the order the shuttle reaches them and the office (last in the
-- morning, first in the evening), and the vehicle the route runs with (the riders' trips carry it). Nothing without an
-- office or a stop. A driver mobile number hands it to that driver.
runSpecOf :: Seconds -> Day -> DShuttleTrip.ShuttleSession -> Text -> Text -> Maybe Text -> [DShuttleTrip.ShuttleTrip] -> Maybe SharedRunSpec
runSpecOf timeDiff date session routeCode tripId driverMobileNumber riders = do
  firstRider <- listToMaybe riders
  office <- officeStop firstRider
  let stops = nubOrdOn (.code) (sortOn reached (mapMaybe riderStop riders))
      ordered = case session of
        DShuttleTrip.MORNING -> stops <> [office]
        DShuttleTrip.EVENING -> office : stops
  guard (not (null stops))
  pure SharedRunSpec {routeCode, tripId, serviceDate = date, stops = map placed ordered, vehicleServiceTier = listToMaybe (mapMaybe (.vehicleServiceTier) riders), driverMobileNumber, driverMobileCountryCode = Nothing}
  where
    officeStop trip = do
      lat <- trip.officeLat
      lon <- trip.officeLon
      minutes <- trip.officeTime >>= hhmmMinutes
      pure PlannedStop {code = fromMaybe "OFFICE" trip.officeStopCode, name = trip.officeName, lat, lon, minutes}
    reached stop = case session of
      DShuttleTrip.MORNING -> stop.minutes
      DShuttleTrip.EVENING -> TripRules.eveningMinutes stop.minutes
    placed stop = SharedRunStop {code = stop.code, name = stop.name, lat = stop.lat, lon = stop.lon, time = TripRules.departureAt timeDiff date (reached stop * 60)}

-- | A stop of a run as planned: minutes after local midnight of the service day, before it is placed on the date.
data PlannedStop = PlannedStop
  { code :: Text,
    name :: Maybe Text,
    lat :: Double,
    lon :: Double,
    minutes :: Int
  }

-- | A rider's stop on their run; Nothing without position or time.
riderStop :: DShuttleTrip.ShuttleTrip -> Maybe PlannedStop
riderStop trip = do
  lat <- trip.stopLat
  lon <- trip.stopLon
  minutes <- trip.stopTime >>= hhmmMinutes
  pure PlannedStop {code = fromMaybe (show lat <> "," <> show lon) trip.stopCode, name = trip.stopName, lat, lon, minutes}

-- | The run's stops, kept once under the run's key for its seats' booking status (the seats' one-way details read them):
-- location rows with the stop's code in the extras, mapped at orders 1..n. Left as they are when they say these stops.
saveRunStops :: DMOC.MerchantOperatingCity -> Text -> SharedRunSpec -> Flow ()
saveRunStops moc key spec = do
  current <- QLM.getLatestStopsByEntityId' key
  currentStops <- catMaybes <$> forM current (QL.findById . (.locationId))
  -- numbered from 1 with no gaps (the last one aside), as the driver platform numbers a run it makes
  let same = and (zipWith (==) (map DLM.order (take (length current - 1) current)) [1 ..]) && length currentStops == length spec.stops && and (zipWith sameStop currentStops spec.stops)
  unless same $ do
    now <- getCurrentTime
    locations <- forM spec.stops $ \stop -> do
      locationId <- generateGUID
      pure
        DL.Location
          { id = locationId,
            lat = stop.lat,
            lon = stop.lon,
            address = pointAddress (Just stop.code) stop.name,
            createdAt = now,
            updatedAt = now,
            merchantId = Just moc.merchantId,
            merchantOperatingCityId = Just moc.id
          }
    mapM_ QL.create locations
    case reverse (map (.id) locations) of
      lastId : restReversed -> SLM.syncStopMappings' key DLM.BOOKING (Just moc.merchantId) (Just moc.id) (reverse restReversed) lastId
      [] -> pure ()
  where
    sameStop location stop = Seats.stopCodeOf location == Just stop.code && location.lat == stop.lat && location.lon == stop.lon

-- | The seat's init to the driver platform, as a rider's confirm sends it (API.UI.Confirm), carrying the run: the first
-- seat's init makes the run there, every seat's binds it to the run. The driver platform answers with on_init and the
-- flow goes on as any booking's (on_init sends the confirm, on_confirm confirms the seat, the driver's assignment and
-- the run's events reach every seat).
sendSeatInit :: DMOC.MerchantOperatingCity -> DM.Merchant -> DRB.Booking -> SharedRunSpec -> Flow ()
sendSeatInit moc merchant booking spec = do
  person <- QPerson.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
  sr <- QSR.findById (Id booking.transactionId) >>= fromMaybeM (SearchRequestNotFound booking.transactionId)
  quoteId <- booking.quoteId & fromMaybeM (InternalError $ "corporate shuttle: seat " <> booking.id.getId <> " has no quote")
  quote <- QQuote.findById quoteId >>= fromMaybeM (QuoteNotFound quoteId.getId)
  riderPhone <- SConfirm.confirmRiderPhone sr person booking
  paymentChargeDetails <- Settlement.resolvePaymentChargeDetails moc.id Nothing
  -- the confirm's answer for the seat, as a rider's confirm would build it, naming the run
  let res = SConfirm.mkDConfirmRes merchant person sr quote booking (Seats.runKey booking) moc.city riderPhone (SConfirm.ConfirmPayment {paymentMethodInfo = Nothing, isStripe = False, paymentInstrument = Nothing, paymentChargeDetails}) Nothing Nothing Nothing False (Nothing, Nothing, Nothing) (Just spec)
  initReq <- ACLInit.buildInitReqV2 res
  withTryCatch "corporateShuttle:seatInit" (void . withShortRetry $ CallBPP.initV2 res.providerUrl initReq merchant.id) >>= \case
    Right () -> pure ()
    -- the driver platform refuses a seat on a run that has left (its quote is valid until the run's end): the seat is
    -- cancelled here, and the rider hears their ride is off, instead of waiting for a run that will never come
    Left err
      | quoteExpired err -> do
        logError $ "corporate shuttle: seat " <> booking.id.getId <> " refused by the driver platform as expired (its run " <> Seats.runKey booking <> " has left): cancelled"
        QRide.findActiveByRBId booking.id >>= \mbRide -> Seats.cancelSeat booking mbRide SBCR.ByApplication
      | otherwise -> throwM err
  where
    quoteExpired err = case fromException err of
      Just (BecknAPICallError _ e) -> e.code == toErrorCode (QuoteExpired "")
      _ -> False

-- | The rider leaves their seat: a seat the driver platform holds leaves its run there ('tellRunSeatLeft'), and the seat
-- is cancelled here unless it was the run's last (the run's on_cancel cancels it then). A seat the driver platform has
-- not acknowledged is cancelled here alone.
cancelSeatOrRun :: DMOC.MerchantOperatingCity -> DRB.Booking -> Maybe DRide.Ride -> Flow ()
cancelSeatOrRun moc booking mbRide = case booking.bppBookingId of
  Nothing -> Seats.cancelSeat booking mbRide SBCR.ByUser
  Just runId -> do
    lastSeat <- tellRunSeatLeft moc booking mbRide runId []
    unless lastSeat $ Seats.cancelSeat booking mbRide SBCR.ByUser

-- | Tells the driver platform a seat it holds leaves its run, through the seat's Beckn cancel as a rider cancels a ride.
-- With other seats still on the run the cancel carries 'seatLeftCancellationReason' and the stops only that seat used: the
-- driver platform takes one passenger and those stops off and goes on, and sends no on_cancel. As the run's last seat it cancels the run, so no driver is sent
-- for nobody; its on_cancel cancels whatever of the run is still live here. Gives whether the seat was the last.
tellRunSeatLeft :: DMOC.MerchantOperatingCity -> DRB.Booking -> Maybe DRide.Ride -> Id DRB.BPPBooking -> [DRB.Booking] -> Flow Bool
tellRunSeatLeft moc booking mbRide runId joining = do
  merchant <- CQM.findById moc.merchantId >>= fromMaybeM (MerchantNotFound moc.merchantId.getId)
  others <- filter ((/= booking.id) . (.id)) <$> Seats.fellowSeats booking
  let lastSeat = null others && null joining
  emptyStops <- if lastSeat then pure [] else Seats.stopsOnlyOf booking joining
  cancelRes <- DCancel.cancel booking mbRide (leaveRequest lastSeat) SBCR.ByUser
  void . withShortRetry $ CallBPP.cancelV2 merchant.id cancelRes.bppUrl =<< ACLCancel.buildSeatLeftReqV2 cancelRes emptyStops
  -- the driver platform took them off its run: they go here too, so both list the same stops
  Seats.removeStops booking emptyStops
  unless (null emptyStops) $ tellRunChanged others
  if lastSeat
    then logInfo $ "corporate shuttle: seat " <> booking.id.getId <> " was the last on run " <> runId.getId <> ": the run is cancelled on the driver platform"
    else -- the cancel took the run's cancellation lock (the seats share the run's transaction) and no on_cancel follows to
    -- release it: released here, or the next seat to leave the run within 30 s is refused
      SharedCancel.releaseCancellationLock booking.transactionId
  pure lastSeat
  where
    leaveRequest lastSeat =
      DCancel.CancelReq
        { reasonCode = CancellationReasonCode (if lastSeat then "OTHER" else seatLeftCancellationReason),
          reasonStage = SCR.OnConfirm,
          additionalInfo = Just (if lastSeat then "corporate shuttle: the last rider left the run" else "corporate shuttle: a rider left the run"),
          reallocate = Just False,
          blockOnCancellationRate = Nothing,
          abortPaytmEdc = Nothing
        }

-- | The run's stops changed under the seats still on it (one taken off with its only rider, one added for a rider
-- joining there): each rider is told their trip was updated, as of any change to a ride's stops, so their app reads the
-- booking again; its stops version (Domain.Types.Booking.API.bookingStopsVersion) tells the app's status poll the same.
-- One rider's push failing does not stop the others'.
tellRunChanged :: [DRB.Booking] -> Flow ()
tellRunChanged seats = forM_ seats $ \seat ->
  withTryCatch "corporateShuttle:runChanged" (QRide.findActiveByRBId seat.id >>= \mbRide -> Notify.notifyOnTripUpdate seat mbRide Nothing) >>= \case
    Left err -> logError $ "corporate shuttle: seat " <> seat.id.getId <> " was not told its run changed: " <> show err
    Right () -> pure ()

-- | The seats of these riders the driver platform holds, each with its ride.
seatsOnRuns :: Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> [Id DP.Person] -> Flow [(DRB.Booking, Maybe DRide.Ride)]
seatsOnRuns _ _ _ [] = pure []
seatsOnRuns cityId date session personIds = do
  rows <- sessionRows cityId date session
  forM [seat.booking | row <- rows, row.trip.personId `elem` personIds, Just seat <- [row.seat], isJust seat.booking.bppBookingId, not (Seats.seatEnded seat.booking.status)] $ \booking ->
    (booking,) <$> QRide.findActiveByRBId booking.id

-- | Ops took riders off their trips or moved them, and everyone's trip (tripIds) is written: the driver platform is told
-- of every one of these seats (as they were before) that ended, as when a rider cancels. One after another, as a run's seats share its cancellation lock. A run already under
-- way is not cancelled for its last seat: the driver ends it. A failure is only logged: the seats have ended here.
tellRunsSeatsLeft :: DMOC.MerchantOperatingCity -> [(DRB.Booking, Maybe DRide.Ride)] -> [Id DShuttleTrip.ShuttleTrip] -> Flow ()
tellRunsSeatsLeft _ [] _ = pure ()
tellRunsSeatsLeft moc before tripIds = do
  timeDiff <- SShuttleConfig.cityTimeDiff moc.id
  rows <- searchesByIds (map cast (nubOrd tripIds)) >>= loadRows timeDiff . catMaybes
  let seatsNow = [seat.booking | row <- rows, Just seat <- [row.seat], not (Seats.seatEnded seat.booking.status)]
  forM_ before $ \(booking, mbRide) ->
    withTryCatch "corporateShuttle:seatLeft" (tellIfLeft seatsNow booking mbRide) >>= \case
      Left err -> logError $ "corporate shuttle: the driver platform was not told seat " <> booking.id.getId <> " left its run: " <> show err
      Right () -> pure ()
  where
    tellIfLeft seatsNow booking mbRide = do
      ended <- maybe False (Seats.seatEnded . (.status)) <$> QRB.findById booking.id
      whenJust booking.bppBookingId $ \runId -> when ended $ do
        lastSeat <- null <$> Seats.fellowSeats booking
        underWay <- maybe (pure False) (fmap (any ((`elem` [DRide.INPROGRESS, DRide.COMPLETED]) . (.status) . fst)) . Seats.ridesOnRun . (.bppRideId)) mbRide
        unless (lastSeat && underWay) . void $ tellRunSeatLeft moc booking mbRide runId (filter ((== Seats.runKey booking) . Seats.runKey) seatsNow)

-- | The runs of these trips on the date go: each run the driver platform holds a seat of is cancelled through the Beckn
-- cancel of one of its seats, as a rider cancels a ride; the driver platform cancels the run for everyone on it and its
-- on_cancel cancels every seat here. The cancel says the run is replaced ('runReplacedCancellationReason'): the seats
-- end without a cancel push, and the seats written after name them as superseded, which the rider's app follows.
-- Throws when a run could not be cancelled, so the caller does not go on as if the runs were gone.
dropSessionRuns :: DMOC.MerchantOperatingCity -> Day -> [Text] -> Flow ()
dropSessionRuns _ _ [] = pure ()
dropSessionRuns moc date tripIds = do
  merchant <- CQM.findById moc.merchantId >>= fromMaybeM (MerchantNotFound moc.merchantId.getId)
  timeDiff <- SShuttleConfig.cityTimeDiff moc.id
  let (from, to) = (fst (sessionWindow timeDiff date DShuttleTrip.MORNING), snd (sessionWindow timeDiff date DShuttleTrip.EVENING))
  rows <- QSR.findAllSharedRouteByCityInWindow moc.id from to >>= currentSearches from to >>= loadRows timeDiff
  let held = [seat.booking | row <- rows, maybe False (`elem` tripIds) row.trip.tripId, Just seat <- [row.seat], isJust seat.booking.bppBookingId, not (Seats.seatEnded seat.booking.status)]
      runs = Map.elems (Map.fromListWith (<>) [(Seats.runKey booking, [booking]) | booking <- held])
  results <- forM runs $ \seats ->
    withTryCatch "corporateShuttle:dropRun" $ do
      case seats of
        lead : _ -> do
          mbRide <- QRide.findActiveByRBId lead.id
          cancelRes <- DCancel.cancel lead mbRide dropRequest SBCR.ByUser
          -- the driver platform's on_cancel of the run cancels every seat of it here (Domain.Action.Beckn.OnCancel)
          void . withShortRetry $ CallBPP.cancelV2 merchant.id cancelRes.bppUrl =<< ACLCancel.buildCancelReqV2 cancelRes (Just False)
          -- the rider's next seat has the same transaction: its lock is released, or taking them off the new run within 30 s
          -- is refused and the driver platform keeps their seat
          SharedCancel.releaseCancellationLock lead.transactionId
        [] -> pure ()
  let failures = lefts results
  logInfo $ "corporate shuttle " <> show date <> ": " <> show (length runs - length failures) <> " runs dropped of " <> show (length tripIds) <> " trips"
  unless (null failures) $ throwError (InternalError $ "runs not dropped on the driver platform: " <> show failures)
  where
    dropRequest =
      DCancel.CancelReq
        { -- the run is replaced: its seats end without a cancel push (Domain.Action.Beckn.Common.cancellationTransaction),
          -- for the seats written next, which name them as superseded ('newSeat')
          reasonCode = CancellationReasonCode runReplacedCancellationReason,
          reasonStage = SCR.OnConfirm,
          additionalInfo = Just "corporate shuttle: the run was dropped by ops to be sent again",
          reallocate = Just False,
          blockOnCancellationRate = Nothing,
          abortPaytmEdc = Nothing
        }
