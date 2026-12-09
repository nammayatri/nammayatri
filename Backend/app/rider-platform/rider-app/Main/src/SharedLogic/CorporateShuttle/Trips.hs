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
--   * the plan it was confirmed on: MANUAL by its trip id, else the session's chosen plan ('chosenPlanKey')
--   * the driver platform's ride carrying them: the seat's ride
--
-- The runs on the driver platform are made through the Beckn flow of any static-offer ride: a seat's init carries the
-- run (tag group SHARED_RUN_INFO, 'Domain.Types.SharedRoute.SharedRunSpec'), the first seat's init makes the run and
-- the later seats bind to it; the run's stops are kept once here under the run's key for the riders' booking status.
module SharedLogic.CorporateShuttle.Trips
  ( findByPersonIdAndServiceDateAndSession,
    findAllByMerchantOperatingCityIdAndServiceDateAndSession,
    create,
    updateByPrimaryKey,
    SentRuns (..),
    sendConfirmedTrips,
    sendManualTrips,
    dropSessionRuns,
    chosenPlanKey,
    manualPlan,
  )
where

import qualified Beckn.ACL.Cancel as ACLCancel
import qualified Beckn.ACL.Init as ACLInit
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Either (lefts)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import qualified Data.Text as T
import Data.Time (Day)
import qualified Domain.Action.UI.Cancel as DCancel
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
import Domain.Types.SharedRoute (SharedRunSpec (..), SharedRunStop (..), sharedRunKey)
import qualified Domain.Types.ShuttleTrip as DShuttleTrip
import qualified Domain.Types.Trip as Trip
import qualified Domain.Types.VehicleVariant as DV
import qualified Domain.Utils as DU
import Environment
import Kernel.Beam.Functions (updateOneWithKV)
import Kernel.External.Encryption (decrypt)
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Common
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import qualified Sequelize as Se
import qualified SharedLogic.CallBPP as CallBPP
import qualified SharedLogic.Confirm as SConfirm
import qualified SharedLogic.LocationMapping as SLM
import qualified SharedLogic.Settlement as Settlement
import qualified SharedLogic.SharedCabPass as SharedCabPass
import qualified SharedLogic.SharedCabPassRules as Rules
import qualified SharedLogic.SharedRoute.Seats as Seats
import qualified SharedLogic.Type as SLT
import qualified Storage.Beam.SearchRequest as BeamSR
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.ValueAddNP as CQVAN
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.BookingPartiesLink as QBPL
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.LocationMapping as QLM
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Quote as QQuote
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.SearchRequest as QSR
import Tools.Error

-- Reads -----------------------------------------------------------------------------------------------------------------

findByPersonIdAndServiceDateAndSession :: Id DP.Person -> Day -> DShuttleTrip.ShuttleSession -> Flow (Maybe DShuttleTrip.ShuttleTrip)
findByPersonIdAndServiceDateAndSession personId serviceDate session = do
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  timeDiff <- SharedCabPass.cityTimeDiff person.merchantOperatingCityId
  let (from, to) = sessionWindow timeDiff serviceDate session
  rows <- QSR.findAllSharedRouteByRiderIdInWindow personId from to >>= loadRows timeDiff
  -- one trip per employee, date and session; were there two, the one written last
  pure (listToMaybe (map (.trip) (sortOn (Down . (.trip.updatedAt)) rows)))

findAllByMerchantOperatingCityIdAndServiceDateAndSession :: Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Flow [DShuttleTrip.ShuttleTrip]
findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId serviceDate session = map (.trip) <$> sessionRows cityId serviceDate session

sessionRows :: Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Flow [TripRow]
sessionRows cityId serviceDate session = do
  timeDiff <- SharedCabPass.cityTimeDiff cityId
  let (from, to) = sessionWindow timeDiff serviceDate session
  QSR.findAllSharedRouteByCityInWindow cityId from to >>= loadRows timeDiff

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

loadRows :: Seconds -> [DSR.SearchRequest] -> Flow [TripRow]
loadRows timeDiff searches = do
  -- each search's seat and ride are read at the same time (16 at once): one after another a session's riders took longer
  -- than a dashboard request may run
  let seatOf sr = do
        mbSeat <- currentSeat sr
        mbRide <- case mbSeat of
          Nothing -> pure Nothing
          Just seat -> listToMaybe . sortOn (Down . (.createdAt)) . filter ((/= DRide.CANCELLED) . (.status)) <$> QRide.findAllByRBId seat.booking.id
        pure (sr, mbSeat, mbRide)
  seats <- concat <$> mapM (DU.mapConcurrently seatOf) (chunksOf16 searches)
  unless (length seats == length searches) $ throwError (InternalError "corporate shuttle: some trips' seats could not be read")
  -- the session's chosen plan, once per date and session among the confirmed trips
  let whens = nubOrd [(sr.merchantOperatingCityId, day, session) | (sr, Just seat, _) <- seats, not (Seats.seatEnded seat.booking.status), seat.booking.status /= DRB.NEW, let (day, session) = dayAndSession timeDiff sr.startTime]
  plans <- fmap (Map.fromList . catMaybes) . forM whens $ \(cityId, day, session) -> fmap ((day, session),) <$> Redis.safeGet (chosenPlanKey cityId day session)
  pure [TripRow {trip = toTrip timeDiff plans sr mbSeat mbRide, search = sr, seat = mbSeat} | (sr, mbSeat, mbRide) <- seats]

toTrip :: Seconds -> Map.Map (Day, DShuttleTrip.ShuttleSession) Text -> DSR.SearchRequest -> Maybe Seat -> Maybe DRide.Ride -> DShuttleTrip.ShuttleTrip
toTrip timeDiff plans sr mbSeat mbRide =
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
      chosenPlan = chosenPlan,
      bppRideId = (.bppRideId.getId) <$> mbRide,
      merchantId = sr.merchantId,
      merchantOperatingCityId = sr.merchantOperatingCityId,
      createdAt = sr.createdAt,
      updatedAt = maybe sr.createdAt (.booking.updatedAt) mbSeat
    }
  where
    (day, session) = dayAndSession timeDiff sr.startTime
    status = maybe DShuttleTrip.SCHEDULED (statusOf . (.booking.status)) mbSeat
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
      | status == DShuttleTrip.CONFIRMED = Map.lookup (day, session) plans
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

-- | The plan a session is confirmed on (FR or DR), kept by the planner while the session lives.
chosenPlanKey :: Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Text
chosenPlanKey cityId date session = "CorporateShuttle:Chosen:" <> cityId.getId <> ":" <> show date <> ":" <> show session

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
    atMinute minutes = Rules.departureAt timeDiff day (minutes * 60)

sessionMinutes :: DShuttleTrip.ShuttleSession -> (Int, Int)
sessionMinutes = \case
  DShuttleTrip.MORNING -> (0, 720)
  DShuttleTrip.EVENING -> (720, 1440)

dayAndSession :: Seconds -> UTCTime -> (Day, DShuttleTrip.ShuttleSession)
dayAndSession timeDiff t = (day, if localMinutes timeDiff day t < 720 then DShuttleTrip.MORNING else DShuttleTrip.EVENING)
  where
    day = Rules.localDay timeDiff t

-- | Minutes after local midnight of the day (past 1440 when the time is the next day).
localMinutes :: Seconds -> Day -> UTCTime -> Int
localMinutes timeDiff day t = round (realToFrac (diffUTCTime t (Rules.localMidnightUtc timeDiff day)) / 60 :: Double)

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
-- the next day). With no times: at the session's start, for no time.
seatTimes :: Seconds -> DShuttleTrip.ShuttleTrip -> (UTCTime, Maybe Seconds)
seatTimes timeDiff trip = case boardAt of
  Nothing -> (clockAt (fst (sessionMinutes trip.session)), Nothing)
  Just board -> (clockAt board, (\alight -> Seconds (60 * ((if alight < board then alight + 1440 else alight) - board))) <$> alightAt)
  where
    clockAt minutes = Rules.departureAt timeDiff trip.serviceDate (minutes * 60)
    stopAt = trip.stopTime >>= hhmmMinutes
    officeAt = trip.officeTime >>= hhmmMinutes
    (boardAt, alightAt) = case trip.session of
      DShuttleTrip.MORNING -> (stopAt, officeAt)
      DShuttleTrip.EVENING -> (officeAt, stopAt)

-- | The search's start time: the trip's slot on its date, in its session's half of the day; the session's start when
-- the trip has no slot (or a slot outside its session, which the session rule could not read back).
slotTime :: Seconds -> DShuttleTrip.ShuttleTrip -> UTCTime
slotTime timeDiff trip = Rules.departureAt timeDiff trip.serviceDate (minutes * 60)
  where
    (from, to) = sessionMinutes trip.session
    minutes = case trip.timeSlot >>= hhmmMinutes of
      Just slot | isJust trip.routeId && slot >= from && slot < to -> slot
      _ -> from

-- Writes ----------------------------------------------------------------------------------------------------------------

data Ctx = Ctx
  { timeDiff :: Seconds,
    moc :: DMOC.MerchantOperatingCity,
    merchant :: DM.Merchant
  }

tripContext :: DShuttleTrip.ShuttleTrip -> Flow Ctx
tripContext trip = do
  timeDiff <- SharedCabPass.cityTimeDiff trip.merchantOperatingCityId
  moc <- CQMOC.findById trip.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound trip.merchantOperatingCityId.getId)
  merchant <- CQM.findById trip.merchantId >>= fromMaybeM (MerchantNotFound trip.merchantId.getId)
  pure Ctx {..}

-- | A new trip: its search with its pickup and drop, and its quote and booking.
create :: DShuttleTrip.ShuttleTrip -> Flow ()
create trip = do
  ctx <- tripContext trip
  now <- getCurrentTime
  let (pickupPoint, dropPoint) = tripEnds trip
  pickup <- newLocation trip now pickupPoint
  dropOff <- newLocation trip now dropPoint
  let sr = searchRequestOf ctx trip pickup dropOff
  QSR.createDSReq sr
  newSeat ctx trip sr

-- | The trip as it is now: its search's route, codes, slot and locations, and its seat, which is replaced when the
-- driver platform already holds it on another run (or no longer in the plan).
updateByPrimaryKey :: DShuttleTrip.ShuttleTrip -> Flow ()
updateByPrimaryKey trip =
  QSR.findById (cast trip.id) >>= \case
    Nothing -> logError $ "corporate shuttle: no search request for trip " <> trip.id.getId <> "; not updated"
    Just sr -> do
      ctx <- tripContext trip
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
  Nothing -> newSeat ctx trip sr
  Just Seat {quote, booking}
    | booking.status == DRB.COMPLETED -> logInfo $ "corporate shuttle: trip " <> trip.id.getId <> " rode already; not changed"
    | Seats.seatEnded booking.status -> unless (trip.status == DShuttleTrip.CANCELLED) $ newSeat ctx trip sr
    | isJust booking.bppBookingId && (Seats.runKey booking /= key || trip.status /= DShuttleTrip.CONFIRMED) -> do
      Seats.leaveRun booking
      unless (trip.status == DShuttleTrip.CANCELLED) $ newSeat ctx trip sr
    | otherwise -> do
      now <- getCurrentTime
      when (quote.itemId /= item || bppQuoteIdOf quote /= key || quote.validTill /= validTill) $
        QQuote.updateByPrimaryKey quote {DQuote.itemId = item, DQuote.quoteDetails = seatQuoteDetails key, DQuote.validTill = validTill, DQuote.updatedAt = now}
      when (booking.fulfillmentId /= Just key || booking.bppEstimateId /= item || booking.startTime /= boardAt || booking.estimatedDuration /= duration) $
        QRB.updateRunSeat booking.id key item boardAt duration booking.estimatedFare
      if trip.status == DShuttleTrip.CANCELLED
        then Seats.leaveRun booking
        else when (statusOf booking.status /= trip.status) $ QRB.updateStatus booking.riderId booking.id (bookingStatusOf trip.status)
  where
    key = runKeyOf trip
    item = fromMaybe "" trip.tripId
    (boardAt, duration) = seatTimes ctx.timeDiff trip
    validTill = snd (sessionWindow ctx.timeDiff trip.serviceDate trip.session)

bookingStatusOf :: DShuttleTrip.ShuttleTripStatus -> DRB.BookingStatus
bookingStatusOf = \case
  DShuttleTrip.SCHEDULED -> DRB.NEW
  DShuttleTrip.CONFIRMED -> DRB.CONFIRMED
  DShuttleTrip.CANCELLED -> DRB.CANCELLED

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

-- | The vehicle a corporate shuttle seat is sold as: the fare product the driver platform makes the run with.
seatServiceTier :: DVST.ServiceTierType
seatServiceTier = DVST.SEDAN

-- | The trip's quote and booking, built as a confirm builds them from a search and a quote (SharedLogic.Confirm), the
-- booking in the trip's status: NEW until the session's plan is confirmed. The seat rides at no fare.
newSeat :: Ctx -> DShuttleTrip.ShuttleTrip -> DSR.SearchRequest -> Flow ()
newSeat Ctx {..} trip sr = do
  now <- getCurrentTime
  quoteId <- generateGUID
  let key = runKeyOf trip
      fare = mkPrice Nothing 0
      validTill = snd (sessionWindow timeDiff trip.serviceDate trip.session)
      quote =
        DQuote.Quote
          { id = quoteId,
            requestId = sr.id,
            itemId = fromMaybe "" trip.tripId,
            quoteDetails = seatQuoteDetails key,
            estimatedFare = fare,
            estimatedTotalFare = fare,
            discount = Nothing,
            providerId = merchant.driverOfferMerchantId,
            providerUrl = merchant.driverOfferBaseUrl {baseUrlPath = baseUrlPath merchant.driverOfferBaseUrl <> "/beckn/" <> T.unpack merchant.driverOfferMerchantId},
            vehicleServiceTierType = seatServiceTier,
            tripCategory = Just (Trip.SharedRoute Trip.OnDemandStaticOffer),
            billingCategory = SLT.PERSONAL,
            distanceUnit = Meter,
            isSafetyPlus = False,
            validTill = validTill,
            createdAt = now,
            updatedAt = now,
            merchantId = trip.merchantId,
            merchantOperatingCityId = trip.merchantOperatingCityId,
            quoteBreakupList = [],
            area = Nothing,
            backendAppVersion = Nothing,
            backendConfigVersion = Nothing,
            bookingDeposit = Nothing,
            clientBundleVersion = Nothing,
            clientConfigVersion = Nothing,
            clientDevice = Nothing,
            clientSdkVersion = Nothing,
            driverCancellationNotAllowed = Nothing,
            estimatedPickupDuration = Nothing,
            fareSettlementType = Nothing,
            fixedPriceIncludedCharges = Nothing,
            isAirConditioned = Nothing,
            isBlockedRoute = Nothing,
            isCustomerPrefferedSearchRoute = Nothing,
            luggageFitEnabled = Nothing,
            navigationInstruction = Nothing,
            riderTaxRates = Nothing,
            selectedOfferDiscountAmount = Nothing,
            selectedOfferId = Nothing,
            serviceTierName = Nothing,
            serviceTierShortDesc = Nothing,
            specialLocationName = Nothing,
            specialLocationSupportNumber = Nothing,
            specialLocationTag = Nothing,
            tollChargesInfo = Nothing,
            vehicleIconUrl = Nothing,
            vehicleServiceTierAirConditioned = Nothing,
            vehicleServiceTierLuggageCapacity = Nothing,
            vehicleServiceTierSeatingCapacity = Nothing
          }
  exophone <- SConfirm.findRandomExophone trip.merchantOperatingCityId
  dropOff <- sr.toLocation & fromMaybeM (InternalError $ "corporate shuttle: search " <> sr.id.getId <> " has no drop")
  (built, parties) <- SConfirm.buildBooking merchant trip.personId sr key quote sr.fromLocation (Just dropOff) exophone now Nothing Nothing Nothing True Nothing [] Nothing Nothing False Nothing Nothing Nothing
  let (boardAt, duration) = seatTimes timeDiff trip
      booking = built {DRB.startTime = boardAt, DRB.estimatedDuration = duration, DRB.status = bookingStatusOf trip.status}
  -- the quote is written only once its booking can be: a write that fails before (no exophone, no drop) must not leave a
  -- quote without a booking, which every later read of the seat goes through
  QQuote.createQuote' quote
  QRB.createBooking booking
  QBPL.createMany parties

searchRequestOf :: Ctx -> DShuttleTrip.ShuttleTrip -> DL.Location -> DL.Location -> DSR.SearchRequest
searchRequestOf Ctx {timeDiff} trip pickup dropOff =
  DSR.SearchRequest
    { id = cast trip.id,
      riderId = trip.personId,
      merchantId = trip.merchantId,
      merchantOperatingCityId = trip.merchantOperatingCityId,
      createdAt = trip.createdAt,
      startTime = slotTime timeDiff trip,
      validTill = snd (sessionWindow timeDiff trip.serviceDate trip.session),
      fromLocation = pickup,
      toLocation = Just dropOff,
      stops = [],
      hasStops = Just False,
      routeCode = trip.routeId,
      originStopCode = originStopCode,
      destinationStopCode = destinationStopCode,
      -- the seat's booking carries a distance: as the crow flies between its ends (0 while it has no leg)
      distance = Just (mkDistanceWithDefault (Just Meter) Nothing (distanceBetweenInMeters (LatLong pickup.lat pickup.lon) (LatLong dropOff.lat dropOff.lon))),
      distanceUnit = Meter,
      riderPreferredOption = DRPO.SharedRoute,
      availablePaymentMethods = [],
      configInExperimentVersions = [],
      busLocationData = [],
      hasMultimodalSearch = Just False,
      allJourneysLoaded = Nothing,
      autoAssignEnabled = Nothing,
      autoAssignEnabledV2 = Nothing,
      backendAppVersion = Nothing,
      backendConfigVersion = Nothing,
      betterPointRideDistanceSaved = Nothing,
      betterPointWalkFromDrop = Nothing,
      betterPointWalkToPickup = Nothing,
      clientBundleVersion = Nothing,
      clientConfigVersion = Nothing,
      clientDevice = Nothing,
      clientId = Nothing,
      clientReactNativeVersion = Nothing,
      clientSdkVersion = Nothing,
      cloudType = Nothing,
      customerExtraFee = Nothing,
      device = Nothing,
      disabilityTag = Nothing,
      discoveredDropSpecialLocationId = Nothing,
      discoveredSpecialLocationId = Nothing,
      driverIdentifier = Nothing,
      estimatedRideDuration = Nothing,
      estimatedRideStaticDuration = Nothing,
      fromSpecialLocationId = Nothing,
      hasBetterPointSuggestion = Nothing,
      initiatedBy = Nothing,
      isAdvanceBookingEnabled = Nothing,
      isDashboardRequest = Nothing,
      isMeterRideSearch = Nothing,
      isMultimodalSearch = Nothing,
      isPetRide = Nothing,
      isSilentReallocationEnabled = Nothing,
      isWhatsappRequest = Nothing,
      language = Nothing,
      maxDistance = Nothing,
      multimodalSearchRequestId = Nothing,
      negativeFareAdjustment = Nothing,
      numberOfCabinBags = Nothing,
      numberOfCheckInBags = Nothing,
      numberOfPassengers = Nothing,
      offersFraudCheckFailureReason = Nothing,
      onSearchFailed = Nothing,
      parentSearchRequestId = Nothing,
      placeNameSource = Nothing,
      recentLocationId = Nothing,
      rescheduledFromBookingId = Nothing,
      returnTime = Nothing,
      roundTrip = Nothing,
      routeCacheUsed = Nothing,
      searchMode = Nothing,
      selectedPaymentInstrument = Nothing,
      selectedPaymentMethodId = Nothing,
      silentReallocationWindowSeconds = Nothing,
      syncSearch = Nothing,
      toSpecialLocationId = Nothing,
      totalRidesCount = Nothing,
      vehicleCategory = Nothing
    }
  where
    (originStopCode, destinationStopCode) = tripStopCodes trip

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
      res <- sendRuns cityId date session Map.empty rows
      logInfo $ "corporate shuttle " <> show date <> " " <> show session <> ": " <> show (length rows) <> " trips sent, " <> show res.created <> " runs created, " <> show res.existing <> " already there"
      unless (null res.failures) $ logError $ "corporate shuttle " <> show date <> " " <> show session <> ": runs not made: " <> show res.failures
      pure (null res.failures)

-- | Manual mode (control centre): the session's manual trips sent as runs, each handed to the driver ops named (by mobile
-- number) instead of being searched for.
sendManualTrips :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> [(Text, Text)] -> Flow SentRuns
sendManualTrips moc date session drivers = do
  let driverOf = Map.fromList drivers
  rows <- filter (\row -> row.trip.status == DShuttleTrip.CONFIRMED && maybe False (`Map.member` driverOf) row.trip.tripId) <$> sessionRows moc.id date session
  res <- sendRuns moc.id date session driverOf rows
  logInfo $ "corporate shuttle " <> show date <> " " <> show session <> " (manual): " <> show (length rows) <> " trips sent, " <> show res.created <> " runs created, " <> show res.existing <> " already there, failures " <> show res.failures
  pure res

sendRuns :: Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Map.Map Text Text -> [TripRow] -> Flow SentRuns
sendRuns cityId date session driverOf rows = do
  moc <- CQMOC.findById cityId >>= fromMaybeM (MerchantOperatingCityNotFound cityId.getId)
  merchant <- CQM.findById moc.merchantId >>= fromMaybeM (MerchantNotFound moc.merchantId.getId)
  timeDiff <- SharedCabPass.cityTimeDiff cityId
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
      saveRunStops moc key spec
      forM_ [b | b <- seats, isNothing b.bppBookingId] $ \booking -> sendSeatInit moc merchant booking spec
      pure (all (isNothing . (.bppBookingId)) seats)

-- | A trip of the session as a run: its riders' stops in the order the shuttle reaches them and the office (last in the
-- morning, first in the evening). Nothing without an office or a stop. A driver mobile number hands it to that driver.
runSpecOf :: Seconds -> Day -> DShuttleTrip.ShuttleSession -> Text -> Text -> Maybe Text -> [DShuttleTrip.ShuttleTrip] -> Maybe SharedRunSpec
runSpecOf timeDiff date session routeCode tripId driverMobileNumber riders = do
  firstRider <- listToMaybe riders
  office <- officeStop firstRider
  let stops = nubOrdOn (.code) (sortOn reached (mapMaybe riderStop riders))
      ordered = case session of
        DShuttleTrip.MORNING -> stops <> [office]
        DShuttleTrip.EVENING -> office : stops
  guard (not (null stops))
  pure SharedRunSpec {routeCode, tripId, serviceDate = date, stops = map placed ordered, driverMobileNumber, driverMobileCountryCode = Nothing}
  where
    officeStop trip = do
      lat <- trip.officeLat
      lon <- trip.officeLon
      minutes <- trip.officeTime >>= hhmmMinutes
      pure PlannedStop {code = fromMaybe "OFFICE" trip.officeStopCode, name = trip.officeName, lat, lon, minutes}
    -- an evening time earlier on the clock than noon is past midnight
    reached stop = case session of
      DShuttleTrip.MORNING -> stop.minutes
      DShuttleTrip.EVENING -> if stop.minutes < 720 then stop.minutes + 1440 else stop.minutes
    placed stop = SharedRunStop {code = stop.code, name = stop.name, lat = stop.lat, lon = stop.lon, time = Rules.departureAt timeDiff date (reached stop * 60)}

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

-- | The run's stops, kept once under the run's key for its seats' booking status (Domain.Types.Booking.SharedRouteDetails):
-- location rows with the stop's code in the extras, mapped at orders 1..n. Left as they are when they say these stops.
saveRunStops :: DMOC.MerchantOperatingCity -> Text -> SharedRunSpec -> Flow ()
saveRunStops moc key spec = do
  current <- QLM.getLatestStopsByEntityId' key
  currentStops <- catMaybes <$> forM current (QL.findById . (.locationId))
  let same = length currentStops == length spec.stops && and (zipWith sameStop currentStops spec.stops)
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
  dropOff <- Seats.seatDrop booking & fromMaybeM (InternalError $ "corporate shuttle: seat " <> booking.id.getId <> " has no drop")
  isValueAddNP <- CQVAN.isValueAddNP booking.providerId
  riderPhone <- if isValueAddNP then mapM decrypt person.mobileNumber else pure (Just ("0" <> booking.primaryExophone))
  paymentChargeDetails <- Settlement.resolvePaymentChargeDetails moc.id Nothing
  let res =
        SConfirm.DConfirmRes
          { providerId = booking.providerId,
            providerUrl = booking.providerUrl,
            itemId = booking.bppEstimateId,
            fromLoc = booking.fromLocation,
            toLoc = Just dropOff,
            stops = [],
            vehicleVariant = DV.castServiceTierToVariant booking.vehicleServiceTierType,
            bppQuoteId = Seats.runKey booking,
            booking,
            riderPhone,
            riderName = person.firstName,
            searchRequestId = Id booking.transactionId,
            merchant,
            city = moc.city,
            maxEstimatedDistance = Nothing,
            paymentMethodInfo = Nothing,
            isStripe = False,
            paymentInstrument = Nothing,
            confirmResDetails = Nothing,
            isAdvanceBookingEnabled = Nothing,
            isInsured = Just booking.isInsured,
            insuredAmount = booking.driverInsuredAmount,
            paymentMode = booking.paymentMode,
            riderGender = Just (show person.gender),
            bookingOfferEntity = Nothing,
            fixedPriceRedemptionMethod = Nothing,
            paymentChargeDetails,
            bookingFeePending = False,
            numberOfPassengers = Nothing,
            numberOfCheckInBags = Nothing,
            numberOfCabinBags = Nothing,
            sharedRun = Just spec
          }
  initReq <- ACLInit.buildInitReqV2 res
  void . withShortRetry $ CallBPP.initV2 res.providerUrl initReq merchant.id

-- | The runs of these trips on the date go: each run the driver platform holds a seat of is cancelled through the Beckn
-- cancel of one of its seats, as a rider cancels a ride (the driver platform cancels the run for everyone on it), and
-- every seat of it leaves the run here. Throws when a run could not be cancelled, so the caller does not go on as if
-- the runs were gone.
dropSessionRuns :: DMOC.MerchantOperatingCity -> Day -> [Text] -> Flow ()
dropSessionRuns _ _ [] = pure ()
dropSessionRuns moc date tripIds = do
  merchant <- CQM.findById moc.merchantId >>= fromMaybeM (MerchantNotFound moc.merchantId.getId)
  timeDiff <- SharedCabPass.cityTimeDiff moc.id
  rows <- QSR.findAllSharedRouteByCityInWindow moc.id (fst (sessionWindow timeDiff date DShuttleTrip.MORNING)) (snd (sessionWindow timeDiff date DShuttleTrip.EVENING)) >>= loadRows timeDiff
  let held = [seat.booking | row <- rows, maybe False (`elem` tripIds) row.trip.tripId, Just seat <- [row.seat], isJust seat.booking.bppBookingId, not (Seats.seatEnded seat.booking.status)]
      runs = Map.elems (Map.fromListWith (<>) [(Seats.runKey booking, [booking]) | booking <- held])
  results <- forM runs $ \seats ->
    withTryCatch "corporateShuttle:dropRun" $ do
      case seats of
        lead : _ -> do
          mbRide <- QRide.findActiveByRBId lead.id
          cancelRes <- DCancel.cancel lead mbRide dropRequest SBCR.ByUser
          void . withShortRetry $ CallBPP.cancelV2 merchant.id cancelRes.bppUrl =<< ACLCancel.buildCancelReqV2 cancelRes (Just False)
        [] -> pure ()
      forM_ seats Seats.leaveRun
  let failures = lefts results
  logInfo $ "corporate shuttle " <> show date <> ": " <> show (length runs - length failures) <> " runs dropped of " <> show (length tripIds) <> " trips"
  unless (null failures) $ throwError (InternalError $ "runs not dropped on the driver platform: " <> show failures)
  where
    dropRequest =
      DCancel.CancelReq
        { reasonCode = CancellationReasonCode "OTHER",
          reasonStage = SCR.OnConfirm,
          additionalInfo = Just "corporate shuttle: the run was dropped by ops",
          reallocate = Just False,
          blockOnCancellationRate = Nothing,
          abortPaytmEdc = Nothing
        }
