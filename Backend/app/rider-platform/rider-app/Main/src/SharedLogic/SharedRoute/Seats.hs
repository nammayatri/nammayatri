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
    isOnDemandSeat,
    runKey,
    runBookingId,
    seatEnded,
    seatsOfRun,
    activeSeats,
    fellowSeats,
    seatWaiting,
    seatsAtFirstStop,
    removeStops,
    stopsOnlyOf,
    stopReached,
    seatsBoardingAt,
    seatRide,
    ridesOnRun,
    onBoard,
    runStops,
    saveRunStops,
    pointAddress,
    runStopOfOrder,
    firstStopReached,
    firstStopLeft,
    stopCodeOf,
    seatPickup,
    seatDrop,
    seatBoardsAt,
    seatAlightsAt,
    boardSeat,
    dropSeat,
    cancelSeat,
    cancelSeatAs,
    noShowReason,
    noShowSeat,
    supersedeSeat,
    rescheduleSeat,
    forSeatsOn,
    Concern (..),
    audience,
    deliver,
    cancelWaitingSeats,
    cancelFellowSeats,
    notifySeatArrival,
    safely,
  )
where

import qualified BecknV2.OnDemand.Settlement as Settlement
import qualified Domain.Action.Beckn.Common as Common
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingCancellationReason as DBCR
import qualified Domain.Types.BookingStatus as DBS
import Domain.Types.Extra.CancellationReason (CancellationReasonCode (..), getCancellationReasonCode)
import qualified Domain.Types.Location as DL
import qualified Domain.Types.LocationAddress as DLA
import qualified Domain.Types.LocationMapping as DLM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import qualified Domain.Types.SharedRoute as SharedRoute
import qualified Domain.Types.StopInformation as DSI
import qualified Domain.Types.Trip as Trip
import Environment
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified SharedLogic.LocationMapping as SLM
import qualified SharedLogic.RiderPayment.BeforeConfirm as BeforeConfirm
import SharedLogic.SharedRoute.Passengers (isOnDemandSeat, matchesStop, ridesOnRun, sameStop, seatDrop, seatEnded, seatPickup, stopCodeOf)
import qualified Storage.CachedQueries.Person.PersonFlowStatus as QPFS
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.BookingCancellationReason as QBCR
import qualified Storage.Queries.BookingPartiesLink as QBPL
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.LocationMapping as QLM
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.StopInformation as QSI
import Tools.Error

-- | A booking that is a seat on a shared-route run.
isSeat :: DRB.Booking -> Bool
isSeat booking = Trip.hasSharedRouteTrip booking.tripCategory

-- | The run the seat is on: 'Domain.Types.SharedRoute.sharedRunKey' of its route, trip and date. It is the BPP's quote
-- for the run, so the seat's fulfillment id from its booking on (and its BPP booking id once the BPP has acknowledged it);
-- the seat's item (bppEstimateId) is the trip. The run's stops are mapped under it.
runKey :: DRB.Booking -> Text
runKey seat = fromMaybe seat.bppEstimateId seat.fulfillmentId

-- | The run as the BPP booking the seats name: the acknowledged BPP booking id (the driver platform's own, learnt from
-- on_init; a run dropped and made again gets a new one), else the run key, under which nothing is booked yet.
runBookingId :: DRB.Booking -> Id DRB.BPPBooking
runBookingId seat = fromMaybe (Id (runKey seat)) seat.bppBookingId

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

-- | The seats whose stops stay on the run: all but the ones that left it. A no-show's stay, the driver being told of no
-- change for them.
seatsHoldingStops :: Id DRB.BPPBooking -> Flow [DRB.Booking]
seatsHoldingStops bppBookingId = seatsOfRun bppBookingId >>= filterM holds
  where
    holds seat
      | seat.status == DBS.CANCELLED = maybe False ((== Just noShowReason) . (.reasonCode)) <$> QBCR.findByRideBookingId seat.id
      | otherwise = pure (seat.status == DBS.COMPLETED || not (seatEnded seat.status))

-- | The codes of the stops only this seat uses: they leave the run with it, on the driver platform and here
-- ('removeStops'). The seats joining the run, which the driver platform does not hold yet, keep their stops too, and a
-- stop the driver has reached stays.
stopsOnlyOf :: DRB.Booking -> [DRB.Booking] -> Flow [Text]
stopsOnlyOf seat joining = do
  others <- filter ((/= seat.id) . (.id)) . (<> joining) <$> seatsHoldingStops (runBookingId seat)
  stops <- runStops seat
  reached <- map DSI.stopId <$> QSI.findAllByRideId (cast (runBookingId seat))
  let stopsOf s = seatPickup s : maybeToList (seatDrop s)
      uses s stop = any (sameStop stop) (stopsOf s)
  pure [code | stop <- stops, uses seat stop, not (any (`uses` stop) others), stop.id `notElem` reached, Just code <- [stopCodeOf stop]]

-- | The run has reached the stop the seat boards at.
stopReached :: DRB.Booking -> Flow Bool
stopReached seat = do
  reached <- map DSI.stopId <$> QSI.findAllByRideId (cast (runBookingId seat))
  any (\stop -> stop.id `elem` reached && seatBoardsAt stop seat) <$> runStops seat

-- | Takes the stops with these codes off the run. The ones left keep their order numbers ('runStopOfOrder').
removeStops :: DRB.Booking -> [Text] -> Flow ()
removeStops _ [] = pure ()
removeStops seat codes = do
  stops <- runStopMappings seat
  forM_ stops $ \(mapping, stop) ->
    when (maybe False (`elem` codes) (stopCodeOf stop)) $ QLM.updatePastMappingVersions (runStopsKey seat) (DLM.order mapping)

-- | The seat is still waiting for the run at its stop: its ride on the run has not started. A scheduled run's ride is
-- UPCOMING until the driver activates it at the first stop, NEW after; either way the rider has not boarded.
seatWaiting :: DRide.Ride -> Bool
seatWaiting ride = ride.status `elem` [DRide.NEW, DRide.UPCOMING]

-- | The seat's ride on this ride of the run (the run may have had a driver before, each with a ride).
seatRide :: DRB.Booking -> Id DRide.BPPRide -> Flow (Maybe DRide.Ride)
seatRide seat bppRideId = listToMaybe . filter ((== bppRideId) . (.bppRideId)) <$> QRide.findAllByRBId seat.id

-- | The seats on board the run's ride now: those whose ride on it is in progress.
onBoard :: Id DRide.BPPRide -> Flow [DRB.Booking]
onBoard bppRideId = map snd . filter ((== DRide.INPROGRESS) . (.status) . fst) <$> ridesOnRun bppRideId

-- | The run's stops in driving order, from the one copy kept under the run's key.
runStops :: DRB.Booking -> Flow [DL.Location]
runStops seat = map snd <$> runStopMappings seat

runStopMappings :: DRB.Booking -> Flow [(DLM.LocationMapping, DL.Location)]
runStopMappings seat = do
  mappings <- QLM.getLatestStopsByEntityId' (runStopsKey seat)
  catMaybes <$> forM mappings (\mapping -> fmap (mapping,) <$> QL.findById (DLM.locationId mapping))

runStopsKey :: DRB.Booking -> Text
runStopsKey seat = "run:" <> runKey seat

-- | The run's stops, kept once under the run's key for its seats' booking status (the seats' one-way details read them):
-- location rows with the stop's code in the extras, mapped at orders 1..n. Left as they are when they say these stops.
saveRunStops :: DMOC.MerchantOperatingCity -> Text -> [SharedRoute.SharedRunStop] -> Flow ()
saveRunStops moc key stops = do
  current <- QLM.getLatestStopsByEntityId' key
  currentStops <- catMaybes <$> forM current (QL.findById . (.locationId))
  -- numbered from 1 with no gaps (the last one aside), as the driver platform numbers a run it makes
  let same = and (zipWith (==) (map DLM.order (take (length current - 1) current)) [1 ..]) && length currentStops == length stops && and (zipWith isStop currentStops stops)
  unless same $ do
    now <- getCurrentTime
    (stopIds, _) <- foldM (placeStop now) ([], currentStops) stops
    case stopIds of
      lastId : restReversed -> SLM.syncStopMappings' key DLM.BOOKING (Just moc.merchantId) (Just moc.id) (reverse restReversed) lastId
      [] -> pure ()
  where
    placeStop now (placed, unused) stop = case break (`isStop` stop) unused of
      (before, location : after) -> pure (location.id : placed, before <> after)
      _ -> do
        locationId <- generateGUID
        QL.create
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
        pure (locationId : placed, unused)
    isStop location stop = stopCodeOf location == Just stop.code && location.lat == stop.lat && location.lon == stop.lon

-- | A stop's address: its name, and its code in the extras (where a seat is matched to the run's stops, Seats.stopCodeOf).
pointAddress :: Maybe Text -> Maybe Text -> DLA.LocationAddress
pointAddress code name = DLA.LocationAddress {street = Nothing, door = Nothing, city = Nothing, state = Nothing, country = Nothing, building = Nothing, areaCode = Nothing, area = name, ward = Nothing, placeId = Nothing, instructions = Nothing, title = name, extras = code}

-- | The run's stop a driver-platform stop event names. The driver platform numbers the run's stops from 0, the pickup (the
-- drop reaches no stop event), and they are mapped here from 1, so the stop of order k is mapped at k + 1. Both keep the
-- numbers when a stop leaves the run; order 0 is whichever stop is the first then.
runStopOfOrder :: DRB.Booking -> Int -> Flow (Maybe DL.Location)
runStopOfOrder seat stopOrder = do
  stops <- runStopMappings seat
  pure $ snd <$> if stopOrder == 0 then listToMaybe stops else find ((== stopOrder + 1) . DLM.order . fst) stops

-- | The run's first stop gets no stop event from the driver platform: reaching it is the ride's "arrived at pickup",
-- leaving it the ride's start. Its progress is written from those callbacks instead, under the run's ride with the
-- other stops' (Domain.Action.Internal.StopEvents), as the stop of order 0, so a seat boarding later sees the vehicle
-- past it like any other stop.
-- Written once: the run's callbacks reach every seat.
firstStopReached :: DRB.Booking -> Flow ()
firstStopReached seat = do
  mbReached <- listToMaybe <$> runStops seat
  whenJust mbReached $ \reachedStop -> do
    let runRideId = cast (runBookingId seat)
    rows <- QSI.findAllByRideId runRideId
    unless (any ((== 0) . (.stopOrder)) rows) $ do
      id <- generateGUID
      now <- getCurrentTime
      QSI.create
        DSI.StopInformation
          { stopId = reachedStop.id,
            stopOrder = 0,
            waitingTimeStart = now,
            waitingTimeEnd = Nothing,
            rideId = runRideId,
            createdAt = now,
            updatedAt = now,
            id,
            merchantOperatingCityId = Just seat.merchantOperatingCityId,
            merchantId = Just seat.merchantId
          }

-- | The run has left its first stop (the ride started); a start the arrival never preceded still leaves its row.
firstStopLeft :: DRB.Booking -> Flow ()
firstStopLeft seat = do
  firstStopReached seat
  now <- getCurrentTime
  QSI.updateByStopOrderAndRideId (Just now) (cast (runBookingId seat)) 0
  -- the run is on its way to the next stop: its riders see the driver coming (after a later stop, its stop event does this)
  stops <- runStops seat
  seats <- fellowSeats seat
  whenJust (find (\stop -> any (seatBoardsAt stop) seats) (drop 1 stops)) $ \nextStop ->
    forM_ (filter (seatBoardsAt nextStop) seats) $ \s ->
      safely "next stop on the way" $
        QRide.findActiveByRBId s.id >>= mapM_ (\ride -> when (seatWaiting ride) $ notifySeatArrival s ride DRide.DRIVER_ON_THE_WAY)

-- | The seat gets in at this stop of the run.
seatBoardsAt :: DL.Location -> DRB.Booking -> Bool
seatBoardsAt stop seat = sameStop stop (seatPickup seat)

-- | The seat gets off at this stop of the run.
seatAlightsAt :: DL.Location -> DRB.Booking -> Bool
seatAlightsAt stop seat = maybe False (sameStop stop) (seatDrop seat)

-- | The seats of this seat's run boarding at the stop with this code (or at this point, when a code is missing): what
-- the location service's stop detection names.
seatsBoardingAt :: DRB.Booking -> Maybe Text -> LatLong -> Flow [DRB.Booking]
seatsBoardingAt seat code point = do
  onDemand <- isOnDemandSeat seat
  filter (matchesStop (if onDemand then Nothing else code) point . seatPickup) <$> fellowSeats seat

-- | The seat's ride as a driver assignment describes one, from the seat's own ride: the run's driver and vehicle. What
-- the ride-hailing start and end handlers read.
seatDetails :: DRB.Booking -> DRide.Ride -> Common.BookingDetails
seatDetails seat ride =
  Common.BookingDetails
    { bppBookingId = runBookingId seat,
      bppRideId = ride.bppRideId,
      driverName = ride.driverName,
      driverImage = ride.driverImage,
      driverMobileNumber = fromMaybe "" ride.driverMobileNumber,
      driverAlternatePhoneNumber = Nothing,
      driverMobileCountryCode = ride.driverMobileCountryCode,
      driverRating = ride.driverRating,
      driverRegisteredAt = ride.driverRegisteredAt,
      vehicleNumber = ride.vehicleNumber,
      vehicleColor = ride.vehicleColor,
      vehicleModel = ride.vehicleModel,
      assignedVehicleVariant = Just ride.vehicleVariant,
      otp = ride.otp,
      isInitiatedByCronJob = False,
      isBetterDriverSwap = False,
      isTierUpgrade = False,
      assignedServiceTierName = Nothing,
      betterDriverAbortRadiusMeters = Nothing,
      driverCallIdentity = ride.driverCallIdentity
    }

-- | The rider got in at their stop: their ride starts as any ride does (Common.rideStartedReqHandler), the stop as the
-- start point.
boardSeat :: DRB.Booking -> DRide.Ride -> Flow ()
boardSeat seat ride = do
  now <- getCurrentTime
  let pickup = seatPickup seat
  Common.rideStartedReqHandler
    Common.ValidatedRideStartedReq
      { bookingDetails = seatDetails seat ride,
        tripStartLocation = Just (LatLong pickup.lat pickup.lon),
        endOtp_ = Nothing,
        startOdometerReading = Nothing,
        rideStartTime = Just now,
        driverArrivalTime = ride.driverArrivalTime,
        ride,
        booking = seat,
        estimatedEndTimeRange = Nothing
      }

-- | The rider got off at their stop: their ride and booking end as any ride does (Common.rideCompletedReqHandler), at
-- the seat's quoted fare, the stop as the end point.
dropSeat :: DRB.Booking -> DRide.Ride -> Flow ()
dropSeat seat ride = do
  now <- getCurrentTime
  person <- QPerson.findById seat.riderId >>= fromMaybeM (PersonNotFound seat.riderId.getId)
  Common.rideCompletedReqHandler
    Common.ValidatedRideCompletedReq
      { bookingDetails = seatDetails seat ride,
        fare = seat.estimatedFare,
        totalFare = seat.estimatedTotalFare,
        fareBreakups = [],
        chargeableDistance = Nothing,
        traveledDistance = Nothing,
        tollConfidence = Nothing,
        paymentUrl = Nothing,
        tripEndLocation = (\stop -> LatLong stop.lat stop.lon) <$> seatDrop seat,
        endOdometerReading = Nothing,
        rideEndTime = Just now,
        booking = seat,
        ride,
        person,
        paymentStatus = Nothing,
        isValidRide = Just True,
        commission = Nothing,
        paymentCharge = Nothing,
        paymentChargeBearer = Nothing
      }

-- | The seat is cancelled as any booking is (Common.cancellationTransaction): by the rider who gave up their trip, by the
-- driver who gave up on them at the stop, or by the run ending without them.
cancelSeat :: DRB.Booking -> Maybe DRide.Ride -> DBCR.CancellationSource -> Flow ()
cancelSeat seat mbRide source = cancelSeatAs seat mbRide source Nothing Nothing

-- | cancelSeat naming who is at fault and the reason code kept on the cancellation (only a customer's fault keeps it), as
-- a no-show marked by ops is.
cancelSeatAs :: DRB.Booking -> Maybe DRide.Ride -> DBCR.CancellationSource -> Maybe DBCR.FaultParty -> Maybe Text -> Flow ()
cancelSeatAs seat mbRide source faultParty reasonCode =
  Common.cancellationTransaction seat mbRide source faultParty reasonCode Nothing Nothing Nothing False False (Settlement.settlementFromTags Nothing)

-- | The reason a seat is cancelled when its rider did not turn up; the trip reads NO_SHOW from it.
noShowReason :: CancellationReasonCode
noShowReason = CancellationReasonCode "NO_SHOW"

-- | The seat of a rider who did not turn up is cancelled with the customer at fault and the no-show reason, whether ops
-- mark it or the driver does at a stop or the end of the run; the seat's ride may already be under way when the driver
-- corrects a boarding they ticked by mistake.
noShowSeat :: DRB.Booking -> Maybe DRide.Ride -> DBCR.CancellationSource -> Flow ()
noShowSeat seat mbRide source = cancelSeatAs seat mbRide source (Just DBCR.CustomerAtFault) (Just (getCancellationReasonCode noShowReason))

-- | The seat is replaced by another (the plan moved the rider to another run): cancelled as a booking swapped out for
-- another is, naming its replacement, which keeps the rider's cancel push away (the replacement is what they hear of).
supersedeSeat :: DRB.Booking -> Id DRB.Booking -> Flow ()
supersedeSeat seat replacementId = do
  QRB.updateSupersededByBookingId seat.id (Just replacementId)
  mbRide <- QRide.findActiveByRBId seat.id
  cancelSeat seat {DRB.supersededByBookingId = Just replacementId.getId} mbRide DBCR.ByApplication

-- | The rider moved their seat to another trip: the seat ends RESCHEDULED, naming its replacement, as a scheduled ride a
-- rider rescheduled does (SharedLogic.Reschedule.completeRescheduleOnConfirm): what it carries moves to the replacement,
-- its ride, if any, is cancelled, and the rider gets no cancel push.
rescheduleSeat :: DRB.Booking -> DRB.Booking -> Flow ()
rescheduleSeat seat replacement = do
  QRB.updateSupersededByBookingId seat.id (Just replacement.id)
  mbRide <- QRide.findActiveByRBId seat.id
  QBPL.makeAllInactiveByBookingId seat.id
  BeforeConfirm.retireReplacedBooking BeforeConfirm.MustMove DBS.RESCHEDULED seat replacement mbRide

-- | Who an event about a BPP booking or ride concerns. A plain booking concerns itself. On a shared-route run the event
-- reaches the seats it is about: the way to, and the arrival and start at, the run's first stop concern the riders
-- boarding there; the run's end and a safety alert concern the riders on board; a cancel, a message, a driver assignment
-- concern everyone. The run's other stops are followed through its stop events (Domain.Action.Internal.StopEvents).
data Concern
  = -- | the seats boarding at the run's first stop, not yet on board
    Boarding
  | -- | the seats whose ride is in progress
    OnBoard
  | -- | the seats still waiting for the run, whichever stop they board at
    Waiting
  | -- | every active seat, with its ride on the run's ride when it has one
    Everyone
  | -- | the seats without a ride on the run's ride; with the activation flag, those whose ride is still UPCOMING too
    Unassigned Bool

-- | The bookings an event concerns, each with its ride on the BPP ride the event names (its active ride when the event
-- names none).
audience :: Concern -> DRB.Booking -> Maybe DRide.Ride -> Maybe (Id DRide.BPPRide) -> Flow [(DRB.Booking, Maybe DRide.Ride)]
audience concern booking mbRide mbBppRideId
  | not (isSeat booking) = pure [(booking, mbRide)]
  | otherwise = do
    seats <- case concern of
      Boarding -> seatsAtFirstStop booking
      _ -> fellowSeats booking
    pairs <- forM seats $ \seat -> (seat,) <$> maybe (QRide.findActiveByRBId seat.id) (seatRide seat) mbBppRideId
    pure (filter (concerned . snd) pairs)
  where
    concerned mbSeatRide = case concern of
      Boarding -> maybe False seatWaiting mbSeatRide
      OnBoard -> maybe False ((== DRide.INPROGRESS) . (.status)) mbSeatRide
      Waiting -> maybe False seatWaiting mbSeatRide
      Everyone -> True
      Unassigned activated -> maybe True (\ride -> activated && ride.status == DRide.UPCOMING) mbSeatRide

-- | An event delivered to its audience: straight to a plain booking (its failure is the caller's), and to each seat of
-- a run on its own, one seat's failure never stopping the others.
deliver :: Text -> Concern -> DRB.Booking -> Maybe DRide.Ride -> Maybe (Id DRide.BPPRide) -> (DRB.Booking -> Maybe DRide.Ride -> Flow ()) -> Flow ()
deliver tag concern booking mbRide mbBppRideId act
  | not (isSeat booking) = act booking mbRide
  | otherwise = audience concern booking mbRide mbBppRideId >>= mapM_ (\(seat, ride) -> safely tag (act seat ride))

-- | The run ended: the seats still waiting for it (a ride on it not yet in progress) did not show up and are cancelled
-- by the driver, as a rider who was not at the pickup is.
cancelWaitingSeats :: DRB.Booking -> Id DRide.BPPRide -> Flow ()
cancelWaitingSeats seat bppRideId = do
  seats <- fellowSeats seat
  forSeatsOn "run ended" bppRideId seats $ \s ride ->
    when (seatWaiting ride) $ cancelSeat s (Just ride) DBCR.ByDriver

-- | An action on every seat of these with a ride on the run's ride, one seat's failure never stopping the others (or the
-- callback or call that triggered it).
forSeatsOn :: Text -> Id DRide.BPPRide -> [DRB.Booking] -> (DRB.Booking -> DRide.Ride -> Flow ()) -> Flow ()
forSeatsOn tag bppRideId seats act = forM_ seats $ \seat -> safely tag $ seatRide seat bppRideId >>= maybe (pure ()) (act seat)

-- | The run's cancel is every seat's: applied to each other active seat of this seat's run, with its active ride, one
-- seat's failure never stopping the others.
cancelFellowSeats :: DRB.Booking -> (DRB.Booking -> Maybe DRide.Ride -> Flow ()) -> Flow ()
cancelFellowSeats seat cancelOne = do
  others <- filter ((/= seat.id) . (.id)) <$> fellowSeats seat
  forM_ others $ \other -> safely "run cancelled" $ QRide.findActiveByRBId other.id >>= cancelOne other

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
