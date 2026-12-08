{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Corporate shuttle: puts a trip's employees on its run once the driver platform has a driver for it.
--
-- A session's trips are planned here (FR or DR, from the GIMS base) and kept only as the employees' trips (search requests,
-- Storage.Queries.ShuttleTrip). When ops (or the default)
-- confirm the plan, 'sendConfirmedTrips' sends each trip with its stops and times to the driver platform, which makes it a
-- run; nothing on this side stands behind the run until a driver is assigned. Then it becomes a ride run like a shared ride-hailing one: an anchor booking and ride, held by the city's
-- ops account (corporateShuttleConfig.runAnchorPersonId) and carrying the driver platform's booking and ride ids, and one
-- booking and ride per employee riding that trip that date (their trip, CONFIRMED), on the same BPP ride. Their
-- pickup and drop are their stop and the office: stop to office in the morning, office to stop in the evening, and their
-- booking's time is when the shuttle is at their pickup (stop_time in the morning, office_time in the evening). Fare is 0.
--
-- When the driver changes (the first driver dropped the run and another took it), the old ride's employees and anchor
-- ride are closed and everyone rides on the new ride. A repeated call for the same ride attaches nobody twice.
module SharedLogic.CorporateShuttle.RunLink
  ( linkAssignedRun,
    applyRunEvent,
    sendConfirmedTrips,
    dropSessionRuns,
    sendManualTrips,
    requireRunAnchor,
  )
where

import qualified API.Types.UI.RideRunInternal as API
import qualified BecknV2.OnDemand.Settlement as PaymentCharge
import qualified Data.ByteString as BS
import qualified Data.HashMap.Strict as HM
import Data.List (nubBy, sortOn)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (Day, UTCTime (..))
import qualified Data.UUID as UU
import qualified Data.UUID.V5 as UUV5
import qualified Domain.Action.Beckn.Common as Common
import qualified Domain.Action.UI.Registration as Registration
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingCancellationReason as DBCR
import qualified Domain.Types.BookingStatus as DRB
import qualified Domain.Types.Location as DL
import Domain.Types.LocationAddress (LocationAddress (..))
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.ServiceTierType as ServiceTierType
import qualified Domain.Types.ShuttleTrip as DShuttleTrip
import qualified Domain.Types.VehicleVariant as DV
import Environment
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import qualified SharedLogic.CallBPPInternal as CallBPPInternal
import qualified SharedLogic.CorporateShuttle.Config as SShuttleConfig
import qualified SharedLogic.RideRun as RideRun
import qualified SharedLogic.RideRun.Flow as RideRunFlow
import qualified SharedLogic.SharedCabPass as SharedCabPass
import qualified SharedLogic.Type as BillingCategory
import Storage.Beam.SystemConfigs ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.ShuttleTrip as QShuttleTrip

-- | One run is linked, and its events applied, one at a time: a retried link that overlaps one still running (the
-- driver platform's call timed out) would otherwise make a second anchor booking for the same BPP booking, after which
-- the run has two anchors and none of its events reach the employees; two events at once would both activate it.
-- Keyed by the run (the driver platform's booking id), so it covers every driver's ride of it. The lock expires on
-- its own, so a crashed holder blocks the run for at most that long.
withRunLock :: Text -> Flow a -> Flow a
withRunLock bppBookingId = Redis.withWaitAndLockRedis ("CorporateShuttle:RunLink:" <> bppBookingId) 120 200000

linkAssignedRun :: API.CorporateRunAssignedReq -> Flow API.AttachRunPassengersRes
linkAssignedRun req = withRunLock req.bppBookingId $ do
  trips <- QShuttleTrip.findAllByTripIdAndServiceDate (Just req.tripId) req.serviceDate
  timeDiff <- maybe (pure (Seconds 19800)) (SharedCabPass.cityTimeDiff . (.merchantOperatingCityId)) (listToMaybe trips)
  let confirmedRows = filter ((== DShuttleTrip.CONFIRMED) . (.status)) trips
      riding = mapMaybe (passengerOf timeDiff (tripStartMinutes confirmedRows)) confirmedRows
  case trips of
    -- every run is made from its trip's rows, so none read means they are not readable yet (or the trip id is wrong):
    -- fail, and the driver platform tries again
    [] -> throwError (InvalidRequest $ "corporate run " <> req.bppRideId <> ": no shuttle trip for trip " <> req.tripId <> " on " <> show req.serviceDate)
    trip : _ -> do
      anchorPersonId <- requireRunAnchor trip.merchantOperatingCityId
      merchant <- CQM.findById trip.merchantId >>= fromMaybeM (MerchantNotFound trip.merchantId.getId)
      -- the anchor is made even when nobody rides: the run's events then always find it, so an event without one
      -- means the run is not linked yet (applyRunEvent)
      anchor <- ensureAnchor merchant trip.merchantOperatingCityId anchorPersonId req
      -- an employee who left the run (cancelled, or did not show up at the pickup) is not put back on it when it is linked
      -- again (the next driver's ride, or a repeated link): their latest booking on the run is CANCELLED. Those waiting
      -- for the next driver after a drop are REALLOCATED, and do come back.
      leaverBookings <- filter ((== DRB.CANCELLED) . (.status)) <$> latestEmployeeBookings anchor
      let leavers = map (.riderId.getId) leaverBookings
          toAttach = filter (\p -> p.personId `notElem` leavers) riding
      unless (null leavers) $ do
        logInfo $ "corporate run " <> req.bppRideId <> " (trip " <> req.tripId <> "): not put back on it, they left: " <> show leavers
        -- the new ride has every stop of the run again (a leaver's stop was skipped on the ride they left): the
        -- leavers' stops nobody still riding uses are skipped on it too, as when they left
        let usedBy p pt = RideRun.samePoint pt (LatLong p.pickup.lat p.pickup.lon) || RideRun.samePoint pt (LatLong p.drop.lat p.drop.lon)
            leaverPoints = concat [toLatLong b.fromLocation : maybeToList (toLatLong <$> dropOf b) | b <- leaverBookings]
            unused = nubBy RideRun.samePoint [pt | pt <- leaverPoints, not (any (`usedBy` pt) toAttach)]
        unless (null unused) $
          RideRunFlow.safely "skip leavers' stops" $
            void $ CallBPPInternal.rideRunSkipStops merchant.driverOfferApiKey merchant.driverOfferBaseUrl req.bppRideId (CallBPPInternal.RideRunSkipStopsReq unused)
      if null toAttach
        then do
          logInfo $ "corporate run " <> req.bppRideId <> " (trip " <> req.tripId <> ", " <> show req.serviceDate <> "): linked, nobody to attach (no CONFIRMED employee with a stop still on the run)"
          pure API.AttachRunPassengersRes {bookingIds = [], bppRideId = req.bppRideId}
        else do
          res <- RideRunFlow.attachPassengers anchor.id API.AttachRunPassengersReq {passengers = toAttach}
          -- each employee's row keeps the run's ride: their trip card reads its driver and vehicle from it
          now <- getCurrentTime
          let attached = map (.personId) toAttach
          forM_ [r | r <- confirmedRows, r.personId.getId `elem` attached, r.bppRideId /= Just req.bppRideId] $ \r ->
            QShuttleTrip.updateByPrimaryKey r {DShuttleTrip.bppRideId = Just req.bppRideId, DShuttleTrip.updatedAt = now}
          logInfo $ "corporate run " <> req.bppRideId <> " (trip " <> req.tripId <> ", " <> show req.serviceDate <> "): " <> show (length res.bookingIds) <> " employees attached"
          pure res

-- | The account that holds each run's anchor booking in the city. Normally the city's own run account
-- ('systemRunAnchor', made the first time it is needed); corporateShuttleConfig.runAnchorPersonId, when set, names
-- another one instead, which must exist. Checked before the session's trips are sent to the driver platform (and when
-- ops confirm a session), not only when a driver takes a run.
requireRunAnchor :: Id DMOC.MerchantOperatingCity -> Flow (Id DP.Person)
requireRunAnchor cityId = do
  shuttleCfg :: DRC.CorporateShuttleConfig <- SShuttleConfig.getShuttleConfig cityId
  case shuttleCfg.runAnchorPersonId of
    Just configured -> do
      let anchorPersonId = Id configured
      void $ QPerson.findById anchorPersonId >>= fromMaybeM (InvalidRequest $ "corporateShuttleConfig.runAnchorPersonId " <> configured <> " is not a person (city " <> cityId.getId <> ")")
      pure anchorPersonId
    Nothing -> systemRunAnchor cityId

-- | The city's own run account: a rider person with no phone, email or device, so nobody can log in as it and its
-- pushes go nowhere. Its id is fixed by the city (UUID v5 of the city id), so every server finds the same one; it is made
-- the first time it is needed, and a second call making it at the same moment finds the first one's.
systemRunAnchor :: Id DMOC.MerchantOperatingCity -> Flow (Id DP.Person)
systemRunAnchor cityId =
  QPerson.findById anchorPersonId >>= \case
    Just _ -> pure anchorPersonId
    Nothing -> do
      moc <- CQMOC.findById cityId >>= fromMaybeM (MerchantOperatingCityNotFound cityId.getId)
      merchant <- CQM.findById moc.merchantId >>= fromMaybeM (MerchantNotFound moc.merchantId.getId)
      person <- Registration.buildPerson (authReq merchant) DP.MOBILENUMBER Nothing Nothing Nothing Nothing Nothing Nothing Nothing merchant moc.city cityId Nothing Nothing
      withTryCatch "corporateShuttle:runAnchor" (QPerson.create person {DP.id = anchorPersonId, DP.isNew = False}) >>= \case
        Right () -> do
          logInfo $ "corporate shuttle: made the run account " <> anchorPersonId.getId <> " of city " <> cityId.getId
          pure anchorPersonId
        Left err ->
          QPerson.findById anchorPersonId >>= \case
            Just _ -> pure anchorPersonId
            Nothing -> throwError (InternalError $ "corporate shuttle: the run account of city " <> cityId.getId <> " could not be made: " <> show err)
  where
    anchorPersonId = Id (UU.toText (UUV5.generateNamed UU.nil (BS.unpack (TE.encodeUtf8 ("corporate-shuttle-run-anchor:" <> cityId.getId)))))
    authReq merchant =
      Registration.AuthReq
        { mobileNumber = Nothing,
          mobileCountryCode = Nothing,
          identifierType = Nothing,
          merchantId = merchant.shortId,
          deviceToken = Nothing,
          notificationToken = Nothing,
          whatsappNotificationEnroll = Nothing,
          firstName = Just "Corporate shuttle",
          middleName = Nothing,
          lastName = Just "runs",
          email = Nothing,
          businessEmail = Nothing,
          language = Nothing,
          gender = Nothing,
          otpChannel = Nothing,
          registrationLat = Nothing,
          registrationLon = Nothing,
          enableOtpLessRide = Just True,
          allowBlockedUserLogin = Nothing,
          isOperatorReq = Nothing,
          reuseToken = Nothing,
          operatorBadgeToken = Nothing,
          deviceSerialNumber = Nothing,
          vehicleType = Nothing
        }

-- | The run's event, applied to its anchor ride and its employees' rides (SharedLogic.RideRun.Flow does the employees,
-- as for a shared ride-hailing run). Every linked run has an anchor ride (linkAssignedRun makes it even when nobody
-- rides), so an event of a running ride without one came before the link: it fails, and the driver platform sends it
-- again once the run is linked. A drop or cancel of a run that was never linked has nothing to undo.
applyRunEvent :: API.CorporateRunEventReq -> Flow ()
applyRunEvent req = withRunLock req.bppBookingId $ case (req.event, req.bppRideId) of
  (API.CANCELLED, _) -> cancelRun req
  (_, Nothing) -> logInfo $ "corporate run " <> req.bppBookingId <> ": " <> show req.event <> " without a ride; nothing to do"
  (_, Just rideIdText) -> do
    let bppRideId = Id rideIdText
        mbPoint = LatLong <$> req.stopLat <*> req.stopLon
    QRide.findAnchorByBPPRideId bppRideId >>= \case
      Nothing
        | req.event == API.DRIVER_DROPPED -> logInfo $ "corporate run " <> rideIdText <> ": DRIVER_DROPPED for a ride never linked; nothing to do"
        | otherwise -> throwError (InvalidRequest $ "corporate run " <> rideIdText <> ": " <> show req.event <> " before the run is linked; send it again")
      Just anchorRide
        -- a ride already closed was replaced (the next driver's link moved its employees) or has ended: a late event
        -- for it, e.g. the old driver's DRIVER_DROPPED queued before the new link, must not touch the run again
        | anchorRide.status `elem` [DRide.CANCELLED, DRide.COMPLETED] ->
          logInfo $ "corporate run " <> rideIdText <> ": " <> show req.event <> " for a ride already " <> show anchorRide.status <> "; ignored"
      Just anchorRide -> do
        logInfo $ "corporate run " <> rideIdText <> ": " <> show req.event
        -- run events are separate jobs and can arrive out of order (the driver activates at the pickup and marks arrival
        -- moments later): any event of the running ride means it was activated, so a ride still UPCOMING is activated first
        -- (a chat message can come before activation, so it activates nothing)
        when (req.event `notElem` [API.CANCELLED, API.DRIVER_DROPPED, API.NEW_MESSAGE]) $ activateRun anchorRide bppRideId
        case req.event of
          API.ACTIVATED -> pure ()
          API.STARTED -> do
            QRide.updateStatus anchorRide.id DRide.INPROGRESS
            RideRunFlow.onRunStarted bppRideId
          API.DRIVER_ARRIVED -> RideRunFlow.onRunDriverArrivedAtPickup bppRideId DRide.DRIVER_REACHED
          API.STOP_ARRIVED -> whenJust mbPoint $ RideRunFlow.onRunStopArrived bppRideId
          API.STOP_DEPARTED -> whenJust mbPoint $ RideRunFlow.onRunStopDeparted bppRideId
          API.COMPLETED -> do
            RideRunFlow.onRunCompleted bppRideId
            QRide.updateStatus anchorRide.id DRide.COMPLETED
            setAnchorBooking anchorRide.bookingId DRB.COMPLETED
          -- the driver's chat: everyone still on the run gets it, as on a ride-hailing run (driver chat cannot tell
          -- which employee it is for)
          API.NEW_MESSAGE -> whenJust req.message $ RideRunFlow.onRunNewMessage bppRideId
          -- a safety alert (route deviation, a long stop): those on board are asked if they are safe
          API.SAFETY_ALERT -> whenJust req.message $ RideRunFlow.onRunSafetyAlert bppRideId
          API.DRIVER_DROPPED -> do
            -- the run is searched again: its employees wait for the next driver, who gets them all on the new ride
            closeRide anchorRide
            setAnchorBooking anchorRide.bookingId DRB.NEW

-- | The driver activated the run at its pickup (the driver platform's ride UPCOMING -> NEW, and it is now trackable):
-- the anchor ride and the employees still UPCOMING become NEW and are told the driver is on the way. A no-op for a ride
-- already past UPCOMING, so a replayed or late ACTIVATED changes nothing.
activateRun :: DRide.Ride -> Id DRide.BPPRide -> Flow ()
activateRun anchorRide bppRideId =
  when (anchorRide.status == DRide.UPCOMING) $ do
    QRide.updateStatus anchorRide.id DRide.NEW
    RideRunFlow.onRunActivated bppRideId

-- | The run is cancelled: the employees on its driver's ride, and those still waiting for a driver after a drop (their
-- latest booking on the run REALLOCATED), are cancelled and told, as for a cancelled ride-hailing booking.
cancelRun :: API.CorporateRunEventReq -> Flow ()
cancelRun req =
  QRB.findByBPPBookingId (Id req.bppBookingId) >>= \case
    Nothing -> logInfo $ "corporate run " <> req.bppBookingId <> ": CANCELLED for a run with no employees linked; nothing to do"
    Just anchorBooking -> do
      let source = fromMaybe DBCR.ByMerchant (req.cancelledBy >>= readMaybe . toString)
      anchorRides <- QRide.findAllByRBId anchorBooking.id
      whenJust (find (\r -> r.status `notElem` [DRide.CANCELLED, DRide.COMPLETED]) anchorRides) $ \ride -> do
        RideRunFlow.onRunCancelled ride.bppRideId source
        QRide.updateStatus ride.id DRide.CANCELLED
      waiting <- filter ((== DRB.REALLOCATED) . (.status)) <$> latestEmployeeBookings anchorBooking
      forM_ waiting $ \booking ->
        RideRunFlow.safely "cancel waiting employee" $
          Common.cancellationTransaction booking Nothing source Nothing Nothing Nothing Nothing Nothing False False (PaymentCharge.settlementFromTags Nothing)
      QRB.updateStatus anchorBooking.riderId anchorBooking.id DRB.CANCELLED
      logInfo $ "corporate run " <> req.bppBookingId <> ": cancelled; " <> show (length waiting) <> " waiting employees cancelled too"

toLatLong :: DL.Location -> LatLong
toLatLong loc = LatLong loc.lat loc.lon

dropOf :: DRB.Booking -> Maybe DL.Location
dropOf booking = case booking.bookingDetails of
  DRB.OneWayDetails details -> Just details.toLocation
  _ -> Nothing

-- | Each employee's latest booking on the run, over every driver's ride of it (the anchor booking has one ride per
-- driver; each ride's employees have their own bookings). Its status says where they are: active on the current ride,
-- REALLOCATED (waiting for the next driver after a drop), CANCELLED (left or did not show up) or COMPLETED.
latestEmployeeBookings :: DRB.Booking -> Flow [DRB.Booking]
latestEmployeeBookings anchorBooking = do
  anchorRides <- QRide.findAllByRBId anchorBooking.id
  legs <- concat <$> mapM (QRide.findAllByBPPRideId . (.bppRideId)) anchorRides
  bookings <- catMaybes <$> mapM (QRB.findById . (.bookingId)) (filter ((/= anchorBooking.id) . (.bookingId)) legs)
  pure $ HM.elems $ HM.fromListWith (\a b -> if a.createdAt >= b.createdAt then a else b) [(b.riderId.getId, b) | b <- bookings]

setAnchorBooking :: Id DRB.Booking -> DRB.BookingStatus -> Flow ()
setAnchorBooking bookingId status = do
  mbBooking <- QRB.findById bookingId
  whenJust mbBooking $ \booking -> QRB.updateStatus booking.riderId booking.id status

-- | An employee's leg on the run: their stop and the office, in the session's direction.
passengerOf :: Seconds -> Maybe Int -> DShuttleTrip.ShuttleTrip -> Maybe API.AttachRunPassenger
passengerOf timeDiff tripStart trip = do
  stop <- point (fromMaybe "Stop" trip.stopName) <$> trip.stopLat <*> trip.stopLon
  office <- point (fromMaybe "Office" trip.officeName) <$> trip.officeLat <*> trip.officeLon
  let (pickup, dropPoint, pickupClock) = case trip.session of
        DShuttleTrip.MORNING -> (stop, office, trip.stopTime)
        DShuttleTrip.EVENING -> (office, stop, trip.officeTime)
  pure API.AttachRunPassenger {personId = trip.personId.getId, pickup, drop = dropPoint, pickupTime = pickupClock >>= clockMinutes >>= localTimeOn timeDiff trip.serviceDate . onTripDay tripStart}
  where
    point address lat lon = API.RideRunPoint {lat, lon, address}

-- | Minutes after midnight of an HH:MM clock.
clockMinutes :: Text -> Maybe Int
clockMinutes clock = case T.splitOn ":" clock of
  [h, m] -> do
    hours <- readMaybe (T.unpack h)
    minutes <- readMaybe (T.unpack m)
    guard (hours >= 0 && hours < 24 && minutes >= 0 && minutes < 60)
    pure (hours * 60 + minutes)
  _ -> Nothing

-- | Where a trip's first point is on its service day, in minutes: its earliest stop in the morning (the stop farthest
-- before the office), the office in the evening. A service day's trips start within it (GTFS), so the start is in
-- [0, 1440) even when the office is reached after midnight. A trip keeps HH:MM only, so a trip that runs past
-- midnight reads every time from here: one earlier on the clock than the start is the next day.
tripStartMinutes :: [DShuttleTrip.ShuttleTrip] -> Maybe Int
tripStartMinutes rows = do
  row <- listToMaybe rows
  office <- row.officeTime >>= clockMinutes
  case row.session of
    DShuttleTrip.EVENING -> pure office
    DShuttleTrip.MORNING ->
      let before = [(office - m) `mod` 1440 | r <- rows, Just m <- [r.stopTime >>= clockMinutes]]
       in pure ((if null before then office else office - maximum before) `mod` 1440)

-- | A clock time of the trip, as minutes after its service day's midnight: past 1440 when it is after midnight.
onTripDay :: Maybe Int -> Int -> Int
onTripDay tripStart m = case tripStart of
  Just start -> start + (m - start) `mod` 1440
  Nothing -> m

-- | Minutes after a service day's local midnight, as UTC.
localTimeOn :: Seconds -> Day -> Int -> Maybe UTCTime
localTimeOn timeDiff day minutes = Just $ addUTCTime (fromIntegral (minutes * 60) - secondsToNominalDiffTime timeDiff) (UTCTime day 0)

-- | A session reset (test mode): the day's runs of these trips go on the driver platform, so the plan confirmed next
-- is sent as new runs. Throws when the driver platform could not be reached.
dropSessionRuns :: DMOC.MerchantOperatingCity -> Day -> [Text] -> Flow ()
dropSessionRuns _ _ [] = pure ()
dropSessionRuns moc date tripIds = do
  merchant <- CQM.findById moc.merchantId >>= fromMaybeM (MerchantNotFound moc.merchantId.getId)
  driverCityId <- moc.driverOfferMerchantOperatingCityId & fromMaybeM (InvalidRequest $ "city " <> moc.id.getId <> " has no driverOfferMerchantOperatingCityId")
  res <- CallBPPInternal.corporateDropRuns merchant.driverOfferApiKey merchant.driverOfferBaseUrl merchant.driverOfferMerchantId driverCityId CallBPPInternal.CorporateDropRunsReq {serviceDate = date, tripIds}
  logInfo $ "corporate shuttle " <> show date <> ": " <> show res.dropped <> " runs dropped of " <> show (length tripIds) <> " trips"
  unless (null res.failures) $ throwError (InternalError $ "runs not dropped on the driver platform: " <> show res.failures)

-- | A confirmed session's trips, sent to the driver platform to become runs (each with its riders' stops in stop_time
-- order and the office at office_time: office last in the morning, first in the evening). Idempotent on the driver
-- platform, so sending a session again creates only what is missing. Gives whether every trip is a run now; throws when
-- the driver platform could not be reached.
sendConfirmedTrips :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Flow Bool
sendConfirmedTrips moc date session = do
  rows <- QShuttleTrip.findAllByMerchantOperatingCityIdAndServiceDateAndSession moc.id date session
  let confirmed = [(tid, r) | r <- rows, r.status == DShuttleTrip.CONFIRMED, Just tid <- [r.tripId]]
      byTrip = HM.toList (HM.fromListWith (flip (<>)) [(tid, [r]) | (tid, r) <- confirmed])
      trips = mapMaybe plannedTrip byTrip
      -- not sent, and not counted as failures: logged so a trip or stop missing from the runs can be traced
      droppedTrips = [tid | (tid, rs) <- byTrip, isNothing (plannedTrip (tid, rs))]
      droppedStops = [(tid, r.personId.getId) | (tid, r) <- confirmed, isNothing (plannedRiderStop r)]
  unless (null droppedTrips) $
    logError $ "corporate shuttle " <> show date <> " " <> show session <> ": trips not sent (no route, office or stop with lat, lon and time): " <> show droppedTrips
  unless (null droppedStops) $
    logError $ "corporate shuttle " <> show date <> " " <> show session <> ": riders whose stop is left out of their trip's run (no stop lat, lon or time), as (trip, person): " <> show droppedStops
  if null trips
    then do
      logInfo $ "corporate shuttle " <> show date <> " " <> show session <> ": no confirmed trip to send"
      pure True
    else do
      -- a run nobody can be linked to is not sent: the session is sent again (FinaliseShuttleSessions) once it is set
      res <- sendPlannedTrips moc date trips
      logInfo $ "corporate shuttle " <> show date <> " " <> show session <> ": " <> show (length trips) <> " trips sent, " <> show res.created <> " runs created, " <> show res.existing <> " already there"
      unless (null res.failures) $ logError $ "corporate shuttle " <> show date <> " " <> show session <> ": runs not made: " <> show res.failures
      pure (null res.failures)
  where
    plannedTrip = plannedTripOf session Nothing

-- | Manual mode (control centre): the session's manual trips sent as runs, each handed to the driver ops named (by mobile
-- number) instead of being searched for. Gives the driver platform's answer: what was made and what failed.
sendManualTrips :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> [(Text, Text)] -> Flow CallBPPInternal.CorporatePlannedRunsRes
sendManualTrips moc date session drivers = do
  trips <- forM drivers $ \(tid, mobileNumber) -> do
    -- by trip id: the rows were just written and may be in KV only, which the city/date/session query does not see
    rows <- QShuttleTrip.findAllByTripIdAndServiceDate (Just tid) date
    let riders = [r | r <- rows, r.session == session, r.merchantOperatingCityId == moc.id, r.status == DShuttleTrip.CONFIRMED]
    plannedTripOf session (Just mobileNumber) (tid, riders)
      & fromMaybeM (InvalidRequest $ "trip " <> tid <> " has no rider with a stop, or no office")
  res <- sendPlannedTrips moc date trips
  logInfo $ "corporate shuttle " <> show date <> " " <> show session <> " (manual): " <> show (length trips) <> " trips sent, " <> show res.created <> " runs created, " <> show res.existing <> " already there, failures " <> show res.failures
  pure res

-- | Trips to the driver platform, to become runs (idempotent there). Not sent when no account can hold their anchors.
sendPlannedTrips :: DMOC.MerchantOperatingCity -> Day -> [CallBPPInternal.CorporatePlannedTrip] -> Flow CallBPPInternal.CorporatePlannedRunsRes
sendPlannedTrips moc date trips = do
  void $ requireRunAnchor moc.id
  merchant <- CQM.findById moc.merchantId >>= fromMaybeM (MerchantNotFound moc.merchantId.getId)
  driverCityId <- moc.driverOfferMerchantOperatingCityId & fromMaybeM (InvalidRequest $ "city " <> moc.id.getId <> " has no driverOfferMerchantOperatingCityId")
  CallBPPInternal.corporatePlannedRuns merchant.driverOfferApiKey merchant.driverOfferBaseUrl merchant.driverOfferMerchantId driverCityId CallBPPInternal.CorporatePlannedRunsReq {serviceDate = date, trips}

-- | A trip of the session as a run: its riders' stops in the order the shuttle reaches them and the office (last in the
-- morning, first in the evening). Nothing without a route, an office or a stop. A driver mobile number hands it to
-- that driver (manual mode).
plannedTripOf :: DShuttleTrip.ShuttleSession -> Maybe Text -> (Text, [DShuttleTrip.ShuttleTrip]) -> Maybe CallBPPInternal.CorporatePlannedTrip
plannedTripOf session driverMobileNumber (tid, rs) = do
  row <- listToMaybe rs
  routeCode <- row.routeId
  office <- officeStop row
  -- in the order the shuttle reaches them, read from the trip's start (a trip past midnight wraps on the clock)
  let start = tripStartMinutes rs
      reached st = onTripDay start <$> clockMinutes st.time
      stops = nubBy ((==) `on` (.code)) . sortOn reached $ mapMaybe plannedRiderStop rs
      ordered = case session of
        DShuttleTrip.MORNING -> stops <> [office]
        DShuttleTrip.EVENING -> office : stops
  guard (not (null stops))
  pure CallBPPInternal.CorporatePlannedTrip {tripId = tid, routeCode, session = show session, timeSlot = row.timeSlot, stops = ordered, seats = Just (length rs), driverMobileNumber, driverMobileCountryCode = Nothing}
  where
    officeStop r = do
      lat <- r.officeLat
      lon <- r.officeLon
      time <- r.officeTime
      pure CallBPPInternal.CorporatePlannedStop {code = fromMaybe "OFFICE" r.officeStopCode, name = r.officeName, lat, lon, time}

plannedRiderStop :: DShuttleTrip.ShuttleTrip -> Maybe CallBPPInternal.CorporatePlannedStop
plannedRiderStop r = do
  lat <- r.stopLat
  lon <- r.stopLon
  time <- r.stopTime
  pure CallBPPInternal.CorporatePlannedStop {code = fromMaybe (show lat <> "," <> show lon) r.stopCode, name = r.stopName, lat, lon, time}

-- | The run's anchor booking with a live ride on the request's BPP ride: made the first time, given a new ride when
-- the driver changed (the old ride's employees and anchor ride are closed first).
ensureAnchor :: DM.Merchant -> Id DMOC.MerchantOperatingCity -> Id DP.Person -> API.CorporateRunAssignedReq -> Flow DRB.Booking
ensureAnchor merchant cityId anchorPersonId req = do
  booking <-
    QRB.findByBPPBookingId (Id req.bppBookingId) >>= \case
      Just booking -> pure booking
      Nothing -> do
        booking <- buildAnchorBooking merchant cityId anchorPersonId req
        QRB.createBooking booking
        pure booking
  QRide.findActiveByRBId booking.id >>= \case
    Just ride | ride.bppRideId == Id req.bppRideId -> pure ()
    Just oldRide -> do
      closeRide oldRide
      createAnchorRide booking req
    Nothing -> createAnchorRide booking req
  unless (booking.status == DRB.TRIP_ASSIGNED) $ QRB.updateStatus booking.riderId booking.id DRB.TRIP_ASSIGNED
  pure booking {DRB.status = DRB.TRIP_ASSIGNED}

-- | The previous driver's ride: its employees' bookings and rides and the anchor ride are closed, so they ride on the new one.
closeRide :: DRide.Ride -> Flow ()
closeRide oldRide = do
  mbRun <- RideRun.loadRun oldRide.bppRideId
  forM_ (maybe [] RideRun.activePassengers mbRun) $ \member -> do
    QRide.updateStatus member.ride.id DRide.CANCELLED
    QRB.updateStatus member.booking.riderId member.booking.id DRB.REALLOCATED
  QRide.updateStatus oldRide.id DRide.CANCELLED
  logInfo $ "corporate run: driver changed, closed ride " <> oldRide.bppRideId.getId <> " and its employees"

buildAnchorBooking :: DM.Merchant -> Id DMOC.MerchantOperatingCity -> Id DP.Person -> API.CorporateRunAssignedReq -> Flow DRB.Booking
buildAnchorBooking merchant cityId anchorPersonId req = do
  now <- getCurrentTime
  bookingId <- generateGUID
  transactionId <- generateGUID
  pickup <- buildLocation merchant.id cityId now req.runPickup
  dropLoc <- buildLocation merchant.id cityId now req.runDrop
  let distance = convertHighPrecMetersToDistance Meter $ distanceBetweenInMeters (LatLong pickup.lat pickup.lon) (LatLong dropLoc.lat dropLoc.lon)
      tier = fromMaybe ServiceTierType.SEDAN (readMaybe (toString req.vehicleServiceTierType))
      zeroFare = Price {amount = 0, amountInt = 0, currency = INR}
  pure
    DRB.Booking
      { id = bookingId,
        transactionId = transactionId,
        bppBookingId = Just (Id req.bppBookingId),
        bppEstimateId = req.bppBookingId,
        riderId = anchorPersonId,
        merchantId = merchant.id,
        merchantOperatingCityId = cityId,
        -- the driver platform's subscriber id, as on every other booking (bpp_details is keyed by it); a driver platform
        -- that does not send it yet leaves the merchant id
        providerId = fromMaybe merchant.driverOfferMerchantId req.bppSubscriberId,
        -- the driver platform's Beckn URL (its base URL + /beckn/<merchant id>), as on every other booking: Beckn calls
        -- for the run (track) go to it
        providerUrl = merchant.driverOfferBaseUrl {baseUrlPath = baseUrlPath merchant.driverOfferBaseUrl <> "/beckn/" <> T.unpack merchant.driverOfferMerchantId},
        primaryExophone = "",
        status = DRB.TRIP_ASSIGNED,
        startTime = req.startTime,
        isScheduled = True,
        fromLocation = pickup,
        initialPickupLocation = pickup,
        bookingDetails = DRB.OneWayDetails DRB.OneWayBookingDetails {distance, isUpgradedToCab = Nothing, stops = [], toLocation = dropLoc},
        estimatedDistance = Just distance,
        estimatedFare = zeroFare,
        estimatedTotalFare = zeroFare,
        distanceUnit = Meter,
        vehicleServiceTierType = tier,
        hasStops = Just False,
        billingCategory = BillingCategory.PERSONAL,
        configInExperimentVersions = [],
        isBookingUpdated = False,
        isInsured = False,
        isPetRide = False,
        preferSafetyPlus = False,
        requiresPaymentBeforeConfirm = False,
        createdAt = now,
        updatedAt = now,
        backendAppVersion = Nothing,
        backendConfigVersion = Nothing,
        betterDriverAbortRadiusMeters = Nothing,
        bookingDepositAmount = Nothing,
        clientBundleVersion = Nothing,
        clientConfigVersion = Nothing,
        clientDevice = Nothing,
        clientId = Nothing,
        clientSdkVersion = Nothing,
        commission = Nothing,
        dashboardAgentId = Nothing,
        disabilityTag = Nothing,
        discount = Nothing,
        displayBookingId = Nothing,
        driverCancellationNotAllowed = Nothing,
        driverInsuredAmount = Nothing,
        driverPreference = Nothing,
        eligibleForBetterDriverSearch = Nothing,
        estimatedDuration = Nothing,
        estimatedStaticDuration = Nothing,
        fareSettlementType = Nothing,
        fulfillmentId = Nothing,
        initiatedBy = Nothing,
        insuredAmount = Nothing,
        isAirConditioned = Nothing,
        isDashboardRequest = Nothing,
        isMultimodalSearch = Nothing,
        isReferredRide = Nothing,
        isWhatsappRequest = Nothing,
        issuedByAddress = Nothing,
        issuedByGstin = Nothing,
        issuedById = Nothing,
        issuedByLogoUrl = Nothing,
        issuedByName = Nothing,
        issuedByTaxNo = Nothing,
        multimodalSearchRequestId = Nothing,
        numberOfCabinBags = Nothing,
        numberOfCheckInBags = Nothing,
        numberOfPassengers = Nothing,
        offersFraudCheckFailureReason = Nothing,
        parentSearchRequestLocationInfo = Nothing,
        paymentCharge = Nothing,
        paymentChargeBearer = Nothing,
        paymentInstrument = Nothing,
        paymentMethodId = Nothing,
        paymentMode = Nothing,
        paymentStatus = Nothing,
        paymentUrl = Nothing,
        pickupArea = Nothing,
        quoteId = Nothing,
        recentLocationId = Nothing,
        returnTime = Nothing,
        riderTaxRates = Nothing,
        roundTrip = Nothing,
        selectedOfferId = Nothing,
        serviceTierName = Nothing,
        serviceTierShortDesc = Nothing,
        specialLocationName = Nothing,
        specialLocationSupportNumber = Nothing,
        specialLocationTag = Nothing,
        supersededByBookingId = Nothing,
        supplierAddress = Nothing,
        supplierGSTIN = Nothing,
        supplierId = Nothing,
        supplierName = Nothing,
        supplierTaxNo = Nothing,
        tripCategory = Nothing,
        vehicleCategory = Nothing,
        vehicleIconUrl = Nothing,
        vehicleServiceTierAirConditioned = Nothing,
        vehicleServiceTierLuggageCapacity = Nothing,
        vehicleServiceTierSeatingCapacity = Nothing
      }

createAnchorRide :: DRB.Booking -> API.CorporateRunAssignedReq -> Flow ()
createAnchorRide booking req = do
  now <- getCurrentTime
  rideId <- generateGUID
  shortId <- generateShortId
  let variant = fromMaybe (DV.castServiceTierToVariant booking.vehicleServiceTierType) (readMaybe (toString req.vehicleVariant))
  let ride :: DRide.Ride
      ride =
        DRide.Ride
          { id = rideId,
            shortId = shortId,
            bookingId = booking.id,
            bppRideId = Id req.bppRideId,
            merchantId = Just booking.merchantId,
            merchantOperatingCityId = Just booking.merchantOperatingCityId,
            -- a scheduled run's ride waits for the driver to activate it at the pickup (ACTIVATED), as on the driver
            -- platform: until then its employees see an upcoming ride, not live tracking that cannot work yet
            status = if fromMaybe False req.awaitingActivation then DRide.UPCOMING else DRide.NEW,
            otp = "",
            enableOtpLessRide = Just True,
            driverName = req.driverName,
            driverMobileNumber = Just req.driverMobileNumber,
            driverMobileCountryCode = req.driverMobileCountryCode,
            vehicleNumber = req.vehicleNumber,
            vehicleModel = req.vehicleModel,
            vehicleColor = req.vehicleColor,
            vehicleVariant = variant,
            vehicleServiceTierType = Just booking.vehicleServiceTierType,
            fromLocation = booking.fromLocation,
            toLocation = case booking.bookingDetails of
              DRB.OneWayDetails details -> Just details.toLocation
              _ -> Nothing,
            stops = [],
            hasStops = Just False,
            distanceUnit = booking.distanceUnit,
            billingCategory = booking.billingCategory,
            paymentStatus = DRide.NotInitiated,
            feedbackSkipped = False,
            isInsured = False,
            isPetRide = False,
            isSafetyPlus = False,
            onlinePayment = False,
            showDriversPreviousRideDropLoc = False,
            createdAt = now,
            updatedAt = now,
            allowedEditLocationAttempts = Nothing,
            allowedEditPickupLocationAttempts = Nothing,
            assignedServiceTierName = Nothing,
            backendAppVersion = Nothing,
            backendConfigVersion = Nothing,
            cancellationChargesOnCancel = Nothing,
            cancellationFeeIfCancelled = Nothing,
            cancellationFeeImmediateCapture = Nothing,
            cancellationFeeStatus = Nothing,
            cancellationPaymentCharge = Nothing,
            cancellationPaymentChargeTaxBreakup = Nothing,
            chargeableDistance = Nothing,
            clientBundleVersion = Nothing,
            clientConfigVersion = Nothing,
            clientDevice = Nothing,
            clientId = Nothing,
            clientSdkVersion = Nothing,
            cloudType = Nothing,
            collectedFare = Nothing,
            collectedFareAt = Nothing,
            collectedFareTollPendingConfirmation = Nothing,
            commission = Nothing,
            destinationReachedAt = Nothing,
            driverAccountId = Nothing,
            driverAlternateNumber = Nothing,
            driverArrivalStatus = Nothing,
            driverArrivalTime = Nothing,
            driverCallIdentity = Nothing,
            driverImage = Nothing,
            driverPhoneNumber = Nothing,
            driverRating = Nothing,
            driverRegisteredAt = Nothing,
            driversPreviousRideDropLoc = Nothing,
            endOdometerReading = Nothing,
            endOtp = Nothing,
            estimatedEndTimeRange = Nothing,
            fare = Nothing,
            favCount = Nothing,
            insuredAmount = Nothing,
            isAlreadyFav = Nothing,
            isFreeRide = Nothing,
            isTierUpgrade = Nothing,
            offersFraudCheckFailureReason = Nothing,
            paymentCharge = Nothing,
            paymentChargeBearer = Nothing,
            pickupEtaLogicVersion = Nothing,
            pickupRouteCallCount = Nothing,
            pickupSpeedInMPS = Nothing,
            refundRequestStatus = Nothing,
            returnOtp = Nothing,
            returnStartedAt = Nothing,
            rideEndTime = Nothing,
            rideRating = Nothing,
            rideStartTime = Nothing,
            rideTags = Nothing,
            safetyCheckStatus = Nothing,
            safetyJourneyStatus = Nothing,
            sosId = Nothing,
            startOdometerReading = Nothing,
            talkedWithDriver = Nothing,
            tipAmount = Nothing,
            tollConfidence = Nothing,
            totalFare = Nothing,
            -- the driver platform's tracking URL: every employee's ride is copied from this one, so all track the driver
            trackingUrl = req.trackingUrl >>= parseBaseUrl,
            traveledDistance = Nothing,
            vehicleAge = Nothing,
            wasRideSafe = Nothing
          }
  QRide.createRide ride

buildLocation :: Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> UTCTime -> API.RideRunPoint -> Flow DL.Location
buildLocation merchantId cityId now point = do
  locId <- generateGUID
  pure
    DL.Location
      { id = locId,
        lat = point.lat,
        lon = point.lon,
        address = LocationAddress {street = Nothing, door = Nothing, city = Nothing, state = Nothing, country = Nothing, building = Nothing, areaCode = Nothing, area = Just point.address, ward = Nothing, placeId = Nothing, instructions = Nothing, title = Just point.address, extras = Nothing},
        createdAt = now,
        updatedAt = now,
        merchantId = Just merchantId,
        merchantOperatingCityId = Just cityId
      }
