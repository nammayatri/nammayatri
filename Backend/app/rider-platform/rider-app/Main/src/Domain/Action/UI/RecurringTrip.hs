-- | A rider's recurring trip (docs/backend/design/recurring-trips.md, SharedLogic.RecurringTrip.Store): the request, its
-- review, the commitment, pauses, and the rides it becomes (today: corporate shuttle seats, SharedLogic.CorporateShuttle.Sessions).
module Domain.Action.UI.RecurringTrip
  ( postRecurringTrip,
    getRecurringTrip,
    postRecurringTripCommit,
    postRecurringTripPause,
    postRecurringTripResume,
    postRecurringTripRideReschedule,
    stopItemOf,
    requirePerson,
  )
where

import qualified API.Types.UI.RecurringTrip as API
import Control.Applicative ((<|>))
import Data.Containers.ListUtils (nubOrd)
import qualified Data.Text as T
import Data.Time (dayOfWeek)
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.PassOrganization as DPassOrganization
import qualified Domain.Types.Person as DP
import qualified Domain.Types.RecurringTrip as DRT
import qualified Domain.Types.RecurringTripLeg as DRTL
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.ShuttleTrip as DShuttleTrip
import Domain.Types.TranslationKey (textAsReceived)
import qualified Environment
import Kernel.Prelude
import Kernel.Types.APISuccess (APISuccess (Success))
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified SharedLogic.CorporateMembership as SCorporate
import qualified SharedLogic.CorporateShuttle.Config as SShuttleConfig
import qualified SharedLogic.CorporateShuttle.Sessions as Sessions
import qualified SharedLogic.CorporateShuttle.TripRules as TripRules
import qualified SharedLogic.CorporateShuttle.TripStops as TS
import qualified SharedLogic.CorporateShuttle.Trips as Trips
import qualified SharedLogic.RecurringTrip.Store as Store
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.Queries.Person as QPerson
import Tools.Error
import qualified Tools.Maps as Maps

requirePerson :: Maybe (Id DP.Person) -> Environment.Flow DP.Person
requirePerson mbPersonId = do
  personId <- mbPersonId & fromMaybeM (PersonNotFound "No person found")
  QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)

-- | The rider asks for a recurring trip, or a change to the one in force: its legs (each with its places, time and, in a
-- company whose riders pick one, the stop), days and vehicle. Every request waits for ops; meanwhile the trip approved
-- before is ridden, and another request replaces it. Sending the trip in force again withdraws a pending change. The
-- request is accepted after the work-email OTP, when the email's domain belongs to a company
-- (SharedLogic.CorporateMembership).
postRecurringTrip :: (Maybe (Id DP.Person), Id DM.Merchant) -> API.RecurringTripReq -> Environment.Flow APISuccess
postRecurringTrip (mbPersonId, _) req = do
  person <- requirePerson mbPersonId
  -- the office the rider goes to (a company with more offices asks); none: their own office
  (company, _) <- SCorporate.requireCorporateOffice person req.officeId
  validateRequest req
  shuttleCfg <- SShuttleConfig.getShuttleConfig person.merchantOperatingCityId
  -- the base's stops are needed only for a leg that names one
  pickups <-
    if any (isJust . mfilter (not . T.null) . fmap T.strip . (.stopCode)) req.legs
      then do
        moc <- CQMOC.findById person.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound person.merchantOperatingCityId.getId)
        Sessions.basePickupStops moc company
      else pure []
  approved <- Store.riderApproved person.id
  legs <- forM req.legs $ \l -> do
    origin <- placeOf person "from" l.from
    destination <- placeOf person "to" l.to
    stop <- legStop shuttleCfg company pickups l
    let own = if l.direction == Just DRTL.FROM_HUB then l.to else l.from
    pure
      Store.LegInput
        { direction = l.direction,
          origin,
          destination,
          departAt = l.departAt,
          placeSource = own.locationSource,
          placeAccuracyMeters = own.accuracyMeters,
          stop
        }
  -- the vehicle they prefer (anyVehicle: none); an older app sends neither, and the one saved (theirs or ops') is kept
  let vehicle = if req.anyVehicle == Just True then Nothing else req.vehiclePreference <|> (approved >>= (.trip.vehiclePreference))
  void $ Store.request person (Just company.id) legs (nubOrd req.daysOfWeek) vehicle
  pure Success

-- | The leg's stop: one of the base's stops when given (always, in a company whose riders pick one); none when the
-- rider asks for their own location (the planner gives it a stop once ops approve).
legStop :: DRC.CorporateShuttleConfig -> DPassOrganization.PassOrganization -> [TS.TripStop] -> API.RecurringLegReq -> Environment.Flow (Maybe Store.StopInput)
legStop shuttleCfg company pickups l = case mfilter (not . T.null) (T.strip <$> l.stopCode) of
  Just code -> do
    m <- find ((== code) . (.code)) pickups & fromMaybeM (InvalidRequest "That is not one of your company's shuttle stops")
    pure (Just Store.StopInput {code = m.code, name = m.name, lat = m.lat, lon = m.lon, source = DRTL.CHOSEN})
  Nothing
    | not (SShuttleConfig.allowsAnyLocation (Just shuttleCfg) company) -> throwError $ InvalidRequest "Pick one of your company's shuttle stops"
    | otherwise -> pure Nothing

validateRequest :: API.RecurringTripReq -> Environment.Flow ()
validateRequest req = do
  when (null req.legs) $ throwError $ InvalidRequest "Add at least one leg"
  when (null req.daysOfWeek) $ throwError $ InvalidRequest "Select at least one day of the week"
  let directions = mapMaybe (.direction) req.legs
  when (length directions /= length (nubOrd directions)) $ throwError $ InvalidRequest "One leg each way"
  forM_ req.legs $ \l -> do
    checkPlace "from" l.from
    checkPlace "to" l.to
    when ((l.from.lat, l.from.lon) == (l.to.lat, l.to.lon)) $ throwError $ InvalidRequest "A leg goes from one place to another"
  where
    checkPlace end (place :: API.RecurringPlaceReq) = do
      unless (validLatLon place.lat place.lon) $ throwError $ InvalidRequest ("Invalid " <> end <> " location")
      checkGps end place.locationSource place.accuracyMeters
    validLatLon lat lon = lat >= -90 && lat <= 90 && lon >= -180 && lon <= 180 && not (lat == 0 && lon == 0)
    -- a GPS location must say how accurate it is, and be accurate enough to plan a pickup point from; else the rider is
    -- asked to search for their address instead
    checkGps end source accuracy = when (source == Just DRTL.GPS) $ case accuracy of
      Nothing -> throwError $ InvalidRequest ("The " <> end <> " GPS location has no accuracy; search for the address instead")
      Just meters
        | meters <= 0 || meters > maxGpsAccuracyMeters ->
          throwError $ InvalidRequest ("The " <> end <> " GPS location is only accurate to " <> show (round meters :: Int) <> " m; search for the address instead")
      Just _ -> pure ()

-- | Worse than this, a GPS fix could be on the wrong street.
maxGpsAccuracyMeters :: Double
maxGpsAccuracyMeters = 50

-- | The place as the rider chose it (the coordinates are never changed), with the address given or else the formatted
-- address of those coordinates.
placeOf :: DP.Person -> Text -> API.RecurringPlaceReq -> Environment.Flow Store.Place
placeOf person end p = do
  address <- case mfilter (not . T.null) (T.strip <$> p.address) of
    Just address -> pure address
    Nothing -> do
      res <- withTryCatch "recurringTrip:address" (Maps.getPlaceName person.merchantId person.merchantOperatingCityId Nothing (Maps.GetPlaceNameReq (Maps.ByLatLong (Maps.LatLong p.lat p.lon)) Nothing Nothing))
      case either (const Nothing) (\places -> listToMaybe (mapMaybe (mfilter (not . T.null) . (.formattedAddress)) places)) res of
        Just address -> pure address
        Nothing -> throwError $ InvalidRequest ("Could not find the " <> end <> " address; search for it and pick it from the list")
  pure Store.Place {lat = p.lat, lon = p.lon, address}

-- | The rider's trip in force and their open request (a change waiting for ops, or rejected), each with its legs; whether
-- their company lets them ask for their own location; the vehicles and times the form offers; when enrolment closes; and the stop they ride from now.
getRecurringTrip :: (Maybe (Id DP.Person), Id DM.Merchant) -> Environment.Flow API.RecurringTripResp
getRecurringTrip (mbPersonId, _) = do
  person <- requirePerson mbPersonId
  versions <- Store.riderTrips person.id
  shuttleCfg <- SShuttleConfig.findShuttleConfig person.merchantOperatingCityId
  mbCompany <- fmap fst <$> SCorporate.findCorporateOrg person
  -- every office of the rider's company: with more than one, the form asks which they go to
  offices <- maybe [] fst <$> SCorporate.findCorporateOffices person
  let approved = find ((== DRT.APPROVED) . (.trip.status)) versions
  currentStop <- maybe (pure Nothing) (currentStopOf person . (.legs)) approved
  currentDropStop <- maybe (pure Nothing) (currentStopOf person . filter ((== Just DRTL.FROM_HUB) . (.leg.direction)) . (.legs)) approved
  pure
    API.RecurringTripResp
      { program = mkProgram <$> mbCompany,
        offices = map mkProgram offices,
        approved = mkDetails <$> approved,
        request = mkDetails <$> Store.riderRequest versions,
        allowNewStops = maybe False (SShuttleConfig.allowsAnyLocation shuttleCfg) mbCompany,
        vehicles = maybe [] SShuttleConfig.offeredVehicles shuttleCfg,
        morningSlots = SShuttleConfig.offeredTimes (shuttleCfg >>= (.morningSlots)),
        eveningSlots = SShuttleConfig.offeredTimes (shuttleCfg >>= (.eveningSlots)),
        enrolmentClosesAt = shuttleCfg >>= (.enrolmentClosesAt),
        currentStop,
        currentDropStop
      }
  where
    -- the programme's routes in the city's corporate feed are CORP-<ORG>-…; its stops are read with GET /frfs/stations
    mkProgram (c :: DPassOrganization.PassOrganization) =
      API.RecurringProgram
        { id = c.id,
          name = c.name,
          hubAddress = c.address,
          hubLat = c.officeLat,
          hubLon = c.officeLon,
          -- every company's routes: a route takes riders of more companies and stops at each one's office
          routeCodePrefix = "CORP-"
        }

mkDetails :: Store.Trip -> API.RecurringTripDetails
mkDetails t =
  API.RecurringTripDetails
    { id = t.trip.id,
      status = t.trip.status,
      legs = map legDetails t.legs,
      daysOfWeek = t.trip.daysOfWeek,
      vehiclePreference = t.trip.vehiclePreference,
      pausedFrom = t.trip.pausedFrom,
      pausedUntil = t.trip.pausedUntil,
      committedAt = t.trip.committedAt,
      activeFrom = t.trip.activeFrom,
      -- ops typed it: shown to the rider as it is
      reviewNote = textAsReceived <$> t.trip.reviewNote,
      reviewedAt = t.trip.reviewedAt,
      submittedAt = t.trip.createdAt,
      updatedAt = t.trip.updatedAt
    }
  where
    legDetails l =
      API.RecurringLegDetails
        { id = l.leg.id,
          direction = l.leg.direction,
          from = place l.origin (l.leg.direction /= Just DRTL.FROM_HUB),
          to = place l.destination (l.leg.direction == Just DRTL.FROM_HUB),
          departAt = l.leg.departAt,
          stop = stopItemOf l.leg,
          routeCode = l.leg.baseRouteCode <|> l.leg.opsRouteCode,
          tripId = l.leg.baseTripId
        }
      where
        -- the GPS details are the rider's own end's
        place (p :: Store.Place) own = API.RecurringPlace {lat = p.lat, lon = p.lon, address = p.address, locationSource = if own then l.leg.placeSource else Nothing, accuracyMeters = if own then l.leg.placeAccuracyMeters else Nothing}

stopItemOf :: DRTL.RecurringTripLeg -> Maybe API.RecurringStop
stopItemOf leg = (\code source -> API.RecurringStop {stopCode = code, name = fromMaybe code leg.stopName, lat = leg.stopLat, lon = leg.stopLon, source}) <$> leg.stopCode <*> leg.stopSource

-- | The rider's current base stop on these legs (the first leg with one), as the saved base has it now (ops may have moved
-- or renamed it); else by the leg's own name and place for it, else by the name on their rides.
currentStopOf :: DP.Person -> [Store.Leg] -> Environment.Flow (Maybe API.RecurringStop)
currentStopOf person legs = case listToMaybe [(l, code) | l <- legs, Just code <- [l.leg.baseStopCode]] of
  Nothing -> pure Nothing
  Just (l, code) -> do
    saved <- savedStop code
    let own = mfilter ((== Just code) . (.leg.stopCode)) (Just l)
        known = ((.name) <$> saved) <|> (own >>= (.leg.stopName))
    name <- maybe (rideStopName code) (pure . Just) known
    pure $
      Just
        API.RecurringStop
          { stopCode = code,
            name = fromMaybe code name,
            lat = ((.lat) <$> saved) <|> (own >>= (.leg.stopLat)),
            lon = ((.lon) <$> saved) <|> (own >>= (.leg.stopLon)),
            source = fromMaybe DRTL.PLANNED l.leg.stopSource
          }
  where
    rideStopName code = do
      result <- withTryCatch "getRecurringTrip:rideStopName" $ do
        now <- getCurrentTime
        trips <- Trips.findAllOpenByPersonId person.id now
        pure $ listToMaybe [n | t' <- trips, t'.stopCode == Just code, Just n <- [t'.stopName], not (T.null (T.strip n))]
      pure $ either (const Nothing) identity result
    savedStop code = do
      result <- withTryCatch "getRecurringTrip:baseStop" $ do
        moc <- CQMOC.findById person.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound person.merchantOperatingCityId.getId)
        Sessions.baseStopOf moc code
      pure $ either (const Nothing) identity result

-- | The rider's trip in force, needed for what follows.
requireApproved :: Id DP.Person -> Environment.Flow Store.Trip
requireApproved personId = Store.riderApproved personId >>= fromMaybeM (InvalidRequest "Your recurring trip is not approved yet")

-- | What a pause or resume acts on: the trip in force, else the rider's first request (pausing it withdraws it).
requireApprovedOrRequest :: Id DP.Person -> Environment.Flow Store.Trip
requireApprovedOrRequest personId = do
  versions <- Store.riderTrips personId
  find ((== DRT.APPROVED) . (.trip.status)) versions <|> Store.riderRequest versions & fromMaybeM (InvalidRequest "You have no recurring trip yet")

-- | The rider accepts the trip ops offered and rides from the date: once set the date is fixed (stopping the trip clears
-- it). Their stop must be on a route (the base), and the date a weekday they ride, from tomorrow on (today's plan is fixed).
postRecurringTripCommit :: (Maybe (Id DP.Person), Id DM.Merchant) -> API.RecurringCommitReq -> Environment.Flow APISuccess
postRecurringTripCommit (mbPersonId, _) req = do
  person <- requirePerson mbPersonId
  approved <- requireApproved person.id
  case approved.trip.activeFrom of
    Just from | from == req.activeFrom -> pure Success
    Just _ -> throwError $ InvalidRequest "Your start date is set already"
    Nothing -> do
      unless (any (isJust . (.leg.baseStopCode)) approved.legs) $ throwError $ InvalidRequest "You can commit once your stop is on a route"
      timeDiff <- SShuttleConfig.cityTimeDiff person.merchantOperatingCityId
      now <- getCurrentTime
      when (req.activeFrom <= TripRules.localDay timeDiff now) $ throwError $ InvalidRequest "Pick a start date from tomorrow on"
      unless (dayOfWeek req.activeFrom `elem` approved.trip.daysOfWeek) $ throwError $ InvalidRequest "Pick a day you travel"
      Store.commit approved req.activeFrom
      pure Success

-- | Pause the trip from a date, through untilDate or (without one) until the rider resumes: they are left out of every
-- session not yet planned on those dates. Stopping it (no untilDate) also ends the commitment. Rides on sessions whose
-- cancellation window has closed stay booked (their routes are final), and the answer says how many. A first request not
-- approved yet is withdrawn by it (Store.withdrawn); it has no rides of its own, so a seat ops gave the rider by hand
-- stays. Stopping it with a discontinueReason (why the rider discontinues) ends the trip from today instead: riding again
-- takes a new request. Sent again for the same trip, it cancels the rides the first call did not get to
-- (the finalise job does too, Sessions.finishDiscontinues).
postRecurringTripPause :: (Maybe (Id DP.Person), Id DM.Merchant) -> API.RecurringPauseReq -> Environment.Flow API.RecurringPauseResp
postRecurringTripPause (mbPersonId, _) req = do
  person <- requirePerson mbPersonId
  timeDiff <- SShuttleConfig.cityTimeDiff person.merchantOperatingCityId
  now <- getCurrentTime
  when (req.fromDate < TripRules.localDay timeDiff now) $ throwError $ InvalidRequest "A pause cannot start in the past"
  whenJust req.untilDate $ \untilDate -> when (untilDate < req.fromDate) $ throwError $ InvalidRequest "A pause cannot end before it starts"
  let discontinueReason = guard (isNothing req.untilDate) *> mfilter (not . T.null) (T.strip <$> req.discontinueReason)
  (tripsCancelled, tripsKept) <- case discontinueReason of
    Just reason -> Sessions.discontinueTrip person req.recurringTripId reason
    Nothing -> do
      trip <- requireApprovedOrRequest person.id
      Store.pause trip req.fromDate req.untilDate
      if trip.trip.status == DRT.APPROVED then Sessions.cancelTripsInPause person req.fromDate req.untilDate else pure (0, 0)
  pure API.RecurringPauseResp {tripsCancelled, tripsKept}

-- | End the pause: the rider is planned again from the next session whose plan is not fixed yet (a withdrawn first
-- request waits for ops again).
postRecurringTripResume :: (Maybe (Id DP.Person), Id DM.Merchant) -> Environment.Flow APISuccess
postRecurringTripResume (mbPersonId, _) = do
  person <- requirePerson mbPersonId
  trip <- requireApprovedOrRequest person.id
  Store.resume trip
  pure Success

-- Rides --------------------------------------------------------------------------------------------------------------------
--
-- A trip's ride on a date is a booking (SharedLogic.CorporateShuttle.Trips): the app lists, shows and cancels it through
-- rideBooking/list, rideBooking/{id} and rideBooking/{id}/cancel like any scheduled ride, with the seat's stop, trip, change
-- window and reschedule options on the booking entity (seatDetails). Only the reschedule is the seat's own.

-- | Move the ride a seat booking is onto another time of its date and session, while its change window is open.
postRecurringTripRideReschedule :: (Maybe (Id DP.Person), Id DM.Merchant) -> API.RecurringRideRescheduleReq -> Environment.Flow APISuccess
postRecurringTripRideReschedule (mbPersonId, _) req = do
  person <- requirePerson mbPersonId
  Sessions.rescheduleSeat person req.bookingId req.tripId
  pure Success
