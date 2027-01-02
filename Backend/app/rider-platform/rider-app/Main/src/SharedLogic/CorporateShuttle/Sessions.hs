-- | The corporate shuttle's engine: the city's routes planned from the riders' recurring trips and published to GIMS (the
-- base), each date and session's plans (base, fixed, dynamic), their confirmation and the runs sent to the driver platform,
-- the riders' trips (cancel, reschedule, the ride card) and ops' changes to a session. The dashboard modules
-- (Domain.Action.Dashboard.AppManagement.CorporateShuttle / RecurringTrip) and the rider endpoints
-- (Domain.Action.UI.RecurringTrip / CorporateShuttle) call this; the riders come from SharedLogic.CorporateShuttle.Riders.
module SharedLogic.CorporateShuttle.Sessions
  ( findCity,
    publishedRoutesOf,
    riderSubscriptions,
    publishGtfs,
    finaliseSession,
    finaliseSessionNow,
    cancelSeat,
    cancelTripsInPause,
    discontinueTrip,
    finishDiscontinues,
    resetOpenTrips,
    basePickupStops,
    baseStopNames,
    baseStopOf,
    isFinalised,
    PlannedRoute (..),
    PlannedStop (..),
    RiderLeg (..),
    RiderTripView (..),
    TripOption (..),
    riderTripView,
    rescheduleSeat,
    tripOfSeat,
    rescheduleOptions,
    rescheduleTrip,
    sessionFirstDepartures,
    orgCode,
    sessionStatusOf,
    sessionAnalysis,
    selectSessionPlan,
    resetSessionPlan,
    markSessionInGims,
    sessionHistory,
    gimsCheckRequests,
    companyStopModes,
    setCompanyStopMode,
    sendRunsIfUnsent,
    runManualSession,
    saveRequestDecisions,
    replanSessionRides,
  )
where

import qualified API.Types.Dashboard.AppManagement.CorporateShuttle as ShuttleAPI
import qualified Codec.Archive.Zip as Zip
import Control.Applicative ((<|>))
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlphaNum, isDigit)
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Hashable (hash)
import qualified Data.IntMap.Strict as IntMap
import Data.List (elemIndex, nub, partition, sort, sortOn)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (Day, DayOfWeek, TimeOfDay (..), addDays, dayOfWeek, defaultTimeLocale, diffDays, formatTime, utctDay)
import qualified Domain.Action.UI.Registration as Registration
import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.BookingStatus as DBooking
import qualified Domain.Types.Location as DLoc
import qualified Domain.Types.Merchant as DMerchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified "this" Domain.Types.PassOrganization as DPassOrganization
import qualified Domain.Types.PassType as DPassType
import qualified "this" Domain.Types.Person as DPerson
import qualified Domain.Types.PurchasedPass as DPurchasedPass
import qualified Domain.Types.PurchasedPassPayment as DPurchasedPassPayment
import qualified Domain.Types.RecurringTrip as DRT
import qualified Domain.Types.RecurringTripLeg as DRTL
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.ServiceTierType as DVST
import qualified Domain.Types.ShuttleTrip as DShuttleTrip
import qualified Domain.Types.StopInformation as DSI
import qualified Environment
import Kernel.External.Encryption (getDbHash)
import qualified Kernel.External.Maps.Google.PolyLinePoints as PolyLinePoints
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess (APISuccess (Success))
import qualified Kernel.Types.Beckn.Context as Context
import qualified Kernel.Types.Id as Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common (Price, Seconds (..), addUTCTime, decodeFromText, encodeToText, fork, fromMaybeM, generateGUID, getCurrentTime, logError, logInfo, threadDelayMilliSec, throwError, withTryCatch)
import Lib.ShuttleRoutePlanner.RoutePlanner (ReplanPlan (..), SessionReplanConfig, bufferMaxOf, bufferWarnOf, dynamicLimits, maxPickupShiftOf, minRidersToRunOf, parsePlan, planText, selectedPlanOf, testModeOf)
import qualified Lib.ShuttleRoutePlanner.RoutePlanner as RP
import qualified SharedLogic.CorporateMembership as SCorporate
import qualified SharedLogic.CorporateShuttle.Config as SShuttleConfig
import SharedLogic.CorporateShuttle.PlanTrip (Plan, PlannedRoute (..), PlannedStop (..), plannerVersion, sessionKey)
import qualified SharedLogic.CorporateShuttle.PlanTrip as DPlanTrip
import SharedLogic.CorporateShuttle.Planning (Driving (..), Pickup (..), Rider (..), Sides (..), Traffic (..), Unserved (..), chunksOf, closestOn, driveThrough, everyInParallel, fillInTime, fleetLimits, inParallel, legRiders, matrixChunk, nearestRoad, nextDeparture, noRoadsYet, onTheWay, osrmDriving, pickupPoints, placeLabel, plannerConfigOf, riderOfLeg, roadDistances, roadMatrix, sessionReplanConfigOf, sideOf, unnamedStop, walkDistances)
import qualified SharedLogic.CorporateShuttle.Riders as Riders
import qualified SharedLogic.CorporateShuttle.TripRules as TripRules
import qualified SharedLogic.CorporateShuttle.TripStops as TS
import qualified SharedLogic.CorporateShuttle.Trips as Trips
import qualified SharedLogic.External.Nandi.FeedTrip as FeedTrip
import qualified SharedLogic.External.Nandi.Flow as NandiFlow
import qualified SharedLogic.External.Nandi.Types as NandiTypes
import qualified SharedLogic.RecurringTrip.Store as Store
import qualified SharedLogic.SharedRoute.Seats as Seats
import qualified Storage.CachedQueries.Merchant as QMerchant
import qualified Storage.CachedQueries.Person as CQPerson
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.MerchantOperatingCity as QMerchantOperatingCity
import qualified Storage.Queries.PassOrganization as QPassOrganization
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.PurchasedPassPayment as QPurchasedPassPayment
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.StopInformation as QSI
import Tools.Error
import qualified Tools.Maps as Maps
import qualified Tools.MultiModal as MM
import qualified Tools.Notifications as Notify

findCity :: Id.ShortId DMerchant.Merchant -> Context.City -> Environment.Flow DMOC.MerchantOperatingCity
findCity merchantShortId opCity =
  QMerchantOperatingCity.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (InvalidRequest "Merchant Operating City not found")

-- | The city's corporate shuttle routes, planned from the interest forms (the same plan the GTFS download gives): each
-- with its stops in order and its trips with the days they run. With a day (e.g. monday), only the routes that run that
-- day, with that day's trips and riders.
publishedRoutesOf :: Id.ShortId DMerchant.Merchant -> Context.City -> Maybe Text -> Maybe Bool -> Maybe Day -> Maybe DShuttleTrip.ShuttleSession -> Environment.Flow ShuttleAPI.ShuttlePublishedRoutesResp
publishedRoutesOf merchantShortId opCity mbDay mbSubscribedOnly mbServiceDate mbSession = do
  merchantOperatingCity <- findCity merchantShortId opCity
  planned <- case (mbServiceDate, mbSession) of
    (Just date, Just session) -> sessionPlan merchantOperatingCity date session
    _ -> planCity merchantOperatingCity (fromMaybe False mbSubscribedOnly)
  gone <- case (mbServiceDate, mbSession) of
    (Just date, Just session) -> cancelledRunsOf merchantOperatingCity.id date session
    _ -> pure Map.empty
  runs <- case (mbServiceDate, mbSession) of
    (Just date, Just session) -> Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession merchantOperatingCity.id date session >>= runsOfTrips
    _ -> pure Map.empty
  let -- a trip ops cancelled stays in the list, to be restored; the plan has it no more once finalised
      inPlan = [baseTripId t.tripId | (_, ts) <- planned, t <- ts]
      struckOut = [(run.cancelledRoute {stops = [st {stopRiders = []} | st <- run.cancelledRoute.stops]}, [mkTripRow merchantOperatingCity run.cancelledAt run.cancelledRoute.routeCode run.cancelledTrip (dayName date) (tripDeparture run.cancelledRoute run.cancelledTrip) 0]) | Just date <- [mbServiceDate], (tid, run) <- Map.toList gone, tid `notElem` inPlan]
      asItStands :: ShuttleAPI.ShuttlePublishedTripInfo -> ShuttleAPI.ShuttlePublishedTripInfo
      movedOff run = [ShuttleAPI.ShuttleMovedRider {ShuttleAPI.personId = Id.Id rider, ShuttleAPI.stopCode = stop} | (rider, stop) <- fromMaybe [] run.cancelledMoved]
      asItStands t = t {ShuttleAPI.tripCancelled = if Map.member (baseTripId t.tripId) gone then Just True else Nothing, ShuttleAPI.movedRiders = movedOff <$> Map.lookup (baseTripId t.tripId) gone, ShuttleAPI.runStatus = (\TripRun {runStatus = status} -> status) <$> (Map.lookup t.tripId runs <|> Map.lookup (baseTripId t.tripId) runs)}
      published :: ShuttleAPI.ShuttlePublishedRoute -> ShuttleAPI.ShuttlePublishedRoute
      published r = r {ShuttleAPI.trips = map asItStands r.trips, ShuttleAPI.shape = r.shape}
      day = mfilter (not . T.null) (T.toLower . T.strip <$> (mbDay <|> (show . dayOfWeek <$> mbServiceDate)))
      shown = [(r, ts) | (r, all') <- planned <> struckOut, let ts = filter (\t -> maybe True (== t.day) day) all', not (null ts)]
  -- of the city's routes only: a session's are for the riders coming
  unserved <- if isNothing mbServiceDate && mbSubscribedOnly /= Just True then unservedRiders merchantOperatingCity planned else pure []
  planner <- getPlannerConfig merchantOperatingCity
  vehicles <- SShuttleConfig.getVehicles merchantOperatingCity.id
  riders <- Riders.corporateRiders merchantOperatingCity
  let homesOn session = Map.fromList [(Riders.riderKey r, h) | r <- riders, Just h <- [Riders.homeOn session r]]
      (morningHomes, eveningHomes) = (homesOn DShuttleTrip.MORNING, homesOn DShuttleTrip.EVENING)
      -- the riders' homes the way a route goes
      homesFor r = if r.routeKind == RP.routeKindText RP.ToOffice then morningHomes else eveningHomes
  -- who could be put on a stop: every rider, an open request standing in for their trip
  candidates <-
    if isJust mbServiceDate
      then pure []
      else do
        rows <- Store.cityRows merchantOperatingCity.id Nothing Nothing
        concatMap snd <$> Riders.ridersByCompanyWithTrial merchantOperatingCity (Set.fromList [t.riderId.getId | t <- rows, Store.awaitsOps t])
  let nearTo :: PlannedRoute -> PlannedStop -> [(Riders.ShuttleRider, Maps.LatLong)]
      nearTo r st = [(c, h) | not st.isOffice, c <- candidates, let session = if r.routeKind == "TO_OFFICE" then DShuttleTrip.MORNING else DShuttleTrip.EVENING, Riders.ridesWay session c, Just h <- [Riders.homeOn session c], RP.metersBetween h (stopPlace st) <= 3 * planner.walkMeters]
  walkOf <- walksTo merchantOperatingCity ([(h, st) | (r, _) <- shown, st <- r.stops, not st.isOffice, rider <- st.stopRiders, Just h <- [Map.lookup rider (homesFor r)]] <> [(h, st) | (r, _) <- shown, st <- r.stops, (_, h) <- nearTo r st])
  let walksHere :: PlannedRoute -> PlannedStop -> Maybe [ShuttleAPI.ShuttleStopWalk]
      walksHere r st = if isJust mbServiceDate || st.isOffice then Nothing else Just [ShuttleAPI.ShuttleStopWalk {ShuttleAPI.personId = c.personId, ShuttleAPI.meters = metres} | (c, h) <- nearTo r st, Just metres <- [walkOf h st]]
  directOf <- directDrives merchantOperatingCity homesFor (map fst planned)
  pure
    ShuttleAPI.ShuttlePublishedRoutesResp
      { ShuttleAPI.feedKey = Just (SShuttleConfig.corpFeedKey merchantOperatingCity),
        ShuttleAPI.maxWalkMeters = Just (round planner.walkMeters),
        ShuttleAPI.routes = [published (mkPublishedRoute vehicles (\rider st -> (`walkOf` st) =<< Map.lookup rider (homesFor r)) (directOf r) (walksHere r) r ts) | (r, ts) <- shown],
        ShuttleAPI.unserved = unserved
      }

-- | The approved riders with no stop on the city's routes one way or both (the planner could not serve them, they were
-- approved after it ran, their approved change moved them, or their stop is gone from GIMS), with their names, companies
-- and homes: ops give them a stop.
unservedRiders :: DMOC.MerchantOperatingCity -> Plan -> Environment.Flow [ShuttleAPI.ShuttleUnservedRider]
unservedRiders merchantOperatingCity plan = do
  approved <- Riders.corporateRiders merchantOperatingCity
  onBase <- isJust <$> loadBase merchantOperatingCity
  let without r = [way | (session, way) <- [(DShuttleTrip.MORNING, "morning"), (DShuttleTrip.EVENING, "evening")], needsStop onBase plan session r] :: [Text]
      noStop (r :: Riders.ShuttleRider) = case without r of
        [] -> Nothing
        ways
          | null r.trip.trip.daysOfWeek -> Just (Unserved (Riders.riderKey r) "FORM_INCOMPLETE" "The trip has no days")
          | otherwise -> Just (Unserved (Riders.riderKey r) "NOT_PLANNED" ("Approved, but has no " <> T.intercalate " or " ways <> " stop: assign one"))
      unserved = mapMaybe noStop approved
  if null unserved
    then pure []
    else do
      byCompany <- Riders.ridersByCompany merchantOperatingCity
      let riders = concatMap snd byCompany
          companyNames = Map.fromList [(c.id, c.name) | (c, _) <- byCompany]
          byPerson = Map.fromList [(Riders.riderKey r, r) | r <- riders]
      names <- Riders.employeeNames (map (.personId) riders)
      pure
        [ ShuttleAPI.ShuttleUnservedRider
            { ShuttleAPI.personId = Id.Id u.unservedRider,
              ShuttleAPI.employeeName = Map.lookup (Id.Id u.unservedRider) names,
              ShuttleAPI.companyName = r >>= \x -> Map.lookup x.companyId companyNames,
              ShuttleAPI.homeAddress = r >>= Riders.homeAddressOf,
              ShuttleAPI.homeLat = (.lat) <$> home,
              ShuttleAPI.homeLon = (.lon) <$> home,
              ShuttleAPI.reason = u.unservedReason,
              ShuttleAPI.detail = u.unservedDetail
            }
          | u <- unserved,
            let r = Map.lookup u.unservedRider byPerson
                home = r >>= Riders.homeOn DShuttleTrip.MORNING
        ]

-- | Whether the rider rides that way and has no stop for it on these routes. On the saved base a change approved at another
-- place has no stop yet, though the rider rides the old one until ops give them one.
needsStop :: Bool -> Plan -> DShuttleTrip.ShuttleSession -> Riders.ShuttleRider -> Bool
needsStop onBase plan session r = Riders.ridesWay session r && (not seated || (onBase && isNothing (Riders.basePlaceOn session r) && isNothing (Riders.opsPlaceOn session r)))
  where
    seated = or [Riders.riderKey r `elem` ids | (route, _) <- plan, ((tid, _), ids) <- Map.toList route.tripRiders, (snd <$> Map.lookup tid route.tripSlots) == Just (sessionDirection session)]

-- | The walks from homes to stops, in metres along the streets (walkDistances): Google's when a plan or a moved stop
-- (askMovedWalks) asked for it, else OSRM's; looking at the routes bills nothing.
walksTo :: DMOC.MerchantOperatingCity -> [(Maps.LatLong, PlannedStop)] -> Environment.Flow (Maps.LatLong -> PlannedStop -> Maybe Int)
walksTo merchantOperatingCity pairs = do
  let key :: Maps.LatLong -> PlannedStop -> (Int, Int, Int, Int)
      key h st = (round (h.lat * 1e5), round (h.lon * 1e5), round (st.lat * 1e5), round (st.lon * 1e5))
      wanted = Map.toList (Map.fromList [(key h st, (h, Maps.LatLong st.lat st.lon)) | (h, st) <- pairs])
  walks <- walkDistances Nothing merchantOperatingCity (map snd wanted)
  let known = Map.fromList (zip (map fst wanted) (map round walks))
  pure (\h st -> Map.lookup (key h st) known)

-- | Google's walks from home for the riders of every stop now at another place on its route (or new on it), asked for as
-- the change is saved and kept (walkDistances): the routes read after it show them (walksTo). A walk that cannot be had
-- never fails the change. before: the routes as they were.
askMovedWalks :: DMOC.MerchantOperatingCity -> Plan -> [PlannedRoute] -> Environment.Flow ()
askMovedWalks merchantOperatingCity before after = do
  let spotsBefore = Map.fromListWith (<>) [(baseRouteCode route.routeCode, map spotOf route.stops) | (route, _) <- before]
      movedStops = [(route, st) | route <- after, Just spots <- [Map.lookup (baseRouteCode route.routeCode) spotsBefore], st <- route.stops, not st.isOffice, spotOf st `notElem` spots]
  unless (null movedStops) $ do
    asked <- withTryCatch "corporateShuttle:movedWalks" $ do
      riders <- Riders.corporateRiders merchantOperatingCity
      let byKey = Map.fromList [(Riders.riderKey r, r) | r <- riders]
          sessionOf :: PlannedRoute -> DShuttleTrip.ShuttleSession
          sessionOf route = if route.routeKind == "TO_OFFICE" then DShuttleTrip.MORNING else DShuttleTrip.EVENING
          pairs = [(home, stopPlace st) | (route, st) <- movedStops, rider <- st.stopRiders, Just r <- [Map.lookup rider byKey], Just home <- [Riders.homeOn (sessionOf route) r]]
      unless (null pairs) $ void (walkDistances (Just ("CorporateShuttle:GoogleUnits:" <> merchantOperatingCity.id.getId)) merchantOperatingCity pairs)
    either (\err -> logError ("Corporate shuttle: the walks to the moved stops were not read: " <> show err)) pure asked
  where
    spotOf :: PlannedStop -> (Integer, Integer)
    spotOf st = (round (st.lat * 1e5), round (st.lon * 1e5))

-- | Each rider's straight-drive minutes between home (else their stop) and each office, by the city's maps.
directDrives :: DMOC.MerchantOperatingCity -> (PlannedRoute -> Map.Map Text Maps.LatLong) -> [PlannedRoute] -> Environment.Flow (PlannedRoute -> Text -> PlannedStop -> Maybe Int)
directDrives merchantOperatingCity homesFor routes = do
  let toOffice route = route.routeKind == RP.routeKindText RP.ToOffice
      placeOf st = Maps.LatLong st.lat st.lon
      -- the drive from home, then the one from the stop
      drivesOf route rider st = [if toOffice route then (p, placeOf office) else (placeOf office, p) | office <- take 1 (filter (.isOffice) route.stops), p <- maybeToList (Map.lookup rider (homesFor route)) <> [placeOf st]]
      spot p = (round (p.lat * 1e5) :: Int, round (p.lon * 1e5) :: Int)
      key (a, b) = (spot a, spot b)
      wanted morning = [pair | r <- routes, toOffice r == morning, st <- r.stops, not st.isOffice, rider <- st.stopRiders, pair <- drivesOf r rider st]
  known <- forM [True, False] $ \morning -> do
    let pairs = Map.elems (Map.fromList [(key pair, pair) | pair <- wanted morning])
        officeOf (a, b) = if morning then b else a
        homeOf (a, b) = if morning then a else b
        offices = Map.elems (Map.fromList [(spot (officeOf pair), officeOf pair) | pair <- pairs])
    tables <- forM offices $ \office -> do
      let homes = nubOrdOn spot [homeOf pair | pair <- pairs, spot (officeOf pair) == spot office]
      concat <$> forM (chunksOf matrixChunk homes) (\these -> if morning then roadDistances merchantOperatingCity Maps.CAR these [office] else roadDistances merchantOperatingCity Maps.CAR [office] these)
    pure [((morning, key pair), round (secs / 60)) | (pair, (secs, _)) <- concat tables]
  let minutesOf = Map.fromList (concat known)
  pure (\route rider st -> listToMaybe (mapMaybe (\pair -> Map.lookup (toOffice route, key pair) minutesOf) (drivesOf route rider st)))

-- | A planned route as the dashboard shows it, with the vehicle it runs with ('routeTier'). walkOf: a rider's walk to a
-- stop, when it is known; directOf: their drive straight there, when it is; walksHere: the walks to a stop of all who live near.
mkPublishedRoute :: SShuttleConfig.Vehicles -> (Text -> PlannedStop -> Maybe Int) -> (Text -> PlannedStop -> Maybe Int) -> (PlannedStop -> Maybe [ShuttleAPI.ShuttleStopWalk]) -> PlannedRoute -> [DPlanTrip.PlanTrip] -> ShuttleAPI.ShuttlePublishedRoute
mkPublishedRoute vehicles walkOf directOf walksHere route timetable =
  ShuttleAPI.ShuttlePublishedRoute
    { ShuttleAPI.routeCode = route.routeCode,
      ShuttleAPI.routeType = route.routeKind,
      ShuttleAPI.distanceMeters = Just route.distanceMeters,
      ShuttleAPI.durationMinutes = (.minutesFromStart) <$> lastMay route.stops,
      ShuttleAPI.shortName = T.replace "-" " " (T.drop 5 route.routeCode),
      ShuttleAPI.name = route.name,
      ShuttleAPI.tripCount = Just (length trips),
      ShuttleAPI.firstDeparture = (.departure) <$> listToMaybe trips,
      ShuttleAPI.stops = zipWith mkStop [1 ..] route.stops,
      ShuttleAPI.trips = trips,
      ShuttleAPI.passOrganizationId = route.passOrganizationId,
      ShuttleAPI.shape = route.shape,
      ShuttleAPI.vehicle = routeTier vehicles route
    }
  where
    trips = mkTrips route.tripSlots timetable
    mkStop seqNum stop =
      ShuttleAPI.ShuttlePublishedStop
        { ShuttleAPI.stopCode = stop.stopCode,
          ShuttleAPI.name = stop.name,
          ShuttleAPI.lat = stop.lat,
          ShuttleAPI.lon = stop.lon,
          ShuttleAPI.sequence = seqNum,
          ShuttleAPI.minutesFromStart = Just stop.minutesFromStart,
          ShuttleAPI.riders = if stop.isOffice then Nothing else Just stop.stopRiders,
          ShuttleAPI.riderDirectMinutes = if stop.isOffice then Nothing else Just (map (`directOf` stop) stop.stopRiders),
          ShuttleAPI.riderWalkMeters = if stop.isOffice then Nothing else mapM (`walkOf` stop) stop.stopRiders,
          ShuttleAPI.isOffice = Just stop.isOffice,
          ShuttleAPI.walks = walksHere stop
        }

-- | The route's trips from its timetable rows (one row per trip and day), in departure order, days in week order.
mkTrips :: Map.Map Text (Text, Text) -> [DPlanTrip.PlanTrip] -> [ShuttleAPI.ShuttlePublishedTripInfo]
mkTrips slots rows =
  [ ShuttleAPI.ShuttlePublishedTripInfo
      { ShuttleAPI.tripId = tripId,
        ShuttleAPI.departure = maybe "" (.departure) (listToMaybe tripRows),
        ShuttleAPI.days = sortOn dayIndex (map (.day) tripRows),
        ShuttleAPI.riders = maximum (0 : map (.riders) tripRows),
        ShuttleAPI.slot = fst <$> Map.lookup tripId slots,
        ShuttleAPI.direction = snd <$> Map.lookup tripId slots,
        ShuttleAPI.tripCancelled = Nothing,
        ShuttleAPI.movedRiders = Nothing,
        ShuttleAPI.runStatus = Nothing
      }
    | (tripId, tripRows) <- sortOn (fmap (.departure) . listToMaybe . snd) (Map.toList (Map.fromListWith (<>) [(r.tripId, [r]) | r <- rows]))
  ]

-- Planning ------------------------------------------------------------------------------------------------------------
-- From one company's interest forms (the shuttle-route-planner library, Lib.ShuttleRoutePlanner.RoutePlanner, has the
-- algorithms; SharedLogic.CorporateShuttle.Planning asks the city's maps service and GTFS feeds for what they need):
--   pickup points  shared by both directions (each rider's own place each way: one point both ways for a rider dropped
--                  where they are picked up) and every day: a transit stop from the city's GTFS or a main road (told by
--                  the road network's own speed on it, not by names), never a side street or a doorstep. Neighbours share
--                  the point they can all walk to, within the walking limit (transit stops first); someone with none
--                  within it, or with nobody else living nearby, is left off
--   routes         one set for every slot and day, so a route keeps its id whenever it runs: Clarke-Wright savings, moves
--                  between routes and VND stop order on the road travel times both ways, joining points while it saves
--                  driving and no slot has more riders than its vehicle's seats; a group runs as a loop (office, stops,
--                  office) or straight (to the office, and from it), whichever its geography suits
--   shuttles       two slots each way for the whole city, the half-hour pair that best fits everyone's times on the forms;
--                  everyone rides the slot nearer their time; a route runs one shuttle in each slot it has riders in (more
--                  at the same time only when one stop alone has more riders than seats), reaching the office at the
--                  morning slot and leaving it at the evening slot
--   coming         the riders subscribed and coming keep the interest forms' routes, the same route, stop and trip ids
--                  (a morning route and an evening route have their own ids): only the stops, trips and routes nobody
--                  coming uses are taken off (comingPlan)
--   roads          the shuttle never drives into a road and back out the same way: such a stop moves to where that road
--                  leaves the route, and stops that end up together are one; a stop is named after its transit stop or
--                  its address

weekDays :: [Text]
weekDays = ["monday", "tuesday", "wednesday", "thursday", "friday", "saturday", "sunday"]

dayIndex :: Text -> Int
dayIndex d = fromMaybe 7 (elemIndex d weekDays)

-- | The vehicle a route runs with: the one ops set on it in GIMS (the route's tag, a service tier), else the planner's,
-- the smallest of the city's shuttle vehicles (corporate_shuttle_config.vehicles) that seats its fullest trip. Its seats are sold and its run made with
-- this service tier (the driver platform's SharedRoute fare product of the tier). The route decides: a rider's own
-- vehicle preference is a hint for ops only.
routeTier :: SShuttleConfig.Vehicles -> PlannedRoute -> DVST.ServiceTierType
routeTier vehicles route = fromMaybe (SShuttleConfig.vehicleFor vehicles (maximum (0 : map length (Map.elems route.tripRiders)))) route.vehicleServiceTier

-- | Every company's routes in the city, each with its trips (one row per trip and day), planned from the interest forms.
-- A company without an office location has no routes yet.
-- subscribedOnly: only the riders subscribed and coming (their latest pass term Active). The routes stay the interest
-- forms' routes, with the same route and trip ids (a subscription is saved with its route id, and its trips are booked
-- by trip id all month): someone who cancels only takes their stop off the route when nobody else coming uses it, and a
-- route nobody coming uses is not run (comingPlan).
planCity :: DMOC.MerchantOperatingCity -> Bool -> Environment.Flow [(PlannedRoute, [DPlanTrip.PlanTrip])]
planCity merchantOperatingCity True = do
  shuttleCfg <- SShuttleConfig.getShuttleConfig merchantOperatingCity.id
  full <- planCity merchantOperatingCity False
  riders <- Riders.corporateRiders merchantOperatingCity
  let coming = Set.fromList (map Riders.riderKey (comingRiders shuttleCfg riders))
  let isComing _ _ r = Set.member r coming
      fingerprint = hash (show (Set.toList coming, [(r.routeCode, map (\st -> (st.stopCode, st.name)) r.stops, Map.keys r.tripSlots) | (r, _) <- full]) :: Text)
      cacheKey = "CorporateShuttle:Plan:" <> planVersion <> ":coming:" <> merchantOperatingCity.id.getId <> ":" <> settingsKey shuttleCfg <> ":" <> show fingerprint
  Redis.safeGet cacheKey >>= \case
    Just cached -> pure cached
    Nothing -> do
      planned <- comingPlan merchantOperatingCity isComing full
      Redis.setExp cacheKey planned (24 * 3600)
      pure planned
planCity merchantOperatingCity False = do
  (fromBase, planned) <- plannedCity merchantOperatingCity
  -- (one the routes have as it is stays as it was saved)
  let there (rider, _, leg) = or [st.stopCode == leg.handStop && rider `elem` st.stopRiders | (route, _) <- planned, route.routeCode == leg.handRoute, st <- route.stops]
  placed <- filter (not . there) <$> handPlacedOf merchantOperatingCity
  if null placed
    then pure planned
    else do
      laid <- withHandPlacedFor merchantOperatingCity placed planned
      now <- getCurrentTime
      pure (if fromBase then keepEmptyTrips (mkTripRow merchantOperatingCity now) planned laid else laid)

-- | The base's trips stay on its routes when moving riders by hand leaves them empty.
keepEmptyTrips :: (Text -> Text -> Text -> Int -> Int -> DPlanTrip.PlanTrip) -> Plan -> Plan -> Plan
keepEmptyTrips mkRow before after = [(route, rows <> emptied route rows) | (route, rows) <- after]
  where
    emptied :: PlannedRoute -> [DPlanTrip.PlanTrip] -> [DPlanTrip.PlanTrip]
    emptied route rows =
      [ if map (.stopCode) old.stops == map (.stopCode) route.stops
          then row {DPlanTrip.riders = 0}
          else mkRow route.routeCode row.tripId row.day (tripDeparture route row.tripId) 0
        | (old, oldRows) <- before,
          old.routeCode == route.routeCode,
          row <- oldRows,
          row.tripId `notElem` map (.tripId) rows
      ]

-- | The city's routes before ops' hand placements ('planCity' lays those over them), and whether they are the base saved
-- (none while there is no base). Looking never plans the city: ops do, with Plan base routes (gimsCheckRequests).
plannedCity :: DMOC.MerchantOperatingCity -> Environment.Flow (Bool, Plan)
plannedCity merchantOperatingCity = do
  companies <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id DPassType.RegularPass
  let corporate = filter (\c -> not (null c.emailDomains)) companies
  forM_ corporate $ \c ->
    when (any (\o -> o.id /= c.id && orgCode o.name == orgCode c.name && not (SCorporate.sameCompany o c)) corporate) $
      throwError $
        InvalidRequest ("Two companies in this city get the same route code " <> orgCode c.name <> "; rename one of them")
  maybe (False, []) (\base -> (True, base.savedShown)) <$> loadBase merchantOperatingCity

-- | Every trip with a vehicle the city has free in its slot that takes its riders (from its fewest to its seats), the
-- fullest trips first: its route's vehicle when that does, else the smallest. A route runs with one vehicle, so trips that
-- need another are a route of their own. A trip no vehicle is left for is not run; its riders are named, with why.
assignVehicles :: (Text -> Text -> Text -> Int -> Int -> DPlanTrip.PlanTrip) -> SShuttleConfig.Vehicles -> Plan -> (Plan, [Unserved])
assignVehicles mkRow vehicles plan = (concat (reverse withVehicles), nubOrdOn (\u -> (u.unservedRider, u.unservedReason)) notRun)
  where
    ridersOf' :: PlannedRoute -> Text -> [[Text]]
    ridersOf' route tid = [ids | ((t, _), ids) <- Map.toList route.tripRiders, t == tid]
    trips = sortOn (\(load, _, _, _) -> Down load) [(maximum (0 : map length (ridersOf' route tid)), slot, route, tid) | (route, _) <- plan, (tid, slot) <- Map.toList route.tripSlots]
    (tierOfTrip, _, _) = foldl give (Map.empty, Map.empty, Map.empty) trips
    give (given, free, routeVehicle) (load, slot, route, tid) =
      case TripRules.takeVehicle (Map.lookup route.routeCode routeVehicle) load (Map.findWithDefault (NE.toList vehicles) slot free) of
        Just (tier, rest) -> (Map.insert tid tier given, Map.insert slot rest free, Map.insertWith (\_ first' -> first') route.routeCode tier routeVehicle)
        Nothing -> (given, free, routeVehicle)
    notRun =
      [ Unserved rider "NO_VEHICLE" (slot <> (if dir == "TO_OFFICE" then " to office" else " from office") <> ": no vehicle available for " <> show load <> " riders")
        | (load, (slot, dir), route, tid) <- trips,
          Map.notMember tid tierOfTrip,
          rider <- nubOrd (concat (ridersOf' route tid))
      ]
    (withVehicles, _) = foldl byVehicle ([], Set.fromList [route.routeCode | (route, _) <- plan]) plan
    byVehicle (done, codes) (route, rows) =
      let tiers = nub (mapMaybe (`Map.lookup` tierOfTrip) (Map.keys route.tripSlots))
          prefix = T.dropWhileEnd isDigit route.routeCode
          ownCodes = take (length tiers - 1) (filter (`Set.notMember` codes) [prefix <> show n | n <- [1 :: Int ..]])
       in ([onVehicle route rows code tier | (code, tier) <- zip (route.routeCode : ownCodes) tiers] : done, Set.union codes (Set.fromList ownCodes))
    onVehicle :: PlannedRoute -> [DPlanTrip.PlanTrip] -> Text -> DVST.ServiceTierType -> (PlannedRoute, [DPlanTrip.PlanTrip])
    onVehicle route rows code tier =
      let its tid = Map.lookup tid tierOfTrip == Just tier
          -- a trip's id starts with its route's code
          idOf tid = code <> T.drop (T.length route.routeCode) tid
          riding = Map.fromList [((idOf tid, day), ids) | ((tid, day), ids) <- Map.toList route.tripRiders, its tid]
          aboard = Set.fromList (concat (Map.elems riding))
          route' =
            PlannedRoute
              { routeCode = code,
                routeKind = route.routeKind,
                passOrganizationId = route.passOrganizationId,
                name = route.name,
                vehicleServiceTier = Just tier,
                stops = [st {stopRiders = filter (`Set.member` aboard) st.stopRiders} | st <- route.stops],
                shape = route.shape,
                distanceMeters = route.distanceMeters,
                tripSlots = Map.fromList [(idOf tid, slot) | (tid, slot) <- Map.toList route.tripSlots, its tid],
                tripRiders = riding
              }
       in (route', recount mkRow route' rows)

-- | One slot's runs within the vehicles there are: when the vehicles of a size run out, the riders of the runs left
-- without one are put together again (fill) for the sizes still there. A run nothing takes is given as it is.
withinFleet :: SShuttleConfig.Vehicles -> RP.PlannerLimits -> (RP.PlannerLimits -> [Text] -> Environment.Flow [([Int], [Text])]) -> [([Int], [Text])] -> Environment.Flow [([Int], [Text])]
withinFleet vehicles lim fill = go (NE.toList vehicles)
  where
    go fleet runs = do
      let (seated, without, rest) = foldl give ([], [], fleet) (sortOn (Down . length . snd) runs)
          sizes vs = [v.serviceTier | v <- vs, v.count /= Just 0]
      if null without || null (sizes rest) || sizes rest == sizes fleet
        then pure (seated <> without)
        else (seated <>) <$> (go rest =<< fill (fleetLimits rest lim) (concatMap snd without))
    give (seated, without, free) run = case TripRules.takeVehicle Nothing (length (snd run)) free of
      Just (_, rest) -> (seated <> [run], without, rest)
      Nothing -> (seated, without <> [run], free)

-- | The plan of a few riders (gimsCheckRequests), kept for ten minutes under what it is made from. It is
-- made on its own (up to a minute or two); meanwhile the request says it is still planning and the control centre asks again.
planTrial :: DMOC.MerchantOperatingCity -> Text -> Environment.Flow ShuttleAPI.ShuttleStopGimsCheckResp -> Environment.Flow ShuttleAPI.ShuttleStopGimsCheckResp
planTrial merchantOperatingCity madeFrom planIt = do
  shuttleCfg <- SShuttleConfig.getShuttleConfig merchantOperatingCity.id
  let cacheKey = "CorporateShuttle:Trial:" <> planVersion <> ":" <> merchantOperatingCity.id.getId <> ":" <> settingsKey shuttleCfg <> ":" <> show (hash madeFrom)
  Redis.safeGet cacheKey >>= \case
    Just cached -> pure cached
    Nothing -> do
      let lockKey = "CorporateShuttle:Planning:" <> cacheKey
      started <- Redis.tryLockRedis lockKey 900
      when started . fork "corporateShuttle:trialPlan" $ do
        result <- withTryCatch "shuttleRoutes:trialPlan" (planIt >>= \made -> Redis.setExp cacheKey made 600)
        either (\err -> logError ("Corporate shuttle: trial planning failed: " <> show err)) pure result
        Redis.unlockRedis lockKey
      waitForTrial cacheKey (20 :: Int)
  where
    waitForTrial cacheKey n =
      Redis.safeGet cacheKey >>= \case
        Just cached -> pure cached
        Nothing
          | n <= 0 -> throwError (InvalidRequest planningMessage)
          | otherwise -> liftIO (threadDelay 500000) >> waitForTrial cacheKey (n - 1)

-- | The city's planner settings.
getPlannerConfig :: DMOC.MerchantOperatingCity -> Environment.Flow RP.PlannerConfig
getPlannerConfig merchantOperatingCity = plannerConfigOf <$> SShuttleConfig.getShuttleConfig merchantOperatingCity.id

-- | The settings as a kept plan's key has them: a plan made by others is not used.
plannerKey :: RP.PlannerConfig -> Text
plannerKey planner = show (hash (T.replace (", rules = " <> show planner.rules) ownRules (show planner)))
  where
    -- rules the city left as they are by default are not in the key
    ownRules = if planner.rules == RP.defaultPlannerRules then "" else show planner.rules

-- | The settings a plan is made by, the vehicles and how many there are of each with them: a change of any plans again.
settingsKey :: DRC.CorporateShuttleConfig -> Text
settingsKey shuttleCfg = plannerKey (plannerConfigOf shuttleCfg) <> "-" <> show (hash (show (fromMaybe [] shuttleCfg.vehicles) :: Text))

-- | What a request says while the routes are still being planned (the control centre matches on it and asks again).
planningMessage :: Text
planningMessage = "The shuttle routes are still being planned; they will show in a minute"

-- | Bumped whenever the planner changes, so a plan cached by an older planner is not used.
planVersion :: Text
planVersion = "v50"

-- | The slot times each way (minutes after midnight).
data DaySlots = DaySlots {morningSlots :: [Int], eveningSlots :: [Int]}

-- | Routes for a company's riders, with riders of nearby offices of other companies; a route stops at each rider's
-- office. Each rider gets a pickup each way (legRiders); the route's riders are the employees.
planCompany :: DMOC.MerchantOperatingCity -> RP.PlannerConfig -> SShuttleConfig.Vehicles -> DaySlots -> (Bool -> Maybe Traffic) -> (Text -> Maybe DPassOrganization.PassOrganization) -> Int -> DPassOrganization.PassOrganization -> [Rider] -> Environment.Flow ([(PlannedRoute, [DPlanTrip.PlanTrip])], [Unserved])
planCompany merchantOperatingCity planner vehicles slots trafficFor companyOf firstNo company riders = do
  (routes, unserved) <- planEachWay merchantOperatingCity planner vehicles slots trafficFor companyOf firstNo company (legRiders riders)
  pure
    ( [(asEmployees r, rows) | (r, rows) <- routes],
      nubOrdOn (\u -> (u.unservedRider, u.unservedReason)) [u {unservedRider = riderOfLeg u.unservedRider} | u <- unserved]
    )
  where
    asEmployees r = r {stops = [st {stopRiders = nubOrd (map riderOfLeg st.stopRiders)} | st <- r.stops], tripRiders = Map.map (nubOrd . map riderOfLeg) r.tripRiders}

-- | planCompany for riders with one place each (legRiders).
-- firstNo: the number of its first route (CORP-SHUTTLE-<firstNo>), so the routes of every cluster have codes of their own.
planEachWay :: DMOC.MerchantOperatingCity -> RP.PlannerConfig -> SShuttleConfig.Vehicles -> DaySlots -> (Bool -> Maybe Traffic) -> (Text -> Maybe DPassOrganization.PassOrganization) -> Int -> DPassOrganization.PassOrganization -> [Rider] -> Environment.Flow ([(PlannedRoute, [DPlanTrip.PlanTrip])], [Unserved])
planEachWay merchantOperatingCity planner vehicles slots trafficFor companyOf firstNo company riders = case (company.officeLat, company.officeLon) of
  (Just lat, Just lon) | not (null riders) -> planRiders (Maps.LatLong lat lon)
  _ -> pure ([], [Unserved r.riderId "NO_OFFICE_LOCATION" (company.name <> " has no office location set") | r <- riders])
  where
    org = orgCode company.name
    planRiders office = do
      officeAt <- fromMaybe office <$> nearestRoad merchantOperatingCity office
      -- the other companies' offices their riders on a route go to, on the road
      let others = nubOrdOn (.id) [c | r <- riders, Just c <- [companyOf (riderOfLeg r.riderId)], c.id /= company.id]
      otherOffices <- fmap Map.fromList . forM others $ \c -> do
        let spot = maybe officeAt (\(lat, lon) -> Maps.LatLong lat lon) ((,) <$> c.officeLat <*> c.officeLon)
        (c.id,) . (c,) . fromMaybe spot <$> nearestRoad merchantOperatingCity spot
      -- everyone has a pickup and a ride, however far from the others they live
      known <- noRoadsYet
      pickups <- pickupPoints known planner trafficFor merchantOperatingCity officeAt riders
      let nodes = IntMap.fromList (zip [0 ..] (Sides officeAt officeAt : map (\p -> Sides p.pickupAt p.pickupEveningAt) pickups))
          nodeAt morning n = sideOf morning (nodes IntMap.! n)
          nodeOf = Map.fromList [(rid, k) | (k, p) <- zip [1 :: Int ..] pickups, rid <- p.pickupRiders]
      -- each way by the city's maps; Google times only the routes planned, when they leave
      toOfficeMatrix <- roadMatrix merchantOperatingCity (map (sideOf True) (IntMap.elems nodes))
      fromOfficeMatrix <- roadMatrix merchantOperatingCity (map (sideOf False) (IntMap.elems nodes))
      let matrixOf morning = if morning then toOfficeMatrix else fromOfficeMatrix
      let -- the slots each way; slot k to the office pairs with slot k home
          slotsOf morning = if morning then slots.morningSlots else slots.eveningSlots
          slotIndex morning w = maybe 0 snd (listToMaybe (sortOn fst [((abs (w - t), t), i) | (i, t) <- zip [0 :: Int ..] (slotsOf morning)]))
          dirOf morning = if morning then (.toOffice) else (.fromOffice)
          waves = [0 .. max 1 (max (length slots.morningSlots) (length slots.eveningSlots)) - 1]
      -- each slot each way on its own, every shuttle filled to its seats; a route is its path: the same path in another
      -- slot (or twice in one slot) is the same route, with one more trip
      let riderById = Map.fromList [(r.riderId, r) | r <- riders]
          homesAt = IntMap.fromListWith (<>) [(k, [r.home]) | (k, p) <- zip [1 :: Int ..] pickups, rid <- p.pickupRiders, Just r <- [Map.lookup rid riderById]]
          -- tooLong: routes that turned out too long for someone once their stops were placed; the riders are grouped without
          -- them. After the last round whoever still rides too long goes in a vehicle of their own
          -- placedYet: the routes of the round before with where their stops were put; those that stay keep them
          groupAndPlace rounds tooLong placedYet = do
            filled <- forM [(morning, wave) | morning <- [True, False], wave <- waves] $ \(morning, wave) -> do
              let kind = if morning then RP.ToOffice else RP.FromOffice
                  lim = (RP.baseLimits planner) {RP.limitDriven = Map.fromList [(ps, 1e9) | (k, ps) <- Set.toList tooLong, k == kind]}
                  slotRiders = [(nodeOf Map.! r.riderId, r.riderId) | r <- riders, (slotIndex morning <$> dirOf morning r) == Just wave]
                  inTime limits = fillInTime planner merchantOperatingCity limits (nodeAt morning) kind
                  thoseOf ids = [x | x@(_, rid) <- slotRiders, rid `elem` ids]
                  -- nobody is left off: whoever has no one to share with goes in an auto of their own, and from further than the
                  -- longest ride straight to the office
                  fill l these = do
                    (shared, alone) <- inTime l (\l' -> RP.fillWithAutos l' (matrixOf morning) kind these)
                    (own, tooFar) <- if null alone then pure ([], []) else inTime l {RP.limitSeats = l.limitAutoSeats, RP.limitMinSeats = 1} (\l' -> RP.fillShuttlesWith l' (matrixOf morning) kind (thoseOf alone))
                    let straight = [([p], ids) | (p, rids) <- Map.toList (Map.fromListWith (flip (<>)) [(p, [rid]) | (p, rid) <- thoseOf tooFar]), ids <- chunksOf (max 1 l.limitSeats) rids]
                    unless (null alone) $ logInfo ("Corporate shuttle: " <> company.name <> ": " <> show (length alone) <> " riders " <> show kind <> " with nobody to share with, in autos of their own")
                    pure (shared <> own <> straight)
              apartYet <- fill lim slotRiders
              -- a vehicle for one only for whom no other run can take, however much longer the rest ride for it (within
              -- loneRideExtraSecs)
              let -- sharing must not make a size no vehicle takes
                  unsized runs = sum [length ids | (_, ids) <- runs, isNothing (TripRules.takeVehicle Nothing (length ids) (NE.toList vehicles))]
                  together = if unsized sharing <= unsized apartYet then sharing else apartYet
                  sharing = RP.shareLoneRides lim {RP.limitExtraSecs = planner.rules.loneRideExtraSecs} (matrixOf morning) kind slotRiders apartYet
              runs <- withinFleet vehicles lim (\l ids -> fill l (thoseOf ids)) together
              pure ((morning, wave), kind, runs, [ps | (ps, _) <- together, ps `notElem` map fst apartYet])
            let shuttlesOf = [((kind, ns), (slot, ids)) | (slot, kind, shs, _) <- filled, (ns, ids) <- shs]
                routes = Map.toList (Map.fromListWith (flip (<>)) [(k, [v]) | (k, v) <- shuttlesOf])
                -- the routes someone who would be alone shares: their riders may ride loneRideExtraSecs longer
                forLone = Set.fromList [(kind, ps) | (_, kind, _, stretched) <- filled, ps <- stretched]
            -- every stop onto the way its shuttle drives anyway (the routes to the office first): no turning into a road for a
            -- stop and back; then named where it is
            let ways = [(kind == RP.ToOffice, RP.nodesOf kind ps) | ((kind, ps), _) <- sortOn (\((kind, _), _) -> kind /= RP.ToOffice) routes]
            placedAt <- onTheWay known planner trafficFor merchantOperatingCity nodes homesAt placedYet ways
            let placeAt morning n = sideOf morning (IntMap.findWithDefault (nodes IntMap.! n) n placedAt)
                minutesThrough kind ns = (\(offsets, _, _) -> offsets) <$> driveThrough planner osrmDriving merchantOperatingCity (map (placeAt (kind == RP.ToOffice)) ns)
                wait = planner.stopSecs / 60
                -- the stops whose riders ride more than extraRideShare longer than straight there, as the route is really driven
                -- (the times are whole minutes: one more is not longer). Both times have one wait in them that is not riding
                -- by the city's maps both: the share is the same however slow the roads are
                ridingTooLong route@(_, ps)
                  | length ps < 2 = pure []
                  | otherwise = ridingLongerThan ps route
                ridingLongerThan those (kind, ps) = do
                  offsets <- minutesThrough kind (RP.nodesOf kind ps)
                  let rideOf k = if kind == RP.ToOffice then fromMaybe 0 (lastMay offsets) - fromMaybe 0 (listToMaybe (drop k offsets)) else fromMaybe 0 (listToMaybe (drop (k + 1) offsets))
                  fmap catMaybes . forM [(k, p) | (k, p) <- zip [0 ..] ps, p `elem` those] $ \(k, p) -> do
                    straight <- fromMaybe 0 . lastMay <$> minutesThrough kind (RP.nodesOf kind [p])
                    let direct = fromIntegral straight - wait
                        longest = max (direct * (1 + planner.rules.extraRideShare)) (if Set.member (kind, ps) forLone then direct + planner.rules.loneRideExtraSecs / 60 else 0)
                    pure (if fromIntegral (rideOf k) - wait > longest + 1 then Just p else Nothing)
            late <- filter (not . null . snd) <$> everyInParallel (\route -> (route,) <$> ridingTooLong route) (map fst routes)
            if null late
              then pure (routes, placedAt)
              else
                if rounds > (0 :: Int)
                  then groupAndPlace (rounds - 1) (Set.union tooLong (Set.fromList (map fst late))) (ways, placedAt)
                  else do
                    let apart (route@(kind, ps), runs) = case lookup route late of
                          Nothing -> [(route, runs)]
                          Just out -> [((kind, stay), [(slot, onBoard) | (slot, ids) <- runs, let onBoard = [rid | rid <- ids, Map.lookup rid nodeOf `elem` map Just stay], not (null onBoard)]) | stay <- [filter (`notElem` out) ps] <> map pure out, not (null stay)]
                    pure (Map.toList (Map.fromListWith (flip (<>)) (concatMap apart routes)), placedAt)
      (routes, placedAt) <- groupAndPlace 1 Set.empty ([], IntMap.empty)
      let pointOf morning n = sideOf morning (IntMap.findWithDefault (nodes IntMap.! n) n placedAt)
      -- one name both ways, unless the two sides are places of their own
      let nameOf morning (k, p) = do
            let place = pointOf morning k
                road = if place /= p.pickupAt then Nothing else p.pickupRoad
            (\n -> if n == unnamedStop then fromMaybe n road else n) <$> placeLabel ((.unitsKey) <$> (trafficFor True <|> trafficFor False)) merchantOperatingCity place
      names <- fmap Map.fromList . flip everyInParallel (zip [1 ..] pickups) $ \(k, p) -> do
        morningName <- nameOf True (k, p)
        eveningName <- if RP.metersBetween (pointOf True k) (pointOf False k) > 100 then nameOf False (k, p) else pure morningName
        pure (k, (morningName, eveningName))
      let -- the longest a shuttle may take from its first stop to its last
          maxRideMinutes = (RP.baseLimits planner).limitMaxRideSecs / 60
          driveRoute ((kind, ps), runs) = do
            let ns = RP.nodesOf kind ps
                -- the route's riders at each stop: a stop nobody coming uses can go
                routeRiders = nubOrd (concatMap snd runs)
                labelOf n = if n == 0 then officeLabel company else maybe unnamedStop (if kind == RP.ToOffice then fst else snd) (Map.lookup n names)
                toWork = kind == RP.ToOffice
                pickupsOf = [(pointOf toWork n, labelOf n, False, [rid | rid <- routeRiders, Map.lookup rid nodeOf == Just n], org) | n <- ns, n /= 0]
                -- one stop per office with riders on the route: morning goes from the office nearest the last pickup to the next
                -- nearest; evening is the same chain built back from the first drop
                officesOf =
                  (if toWork then identity else reverse) . maybe identity (\(p, _, _, _, _) -> nearestChain p) (if toWork then lastMay pickupsOf else listToMaybe pickupsOf) $
                    ( [(officeAt, officeLabel company, True, [], org) | leadOnIt || null othersOnIt]
                        <> [(spot, officeLabel c, True, [], orgCode c.name) | (c, spot) <- othersOnIt]
                    )
                -- only offices with riders on the route (a rider with no known office counts for the planning office)
                leadOnIt = any (\rid -> maybe True ((== company.id) . (.id)) (companyOf (riderOfLeg rid))) routeRiders
                othersOnIt = Map.elems (Map.restrictKeys otherOffices (Set.fromList [c.id | rid <- routeRiders, Just c <- [companyOf (riderOfLeg rid)]]))
                sts = if toWork then pickupsOf <> officesOf else officesOf <> pickupsOf
            -- Google with the traffic when the route's earliest trip leaves
            (offsets, shape, meters) <- driveAtSlot planner merchantOperatingCity ((toWork,) <$> listToMaybe (sort [t | ((morning, wave), _) <- runs, t <- take 1 (drop wave (slotsOf morning))])) (map (\(point, _, _, _, _) -> point) sts)
            let atOffice = fromMaybe 0 (lastMay offsets)
                -- MORNING: the shuttle reaches the office at the slot time; EVENING: it leaves the office then. One
                -- shuttle of a route in one slot is <route>-<HHMM>, a second (another full shuttle) <route>-<HHMM>-2
                trips =
                  [ (day, tid, dep, (t, if morning then "TO_OFFICE" else "FROM_OFFICE" :: Text), onDay)
                    | (((morning, wave), ids), k) <- numbered runs,
                      t <- take 1 (drop wave (slotsOf morning)),
                      -- a service day starts at midnight: a shuttle would leave before it leaves at 00:00 instead
                      let dep = max 0 (if morning then t - atOffice else t)
                          tid = tripIdOf "" dep <> (if k > 1 then "-" <> show k else ""),
                      day <- weekDays,
                      let onDay = [i | i <- ids, Just r <- [Map.lookup i riderById], day `elem` r.riderDays],
                      not (null onDay)
                  ]
            -- someone's stop is the same on every route their way; on a divided road its two ways are across the road from each other,
            -- with one name (Sides)
            pure (kind, sts, offsets, shape, meters, trips)
          -- a route Google times longer than the longest ride is cut where it goes over: its far stops get a shuttle of their own
          -- (and are timed again, Google asked only for the new parts)
          fitted route@((kind, ps), runs) = do
            whole@(_, sts, offsets, _, _, _) <- driveRoute route
            let pickupCount = length ps
                officeCount = length sts - pickupCount
                minutesAt i = fromIntegral (fromMaybe 0 (listToMaybe (drop i offsets))) :: Double
                total = minutesAt (length sts - 1)
                cut
                  | kind == RP.ToOffice = length (takeWhile (\i -> total - minutesAt i > maxRideMinutes) [0 .. pickupCount - 1])
                  | otherwise = length (takeWhile (\i -> minutesAt (officeCount + i) <= maxRideMinutes) [0 .. pickupCount - 1])
                (farStops, nearStops) = splitAt (max 1 (min (pickupCount - 1) cut)) ps
                part these = ((kind, these), [(slot, onBoard) | (slot, ids) <- runs, let onBoard = [rid | rid <- ids, Map.lookup rid nodeOf `elem` map Just these], not (null onBoard)])
            if total <= maxRideMinutes || pickupCount < 2
              then pure [whole]
              else do
                logInfo ("Corporate shuttle: " <> company.name <> ": a " <> show kind <> " route takes " <> show (round total :: Int) <> " min with the traffic, over " <> show (round maxRideMinutes :: Int) <> ": split")
                concat <$> mapM fitted [part farStops, part nearStops]
      driven <- concat <$> everyInParallel fitted routes
      let planned = sortOn (\(kind, _, _, _, _, trips) -> (kind, minimum (1440 : [d | (_, _, d, _, _) <- trips]))) (filter (\(_, _, _, _, _, trips) -> not (null trips)) driven)
          stopCodeOf (point, _, _, _, stopOrg) = spotCode stopOrg point.lat point.lon
      now <- getCurrentTime
      pure . (,[]) $
        [ ( PlannedRoute {routeCode, routeKind = RP.routeKindText kind, passOrganizationId = company.id, name = routeName named, stops = named, shape, distanceMeters = meters, tripSlots = Map.fromList [(routeCode <> tid, (minutesToHHMM t, d)) | (_, tid, _, (t, d), _) <- trips], tripRiders = Map.fromList [((routeCode <> tid, day), ids) | (day, tid, _, _, ids) <- trips], vehicleServiceTier = Just (SShuttleConfig.vehicleFor vehicles (maximum (0 : [length ids | (_, _, _, _, ids) <- trips])))},
            [mkTripRow merchantOperatingCity now routeCode (routeCode <> tid) day dep (length ids) | (day, tid, dep, _, ids) <- trips]
          )
          | (n, (kind, sts, offsets, shape, meters, trips)) <- zip [firstNo ..] planned,
            let routeCode = shuttleRoutePrefix <> show n
                named =
                  [ PlannedStop {stopCode = stopCodeOf st, name = stopLabel, lat = point.lat, lon = point.lon, minutesFromStart = offset, isOffice = officeStop, stopRiders = rs}
                    | (st@(point, stopLabel, officeStop, rs, _), offset) <- zip sts offsets
                  ]
        ]

-- | The places in the order a shuttle from `from` reaches them going each time to the nearest one left.
nearestChain :: Maps.LatLong -> [(Maps.LatLong, a, b, c, d)] -> [(Maps.LatLong, a, b, c, d)]
nearestChain start places = case sortOn fst [(RP.metersBetween start spot, i) | (i, (spot, _, _, _, _)) <- zip [0 :: Int ..] places] of
  (_, i) : _ -> case splitAt i places of
    (ahead, nearest@(spot, _, _, _, _) : rest) -> nearest : nearestChain spot (ahead <> rest)
    _ -> places
  [] -> []

-- | Every planned route's code starts so, whatever companies' riders are on it: CORP-SHUTTLE-1, CORP-SHUTTLE-2, ...
shuttleRoutePrefix :: Text
shuttleRoutePrefix = "CORP-SHUTTLE-"

-- | A stop's code from where it is: two routes at one place share the stop, and the same place keeps the same code in every
-- plan (a recompute, a new feed, GIMS and a stop ops make by hand all agree on what a code means).
spotCode :: Text -> Double -> Double -> Text
spotCode org lat lon = "CORP_" <> org <> "_" <> show (round (lat * 1e5) :: Integer) <> "_" <> show (round (lon * 1e5) :: Integer)

-- | Each run with its number among the runs of the same slot (1, 2, ...).
numbered :: Eq a => [(a, b)] -> [((a, b), Int)]
numbered runs = [(run, 1 + length (filter ((== fst run) . fst) (take i runs))) | (i, run) <- zip [0 ..] runs]

-- | The riders coming: committed (a start date), or everyone when the city does not require a subscription.
comingRiders :: DRC.CorporateShuttleConfig -> [Riders.ShuttleRider] -> [Riders.ShuttleRider]
comingRiders shuttleCfg riders
  | not shuttleCfg.requireSubscription = riders
  | otherwise = filter Riders.committed riders

-- | The interest forms' plan for the riders coming only (isComing: whether a rider of a route's trip, by trip id and day, rides it): every route keeps its route id, its stops (where they are, with
-- their stop codes) and its trip ids. What nobody coming needs goes: a stop none of them boards or leaves at, a trip
-- none of them is on, a route none of them rides. No rider moves to another route: the planner filled each to its
-- vehicle's seats, within the longest ride. A route whose stops changed is driven again through its stops (its stop
-- times, road line and distance); its morning trips leave so as to reach the office at the same slot time.
comingPlan :: DMOC.MerchantOperatingCity -> (PlannedRoute -> (Text, Text) -> Text -> Bool) -> [(PlannedRoute, [DPlanTrip.PlanTrip])] -> Environment.Flow [(PlannedRoute, [DPlanTrip.PlanTrip])]
comingPlan merchantOperatingCity isComing full = do
  planner <- getPlannerConfig merchantOperatingCity
  now <- getCurrentTime
  let drafts =
        [ (route, trips)
          | (route, _) <- full,
            let trips = Map.filter (not . null) (Map.mapWithKey (filter . isComing route) route.tripRiders),
            not (Map.null trips)
        ]
  forM drafts $ \(route, trips) -> do
    let live = Set.fromList (concat (Map.elems trips))
        kept = [st {stopRiders = filter (`Set.member` live) st.stopRiders} | st <- route.stops, st.isOffice || any (`Set.member` live) st.stopRiders]
    (sts, shape, meters) <-
      if length kept == length route.stops
        then pure (kept, route.shape, route.distanceMeters)
        else retimeAt (routeSlot route) planner merchantOperatingCity kept
    let route' = (routeThrough route sts shape meters trips) {tripSlots = Map.filterWithKey (\tid _ -> any ((== tid) . fst) (Map.keys trips)) route.tripSlots}
        atOffice = maybe 0 (.minutesFromStart) (lastMay sts)
        -- to the office: leave so as to arrive at the slot time on the route as it is now; from it: at the slot time
        departs tid = case Map.lookup tid route.tripSlots of
          Just (slot, "TO_OFFICE") | Just t <- parseHHMM slot -> max 0 (t - atOffice)
          Just (slot, _) | Just t <- parseHHMM slot -> t
          _ -> 0
    pure (route', [mkTripRow merchantOperatingCity now route.routeCode tid day (departs tid) (length ids) | ((tid, day), ids) <- Map.toList trips])

-- | Drive these stops again with the city's maps: each stop's minutes from the first, the road line and metres.
retime :: RP.PlannerConfig -> DMOC.MerchantOperatingCity -> [PlannedStop] -> Environment.Flow ([PlannedStop], [[Double]], Int)
retime = retimeAt Nothing

-- | 'retime' with the minutes by Google with the traffic when the trip leaves (driveAtSlot).
retimeAt :: Maybe (Bool, Int) -> RP.PlannerConfig -> DMOC.MerchantOperatingCity -> [PlannedStop] -> Environment.Flow ([PlannedStop], [[Double]], Int)
retimeAt mbSlot planner merchantOperatingCity sts = do
  (offsets, shape, meters) <- driveAtSlot planner merchantOperatingCity mbSlot (map stopPlace sts)
  pure (zipWith (\st o -> st {minutesFromStart = o}) sts offsets, shape, meters)

-- | Drive the stops in order (minutes from the first, road line, metres): line and metres by the city's maps, minutes
-- by Google with traffic at the trip's slot when given (to the office: arriving then), else by the city's maps.
driveAtSlot :: RP.PlannerConfig -> DMOC.MerchantOperatingCity -> Maybe (Bool, Int) -> [Maps.LatLong] -> Environment.Flow ([Int], [[Double]], Int)
driveAtSlot planner merchantOperatingCity mbSlot pts = case mbSlot of
  Nothing -> driveThrough planner osrmDriving merchantOperatingCity pts
  Just (toOffice, slot) -> do
    leave <- if toOffice then (\(est, _, _) -> max 0 (slot - fromMaybe 0 (lastMay est))) <$> driveThrough planner osrmDriving merchantOperatingCity pts else pure slot
    timeDiff <- SShuttleConfig.cityTimeDiff merchantOperatingCity.id
    now <- getCurrentTime
    let atDeparture = Traffic {departAt = nextDeparture timeDiff now leave, unitsKey = "CorporateShuttle:GoogleUnits:" <> merchantOperatingCity.id.getId}
    driveThrough planner (Driving (Just atDeparture)) merchantOperatingCity pts

-- | A route's earliest trip: (to the office, its time).
routeSlot :: PlannedRoute -> Maybe (Bool, Int)
routeSlot route = (route.routeKind == RP.routeKindText RP.ToOffice,) <$> listToMaybe (sort [t | (slot, _) <- Map.elems route.tripSlots, Just t <- [parseHHMM slot]])

stopPlace :: PlannedStop -> Maps.LatLong
stopPlace st = Maps.LatLong st.lat st.lon

-- | A rider's latest pass term (purchased_pass_payment), any status.
latestTerm :: Id.Id DPerson.Person -> Environment.Flow (Maybe DPurchasedPassPayment.PurchasedPassPayment)
latestTerm personId = listToMaybe <$> QPurchasedPassPayment.findAllByPersonIdAndStatuses (Just 1) Nothing personId allStatuses
  where
    allStatuses = [DPurchasedPass.Pending, DPurchasedPass.Active, DPurchasedPass.PreBooked, DPurchasedPass.Failed, DPurchasedPass.Expired, DPurchasedPass.RefundPending, DPurchasedPass.RefundInitiated, DPurchasedPass.Refunded, DPurchasedPass.RefundFailed, DPurchasedPass.PhotoPending]

-- | Every rider of the city with their shuttle subscription: committed from their start date (a rider without one has not
-- subscribed). For a service date and session, per trip: COMING (committed by that date and riding that session that day),
-- CANCELLED (cancelled that trip), PAUSED (paused the shuttle that date), NOT_SCHEDULED (committed but not riding it),
-- NOT_SUBSCRIBED; with the trip's route once the session is planned. Without a date: COMING once committed, else
-- NOT_SUBSCRIBED. A city that does not require a subscription counts every rider as subscribed. The pass fields are the
-- rider's latest pass term, if any.
riderSubscriptions :: Id.ShortId DMerchant.Merchant -> Context.City -> Maybe Day -> Maybe DShuttleTrip.ShuttleSession -> Environment.Flow ShuttleAPI.ShuttleSubscriptionListResp
riderSubscriptions merchantShortId opCity mbServiceDate mbSession = do
  merchantOperatingCity <- findCity merchantShortId opCity
  byCompany <- Riders.ridersByCompany merchantOperatingCity
  let riders = concatMap snd byCompany
      companyNames = Map.fromList [(c.id, c.name) | (c, _) <- byCompany]
  employeeNames <- Riders.employeeNames (map (.personId) riders)
  terms <- inParallel (\r -> (r,) <$> latestTerm r.personId) riders
  shuttleCfg <- SShuttleConfig.getShuttleConfig merchantOperatingCity.id
  let tripOf = (,) <$> mbServiceDate <*> mbSession
      confirmedOn date r = Riders.startedOn date r || not shuttleCfg.requireSubscription
  trips <- maybe (pure []) (\(date, session) -> Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession merchantOperatingCity.id date session) tripOf
  finalised <- maybe (pure False) (\(date, session) -> isFinalised merchantOperatingCity.id date session) tripOf
  arrivals <- stopArrivals trips
  -- until the session is finalised a rider has no row (or, after a test reset, one with no route): their trip is the leg
  -- the base gives them, the one finalisation books, so ops see who is planned on each trip before the seats exist
  -- a rider whose cancelled row names no trip is shown at the stop they had, too
  now <- getCurrentTime
  let offNoTrip t = t.status == DShuttleTrip.CANCELLED && isNothing t.tripId
  plannedLegs <- case tripOf of
    Just (date, session) | not finalised || any offNoTrip trips -> do
      -- a session never finalised on its day did not run: nobody is planned on it any more
      departure <- fmap snd <$> sessionTimesOf merchantOperatingCity.id date session
      timeDiff <- SShuttleConfig.cityTimeDiff merchantOperatingCity.id
      if maybe True (TripRules.sessionOver timeDiff now date) departure
        then pure Map.empty
        else
          sessionBase merchantOperatingCity date session >>= \case
            Nothing -> pure Map.empty
            Just base -> do
              (subscribed, chosen) <- sessionSubscribers merchantOperatingCity date session
              moved <- rescheduledTrips merchantOperatingCity.id date session
              officeOf <- riderOffices merchantOperatingCity.id
              pure (Map.restrictKeys (baseLegs officeOf base date session chosen moved) subscribed)
    _ -> pure Map.empty
  -- riders ops put on a trip who never asked for the shuttle: they have no request, only this trip
  let formRiders = Set.fromList (map (.personId) riders)
      manualOnly = [t | t <- trips, isJust t.tripId, Set.notMember t.personId formRiders]
  manualNames <- Riders.employeeNames (map (.personId) manualOnly)
  let tripByPerson = Map.fromList [(t.personId, t) | t <- trips]
      -- a row that says where the rider rides; a reset's row with no route says nothing
      rowOf r = mfilter (\t -> t.status /= DShuttleTrip.SCHEDULED || isJust t.tripId) (Map.lookup r.personId tripByPerson)
      plannedOf r = Map.lookup r.personId.getId plannedLegs
      clock m = minutesToHHMM (m `mod` 1440)
      attendanceOf r = case tripOf of
        Just (date, session)
          | Just t <- Map.lookup r.personId tripByPerson, t.status == DShuttleTrip.CANCELLED -> "CANCELLED"
          | Riders.pausedOn date r -> "PAUSED"
          | confirmedOn date r, Riders.ridesOn date session r -> "COMING"
          | confirmedOn date r -> "NOT_SCHEDULED"
          | otherwise -> "NOT_SUBSCRIBED"
        Nothing
          | Riders.committed r || not shuttleCfg.requireSubscription -> "COMING"
          | otherwise -> "NOT_SUBSCRIBED"
  pure
    ShuttleAPI.ShuttleSubscriptionListResp
      { ShuttleAPI.finalised = finalised,
        ShuttleAPI.arrivals = arrivals <$ tripOf,
        ShuttleAPI.subscriptions =
          [ ShuttleAPI.ShuttleSubscriptionItem
              { ShuttleAPI.personId = r.personId,
                ShuttleAPI.employeeName = Map.lookup r.personId employeeNames,
                ShuttleAPI.companyName = Map.lookup r.companyId companyNames,
                ShuttleAPI.passCode = (.passCode) <$> term,
                ShuttleAPI.passStatus = show . (.status) <$> term,
                ShuttleAPI.attendance = attendanceOf r,
                -- the start date the rider committed from (a pass term's, for one bought before start dates)
                ShuttleAPI.startDate = show <$> (r.trip.trip.activeFrom <|> ((.startDate) <$> term)),
                ShuttleAPI.endDate = show . (.endDate) <$> term,
                ShuttleAPI.amount = realToFrac . (.amount) <$> term,
                -- the rider's row, else their planned leg: SCHEDULED (planned, not booked) on its trip
                ShuttleAPI.tripStatus = (show . (.status) <$> row) <|> (show DShuttleTrip.SCHEDULED <$ leg),
                ShuttleAPI.routeId = (row >>= (.routeId)) <|> ((.trip.routeCode) <$> leg),
                ShuttleAPI.tripId = (row >>= (.tripId)) <|> ((.trip.tripId) <$> leg),
                ShuttleAPI.timeSlot = (row >>= (.timeSlot)) <|> (clock . (.trip.slot) <$> leg),
                ShuttleAPI.stopCode = (row >>= (.stopCode)) <|> ((.atStop.code) <$> leg),
                ShuttleAPI.stopName = (row >>= (.stopName)) <|> ((.atStop.name) <$> leg),
                ShuttleAPI.stopTime = (row >>= (.stopTime)) <|> (clock . (.atStop.minutes) <$> leg),
                ShuttleAPI.officeName = (row >>= (.officeName)) <|> ((.atOffice.name) <$> leg),
                ShuttleAPI.officeTime = (row >>= (.officeTime)) <|> (clock . (.atOffice.minutes) <$> leg),
                ShuttleAPI.plan = row >>= (.chosenPlan),
                ShuttleAPI.driverAssigned = maybe False (isJust . (.bppRideId)) row,
                ShuttleAPI.sourceStopCode = term >>= (.sourceStopCode),
                ShuttleAPI.destinationStopCode = term >>= (.destinationStopCode),
                ShuttleAPI.pickupAddress = fromMaybe "" (Riders.homeAddressOf r),
                ShuttleAPI.directions = Riders.directionsOf r,
                ShuttleAPI.pickupTime = Riders.timeOn DShuttleTrip.MORNING r,
                ShuttleAPI.dropTime = Riders.timeOn DShuttleTrip.EVENING r,
                ShuttleAPI.daysOfWeek = r.trip.trip.daysOfWeek
              }
            | (r, term) <- sortOn (\(r, _) -> Map.lookup r.personId employeeNames) terms,
              let row = rowOf r
                  leg = if maybe (not finalised) offNoTrip row then plannedOf r else Nothing
          ]
            <> [ ShuttleAPI.ShuttleSubscriptionItem
                   { ShuttleAPI.personId = t.personId,
                     ShuttleAPI.employeeName = Map.lookup t.personId manualNames,
                     ShuttleAPI.companyName = Nothing,
                     ShuttleAPI.passCode = Nothing,
                     ShuttleAPI.passStatus = Nothing,
                     ShuttleAPI.attendance = if t.status == DShuttleTrip.CANCELLED then "CANCELLED" else "COMING",
                     ShuttleAPI.startDate = Nothing,
                     ShuttleAPI.endDate = Nothing,
                     ShuttleAPI.amount = Nothing,
                     ShuttleAPI.tripStatus = Just (show t.status),
                     ShuttleAPI.routeId = t.routeId,
                     ShuttleAPI.tripId = t.tripId,
                     ShuttleAPI.timeSlot = t.timeSlot,
                     ShuttleAPI.stopCode = t.stopCode,
                     ShuttleAPI.stopName = t.stopName,
                     ShuttleAPI.stopTime = t.stopTime,
                     ShuttleAPI.officeName = t.officeName,
                     ShuttleAPI.officeTime = t.officeTime,
                     ShuttleAPI.plan = t.chosenPlan,
                     ShuttleAPI.driverAssigned = isJust t.bppRideId,
                     ShuttleAPI.sourceStopCode = Nothing,
                     ShuttleAPI.destinationStopCode = Nothing,
                     ShuttleAPI.pickupAddress = fromMaybe "" t.stopName,
                     ShuttleAPI.directions = [],
                     ShuttleAPI.pickupTime = Nothing,
                     ShuttleAPI.dropTime = Nothing,
                     ShuttleAPI.daysOfWeek = []
                   }
                 | t <- manualOnly
               ]
      }

-- | The company's code in every id: its name's initials ("Namma Yatri" -> NY), or the whole name when it is one word
-- ("Juspay" -> JUSPAY); words such as Corp or Pvt Ltd are left out ("ACME Corp" -> ACME).
orgCode :: Text -> Text
orgCode companyName =
  let ws = filter ((`notElem` companyWords) . T.toLower) (T.words (T.map (\c -> if isAlphaNum c then c else ' ') companyName))
      companyWords = ["corp", "corporation", "inc", "ltd", "limited", "pvt", "private", "llc", "llp", "co", "company"]
   in T.toUpper (T.take 8 (if length ws > 1 then T.concat (map (T.take 1) ws) else T.concat ws))

routeName :: [PlannedStop] -> Text
routeName stops = T.intercalate " → " (map NE.head (NE.group (map (.name) stops)))

mkTripRow :: DMOC.MerchantOperatingCity -> UTCTime -> Text -> Text -> Text -> Int -> Int -> DPlanTrip.PlanTrip
mkTripRow merchantOperatingCity now routeCode tripId day dep riders =
  DPlanTrip.PlanTrip
    { tripId,
      day,
      feedKey = SShuttleConfig.corpFeedKey merchantOperatingCity,
      routeCode,
      departure = minutesToHHMM dep,
      riders,
      merchantId = merchantOperatingCity.merchantId,
      merchantOperatingCityId = merchantOperatingCity.id,
      createdAt = now,
      updatedAt = now
    }

tripIdOf :: Text -> Int -> Text
tripIdOf routeCode dep = routeCode <> "-" <> T.filter (/= ':') (minutesToHHMM dep)

-- | Minutes after the service day's midnight -> "HH:MM"; past midnight stays on that service day (24:10, as GTFS writes it).
minutesToHHMM :: Int -> Text
minutesToHHMM m = pad (m `div` 60) <> ":" <> pad (m `mod` 60)
  where
    pad n = T.justifyRight 2 '0' (show n)

parseHHMM :: Text -> Maybe Int
parseHHMM t = case T.splitOn ":" t of
  [h, m] | T.length h == 2, T.length m == 2, Just hh <- readMaybe (T.unpack h), Just mm <- readMaybe (T.unpack m), hh < 48, mm < 60 -> Just (hh * 60 + mm)
  _ -> Nothing

-- Sessions ------------------------------------------------------------------------------------------------------------
-- Each service date has two sessions, run apart: MORNING (the trips to the office) and EVENING (the trips home). A session
-- is finalised finaliseBeforeSec before its first shuttle leaves (the city's corporateShuttleConfig), or earlier by ops:
-- everyone enrolled that day gets their seat on their base leg of the GIMS routes (CONFIRMED), is told their stop and
-- time, and the trips go to the driver platform as runs. Before that a date has no rows (a change goes through the
-- rider's recurring trip); after it a seat is a scheduled ride the rider cancels or moves until they board. Nothing is
-- loaded into GIMS, which only has the base: the trips (Storage.Queries.ShuttleTrip) are the session's routes. FR and
-- DR (sessionPlans, confirmSession) are kept for when a session's routes should be re-planned for the riders coming.

sessionDirection :: DShuttleTrip.ShuttleSession -> Text
sessionDirection DShuttleTrip.MORNING = "TO_OFFICE"
sessionDirection DShuttleTrip.EVENING = "FROM_OFFICE"

-- | The riders confirmed for the date, with the pass term covering it: committed by then (their start date), or every
-- rider when the city does not require a subscription.
enrolledOn :: DRC.CorporateShuttleConfig -> Day -> [Riders.ShuttleRider] -> Environment.Flow [(Riders.ShuttleRider, Maybe DPurchasedPassPayment.PurchasedPassPayment)]
enrolledOn shuttleCfg date riders = do
  terms <- inParallel (\r -> (r,) . find (covers date) <$> QPurchasedPassPayment.findAllByPersonIdAndStatuses (Just 5) Nothing r.personId [DPurchasedPass.Active, DPurchasedPass.PreBooked]) riders
  pure [x | x@(r, _) <- terms, Riders.startedOn date r || not shuttleCfg.requireSubscription]

-- | A term that is live on the date.
covers :: Day -> DPurchasedPassPayment.PurchasedPassPayment -> Bool
covers date t = t.status `elem` [DPurchasedPass.Active, DPurchasedPass.PreBooked] && t.startDate <= date && date <= t.endDate

sessionLockKey :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Text
sessionLockKey cityId date session = "CorporateShuttle:SessionLock:" <> cityId.getId <> ":" <> show date <> ":" <> show session

-- | Set while some of a session's routes are sent ahead of its finalisation.
partKey :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Text
partKey cityId date session = "CorporateShuttle:SessionPart:" <> cityId.getId <> ":" <> show date <> ":" <> show session

-- | Where a session's riders ride while it is open, as their trip rows say: their base trip and stop (rider -> trip id,
-- rider -> stop code). A rider's reschedule and ops moving them for the day are both written on the row, and the plan
-- keeps each rider there while a trip still serves it (withChosenTrips, withChosenStops), placing them afresh otherwise
-- (or when their form changed: resetOpenTrips).
rowPlaces :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow (Map.Map Text Text, Map.Map Text Text)
rowPlaces cityId date session = do
  -- CONFIRMED too: a rider on a route finalised ahead of the session keeps the stop they were moved to, or the open
  -- session's plan puts them back at their base stop and redraws it with nobody there
  rows <- filter ((`elem` [DShuttleTrip.SCHEDULED, DShuttleTrip.CONFIRMED]) . (.status)) <$> Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session
  pure
    ( Map.fromList [(t.personId.getId, tid) | t <- rows, Just tid <- [t.tripId]],
      Map.fromList [(t.personId.getId, stop) | t <- rows, Just stop <- [t.stopCode]]
    )

-- | The base trip each rider of an open session is on now (rider -> base trip id).
rescheduledTrips :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow (Map.Map Text Text)
rescheduledTrips cityId date session = fst <$> rowPlaces cityId date session

-- | The stop each rider of an open session is at now (rider -> stop code).
dayStopsOf :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow (Map.Map Text Text)
dayStopsOf cityId date session = snd <$> rowPlaces cityId date session

-- | A rider's form changed (ops approved a request or edited the form): their open trips are placed afresh from the plan
-- by the next scheduling run, instead of staying where their rows had them.
resetOpenTrips :: Id.Id DPerson.Person -> Environment.Flow ()
resetOpenTrips personId = do
  now <- getCurrentTime
  rows <- Trips.findAllOpenByPersonId personId now
  forM_ [t | t <- rows, t.status == DShuttleTrip.SCHEDULED, isJust t.tripId] $ \t -> Trips.updateByPrimaryKey (withLeg Nothing t) {DShuttleTrip.updatedAt = now}

-- | A date and session's window and what the job did after it, for the control centre's session panel. Nothing here is
-- kept for the panel: the window comes from the config and the base plan, the rest from the session's trips and plans.
sessionStatusOf :: Id.ShortId DMerchant.Merchant -> Context.City -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow ShuttleAPI.ShuttleSessionStatusResp
sessionStatusOf merchantShortId opCity serviceDate session = do
  merchantOperatingCity <- findCity merchantShortId opCity
  let cityId = merchantOperatingCity.id
  times <- sessionTimesOf cityId serviceDate session
  -- the session is finalised when its time comes, not on the job's next run: the control centre polls this
  now <- getCurrentTime
  done <- isFinalised cityId serviceDate session
  -- one finalisation at a time: the control centre polls every few seconds and each poll must not queue another run
  -- behind the session lock (they pile up and hold it)
  when (not done && maybe False (\(due, departure) -> due <= now && now < departure) times) $
    fork "corporateShuttle:finalise" $
      Redis.whenWithLockRedis ("CorporateShuttle:Finalising:" <> cityId.getId <> ":" <> show serviceDate <> ":" <> show session) 300 $
        void (finaliseSession cityId serviceDate session)
  plan <- finalisedPlan cityId serviceDate session
  trips <- Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId serviceDate session
  runsPending <- Trips.confirmedWithoutRun cityId serviceDate session
  let count st = length (filter ((== st) . (.status)) trips)
  pure
    ShuttleAPI.ShuttleSessionStatusResp
      { serviceDate,
        session,
        departsAt = snd <$> times,
        finaliseAt = fst <$> times,
        finalised = done,
        routes = maybe [] (map ((.routeCode) . fst)) plan,
        runsPending,
        coming = length (filter (\t -> t.status /= DShuttleTrip.CANCELLED && isJust t.tripId) trips),
        cancelled = count DShuttleTrip.CANCELLED,
        confirmed = count DShuttleTrip.CONFIRMED
      }

-- | The plan the session is confirmed on: as fixed (kept in Redis while the session lives), else as its confirmed trip
-- rows say (planFromRows); Nothing until it is confirmed.
finalisedPlan :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow (Maybe Plan)
finalisedPlan cityId date session =
  Redis.safeGet (sessionKey cityId date session) >>= \case
    Just plan -> pure (Just plan)
    -- some routes sent early: their rows are confirmed, the session is not
    Nothing -> do
      part :: Maybe Bool <- Redis.safeGet (partKey cityId date session)
      -- runs ops typed in are confirmed on their own: with nothing else confirmed, the session is still open
      if isJust part then pure Nothing else mfilter (not . all isManualRoute) <$> planFromRows cityId date session

-- | The fixed plan as the confirmed trip rows say: each route's trips, their stops in the order reached (the office last
-- to the office, first from it), riders and vehicle. A route the session has (its base's, or ops' own for the day) keeps
-- all its stops, also those nobody is left at, and its road line; one whose riders board elsewhere has their stops only.
-- Nothing while no trip is confirmed.
planFromRows :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow (Maybe Plan)
planFromRows cityId date session = do
  rows <- filter (\t -> t.status `elem` [DShuttleTrip.CONFIRMED, DShuttleTrip.NO_SHOW] && isJust t.routeId && isJust t.tripId) <$> Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session
  if null rows
    then pure Nothing
    else do
      merchantOperatingCity <- QMerchantOperatingCity.findById cityId >>= fromMaybeM (MerchantOperatingCityNotFound cityId.getId)
      now <- getCurrentTime
      copy :: Maybe BaseCopy <- Redis.safeGet (baseCopyKey cityId)
      dayRoutes <- dayRoutesOf cityId date session
      planned0 <- maybe [] (.savedPlan) <$> sessionBase merchantOperatingCity date session
      companyOf <- Map.fromList . map (\r -> (Riders.riderKey r, r.companyId)) <$> Riders.corporateRiders merchantOperatingCity
      let dir = sessionDirection session
          day = dayName date
          morning = session == DShuttleTrip.MORNING
          minutes = fromMaybe 0 . (>>= parseHHMM)
          -- when a rider's trip leaves its first stop: their stop to the office, the office from it
          departureOf t = minutes (if morning then t.stopTime else t.officeTime)
          byRoute = Map.toList (Map.fromListWith (flip (<>)) [(code, [t]) | t <- rows, Just code <- [t.routeId]])
          routesNow = Map.fromList ([(r.routeCode, r) | (r, _) <- planned0] <> [(r.routeCode, r) | r <- dayRoutes, isManualRoute (r, [])])
          stopAt r code = find (\st -> not st.isOffice && Just st.stopCode == code) r.stops
          route x@(code, ts) = case Map.lookup code routesNow of
            Just known | all (\t -> isJust (stopAt known t.stopCode) && t.chosenPlan `elem` [Nothing, Just manualPlan]) ts -> onRoute known x
            _ -> byStops x
          onRoute known (code, ts) =
            let trips = Map.fromListWith (flip (<>)) [(tid, [t]) | t <- ts, Just tid <- [t.tripId]]
                leaves t = if morning then minutes t.stopTime - maybe 0 (.minutesFromStart) (stopAt known t.stopCode) else minutes t.officeTime
                planned =
                  (routeThrough known [st {stopRiders = [t.personId.getId | not st.isOffice, t <- ts, t.stopCode == Just st.stopCode]} | st <- known.stops] known.shape known.distanceMeters (Map.fromList [((tid, day), map (.personId.getId) here) | (tid, here) <- Map.toList trips]))
                    { vehicleServiceTier = listToMaybe (mapMaybe (.vehicleServiceTier) ts) <|> known.vehicleServiceTier,
                      tripSlots = Map.fromList [(tid, (fromMaybe "" (listToMaybe (mapMaybe (.timeSlot) here)), dir)) | (tid, here) <- Map.toList trips]
                    }
             in (planned, [mkTripRow merchantOperatingCity now code tid day (maybe 0 leaves (listToMaybe here)) (length here) | (tid, here) <- Map.toList trips])
          byStops (code, ts) =
            let trips = Map.fromListWith (flip (<>)) [(tid, [t]) | t <- ts, Just tid <- [t.tripId]]
                departure tid = maybe 0 (minimum . map departureOf) (Map.lookup tid trips)
                offsetOf t = minutes t.stopTime - departure (fromMaybe "" t.tripId)
                -- one office call for each office its riders go to (riders of more companies), at the time they are due there
                offices =
                  sortOn
                    (.minutesFromStart)
                    [ PlannedStop {stopCode = fromMaybe "OFFICE" t.officeStopCode, name = fromMaybe "Office" t.officeName, lat = fromMaybe 0 t.officeLat, lon = fromMaybe 0 t.officeLon, minutesFromStart = max 0 (minimum [minutes x.officeTime - departure (fromMaybe "" x.tripId) | x <- those]), isOffice = True, stopRiders = []}
                      | those@(t : _) <- Map.elems (Map.fromListWith (flip (<>)) [(x.officeStopCode, [x]) | x <- ts])
                    ]
                pickups =
                  [ PlannedStop {stopCode = stop, name = fromMaybe stop (listToMaybe (mapMaybe (.stopName) here)), lat = fromMaybe 0 (listToMaybe (mapMaybe (.stopLat) here)), lon = fromMaybe 0 (listToMaybe (mapMaybe (.stopLon) here)), minutesFromStart = max 0 (minimum (map offsetOf here)), isOffice = False, stopRiders = map (.personId.getId) here}
                    | (stop, here) <- Map.toList (Map.fromListWith (flip (<>)) [(stop, [t]) | t <- ts, Just stop <- [t.stopCode]])
                  ]
                stops = sortOn (.minutesFromStart) pickups
                sts = if morning then stops <> offices else offices <> stops
                line = copy >>= Map.lookup (baseRouteCode code) . (.copyLines)
                planned =
                  PlannedRoute
                    { routeCode = code,
                      routeKind = dir,
                      passOrganizationId = fromMaybe (Id.Id "") (listToMaybe (mapMaybe (\t -> Map.lookup t.personId.getId companyOf) ts)),
                      name = routeName sts,
                      vehicleServiceTier = listToMaybe (mapMaybe (.vehicleServiceTier) ts),
                      stops = sts,
                      shape = maybe [] (.lineShape) line,
                      distanceMeters = maybe 0 (.lineMeters) line,
                      tripSlots = Map.fromList [(tid, (fromMaybe "" (listToMaybe (mapMaybe (.timeSlot) here)), dir)) | (tid, here) <- Map.toList trips],
                      tripRiders = Map.fromList [((tid, day), map (.personId.getId) here) | (tid, here) <- Map.toList trips]
                    }
             in (planned, [mkTripRow merchantOperatingCity now code tid day (departure tid) (length here) | (tid, here) <- Map.toList trips])
      pure (Just (map route byRoute))

-- | The session's cancellation window has closed: its FR and DR are made, whether or not one is confirmed yet.
isFinalised :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow Bool
isFinalised cityId date session = isJust <$> finalisedPlan cityId date session

-- | When a session is finalised by itself (finaliseAt) and when its first shuttle leaves: from the city's config and the
-- base plan's first departure that session. Nothing while the base has no trip that day.
sessionTimesOf :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow (Maybe (UTCTime, UTCTime))
sessionTimesOf cityId date session = do
  -- computed from the base (loadBase) on every rider's trip view otherwise: kept five minutes
  let cacheKey = sessionTimesKey cityId date session
  cached :: Maybe [(UTCTime, UTCTime)] <- Redis.safeGet cacheKey
  case cached of
    Just known -> pure (listToMaybe known)
    Nothing -> do
      cfg <- SShuttleConfig.getShuttleConfig cityId
      firsts <- sessionFirstDepartures cityId [date]
      let times = [(TripRules.finaliseAt cfg departure, departure) | (d, s', departure) <- firsts, d == date, s' == session]
      -- nothing is kept while there is no base (basePlanned answers nothing until then), or the next five
      -- minutes would say no shuttle runs
      unless (null times) $ Redis.setExp cacheKey times 300
      pure (listToMaybe times)

sessionTimesKey :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Text
sessionTimesKey cityId date session = "CorporateShuttle:SessionTimes:" <> cityId.getId <> ":" <> show date <> ":" <> show session

-- | The plan a session is confirmed on, as its confirmed trips say (their ids carry it: <trip>-D<yyyymmdd>-<FR|DR>).
chosenPlanOf :: [DShuttleTrip.ShuttleTrip] -> Maybe Text
chosenPlanOf trips = listToMaybe (mapMaybe (.chosenPlan) (filter ((== DShuttleTrip.CONFIRMED) . (.status)) trips))

-- | The base stops nobody coming uses that session: left out of its fixed plan.
droppedStopsOf :: DShuttleTrip.ShuttleSession -> Plan -> Plan -> [Text]
droppedStopsOf session base fixed = filter (`notElem` stopsOf fixed) (stopsOf base)
  where
    dir = sessionDirection session
    stopsOf routes = nubOrd [st.stopCode | (r, _) <- routes, dir `elem` map snd (Map.elems r.tripSlots), st <- r.stops, not st.isOffice]

-- | The session's plan: the fixed one once fixed, else for the riders coming so far, with the runs ops typed in.
sessionPlan :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow Plan
sessionPlan merchantOperatingCity date session =
  finalisedPlan merchantOperatingCity.id date session >>= maybe ((<>) <$> livePlan merchantOperatingCity date session <*> manualRoutesOf merchantOperatingCity.id date session) pure

-- | The session's routes for the riders of that date and session: subscribed on the date, riding that session that weekday
-- and not cancelled it. Route and trip ids get the session's tag (CORP-NY-1-AM, CORP-NY-1-AM-0830), so a date's morning
-- and evening plans go in one feed.
livePlan :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow Plan
livePlan merchantOperatingCity date session = map tag <$> sessionRoutes merchantOperatingCity date session
  where
    suffix = case session of DShuttleTrip.MORNING -> "-AM"; DShuttleTrip.EVENING -> "-PM"
    tag :: (PlannedRoute, [DPlanTrip.PlanTrip]) -> (PlannedRoute, [DPlanTrip.PlanTrip])
    tag (r, rows) =
      let code = r.routeCode <> suffix
          retag tid = code <> T.drop (T.length r.routeCode) tid
       in ( r {routeCode = code, tripSlots = Map.mapKeys retag r.tripSlots, tripRiders = Map.mapKeys (\(tid, d) -> (retag tid, d)) r.tripRiders},
            [t {DPlanTrip.tripId = retag t.tripId, DPlanTrip.routeCode = code} | t <- rows]
          )

-- | livePlan with the routes' own ids.
sessionRoutes :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow Plan
sessionRoutes merchantOperatingCity date session = do
  planned <- maybe [] (.savedPlan) <$> sessionBase merchantOperatingCity date session
  (subscribed, chosen) <- sessionSubscribers merchantOperatingCity date session
  cancelled <- cancelledRiders merchantOperatingCity.id date session
  moved <- rescheduledTrips merchantOperatingCity.id date session
  now <- getCurrentTime
  pure (keptRoutes (mkTripRow merchantOperatingCity now) date session subscribed (Set.difference subscribed cancelled) chosen moved planned)

-- | The routes that have riders planned that date and session, with those of them who ride. A stop, or a trip, all of whose
-- riders cancelled stays, and so do the road line and the times: they change only when ops change the route.
keptRoutes :: (Text -> Text -> Text -> Int -> Int -> DPlanTrip.PlanTrip) -> Day -> DShuttleTrip.ShuttleSession -> Set.Set Text -> Set.Set Text -> Map.Map Text Text -> Map.Map Text Text -> Plan -> Plan
keptRoutes mkRow date session planned riding chosen moved plan =
  [ (route', recount mkRow route' [])
    | (route, _) <- withChosenTrips day dir moved (withChosenStops dir chosen plan),
      let inSession (tid, d) _ = d == day && (snd <$> Map.lookup tid route.tripSlots) == Just dir
          trips = Map.filter (any (`Set.member` planned)) (Map.filterWithKey inSession route.tripRiders)
          aboard = Map.map (filter (`Set.member` riding)) trips
          live = Set.fromList (concat (Map.elems aboard))
          route' = (routeThrough route [st {stopRiders = filter (`Set.member` live) st.stopRiders} | st <- route.stops] route.shape route.distanceMeters aboard) {tripSlots = Map.filterWithKey (\tid _ -> Map.member (tid, day) trips) route.tripSlots},
      not (Map.null trips)
  ]
  where
    day = dayName date
    dir = sessionDirection session

-- | The riders of a date and session (confirmed for that day (enrolledOn), riding that session that weekday, not paused
-- and not cancelled it), and each one's stop that way: the one on their form, else the one their pass term was bought for.
sessionRiders :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow (Set.Set Text, Map.Map Text Text)
sessionRiders merchantOperatingCity date session = do
  (riders, chosen) <- sessionSubscribers merchantOperatingCity date session
  cancelled <- cancelledRiders merchantOperatingCity.id date session
  pure (Set.difference riders cancelled, Map.withoutKeys chosen cancelled)

cancelledRiders :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow (Set.Set Text)
cancelledRiders cityId date session = Set.fromList . map (.personId.getId) . filter ((== DShuttleTrip.CANCELLED) . (.status)) <$> Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session

-- | sessionRiders with the riders who cancelled, and those ops added for the day. Never the riders of a run ops typed in:
-- they have their trip.
sessionSubscribers :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow (Set.Set Text, Map.Map Text Text)
sessionSubscribers merchantOperatingCity date session = do
  shuttleCfg <- SShuttleConfig.getShuttleConfig merchantOperatingCity.id
  manual <- map (.personId) . filter (\t -> isManualTrip t && t.status == DShuttleTrip.CONFIRMED) <$> Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession merchantOperatingCity.id date session
  riding <- filter (\r -> Riders.ridesOn date session r && r.personId `notElem` manual) <$> Riders.corporateRiders merchantOperatingCity
  riders <- enrolledOn shuttleCfg date riding
  -- the stop a rider is at now (ops moved them for the day, or the plan put them there) wins over their base stop, and
  -- that over the stop they asked for (ops may have put them at another)
  opsStops <- dayStopsOf merchantOperatingCity.id date session
  added <- Map.keysSet <$> Trips.sessionEntries Trips.riderEntry merchantOperatingCity.id date session
  pure
    ( Set.union (Set.difference added (Set.fromList (map (.getId) manual))) (Set.fromList [Riders.riderKey r | (r, _) <- riders]),
      Map.union opsStops (Map.fromList [(Riders.riderKey r, stop) | (r, term) <- riders, Just stop <- [((\(_, _, baseStop) -> baseStop) <$> Riders.basePlaceOn session r) <|> Riders.stopCodeOn session r <|> (term >>= (.sourceStopCode))]])
    )

-- | Riders ride from the stop they subscribed with: in the direction's routes, a rider with a chosen stop who is not at it yet
-- is moved there (off the stop and trips the planner gave them, on the same days), onto a trip in their own slot that serves
-- it, else the first that does. A rider whose stop no route serves keeps the planner's stop.
withChosenStops :: Text -> Map.Map Text Text -> Plan -> Plan
withChosenStops dir chosen plan = foldl move plan (Map.toList chosen)
  where
    inDir :: PlannedRoute -> [Text]
    inDir r = [tid | (tid, (_, d)) <- Map.toList r.tripSlots, d == dir]
    -- the trips the rider is on this way, with their slots
    ridden :: Text -> PlannedRoute -> [Text]
    ridden rider r = nubOrd [maybe "" fst (Map.lookup tid r.tripSlots) | ((tid, _), ids) <- Map.toList r.tripRiders, tid `elem` inDir r, rider `elem` ids]
    isAt :: Text -> Text -> PlannedRoute -> Bool
    isAt rider stop r = not (null (ridden rider r)) && any (\st -> not st.isOffice && st.stopCode == stop && rider `elem` st.stopRiders) r.stops
    move p (rider, stop)
      | any (isAt rider stop . fst) p = p
      | otherwise =
        let slots = concatMap (ridden rider . fst) p
            serving = [(r.routeCode, tid, maybe "" fst (Map.lookup tid r.tripSlots)) | (r, _) <- p, any (\st -> not st.isOffice && st.stopCode == stop) r.stops, tid <- inDir r]
            days = nubOrd [d | (r, _) <- p, ((tid, d), ids) <- Map.toList r.tripRiders, tid `elem` inDir r, rider `elem` ids]
            offAll :: PlannedRoute -> PlannedRoute
            offAll r =
              r
                { stops = if null (ridden rider r) then r.stops else [st {stopRiders = filter (/= rider) st.stopRiders} | st <- r.stops],
                  tripRiders = Map.mapWithKey (\(tid, _) ids -> if tid `elem` inDir r then filter (/= rider) ids else ids) r.tripRiders
                }
            onto :: Text -> PlannedRoute -> PlannedRoute
            onto tid r =
              r
                { stops = [if not st.isOffice && st.stopCode == stop then st {stopRiders = nubOrd (rider : st.stopRiders)} else st | st <- r.stops],
                  tripRiders = foldl (\m d -> Map.insertWith (\new old -> nubOrd (old <> new)) (tid, d) [rider] m) r.tripRiders days
                }
         in case find (\(_, _, slot) -> slot `elem` slots) serving <|> listToMaybe serving of
              Just (code, tid, _) | not (null days) -> [(if r.routeCode == code then onto tid (offAll r) else offAll r, rows) | (r, rows) <- p]
              _ -> p

-- | Riders who rescheduled their trip of a date (rider -> base trip id) ride the trip they chose that day, at the stop the
-- plan has them at: off the trips it has them on that day and way, onto that one. A rider the chosen trip does not stop
-- for (their stop changed since, or ops changed the trip) stays where the plan put them.
withChosenTrips :: Text -> Text -> Map.Map Text Text -> Plan -> Plan
withChosenTrips day dir moved plan = foldl move plan (Map.toList moved)
  where
    inDir :: PlannedRoute -> Text -> Bool
    inDir r tid = (snd <$> Map.lookup tid r.tripSlots) == Just dir
    ridesOnDay :: Text -> PlannedRoute -> Bool
    ridesOnDay rider r = or [rider `elem` ids | ((tid, d), ids) <- Map.toList r.tripRiders, d == day, inDir r tid]
    servesAt :: Text -> Text -> PlannedRoute -> Bool
    servesAt target stop r = inDir r target && any (\st -> not st.isOffice && st.stopCode == stop) r.stops
    move p (rider, target) =
      case listToMaybe [st.stopCode | (r, _) <- p, ridesOnDay rider r, st <- r.stops, not st.isOffice, rider `elem` st.stopRiders] of
        Just stop | any (servesAt target stop . fst) p -> [(shift rider target stop r, rows) | (r, rows) <- p]
        _ -> p
    shift :: Text -> Text -> Text -> PlannedRoute -> PlannedRoute
    shift rider target stop r =
      let rode = ridesOnDay rider r
          onTarget = inDir r target
          off = Map.mapWithKey (\(tid, d) ids -> if d == day && inDir r tid then filter (/= rider) ids else ids) r.tripRiders
          trips = if onTarget then Map.insertWith (\new old -> nubOrd (old <> new)) (target, day) [rider] off else off
          atStop st
            | st.isOffice = st
            | onTarget && st.stopCode == stop = st {stopRiders = nubOrd (rider : st.stopRiders)}
            | rode = st {stopRiders = filter (/= rider) st.stopRiders}
            | otherwise = st
       in if rode || onTarget then r {tripRiders = trips, stops = map atStop r.stops} else r

-- | The rider cancels a seat through the ordinary booking cancel (API.UI.Cancel), until they board: before their boarding
-- time, and before the run's ride has picked them up. Their seat alone goes; the last seat on a run takes the run with it
-- (Trips.cancelSeatOrRun). Before the session is finalised it is the same as ops marking them not coming: the seat is on
-- no run yet, and finalising leaves a cancelled rider out (sessionRiders, fixSession).
cancelSeat :: DPerson.Person -> DBooking.Booking -> Environment.Flow ()
cancelSeat person asked = do
  let findTrip booking = tripOfSeat person booking >>= fromMaybeM (BookingDoesNotExist booking.id.getId)
  timeDiff <- SShuttleConfig.cityTimeDiff person.merchantOperatingCityId
  (date, session) <- (\t -> (t.serviceDate, t.session)) <$> findTrip asked
  merchantOperatingCity <- QMerchantOperatingCity.findById person.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound person.merchantOperatingCityId.getId)
  Redis.withWaitAndLockRedis (sessionLockKey merchantOperatingCity.id date session) 300 100000 $ do
    -- read again under the lock: the session may have been finalised while this waited, and the seat be on a run now
    booking <- QRB.findById asked.id >>= fromMaybeM (BookingDoesNotExist asked.id.getId)
    when (Seats.seatEnded booking.status) $ throwError (InvalidRequest "This ride has ended or was replaced; it cannot be cancelled")
    trip <- findTrip booking
    unless (cancellable trip) $ throwError (InvalidRequest "This shuttle ride is not booked")
    now <- getCurrentTime
    mbRide <- QRide.findActiveByRBId booking.id
    let boardAt = Trips.boardingTime timeDiff trip booking
    open <- cancelOpen now (cancelTimes timeDiff trip (Just (boardAt, boardAt))) mbRide (Just booking.id)
    unless open $
      throwError (InvalidRequest "The shuttle is at your stop or on its way with you: this ride can no longer be cancelled")
    Trips.cancelSeatOrRun merchantOperatingCity booking mbRide
  logInfo $ "Corporate shuttle: " <> show date <> " " <> show session <> ": " <> person.id.getId <> " cancelled their seat " <> asked.id.getId

-- | A seat the rider can still give up: waiting for its session to be finalised, or booked.
cancellable :: DShuttleTrip.ShuttleTrip -> Bool
cancellable trip = trip.status `elem` [DShuttleTrip.SCHEDULED, DShuttleTrip.CONFIRMED]

-- | The times a cancel closes by: the rider's own, or, for a rider on no trip yet (their seat has only the session's
-- start for a time), the session's end.
cancelTimes :: Seconds -> DShuttleTrip.ShuttleTrip -> Maybe (UTCTime, UTCTime) -> Maybe (UTCTime, UTCTime)
cancelTimes timeDiff trip times
  | trip.status == DShuttleTrip.SCHEDULED && isNothing trip.tripId = let end = snd (Trips.sessionWindow timeDiff trip.serviceDate trip.session) in Just (end, end)
  | otherwise = times

-- | 'changeOpen', and past the boarding time too while the run has a driver who has not reached the rider's stop: a late
-- shuttle need not come for a rider who will not be there.
cancelOpen :: UTCTime -> Maybe (UTCTime, UTCTime) -> Maybe DRide.Ride -> Maybe (Id.Id DBooking.Booking) -> Environment.Flow Bool
cancelOpen now times mbRide mbBookingId
  | changeOpen now times mbRide = pure True
  | maybe False Seats.seatWaiting mbRide = maybe (pure Nothing) QRB.findById mbBookingId >>= maybe (pure False) (fmap not . Seats.stopReached)
  | otherwise = pure False

-- | A booked seat can be cancelled or moved until the rider boards: before their boarding time (the first of the times),
-- and while the run's ride, if it has one, has not picked them up.
changeOpen :: UTCTime -> Maybe (UTCTime, UTCTime) -> Maybe DRide.Ride -> Bool
changeOpen now times mbRide = maybe False ((now <) . fst) times && maybe True (\r -> r.status `notElem` [DRide.INPROGRESS, DRide.COMPLETED]) mbRide

-- Trips (search request, quote and booking per employee, SharedLogic.CorporateShuttle.Trips) ----------------------------------------------------------------

-- | Change the employee's row for the date and session, or make it: change is given their row, or a new one with no route,
-- and gives the row to write (Nothing: leave it). One row per employee, date and session: it is looked up by employee just
-- before it is written (a list of the session's rows can miss one written a moment ago, and a second row would be made).
-- The callers hold the session's lock.
changeTrip :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Id.Id DPerson.Person -> (DShuttleTrip.ShuttleTrip -> Maybe DShuttleTrip.ShuttleTrip) -> Environment.Flow ()
changeTrip merchantOperatingCity date session personId change = void (writeTrip merchantOperatingCity date session personId change)

-- | 'changeTrip', answering the id of the row written (its search request's id), to read it back by its key.
writeTrip :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Id.Id DPerson.Person -> (DShuttleTrip.ShuttleTrip -> Maybe DShuttleTrip.ShuttleTrip) -> Environment.Flow (Maybe (Id.Id DShuttleTrip.ShuttleTrip))
writeTrip = writeTripAs Trips.Swapped

-- | 'writeTrip' saying why a seat the driver platform holds is replaced, when it is.
writeTripAs :: Trips.Replacement -> DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Id.Id DPerson.Person -> (DShuttleTrip.ShuttleTrip -> Maybe DShuttleTrip.ShuttleTrip) -> Environment.Flow (Maybe (Id.Id DShuttleTrip.ShuttleTrip))
writeTripAs replacement merchantOperatingCity date session personId change =
  Trips.findByPersonIdAndServiceDateAndSession personId date session >>= \case
    Just t -> forM (change t) $ \t' -> t'.id <$ Trips.updateByPrimaryKeyAs replacement t'
    Nothing -> do
      rowId <- Id.Id <$> generateGUID
      now <- getCurrentTime
      forM (change (newTrip rowId now)) $ \t' -> t'.id <$ Trips.create t'
  where
    newTrip rowId now =
      DShuttleTrip.ShuttleTrip
        { id = rowId,
          personId,
          serviceDate = date,
          session,
          status = DShuttleTrip.SCHEDULED,
          stopCode = Nothing,
          stopName = Nothing,
          stopLat = Nothing,
          stopLon = Nothing,
          stopTime = Nothing,
          officeStopCode = Nothing,
          officeName = Nothing,
          officeLat = Nothing,
          officeLon = Nothing,
          officeTime = Nothing,
          timeSlot = Nothing,
          routeId = Nothing,
          tripId = Nothing,
          vehicleServiceTier = Nothing,
          chosenPlan = Nothing,
          bppRideId = Nothing,
          merchantId = merchantOperatingCity.merchantId,
          merchantOperatingCityId = merchantOperatingCity.id,
          createdAt = now,
          updatedAt = now
        }

-- | The row with the leg's route, trip, stop, office and times; with none of them when there is no leg.
withLeg :: Maybe TS.RiderLeg -> DShuttleTrip.ShuttleTrip -> DShuttleTrip.ShuttleTrip
withLeg leg t =
  t
    { DShuttleTrip.stopCode = (.atStop.code) <$> leg,
      DShuttleTrip.stopName = (.atStop.name) <$> leg,
      DShuttleTrip.stopLat = (.atStop.lat) <$> leg,
      DShuttleTrip.stopLon = (.atStop.lon) <$> leg,
      DShuttleTrip.stopTime = clock . (.atStop.minutes) <$> leg,
      DShuttleTrip.officeStopCode = (.atOffice.code) <$> leg,
      DShuttleTrip.officeName = (.atOffice.name) <$> leg,
      DShuttleTrip.officeLat = (.atOffice.lat) <$> leg,
      DShuttleTrip.officeLon = (.atOffice.lon) <$> leg,
      DShuttleTrip.officeTime = clock . (.atOffice.minutes) <$> leg,
      DShuttleTrip.timeSlot = clock . (.trip.slot) <$> leg,
      DShuttleTrip.routeId = (.trip.routeCode) <$> leg,
      DShuttleTrip.vehicleServiceTier = leg >>= (.trip.vehicleServiceTier),
      DShuttleTrip.tripId = (.trip.tripId) <$> leg
    }
  where
    clock m = minutesToHHMM (m `mod` 1440)

-- | Where the plan has its riders: each one's stop and trip.
planPlaces :: Plan -> [TS.RiderPlace]
planPlaces plan =
  nubOrdOn
    (.rider)
    [ TS.RiderPlace {rider, plannedTrip = tid, stop = st.stopCode}
      | (r, _) <- plan,
        ((tid, _), ids) <- Map.toList r.tripRiders,
        rider <- ids,
        st <- take 1 [x | x <- r.stops, not x.isOffice, rider `elem` x.stopRiders]
    ]

-- | Every base rider's leg on a date and session (chosen: the pickup stops riders subscribed with; moved: the base trips
-- riders rescheduled onto that date).
baseLegs :: TS.OfficeOf -> SavedBase -> Day -> DShuttleTrip.ShuttleSession -> Map.Map Text Text -> Map.Map Text Text -> Map.Map Text TS.RiderLeg
baseLegs officeOf base date session chosen moved =
  Map.fromList
    [ (p.rider, leg)
      | p <- planPlaces (sessionBaseOf (dayName date) dir (withChosenTrips (dayName date) dir moved (withChosenStops dir chosen base.savedPlan))),
        Just leg <- [Map.lookup p.plannedTrip trips >>= TS.legAt (officeOf p.rider) p.stop]
    ]
  where
    dir = sessionDirection session
    trips = Map.fromList [(t.tripId, t) | t <- base.savedTrips]

-- | inParallel for writes: all of them are tried, then the first failure is thrown (inParallel drops it).
allInParallel :: (a -> Environment.Flow ()) -> [a] -> Environment.Flow ()
allInParallel f xs = void (writeAllInParallel f xs)

-- | 'allInParallel', answering what each write answers.
writeAllInParallel :: (a -> Environment.Flow b) -> [a] -> Environment.Flow [b]
writeAllInParallel f xs = do
  results <- inParallel (withTryCatch "corporateShuttle:write" . f) xs
  let failures = [show err :: Text | Left err <- results]
  whenJust (listToMaybe failures) $ \err -> throwError (InternalError ("Corporate shuttle: " <> show (length failures) <> " of " <> show (length xs) <> " rows not written: " <> err))
  unless (length results == length xs) $ throwError (InternalError "Corporate shuttle: some rows were not written")
  pure [b | Right b <- results]

-- A rider's trip once the session is fixed ---------------------------------------------------------------------------

-- | Where a planned trip puts the rider: its route, trip and the rider's stop.
tripPlace :: DShuttleTrip.ShuttleTrip -> Maybe (Text, Text, Text)
tripPlace t = (,,) <$> t.routeId <*> t.tripId <*> t.stopCode

-- | The plan's day key for a date (lower-case day name, as the trips' rows and tripRiders have it).
dayName :: Day -> Text
dayName date = T.toLower (show (dayOfWeek date))

-- | A rider's trip in a fixed plan on a date: its route, the rider's stop, and when the shuttle is at the stop they board
-- at and the one they leave at (morning: their stop, then the office; evening: the office, then their stop).
data RiderLeg = RiderLeg {legRoute :: PlannedRoute, legStop :: PlannedStop, boardingAt :: UTCTime, arrivalAt :: UTCTime}

-- | Nothing when the plan has no such trip that day, or its route does not stop at the rider's stop.
legOn :: Seconds -> Day -> DShuttleTrip.ShuttleSession -> Plan -> Text -> Text -> Text -> Maybe RiderLeg
legOn timeDiff date session plan routeId tid stopCode = do
  (route, rows) <- find ((== routeId) . (.routeCode) . fst) plan
  row <- find (\r -> r.tripId == tid && r.day == dayName date) rows
  departure <- parseHHMM row.departure
  stop <- find (\st -> not st.isOffice && st.stopCode == stopCode) route.stops
  office <- find (.isOffice) route.stops
  let (board, alight) = if session == DShuttleTrip.MORNING then (stop, office) else (office, stop)
      timeAt st = TripRules.departureAt timeDiff date ((departure + st.minutesFromStart) * 60)
  pure RiderLeg {legRoute = route, legStop = stop, boardingAt = timeAt board, arrivalAt = timeAt alight}

-- | Riders holding a seat on each trip of a session (not cancelled), by trip id.
seatsTaken :: [DShuttleTrip.ShuttleTrip] -> Map.Map Text Int
seatsTaken trips = Map.fromListWith (+) [(tid, 1) | t <- trips, t.status /= DShuttleTrip.CANCELLED, Just tid <- [t.tripId]]

-- | The fixed plan with a rider taken off one trip and/or put on another that day (by route and trip id): cancel, its
-- undo and reschedule keep the plan (the published timetable's rider counts, the control centre) as the riders left it.
reseat :: Text -> Text -> Text -> Maybe (Text, Text) -> Maybe (Text, Text) -> Plan -> Plan
reseat rider day stopCode mbOff mbOn = map move
  where
    move (r, rows) =
      let offs = [tid | Just (rid, tid) <- [mbOff], rid == r.routeCode]
          ons = [tid | Just (rid, tid) <- [mbOn], rid == r.routeCode]
          trips = foldr (\tid -> Map.insertWith (\new old -> nubOrd (old <> new)) (tid, day) [rider]) (foldr (\tid -> Map.adjust (filter (/= rider)) (tid, day)) r.tripRiders offs) ons
          atStop st
            | st.isOffice || st.stopCode /= stopCode = st
            | not (null ons) = st {stopRiders = nubOrd (rider : st.stopRiders)}
            | not (null offs) = st {stopRiders = filter (/= rider) st.stopRiders}
            | otherwise = st
       in if null offs && null ons
            then (r, rows)
            else (r {tripRiders = trips, stops = map atStop r.stops}, [row {DPlanTrip.riders = length (Map.findWithDefault [] (row.tripId, row.day) trips)} | row <- rows])

savePlan :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Plan -> Environment.Flow ()
savePlan cityId date session plan = Redis.setExp (sessionKey cityId date session) plan (3 * 24 * 3600)

-- | Another time of the same date and session the rider can move to.
data TripOption = TripOption {optionRouteId :: Text, optionTripId :: Text, optionBoardingAt :: UTCTime, optionArrivalAt :: UTCTime, optionFreeSeats :: Int, optionVehicleServiceTier :: Maybe DVST.ServiceTierType}

-- | The other trips of the session's plan that day the same way that stop at the rider's stop, have a free seat and
-- board later than now, soonest first. Empty once the rider's own trip has boarded.
tripOptions :: SShuttleConfig.Vehicles -> Seconds -> UTCTime -> Day -> DShuttleTrip.ShuttleSession -> Plan -> Map.Map Text Int -> RiderLeg -> (Text, Text, Text) -> [TripOption]
tripOptions vehicles timeDiff now date session plan taken current (_, tid, stop)
  | current.boardingAt <= now = []
  | otherwise =
    sortOn
      (.optionBoardingAt)
      [ TripOption {optionRouteId = r.routeCode, optionTripId = row.tripId, optionBoardingAt = leg.boardingAt, optionArrivalAt = leg.arrivalAt, optionFreeSeats = free, optionVehicleServiceTier = Just (routeTier vehicles r)}
        | (r, rows) <- plan,
          row <- rows,
          row.day == dayName date,
          row.tripId /= tid,
          (snd <$> Map.lookup row.tripId r.tripSlots) == Just (sessionDirection session),
          Just leg <- [legOn timeDiff date session plan r.routeCode row.tripId stop],
          leg.boardingAt > now,
          let free = TripRules.freeSeats (SShuttleConfig.vehicleSeats vehicles (Just (routeTier vehicles r))) (Map.findWithDefault 0 row.tripId taken),
          free > 0
      ]

-- | The rider's trip of a date and session as the app shows it.
data RiderTripView = RiderTripView
  { viewTrip :: Maybe DShuttleTrip.ShuttleTrip,
    -- | the session is finalised: the trip and its times are final, and the seat is a scheduled ride
    viewFinalised :: Bool,
    viewLeg :: Maybe RiderLeg,
    -- | when the shuttle is where the rider boards and where they leave it: their leg's on the plan, else their row's times
    viewTimes :: Maybe (UTCTime, UTCTime),
    viewCanCancel :: Bool,
    viewCanReschedule :: Bool,
    -- | the rider's own ride on the run of their trip, once a driver took it: its driver and vehicle
    viewDriverRide :: Maybe DRide.Ride,
    -- | the fare of the rider's seat, once the driver platform priced it
    viewFare :: Maybe Price
  }

-- | The rider's boarding and alighting times by their row's HH:MM times: their stop then the office in the morning, the
-- office then their stop in the evening. A time earlier on the clock than the boarding is the next day, as is an evening
-- boarding past midnight.
rowTimes :: Seconds -> DShuttleTrip.ShuttleTrip -> Maybe (UTCTime, UTCTime)
rowTimes timeDiff t = do
  stopAt <- t.stopTime >>= parseHHMM
  officeAt <- t.officeTime >>= parseHHMM
  let (board, alight) = if t.session == DShuttleTrip.MORNING then (stopAt, officeAt) else (TripRules.eveningMinutes officeAt, stopAt)
      clockAt m = TripRules.departureAt timeDiff t.serviceDate (m * 60)
  pure (clockAt board, clockAt (if alight < board then alight + 1440 else alight))

-- | The rider's ride on the run of their confirmed trip: their seat's live ride (made when a driver took the run); none
-- before that, or once they left the run. Read by the seat, the rider's own booking: the run's other seats are other
-- riders' rows, which a rider's request may not read (SharedLogic.Ownership).
runRideOf :: DShuttleTrip.ShuttleTrip -> Environment.Flow (Maybe DRide.Ride)
runRideOf trip
  | trip.status == DShuttleTrip.CONFIRMED && isJust trip.bppRideId = Trips.seatBookingIdOf trip >>= maybe (pure Nothing) QRide.findActiveByRBId
  | otherwise = pure Nothing

riderTripView :: DPerson.Person -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow RiderTripView
riderTripView person date session = do
  let cityId = person.merchantOperatingCityId
  timeDiff <- SShuttleConfig.cityTimeDiff cityId
  now <- getCurrentTime
  mbTrip <- Trips.findByPersonIdAndServiceDateAndSession person.id date session
  fare <- maybe (pure Nothing) Trips.seatFareOf mbTrip
  plan <- finalisedPlan cityId date session
  vehicles <- SShuttleConfig.getVehicles cityId
  driverRide <- maybe (pure Nothing) runRideOf mbTrip
  let status = (.status) <$> mbTrip
      place = mbTrip >>= tripPlace
      mbLeg = do
        p <- plan
        (rid, tid, stop) <- place
        legOn timeDiff date session p rid tid stop
      times = ((\leg -> (leg.boardingAt, leg.arrivalAt)) <$> mbLeg) <|> (mbTrip >>= rowTimes timeDiff)
      open = status == Just DShuttleTrip.CONFIRMED && changeOpen now times driverRide
  canCancel <- case mbTrip of
    Just t | cancellable t -> do
      mbBookingId <- if isJust driverRide then Trips.seatBookingIdOf t else pure Nothing
      cancelOpen now (cancelTimes timeDiff t times) driverRide mbBookingId
    _ -> pure False
  taken <- if open then seatsTaken <$> Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session else pure Map.empty
  let options = case (plan, mbLeg, place) of
        (Just p, Just leg, Just where') | open -> tripOptions vehicles timeDiff now date session p taken leg where'
        _ -> []
  pure
    RiderTripView
      { viewTrip = mbTrip,
        viewFinalised = isJust plan || maybe False isManualTrip mbTrip,
        viewLeg = mbLeg,
        viewTimes = times,
        viewCanCancel = canCancel,
        viewCanReschedule = not (null options),
        viewDriverRide = driverRide,
        viewFare = fare
      }

-- | The rider paused the shuttle from fromDate (through mbUntil, or on): their seats on finalised sessions in those dates
-- are cancelled (a session not finalised yet just leaves them out). Gives (cancelled, kept: seats that could no longer be).
cancelTripsInPause :: DPerson.Person -> Day -> Maybe Day -> Environment.Flow (Int, Int)
cancelTripsInPause person fromDate mbUntil = cancelSeatsFrom person fromDate mbUntil (\_ _ -> pure True)

-- | cancelTripsInPause, for the seats that are concerned; the others are not counted.
cancelSeatsFrom :: DPerson.Person -> Day -> Maybe Day -> (DShuttleTrip.ShuttleTrip -> Trips.Seat -> Environment.Flow Bool) -> Environment.Flow (Int, Int)
cancelSeatsFrom person fromDate mbUntil concerned = do
  now <- getCurrentTime
  rows <- Trips.findAllSeatsAhead person.id now
  let concernedRows = [row | row <- rows, row.trip.status == DShuttleTrip.CONFIRMED, fromDate <= row.trip.serviceDate, maybe True (row.trip.serviceDate <=) mbUntil]
  results <- fmap catMaybes . forM concernedRows $ \row -> case row.seat of
    Just seat | not (Seats.seatEnded seat.booking.status) -> do
      cancels <- concerned row.trip seat
      if cancels then Just . either (const False) (const True) <$> withTryCatch "shuttlePause:cancel" (cancelSeat person seat.booking) else pure Nothing
    _ -> pure (Just False)
  pure (length (filter (== True) results), length (filter not results))

-- | The rider discontinues their trip, saying why: it ends (Store.discontinue) and its seats still to board go, not one of a
-- trip asked for since (TripRules.seatOfEndedTrip). Gives (cancelled, kept) as cancelTripsInPause does. Safe to run again:
-- it then does what is left.
discontinueTrip :: DPerson.Person -> Maybe (Id.Id DRT.RecurringTrip) -> Text -> Environment.Flow (Int, Int)
discontinueTrip person mbTripId reason = do
  plan <- Store.discontinue person.id mbTripId reason
  timeDiff <- SShuttleConfig.cityTimeDiff person.merchantOperatingCityId
  now <- getCurrentTime
  let ofTheTrip trip seat = do
        added <- Trips.sessionEntries Trips.riderEntry trip.merchantOperatingCityId trip.serviceDate trip.session
        let byHand = isManualTrip trip || Map.member person.id.getId added
        -- placed when the seat was last written: made, or set on its run in place (Trips.reseat)
        pure (maybe False (\endedAt -> TripRules.seatOfEndedTrip endedAt byHand seat.booking.createdAt seat.booking.updatedAt) plan.endedAt)
  -- from yesterday: its evening's seats can board after midnight
  if plan.cancelsRides then cancelSeatsFrom person (addDays (-1) (TripRules.localDay timeDiff now)) Nothing ofTheTrip else pure (0, 0)

-- | Runs the city's discontinues again while they have work left: the open change to the trip, or a seat still booked, of
-- one that was cut short or could not cancel a seat (the trip has ended by then, so the rider has nothing to stop again).
-- One older than the furthest seat the trip can have had (Trips.openTripsAhead) has none left. One failing does not stop the others.
finishDiscontinues :: Id.Id DMOC.MerchantOperatingCity -> Environment.Flow ()
finishDiscontinues cityId = do
  now <- getCurrentTime
  rows <- Store.cityRows cityId Nothing Nothing
  let changed = Set.fromList [old.getId | t <- rows, t.status `elem` [DRT.REQUESTED, DRT.REJECTED], Just old <- [t.replaces]]
      -- a trip that was in force has its review; a request had no seats
      seatsLeft t
        | isNothing t.reviewedAt = pure False
        | otherwise = any ((== DShuttleTrip.CONFIRMED) . (.trip.status)) <$> Trips.findAllSeatsAhead t.riderId now
      finish t reason = do
        unfinished <- if Set.member t.id.getId changed then pure True else seatsLeft t
        if unfinished then QPerson.findById t.riderId >>= mapM (\person -> discontinueTrip person (Just t.id) reason) else pure Nothing
  forM_ [(t, reason) | t <- rows, t.status == DRT.DISCONTINUED, t.updatedAt > addUTCTime (negate Trips.openTripsAhead) now, Just reason <- [t.discontinueReason]] $ \(t, reason) ->
    withTryCatch "shuttle:finishDiscontinue" (finish t reason) >>= \case
      Right result -> forM_ result $ \(cancelled, _) -> when (cancelled > 0) $ logInfo ("Corporate shuttle: " <> show cancelled <> " seats left by the discontinue of " <> t.id.getId <> " cancelled")
      Left err -> logError ("Corporate shuttle: could not finish the discontinue of " <> t.id.getId <> ": " <> show err)

-- | The rider's trip a seat booking is (a seat is a booking of its trip, the trip's id its transaction id). Nothing when
-- the booking is not a seat of the rider's.
tripOfSeat :: DPerson.Person -> DBooking.Booking -> Environment.Flow (Maybe DShuttleTrip.ShuttleTrip)
tripOfSeat person booking
  | booking.riderId /= person.id || not (Seats.isSeat booking) = pure Nothing
  | otherwise = do
    timeDiff <- SShuttleConfig.cityTimeDiff person.merchantOperatingCityId
    fmap (.trip) . listToMaybe <$> Trips.tripRows timeDiff [Id.Id booking.transactionId]

-- | The rider moves the ride a seat booking is onto another trip of its date and session (one of rescheduleOptions).
rescheduleSeat :: DPerson.Person -> Id.Id DBooking.Booking -> Text -> Environment.Flow ()
rescheduleSeat person bookingId newTripId = do
  booking <- QRB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
  trip <- tripOfSeat person booking >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
  when (Seats.seatEnded booking.status) $ throwError (InvalidRequest "This ride has ended or was replaced; it cannot be moved")
  rescheduleTrip person trip.serviceDate trip.session newTripId

-- | The rider's other times for their trip of a date and session: once it is finalised, the plan's other trips that stop
-- at their stop with a free seat (tripOptions); nothing before.
rescheduleOptions :: DPerson.Person -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow [TripOption]
rescheduleOptions person date session = do
  let cityId = person.merchantOperatingCityId
  timeDiff <- SShuttleConfig.cityTimeDiff cityId
  now <- getCurrentTime
  finalisedPlan cityId date session >>= \case
    Nothing -> pure []
    Just plan -> do
      vehicles <- SShuttleConfig.getVehicles cityId
      Trips.findByPersonIdAndServiceDateAndSession person.id date session >>= \case
        Just trip | trip.status == DShuttleTrip.CONFIRMED,
                    Just p@(rid, tid, stop) <- tripPlace trip,
                    Just leg <- legOn timeDiff date session plan rid tid stop -> do
          taken <- seatsTaken <$> Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session
          pure (tripOptions vehicles timeDiff now date session plan taken leg p)
        _ -> pure []

-- | Moves the rider's trip of a date and session onto another of its times (one of rescheduleOptions), under the session's
-- lock so two riders cannot both take a trip's last seat.
rescheduleTrip :: DPerson.Person -> Day -> DShuttleTrip.ShuttleSession -> Text -> Environment.Flow ()
rescheduleTrip person date session newTripId = do
  let cityId = person.merchantOperatingCityId
  Redis.withWaitAndLockRedis (sessionLockKey cityId date session) 300 100000 $ do
    vehicles <- SShuttleConfig.getVehicles cityId
    timeDiff <- SShuttleConfig.cityTimeDiff cityId
    now <- getCurrentTime
    trip <- Trips.findByPersonIdAndServiceDateAndSession person.id date session >>= fromMaybeM (InvalidRequest "You have no shuttle trip in this session")
    plan <- finalisedPlan cityId date session >>= fromMaybeM (InvalidRequest "This session's rides are not set yet: change your recurring trip instead")
    unless (trip.status == DShuttleTrip.CONFIRMED) $ throwError (InvalidRequest "Only a booked trip can be rescheduled")
    p@(routeId, tid, stop) <- tripPlace trip & fromMaybeM (InvalidRequest "This trip has no shuttle time yet")
    leg <- legOn timeDiff date session plan routeId tid stop & fromMaybeM (InvalidRequest "This trip is no longer in the shuttle plan")
    unless (leg.boardingAt > now) $ throwError (InvalidRequest "The shuttle has reached your stop: this ride can no longer be moved")
    taken <- seatsTaken <$> Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session
    option <-
      find ((== newTripId) . (.optionTripId)) (tripOptions vehicles timeDiff now date session plan taken leg p)
        & fromMaybeM (InvalidRequest "That time has no free seat at your stop, or can no longer be changed to")
    savePlan cityId date session (reseat person.id.getId (dayName date) stop (Just (routeId, tid)) (Just (option.optionRouteId, option.optionTripId)) plan)
    -- a seat the driver platform holds ends RESCHEDULED and a replacement takes its place, as a rescheduled scheduled ride does;
    -- a seat not yet sent moves in place
    Trips.updateByPrimaryKeyAs Trips.Rescheduled trip {DShuttleTrip.routeId = Just option.optionRouteId, DShuttleTrip.tripId = Just option.optionTripId, DShuttleTrip.vehicleServiceTier = option.optionVehicleServiceTier, DShuttleTrip.updatedAt = now}
    -- the seat is on another run now: the driver platform learns of it as of any seat, through its init
    void $ Trips.sendConfirmedTrips cityId date session

-- | When the first shuttle of each session of these dates leaves, from the base routes and those ops changed for it (a trip
-- they moved earlier): the session is finalised finaliseBeforeSec before that.
sessionFirstDepartures :: Id.Id DMOC.MerchantOperatingCity -> [Day] -> Environment.Flow [(Day, DShuttleTrip.ShuttleSession, UTCTime)]
sessionFirstDepartures cityId dates = do
  merchantOperatingCity <- QMerchantOperatingCity.findById cityId >>= fromMaybeM (InvalidRequest ("City not found: " <> cityId.getId))
  timeDiff <- SShuttleConfig.cityTimeDiff cityId
  full <- basePlanned merchantOperatingCity
  sessions <- forM [(date, session) | date <- dates, session <- [DShuttleTrip.MORNING, DShuttleTrip.EVENING]] $ \(date, session) -> (date,session,) <$> dayRoutesOf cityId date session
  pure
    [ (date, session, TripRules.departureAt timeDiff date (earliest * 60))
      | (date, session, dayRoutes) <- sessions,
        let ownDepartures = [tripDeparture r tid | r <- dayRoutes, not (isManualRoute (r, [])), (tid, (_, dir)) <- Map.toList r.tripSlots, dir == sessionDirection session]
            departures =
              [ m
                | (r, rows) <- full,
                  row <- rows,
                  row.day == dayName date,
                  (snd <$> Map.lookup row.tripId r.tripSlots) == Just (sessionDirection session),
                  Just m <- [parseHHMM row.departure]
              ],
        earliest <- take 1 (sort (departures <> ownDepartures))
    ]

-- | Finalise a session: everyone enrolled that day (committed, riding that weekday, not paused, covered where the city
-- requires a subscription) gets their seat on their base leg of the GIMS routes (CONFIRMED), is told their stop and time,
-- and the trips go to the driver platform as runs (Trips.sendConfirmedTrips). Once: a finalised session is left as it is.
-- Needs the base saved from GIMS and a session whose day is not over (the job stops at its first departure; after it ops
-- finalise by hand). Gives whether this call finalised it.
finaliseSession :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow Bool
finaliseSession cityId date session = finaliseRoutes cityId date session Nothing

-- | 'finaliseSession', or with route codes only those routes' riders and runs: the session stays unfinalised (partKey) and
-- the rest are finalised with it, by the job or ops.
finaliseRoutes :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Maybe [Text] -> Environment.Flow Bool
finaliseRoutes cityId date session only = do
  merchantOperatingCity <- QMerchantOperatingCity.findById cityId >>= fromMaybeM (InvalidRequest ("City not found: " <> cityId.getId))
  mbLegs <- Redis.withWaitAndLockRedis (sessionLockKey cityId date session) 300 100000 $ do
    done <- isFinalised cityId date session
    if done
      then pure Nothing
      else do
        now <- getCurrentTime
        timeDiff <- SShuttleConfig.cityTimeDiff cityId
        departure <- fmap snd <$> sessionTimesOf cityId date session
        case departure of
          Nothing -> throwError (InvalidRequest "No shuttle runs this session: the GIMS routes have no trip then")
          Just leaves | TripRules.sessionOver timeDiff now date leaves -> throwError (InvalidRequest "This session's day is over: it can no longer be finalised")
          _ -> pure ()
        base <- sessionBase merchantOperatingCity date session >>= fromMaybeM (InvalidRequest "Save the base from GIMS first: the riders' seats are made from it")
        (subscribed, chosen) <- sessionSubscribers merchantOperatingCity date session
        moved <- rescheduledTrips cityId date session
        officeOf <- riderOffices cityId
        let legs = Map.filter (\leg -> maybe True (leg.trip.routeCode `elem`) only) (Map.restrictKeys (baseLegs officeOf base date session chosen moved) subscribed)
            -- a rider whose row for the date is cancelled, or marked a no-show on a route sent early, stays off it
            confirmed leg t
              | t.status `elem` [DShuttleTrip.CANCELLED, DShuttleTrip.NO_SHOW] = Nothing
              | otherwise = Just (withLeg (Just leg) t) {DShuttleTrip.status = DShuttleTrip.CONFIRMED}
        -- riders taken off, or not coming, this date do not count
        rows <- if isJust only then Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session else pure []
        let off = Set.fromList [t.personId.getId | t <- rows, t.status `elem` [DShuttleTrip.CANCELLED, DShuttleTrip.NO_SHOW]]
        when (isJust only && Map.null (Map.withoutKeys legs off)) $ throwError (InvalidRequest "None of these routes has riders this session")
        written <- writeAllInParallel (\(rider, leg) -> writeTrip merchantOperatingCity date session (Id.Id rider) (confirmed leg)) (Map.toList legs)
        case only of
          Just codes -> do
            -- until the job, or ops, finalise the rest: also after the first shuttle has left
            Redis.setExp (partKey cityId date session) True sessionTtl
            logEvent merchantOperatingCity date session "FINALISED" Nothing (show (Map.size legs) <> " riders sent early on " <> show codes) Nothing
          Nothing -> do
            made <- fromMaybe [] <$> planFromRows cityId date session
            -- a route everyone cancelled stays in the plan, for ops to put someone on it; one ops cancelled is kept apart
            kept <- sessionRoutes merchantOperatingCity date session
            gone <- cancelledRunsOf cityId date session
            let plan = made <> [x | x@(route, trips) <- kept, route.routeCode `notElem` map ((.routeCode) . fst) made, all ((== 0) . (.riders)) trips, all ((`Map.notMember` gone) . (.tripId)) trips]
            Redis.setExp (sessionKey cityId date session) plan sessionTtl
            void $ Redis.del (partKey cityId date session)
            logEvent merchantOperatingCity date session "FINALISED" Nothing (show (Map.size legs) <> " riders on " <> show (length plan) <> " routes " <> show (map ((.routeCode) . fst) plan)) Nothing
        pure (Just (legs, catMaybes written))
  -- outside the session's lock, and not awaited: a push per rider, and the trips become the drivers' runs
  whenJust mbLegs $ \(legs, _) -> fork "corporateShuttle:tellRiders" $ tellRidersFinalised merchantOperatingCity date session legs
  whenJust mbLegs $ \(_, written) -> fork "corporateShuttle:sendConfirmedTrips" $ case only of
    Nothing -> sendRunsIfUnsent cityId date session
    Just _ -> void $ Trips.sendTripsByIds merchantOperatingCity date session written
  pure (isJust mbLegs)

-- | Ops finalise a session from the control centre: before its time (to test, or to get the runs to the drivers early), or
-- late, the same day.
finaliseSessionNow :: Id.ShortId DMerchant.Merchant -> Context.City -> Maybe Text -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow APISuccess
finaliseSessionNow merchantShortId opCity routes serviceDate session = do
  merchantOperatingCity <- findCity merchantShortId opCity
  let only = map baseRouteCode . filter (not . T.null) . map T.strip . T.splitOn "," <$> routes
  done <- finaliseRoutes merchantOperatingCity.id serviceDate session (mfilter (not . null) only)
  unless done $ throwError (InvalidRequest "This session is already finalised")
  pure Success

-- | Confirm a closed session on FR or DR: every rider's trip is updated to it and they are told their stop and time. Once and
-- for all: drivers get their runs from it (Trips.sendConfirmedTrips). Gives whether this call confirmed it (False: it already was).
confirmSession :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> ReplanPlan -> Text -> Environment.Flow Bool
confirmSession merchantOperatingCity date session choice who = do
  let cityId = merchantOperatingCity.id
  mbLegs <- Redis.withWaitAndLockRedis (sessionLockKey cityId date session) 300 100000 $ do
    already <- isJust <$> finalisedPlan cityId date session
    if already
      then pure Nothing
      else do
        plans <- Redis.safeGet (sessionPlansKey cityId date session) >>= fromMaybeM (InvalidRequest "This session has no plans yet: its cancellation window has not closed")
        hasBase <- isJust <$> loadBase merchantOperatingCity
        unless hasBase $ throwError (InvalidRequest "Save the base from GIMS first: FR and DR are made from it")
        legs <- fixSession merchantOperatingCity date session plans choice
        logEvent merchantOperatingCity date session "CONFIRMED" (Just (planText choice)) (planText choice <> " confirmed " <> who <> ": " <> show (Map.size legs) <> " riders on " <> show (length (planOf choice plans)) <> " routes") Nothing
        pure (Just legs)
  -- outside the session's lock, and not awaited: a push per rider
  whenJust mbLegs $ \legs -> fork "corporateShuttle:tellRiders" $ tellRidersFinalised merchantOperatingCity date session legs
  -- and the session's trips, with their stops and times, become the drivers' runs
  whenJust mbLegs $ \_ -> fork "corporateShuttle:sendConfirmedTrips" $ sendRunsIfUnsent cityId date session
  pure (isJust mbLegs)

-- | A confirmed session's trips go to the driver platform to become its runs, until it has them all: confirmSession sends
-- them, and the FinaliseShuttleSessions job sends again a session whose send failed (the driver platform was down, say).
sendRunsIfUnsent :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow ()
sendRunsIfUnsent cityId date session = do
  confirmed <- isJust <$> finalisedPlan cityId date session
  pending <- Trips.confirmedWithoutRun cityId date session
  when (confirmed && pending > 0) $ void $ Trips.sendConfirmedTrips cityId date session

-- | The city's re-plan config, from its corporateShuttleConfig (the planner block).
replanConfigOf :: DMOC.MerchantOperatingCity -> Environment.Flow SessionReplanConfig
replanConfigOf merchantOperatingCity = sessionReplanConfigOf <$> SShuttleConfig.getShuttleConfig merchantOperatingCity.id

-- | Tell each rider their stop and time (the daily trip details push).
tellRiders :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Map.Map Text TS.RiderLeg -> Environment.Flow ()
tellRiders = tellRidersVia False

-- | 'tellRiders' as the session is finalised (by the job, or by ops): in a city that sends the planned trip on WhatsApp
-- too (corporateShuttleConfig.sendTripPlannedViaWhatsapp), each rider opted in gets it there as well. Only then: a
-- change ops make later, or the driver being assigned, is told by push alone.
tellRidersFinalised :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Map.Map Text TS.RiderLeg -> Environment.Flow ()
tellRidersFinalised = tellRidersVia True

tellRidersVia :: Bool -> DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Map.Map Text TS.RiderLeg -> Environment.Flow ()
tellRidersVia finalised merchantOperatingCity date session legs = unless (Map.null legs) $ do
  timeDiff <- SShuttleConfig.cityTimeDiff merchantOperatingCity.id
  onWhatsapp <- if finalised then maybe False (fromMaybe False . (.sendTripPlannedViaWhatsapp)) <$> SShuttleConfig.findShuttleConfig merchantOperatingCity.id else pure False
  now <- getCurrentTime
  let boardsAt leg = TripRules.departureAt timeDiff date (boardingMinutes leg * 60)
  -- a session finalised late: nobody is told of a time that has passed
  forM_ [x | x@(_, leg) <- Map.toList legs, boardsAt leg > now] $ \(rider, leg) ->
    withTryCatch "shuttleSession:notify" (tell onWhatsapp (boardsAt leg) (Id.Id rider) leg) >>= \case
      Right () -> pure ()
      Left err -> logError ("Corporate shuttle: could not tell " <> rider <> " their trip: " <> show err)
  where
    tell onWhatsapp boardsAt personId leg = do
      person <- QPerson.findById personId >>= fromMaybeM (InvalidRequest ("Person not found: " <> personId.getId))
      -- the ride's booking, for the app to open it as a scheduled ride
      mbBookingId <- Trips.findByPersonIdAndServiceDateAndSession personId date session >>= maybe (pure Nothing) Trips.seatBookingIdOf
      Notify.notifyShuttleTripPlanned person date (show session) leg.trip.tripId leg.atStop.name boardsAt mbBookingId
      when onWhatsapp $ Notify.whatsappShuttleTripPlanned person leg.atStop.name boardsAt

-- | Riders whose ride ops' edits changed: another route, stop, time or vehicle, or a new ride. A run only resent
-- (new trip id or seat, same ride) is no change, so they get no push.
changedLegs :: (Text -> Maybe DShuttleTrip.ShuttleTrip) -> [DShuttleTrip.ShuttleTrip] -> Map.Map Text TS.RiderLeg -> Map.Map Text TS.RiderLeg
changedLegs before after = Map.filterWithKey (\rider _ -> rideChanged (before rider) (Map.lookup rider afterOf))
  where
    afterOf = Map.fromList [(t.personId.getId, t) | t <- after]
    riding t = t.status `elem` [DShuttleTrip.CONFIRMED, DShuttleTrip.SCHEDULED] && isJust t.tripId
    seen t = (baseRouteCode <$> t.routeId, t.stopCode, t.stopTime, t.officeTime)
    -- a vehicle is a change only when both are known (a row from the base may not name it yet)
    otherVehicle was now = fromMaybe False ((/=) <$> was.vehicleServiceTier <*> now.vehicleServiceTier)
    rideChanged mbWas mbNow = case (mfilter riding mbWas, mfilter riding mbNow) of
      (Just was, Just now) -> seen was /= seen now || otherVehicle was now
      (Nothing, Just _) -> True
      _ -> False

-- | When the shuttle is where the rider boards: their stop (morning), the office (evening).
boardingMinutes :: TS.RiderLeg -> Int
boardingMinutes leg = if leg.trip.toOffice then leg.atStop.minutes else leg.atOffice.minutes

-- | How long a session's plans are kept in Redis.
sessionTtl :: Redis.ExpirationTime
sessionTtl = 3 * 24 * 3600

-- | A session's three plans once its window closed.
sessionPlansKey :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Text
sessionPlansKey cityId date session = "CorporateShuttle:SessionPlans:" <> cityId.getId <> ":" <> show date <> ":" <> show session

planOf :: ReplanPlan -> SessionPlans -> Plan
planOf FR plans = plans.fixedPlan
planOf DR plans = plans.dynamicPlan

-- | Fix the session on one of its plans: every rider coming gets their route, trip, stop, office and times on it (CONFIRMED),
-- the plan becomes the session's, and the base stops it leaves out are noted. Cancelled rows are never touched. The session
-- counts as confirmed only once every row is written: when one fails it can be confirmed again. Without a base
-- saved from GIMS no row is written. Gives the riders' legs as written.
fixSession :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> SessionPlans -> ReplanPlan -> Environment.Flow (Map.Map Text TS.RiderLeg)
fixSession merchantOperatingCity date session plans choice = do
  officeOf <- riderOffices merchantOperatingCity.id
  let cityId = merchantOperatingCity.id
      plan = planOf choice plans
      emptyStops = droppedStopsOf session plans.basePlan plan
      legs = planLegs officeOf plan
  hasBase <- isJust <$> loadBase merchantOperatingCity
  when hasBase $ do
    let lost = [p.rider | p <- planPlaces plan, Map.notMember p.rider legs]
    unless (null lost) $ throwError (InternalError ("Corporate shuttle: " <> show (length lost) <> " riders of the " <> planText choice <> " plan have no stop and office on their trip"))
    existing <- Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session
    let gone = [t.personId | t <- existing, t.status /= DShuttleTrip.CANCELLED, not (isManualTrip t), isJust t.tripId, Map.notMember t.personId.getId legs]
        confirmed leg t
          | t.status == DShuttleTrip.CANCELLED = Nothing
          | otherwise = Just (withLeg (Just leg) t) {DShuttleTrip.status = DShuttleTrip.CONFIRMED, DShuttleTrip.chosenPlan = Just (planText choice)}
        offRoute t = if t.status == DShuttleTrip.CANCELLED then Nothing else Just (withLeg Nothing t) {DShuttleTrip.status = DShuttleTrip.SCHEDULED, DShuttleTrip.chosenPlan = Nothing, DShuttleTrip.bppRideId = Nothing}
    allInParallel (\(rider, leg) -> changeTrip merchantOperatingCity date session (Id.Id rider) (confirmed leg)) (Map.toList legs)
    allInParallel (\personId -> changeTrip merchantOperatingCity date session personId offRoute) gone
  Redis.setExp (sessionKey cityId date session) plan sessionTtl
  logInfo $
    "Corporate shuttle: fixed " <> show date <> " " <> show session <> " on " <> planText choice <> ": " <> show (Map.size legs) <> " riders on "
      <> show (length plan)
      <> " routes "
      <> show (map ((.routeCode) . fst) plan)
      <> "; base stops with nobody coming, left out: "
      <> show emptyStops
  pure (if hasBase then legs else Map.empty)

-- | Every rider's leg on the plan's own trips and times.
-- | Each rider's company, by rider (their recurring trip's).
riderCompanies :: Id.Id DMOC.MerchantOperatingCity -> Environment.Flow (Text -> Maybe DPassOrganization.PassOrganization)
riderCompanies cityId = do
  companies <- Riders.corporateCompanies cityId
  rows <- Store.cityRows cityId Nothing Nothing
  let byId = Map.fromList [(c.id, c) | c <- companies]
      -- the office of the rider's trip in force, else of their newest version (rows come newest first; the last one wins)
      inOrder = reverse rows <> filter ((== DRT.APPROVED) . (.status)) rows
      byRider = Map.fromList [(t.riderId.getId, c) | t <- inOrder, Just company <- [t.programId], Just c <- [Map.lookup company byId]]
  pure (`Map.lookup` byRider)

-- | Each rider's company office, by rider: on a trip with riders of more companies their leg ends (or starts) at it.
riderOffices :: Id.Id DMOC.MerchantOperatingCity -> Environment.Flow TS.OfficeOf
riderOffices cityId = do
  companyOf <- riderCompanies cityId
  pure (\rider -> companyOf rider >>= \c -> (,) <$> c.officeLat <*> c.officeLon)

-- | Whether the stop is this office's stop: the company's code, and within officeStopMeters of the office.
isOfficeOf :: PlannedStop -> DPassOrganization.PassOrganization -> Bool
isOfficeOf st c = st.isOffice && ("CORP_" <> orgCode c.name <> "_") `T.isPrefixOf` st.stopCode && maybe True (\office -> RP.metersBetween office (stopPlace st) <= officeStopMeters) (Maps.LatLong <$> c.officeLat <*> c.officeLon)

-- | How far from an office its stop on the road can be (nearestRoad moves it to the road).
officeStopMeters :: Double
officeStopMeters = 500

-- | An office's stop name: the company's, with the office's address (a company with more offices has a stop at each).
officeLabel :: DPassOrganization.PassOrganization -> Text
officeLabel c = c.name <> " office" <> maybe "" (\a -> " (" <> a <> ")") (mfilter (not . T.null) (T.strip <$> c.address))

-- | Whether the route stops at the company's office: its own company's, or one of another's on it.
hasOfficeOf :: PlannedRoute -> DPassOrganization.PassOrganization -> Bool
hasOfficeOf route c = c.id == route.passOrganizationId || any (`isOfficeOf` c) route.stops

-- | The office stops of a route for the companies of its riders (and the route's own), each once.
officesFor :: DMOC.MerchantOperatingCity -> Plan -> (Text -> Maybe DPassOrganization.PassOrganization) -> Maybe DPassOrganization.PassOrganization -> [Text] -> Environment.Flow [PlannedStop]
officesFor merchantOperatingCity plan companyOf own riders = mapM (officeStopOf merchantOperatingCity plan) (nubOrdOn (.id) (maybeToList own <> mapMaybe companyOf riders))

-- | A route's office stops in driving order: morning, nearest the last pickup first; evening, nearest the first drop last.
throughOffices :: Bool -> [PlannedStop] -> [PlannedStop] -> [PlannedStop]
throughOffices toWork pickups offices = if toWork then pickups <> ordered else ordered <> pickups
  where
    ordered = sortOn (\o -> (if toWork then identity else negate) (maybe 0 (RP.metersBetween (stopPlace o) . stopPlace) (if toWork then lastMay pickups else listToMaybe pickups))) (nubOrdOn (.stopCode) offices)

planLegs :: TS.OfficeOf -> Plan -> Map.Map Text TS.RiderLeg
planLegs officeOf plan = Map.fromList [(p.rider, leg) | p <- planPlaces plan, Just leg <- [Map.lookup p.plannedTrip trips >>= TS.legAt (officeOf p.rider) p.stop]]
  where
    trips = Map.fromList [(t.tripId, t) | (route, _) <- plan, t <- tripStopsOf route]

-- | A route's trips, each with its stops and their times.
tripStopsOf :: PlannedRoute -> [TS.ShuttleTripStops]
tripStopsOf r =
  [ TS.ShuttleTripStops
      { tripId = tid,
        routeCode = r.routeCode,
        company = r.passOrganizationId.getId,
        toOffice = dir == "TO_OFFICE",
        slot = fromMaybe 0 (parseHHMM slot),
        calls = [TS.TripStop {code = st.stopCode, name = st.name, lat = st.lat, lon = st.lon, minutes = tripDeparture r tid + st.minutesFromStart, office = st.isOffice} | st <- r.stops],
        vehicleServiceTier = r.vehicleServiceTier
      }
    | (tid, (slot, dir)) <- Map.toList r.tripSlots
  ]

-- Publishing ----------------------------------------------------------------------------------------------------------

-- | Plan the city's routes from the interest forms and give them as the city's GTFS feed (corp_<city>), to load into the
-- GIMS editor: a new feed from the zip the first time, a reload of the feed after that.
-- Ops' edits from the console's Routes view (stops reordered, moved or taken out, the vehicle chosen) are laid over the
-- routes published, so the feed carries them; they are kept nowhere else, GIMS has them once the feed is loaded there.
publishGtfs :: Id.ShortId DMerchant.Merchant -> Context.City -> Maybe Bool -> Maybe Day -> ShuttleAPI.ShuttleRoutesPublishReq -> Environment.Flow ShuttleAPI.ShuttleRoutesPublishResp
publishGtfs merchantShortId opCity mbSubscribedOnly mbServiceDate req = do
  merchantOperatingCity <- findCity merchantShortId opCity
  -- for a date: its morning and evening plans (each fixed once its window closed), as one feed
  routes <-
    filter (not . null . snd) <$> case mbServiceDate of
      Just date -> concat <$> mapM (sessionPlan merchantOperatingCity date) [DShuttleTrip.MORNING, DShuttleTrip.EVENING]
      Nothing -> planCity merchantOperatingCity (fromMaybe False mbSubscribedOnly)
  when (null routes) $ throwError $ InvalidRequest "There are no routes to publish yet: plan the base routes first"
  published <- withRouteEdits merchantOperatingCity req.edits routes
  -- the base feed: where ops' edits put the riders (and the vehicles) is kept, for when it is read back from GIMS
  when (isNothing mbServiceDate && mbSubscribedOnly /= Just True) $
    Redis.setExp (baseDraftKey merchantOperatingCity.id) published savedBaseTtl
  forM_ published $ \(r, _) -> do
    let times = map (.minutesFromStart) r.stops
    unless (length r.stops >= 2) $ throwError $ InvalidRequest (r.routeCode <> " needs at least 2 stops")
    unless (take 1 times == [0] && and (zipWith (<) times (drop 1 times))) $ throwError $ InvalidRequest (r.routeCode <> ": the stop times must increase")
  now <- getCurrentTime
  -- the city's plan (not one date's): riders ops approved at their own location get the stop it planned for them
  when (isNothing mbServiceDate) $ assignNewStops merchantOperatingCity published
  let city = T.drop 5 (SShuttleConfig.corpFeedKey merchantOperatingCity)
      folder = city <> ".corp_shuttle.gtfs"
      files = gtfsFiles merchantOperatingCity (utctDay now) published
      archive = foldr (\(name, body) -> Zip.addEntryToArchive (Zip.toEntry (T.unpack (folder <> "/" <> name)) 315532800 (BL.fromStrict (TE.encodeUtf8 body)))) Zip.emptyArchive files
  pure ShuttleAPI.ShuttleRoutesPublishResp {ShuttleAPI.fileName = folder <> ".zip", ShuttleAPI.gtfsZipBase64 = TE.decodeUtf8 (B64.encode (BL.toStrict (Zip.fromArchive archive)))}

-- | The routes with ops' edits laid over them: each edited route through its pickup stops as edited (in ops' order, where
-- they were moved to, the riders of a stop taken out off the route), driven again, its trips leaving so as to
-- keep their slots, and running with the vehicle chosen. A stop moved is moved on every route that stops there: a stop
-- code is one place; one renamed is renamed on all of them too. An edit names a route published and only its pickup stops; a vehicle is one of the city's (one with too
-- few seats is ops' call: routeWarnings says so before it is saved).
withRouteEdits :: DMOC.MerchantOperatingCity -> [ShuttleAPI.ShuttleRouteEdit] -> Plan -> Environment.Flow Plan
withRouteEdits _ [] plan = pure plan
withRouteEdits merchantOperatingCity edits plan = do
  planner <- getPlannerConfig merchantOperatingCity
  vehicles <- SShuttleConfig.getVehicles merchantOperatingCity.id
  now <- getCurrentTime
  checked <- forM edits $ \e -> do
    let code = T.strip e.routeCode
        bad :: Text -> Environment.Flow b
        bad why = throwError (InvalidRequest ("Route " <> code <> ": " <> why))
        codes = map (T.strip . (.stopCode)) e.stops
    route <- maybe (bad "not among the routes published") (pure . fst) (find ((== code) . (.routeCode) . fst) plan)
    unless (length (nubOrd codes) == length codes) $ bad "a stop is named twice"
    forM_ codes $ \c -> unless (any (\st -> not st.isOffice && st.stopCode == c) route.stops) $ bad ("it has no pickup stop " <> c)
    forM_ e.vehicle $ \v ->
      when (isNothing (SShuttleConfig.seatsOf vehicles v)) $ bad ("the city's shuttles do not include " <> show v)
    stops <- forM e.stops $ \st -> case (st.lat, st.lon) of
      (Just lat, Just lon) | abs lat <= 90 && abs lon <= 180 -> pure (T.strip st.stopCode, Just (lat, lon))
      (Nothing, Nothing) -> pure (T.strip st.stopCode, Nothing)
      _ -> bad ("stop " <> st.stopCode <> " is moved to no valid place: give both lat and lon")
    pure (code, (stops, e.vehicle))
  let byCode = Map.fromList checked
      -- a stop moved is moved wherever it is: its code is one place, on every route that stops there and in the feed
      moves = Map.fromList [(c, ll) | (_, (stops, _)) <- checked, (c, Just ll) <- stops]
      moveAll sts = [maybe st (\(lat, lon) -> st {lat, lon}) (mfilter (const (not st.isOffice)) (Map.lookup st.stopCode moves)) | st <- sts]
      spot (st :: PlannedStop) = (st.stopCode, st.lat, st.lon)
      names = Map.fromList [(T.strip st.stopCode, new) | e <- edits, st <- e.stops, Just new <- [mfilter (not . T.null) (T.strip <$> st.name)]]
      renamed :: PlannedRoute -> PlannedRoute
      renamed route
        | any (\st -> not st.isOffice && maybe False (/= st.name) (Map.lookup st.stopCode names)) route.stops = routeThrough route (map withName route.stops) route.shape route.distanceMeters route.tripRiders
        | otherwise = route
      withName :: PlannedStop -> PlannedStop
      withName st = PlannedStop {stopCode = st.stopCode, name = if st.isOffice then st.name else Map.findWithDefault st.name st.stopCode names, lat = st.lat, lon = st.lon, minutesFromStart = st.minutesFromStart, isOffice = st.isOffice, stopRiders = st.stopRiders}
  forM plan $ \(route, rows) -> do
    let edit = Map.lookup route.routeCode byCode
        sts = moveAll (maybe route.stops (\(stops, _) -> fromMaybe route.stops (editedStops route stops)) edit)
        changed = map spot sts /= map spot route.stops
        -- the riders of a stop taken out: off the route, back to the requests
        staying = Set.fromList (concatMap (.stopRiders) sts)
        takenOff = Set.fromList [rider | st <- route.stops, rider <- st.stopRiders, Set.notMember rider staying]
        boarding = if Set.null takenOff then route.tripRiders else Map.filter (not . null) (Map.map (filter (`Set.notMember` takenOff)) route.tripRiders)
    driven <-
      if not changed
        then pure route
        else do
          (timed, shape, meters) <- retimeAt (routeSlot route) planner merchantOperatingCity sts
          pure (routeThrough route timed shape meters boarding)
    let vehicle = edit >>= snd
        route' = renamed (driven {vehicleServiceTier = vehicle <|> driven.vehicleServiceTier})
    when (changed || isJust vehicle) $
      logInfo ("Corporate shuttle: " <> route.routeCode <> " with ops' edit" <> (if changed then ": stops " <> T.intercalate ", " (map (.stopCode) sts) else "") <> maybe "" ((", vehicle " <>) . show) vehicle)
    pure (route', if changed then [mkTripRow merchantOperatingCity now route.routeCode row.tripId row.day (tripDeparture route' row.tripId) (if Set.null takenOff then row.riders else length (Map.findWithDefault [] (row.tripId, row.day) boarding)) | row <- rows] else rows)

-- | The route's stops as the edit has them: its pickup stops in ops' order, at their new places, the office where the
-- planner had it (first or last); a stop left out goes with its riders. Nothing when the edit has
-- no stops (the route keeps its stops).
editedStops :: PlannedRoute -> [(Text, Maybe (Double, Double))] -> Maybe [PlannedStop]
editedStops route edit = do
  guard (not (null edit))
  let pickups = filter (not . (.isOffice)) route.stops
      offices = filter (.isOffice) route.stops
      officeFirst = maybe False (.isOffice) (listToMaybe route.stops)
  kept <- forM edit $ \(code, moved) -> do
    st <- find ((== code) . (.stopCode)) pickups
    pure (maybe st (movedTo st) moved)
  pure (if officeFirst then offices <> kept else kept <> offices)
  where
    movedTo st (lat, lon) = st {lat, lon}

-- | Riders who asked for their own location (no stop chosen) get the home-side stop the published plan gave them each
-- way; a way the plan does not serve keeps its stop. A rider dropped in the evening where they are picked up gets the stop
-- found either way for both.
assignNewStops :: DMOC.MerchantOperatingCity -> Plan -> Environment.Flow ()
assignNewStops merchantOperatingCity published = do
  riders <- Riders.corporateRiders merchantOperatingCity
  let stopOf dir rider = listToMaybe [st | (r, _) <- published, dir `elem` map snd (Map.elems r.tripSlots), st <- r.stops, not st.isOffice, rider `elem` st.stopRiders]
      asStop st = Store.StopInput {code = st.stopCode, name = st.name, lat = st.lat, lon = st.lon, source = DRTL.PLANNED}
  forM_ riders $ \r -> do
    let own session = mfilter ((/= Just DRTL.CHOSEN) . (.leg.stopSource)) (Riders.legOn session r)
        morningLeg = own DShuttleTrip.MORNING
        eveningLeg = own DShuttleTrip.EVENING
        found session = asStop <$> stopOf (sessionDirection session) (Riders.riderKey r)
        samePlace = (Store.ownPlace <$> morningLeg) == (Store.ownPlace <$> eveningLeg)
        morning = found DShuttleTrip.MORNING <|> (if samePlace then found DShuttleTrip.EVENING else Nothing)
        evening = found DShuttleTrip.EVENING <|> (if samePlace then found DShuttleTrip.MORNING else Nothing)
        set mbLeg new = forM_ ((,) <$> mbLeg <*> new) $ \(l, s) ->
          unless (l.leg.stopCode == Just s.code && l.leg.stopSource == Just DRTL.PLANNED) $ Store.setStop l (Just s)
    set morningLeg morning
    set eveningLeg evening

-- | Every stop of the base's trips, from the base as it is kept (never read from GIMS here: a rider does not wait for it).
-- Empty until the base is saved.
baseCalls :: DMOC.MerchantOperatingCity -> Environment.Flow [TS.TripStop]
baseCalls merchantOperatingCity = concatMap (.calls) <$> baseTrips merchantOperatingCity

baseTrips :: DMOC.MerchantOperatingCity -> Environment.Flow [TS.ShuttleTripStops]
baseTrips merchantOperatingCity = do
  copy :: Maybe BaseCopy <- Redis.safeGet (baseCopyKey merchantOperatingCity.id)
  pure (maybe [] (.copyTrips) copy)

-- | The stops a rider of the company can pick: those of the base's trips in its office cluster, once each, but no office.
basePickupStops :: DMOC.MerchantOperatingCity -> DPassOrganization.PassOrganization -> Environment.Flow [TS.TripStop]
basePickupStops merchantOperatingCity company = do
  clusterOf <- cityClusterOf merchantOperatingCity
  trips <- baseTrips merchantOperatingCity
  let calls = [c | t <- trips, clusterOf t.company == clusterOf company.id.getId, c <- t.calls]
  let offices = Set.fromList [c.code | c <- calls, c.office]
  pure $ Map.elems (Map.fromList [(c.code, c) | c <- calls, Set.notMember c.code offices])

-- | The base's stop of this code: its name and where it is now.
baseStopOf :: DMOC.MerchantOperatingCity -> Text -> Environment.Flow (Maybe TS.TripStop)
baseStopOf merchantOperatingCity code = find ((== code) . (.code)) <$> baseCalls merchantOperatingCity

-- | The names of the base's stops by their codes, from the base as it is kept.
baseStopNames :: DMOC.MerchantOperatingCity -> Environment.Flow (Map.Map Text Text)
baseStopNames merchantOperatingCity = (\calls -> Map.fromList [(c.code, c.name) | c <- calls]) <$> baseCalls merchantOperatingCity

-- | The feed's files: feed_info, agency, stops, routes, trips, stop_times, calendar, calendar_dates and shapes. A trip runs
-- on the days its timetable rows give, a year from today; one GTFS service per distinct set of days and direction (AM: to
-- the office, PM: home).
gtfsFiles :: DMOC.MerchantOperatingCity -> Day -> [(PlannedRoute, [DPlanTrip.PlanTrip])] -> [(Text, Text)]
gtfsFiles merchantOperatingCity today published =
  [ ("feed_info.txt", csv ["feed_publisher_name", "feed_publisher_url", "feed_lang", "feed_start_date", "feed_end_date", "feed_version", "feed_id"] [["Namma Yatri", "https://nammayatri.in", "en", start, end, start, feedKey]]),
    ("agency.txt", csv ["agency_id", "agency_name", "agency_url", "agency_timezone", "agency_lang"] [[feedKey, "Namma Yatri Corporate Shuttle", "https://nammayatri.in", "Asia/Kolkata", "en"]]),
    ("stops.txt", csv ["stop_id", "stop_code", "stop_name", "stop_lat", "stop_lon", "location_type"] [[s.stopCode, s.stopCode, s.name, show s.lat, show s.lon, "0"] | s <- stops]),
    ("routes.txt", csv ["route_id", "agency_id", "route_short_name", "route_long_name", "route_type"] [[r.routeCode, feedKey, T.replace "-" " " (T.drop 5 r.routeCode), r.name, "3"] | (r, _) <- published]),
    ("trips.txt", csv ["route_id", "service_id", "trip_id", "direction_id", "trip_headsign", "shape_id"] [[r.routeCode, serviceOf days dir, tid, "0", maybe "" (.name) (lastMay r.stops), r.routeCode] | (r, tid, _, days, dir) <- trips]),
    ("stop_times.txt", csv ["trip_id", "arrival_time", "departure_time", "stop_id", "stop_sequence", "timepoint"] [[tid, gtfsTime (dep + s.minutesFromStart), gtfsTime (dep + s.minutesFromStart), s.stopCode, show (i :: Int), "1"] | (r, tid, dep, _, _) <- trips, (i, s) <- zip [1 ..] r.stops]),
    ("calendar.txt", csv (["service_id"] <> weekDays <> ["start_date", "end_date"]) [[serviceOf days dir] <> [if d `elem` days then "1" else "0" | d <- weekDays] <> [start, end] | (days, dir) <- services]),
    ("calendar_dates.txt", csv ["service_id", "date", "exception_type"] []),
    ("shapes.txt", csv ["shape_id", "shape_pt_lat", "shape_pt_lon", "shape_pt_sequence"] [[r.routeCode, show lat, show lon, show (i :: Int)] | (r, _) <- published, (i, [lat, lon]) <- zip [1 ..] r.shape])
  ]
  where
    feedKey = SShuttleConfig.corpFeedKey merchantOperatingCity
    ymd = T.pack . formatTime defaultTimeLocale "%Y%m%d"
    start = ymd today
    end = ymd (addDays 365 today)
    dirTag = \case
      "TO_OFFICE" -> "AM"
      "FROM_OFFICE" -> "PM"
      _ -> "X"
    stops = Map.elems (Map.fromList [(s.stopCode, s) | (r, _) <- published, s <- r.stops])
    grouped ts = Map.toList (Map.fromListWith (<>) [(t.tripId, [t]) | t <- ts])
    trips =
      [ (r, tid, fromMaybe 0 (parseHHMM (maybe "" (.departure) (listToMaybe rows))), sortOn dayIndex (map (.day) rows), maybe "" snd (Map.lookup tid r.tripSlots))
        | (r, ts) <- published,
          (tid, rows) <- grouped ts
      ]
    services = nubOrd [(days, dir) | (_, _, _, days, dir) <- trips]
    serviceOf days dir = T.intercalate "_" (map (T.toUpper . T.take 3) days) <> "_" <> dirTag dir <> "_" <> start <> "_" <> end
    gtfsTime m = T.justifyRight 2 '0' (show (m `div` 60)) <> ":" <> T.justifyRight 2 '0' (show (m `mod` 60)) <> ":00"
    csv header rows = T.unlines (map (T.intercalate "," . map field) (header : rows))
    field f = if T.any (`elem` [',', '"', '\n']) f then "\"" <> T.replace "\"" "\"\"" f <> "\"" else f

--- << AUTOGENERATED Check this code, update export list and remove comment >> ---

-- Recompute analysis --------------------------------------------------------------------------------------------------

-- | The control centre's analysis of one date and session: the subscribed riders (coming or cancelled) and the session's
-- plans: BASE (the base routes as published, everyone on them), and FR and DR for the riders coming (made when asked,
-- or the ones kept when the window closed). Per plan: its routes for the map, a route table (what changed against the
-- base, riders, km, times, buffers) and its metrics; per rider: their stop, pickup, walk and ride on each plan, the drive
-- by car without the shuttle, and the ride buffer used (ride minus that drive). Nothing is saved.
sessionAnalysis :: Id.ShortId DMerchant.Merchant -> Context.City -> Maybe Bool -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow ShuttleAPI.ShuttleAnalysisResp
sessionAnalysis merchantShortId opCity mbRecompute serviceDate session = do
  merchantOperatingCity <- findCity merchantShortId opCity
  cfg <- replanConfigOf merchantOperatingCity
  let cityId = merchantOperatingCity.id
      dir = sessionDirection session
      day = T.toLower (show (dayOfWeek serviceDate))
      recompute = fromMaybe False mbRecompute
  companies <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum cityId DPassType.RegularPass
  -- each rider at their place that way
  riders <- filter (Riders.ridesOn serviceDate session) <$> Riders.corporateRiders merchantOperatingCity
  tripRows <- Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId serviceDate session
  let cancelled = Set.fromList [t.personId | t <- tripRows, t.status == DShuttleTrip.CANCELLED]
  runs <- runsOfTrips tripRows
  shuttleCfg <- SShuttleConfig.getShuttleConfig cityId
  vehicles <- SShuttleConfig.getVehicles merchantOperatingCity.id
  subscribed <- enrolledOn shuttleCfg serviceDate riders
  names <- Riders.employeeNames (map ((.personId) . fst) subscribed)
  finalised <- isFinalised cityId serviceDate session
  let chosenPlan = chosenPlanOf tripRows
  fixedNow <- finalisedPlan cityId serviceDate session
  stored0 <- Redis.safeGet (sessionPlansKey cityId serviceDate session)
  -- once confirmed, the chosen plan is the session's as it runs now: ops' ride changes (riders moved, trips retimed or
  -- given another driver, under a new run id) change it in place, not the FR and DR kept from the window's close
  let stored = case (stored0, fixedNow, chosenPlan >>= parsePlan) of
        (Just ps, Just now', Just FR) -> Just ps {fixedPlan = now'}
        (Just ps, Just now', Just DR) -> Just ps {dynamicPlan = now'}
        _ -> stored0
  savedBase <- loadBase merchantOperatingCity
  -- FR and DR are shown only once the base is read from GIMS (they are planned from it)
  plans <- case (savedBase, stored) of
    (Nothing, _) -> pure Nothing
    (_, Just kept) -> pure (Just kept)
    (_, Nothing) | recompute -> Just <$> sessionPlans cfg merchantOperatingCity serviceDate session
    _ -> pure Nothing
  base <- case plans of
    Just ps -> pure ps.basePlan
    Nothing -> pure (sessionBaseOf day dir (maybe [] (.savedPlan) savedBase))
  let fixedP = maybe [] (.fixedPlan) plans
      dynamicP = maybe [] (.dynamicPlan) plans
      homeOf :: Riders.ShuttleRider -> Maps.LatLong
      homeOf i = fromMaybe (Maps.LatLong 0 0) (Riders.homeOn session i)
      officeOf :: Riders.ShuttleRider -> Maps.LatLong
      officeOf i =
        fromMaybe (fromMaybe (homeOf i) (Riders.hubOf i)) $
          listToMaybe [Maps.LatLong s.lat s.lon | (r, _) <- base <> fixedP <> dynamicP, any (\s -> i.personId.getId `elem` s.stopRiders) r.stops, s <- r.stops, s.isOffice]
      key :: Maps.LatLong -> (Int, Int)
      key p = (round (p.lat * 1e6), round (p.lon * 1e6))
      groups = Map.elems (Map.fromListWith (\(o, a) (_, b) -> (o, a <> b)) [(key o, (o, [homeOf i])) | (i, _) <- subscribed, let o = officeOf i])
  -- without the shuttle: by car, home to the office (morning) or the office to home (evening)
  answered <-
    concat
      <$> inParallel
        ( \(o, hs) -> case session of
            DShuttleTrip.MORNING -> roadDistances merchantOperatingCity Maps.CAR hs [o]
            DShuttleTrip.EVENING -> roadDistances merchantOperatingCity Maps.CAR [o] hs
        )
        [(o, hs) | (o, hs0) <- groups, hs <- chunksOf matrixChunk hs0]
  -- the walks to the stops, on every plan
  walkOf <- walksTo merchantOperatingCity [(homeOf i, st) | (i, _) <- subscribed, (r, _) <- base <> fixedP <> dynamicP, st <- r.stops, not st.isOffice, i.personId.getId `elem` st.stopRiders]
  let driveOf = Map.fromList [((key a, key b), v) | ((a, b), v) <- answered]
      direct h o = Map.lookup (case session of DShuttleTrip.MORNING -> (key h, key o); DShuttleTrip.EVENING -> (key o, key h)) driveOf
      companyNames = Map.fromList [(c.id, c.name) | c <- companies]
      legOf :: Plan -> Maps.LatLong -> Text -> Maybe ShuttleAPI.ShuttleAnalysisLeg
      legOf p homeAt rider =
        listToMaybe
          [ analysisLeg session r tid st (walkOf homeAt st)
            | (r, _) <- p,
              ((tid, d), ids) <- Map.toList r.tripRiders,
              d == day,
              (snd <$> Map.lookup tid r.tripSlots) == Just dir,
              rider `elem` ids,
              st <- take 1 [s | s <- r.stops, not s.isOffice, rider `elem` s.stopRiders]
          ]
      -- the leg with its buffer (ride minus the car's drive) and its pickup's shift from the base plan's
      withExtras :: Maybe Int -> Maybe ShuttleAPI.ShuttleAnalysisLeg -> ShuttleAPI.ShuttleAnalysisLeg -> ShuttleAPI.ShuttleAnalysisLeg
      withExtras drvMin baseLeg leg =
        leg{ShuttleAPI.bufferMinutes = (-) <$> leg.rideMinutes <*> drvMin,
            ShuttleAPI.pickupShiftMinutes = (-) <$> (parseHHMM =<< leg.pickupTime) <*> (parseHHMM =<< (baseLeg >>= (.pickupTime)))
           }
      riderRows =
        [ (i, rid, drvMin, bLeg, fLeg, dLeg)
          | (i, _) <- sortOn (\(i, _) -> Map.lookup i.personId names) subscribed,
            let h = homeOf i
                rid = i.personId.getId
                drvMin = (\(secs, _) -> round (secs / 60)) <$> direct h (officeOf i)
                bLeg0 = legOf base h rid
                bLeg = withExtras drvMin Nothing <$> bLeg0
                fLeg = withExtras drvMin bLeg0 <$> legOf fixedP h rid
                dLeg = withExtras drvMin bLeg0 <$> legOf dynamicP h rid
        ]
      legsIn :: Text -> [ShuttleAPI.ShuttleAnalysisLeg]
      legsIn = \case
        "FR" -> [l | (_, _, _, _, Just l, _) <- riderRows]
        "DR" -> [l | (_, _, _, _, _, Just l) <- riderRows]
        _ -> [l | (i, _, _, Just l, _, _) <- riderRows, Set.notMember i.personId cancelled]
      sources = maybe Map.empty (.dynamicSources) plans
      views =
        planView vehicles cfg runs "BASE" base base Map.empty (legsIn "BASE") :
        [planView vehicles cfg runs "FR" base fixedP Map.empty (legsIn "FR") | isJust plans]
          <> [planView vehicles cfg runs "DR" base dynamicP sources (legsIn "DR") | isJust plans]
      selected = selectedPlanOf cfg
      current = fromMaybe selected (chosenPlan >>= parsePlan)
  pure
    ShuttleAPI.ShuttleAnalysisResp
      { ShuttleAPI.serviceDate = serviceDate,
        ShuttleAPI.session = session,
        ShuttleAPI.finalised = finalised,
        ShuttleAPI.recomputed = isJust plans,
        ShuttleAPI.baselineRoutes = [mkPublishedRoute vehicles (\_ _ -> Nothing) (\_ _ -> Nothing) (const Nothing) r ts | (r, ts) <- base],
        ShuttleAPI.recomputedRoutes = [mkPublishedRoute vehicles (\_ _ -> Nothing) (\_ _ -> Nothing) (const Nothing) r ts | (r, ts) <- maybe [] (planOf current) plans],
        ShuttleAPI.plans = views,
        ShuttleAPI.selectedPlan = planText selected,
        ShuttleAPI.chosenPlan = chosenPlan,
        ShuttleAPI.bufferMaxMinutes = bufferMaxOf cfg,
        ShuttleAPI.bufferWarnMinutes = bufferWarnOf cfg,
        ShuttleAPI.maxPickupShiftMinutes = maxPickupShiftOf cfg,
        ShuttleAPI.dynamicFallback = maybe [] (.dynamicFallback) plans,
        ShuttleAPI.baseSource = if isJust savedBase then "GIMS" else "PLAN",
        ShuttleAPI.baseReadAt = (.savedAt) <$> savedBase,
        ShuttleAPI.baseNotInGims = maybe [] (.savedNotInGims) savedBase,
        ShuttleAPI.riders =
          [ ShuttleAPI.ShuttleAnalysisRider
              { ShuttleAPI.personId = i.personId,
                ShuttleAPI.employeeName = Map.lookup i.personId names,
                ShuttleAPI.companyName = Map.lookup i.companyId companyNames,
                ShuttleAPI.attendance = if Set.member i.personId cancelled then "CANCELLED" else "COMING",
                ShuttleAPI.homeAddress = fromMaybe "" (Riders.homeAddressOf i),
                ShuttleAPI.homeLat = (homeOf i).lat,
                ShuttleAPI.homeLon = (homeOf i).lon,
                ShuttleAPI.directMinutes = drvMin,
                ShuttleAPI.directMeters = (\(_, meters) -> round meters) <$> direct (homeOf i) (officeOf i),
                ShuttleAPI.baseline = bLeg,
                ShuttleAPI.recomputed = if current == FR then fLeg else dLeg,
                ShuttleAPI.fixed = fLeg,
                ShuttleAPI.dynamic = dLeg
              }
            | (i, _, drvMin, bLeg, fLeg, dLeg) <- riderRows
          ]
      }

-- | The session's base routes as published: the routes with trips that weekday and direction, with all their riders.
sessionBaseOf :: Text -> Text -> Plan -> Plan
sessionBaseOf day dir full =
  [ (r {tripSlots = Map.filterWithKey (\tid _ -> Set.member tid tids) r.tripSlots, tripRiders = trips}, [row | row <- rows, row.day == day, Set.member row.tripId tids])
    | (r, rows) <- full,
      let trips = Map.filterWithKey (\(tid, d) _ -> d == day && (snd <$> Map.lookup tid r.tripSlots) == Just dir) r.tripRiders
          tids = Set.fromList (map fst (Map.keys trips)),
      not (Map.null trips)
  ]

-- | When a trip leaves its first stop (minutes after midnight): to the office, so as to reach it at the slot; from it,
-- at the slot.
tripDeparture :: PlannedRoute -> Text -> Int
tripDeparture r tid =
  let atOffice = maybe 0 (.minutesFromStart) (find (.isOffice) (reverse r.stops))
   in case Map.lookup tid r.tripSlots of
        Just (slot, "TO_OFFICE") | Just t <- parseHHMM slot -> max 0 (t - atOffice)
        Just (slot, _) | Just t <- parseHHMM slot -> t
        _ -> 0

-- | The run a driver took for a trip of the session (by trip id): its driver, vehicle and ride status, from the ride of a
-- rider's seat on it (every seat on a run has a ride on the run's ride once a driver takes it).
data TripRun = TripRun {runDriver :: Text, runVehicle :: Text, runStatus :: Text}

runsOfTrips :: [DShuttleTrip.ShuttleTrip] -> Environment.Flow (Map.Map Text TripRun)
runsOfTrips trips = do
  -- one rider's ride per trip is enough: a live seat's when there is one
  let byTrip = Map.fromListWith (\_ kept -> kept) [(tid, rideId) | t <- sortOn ((== DShuttleTrip.CANCELLED) . (.status)) trips, Just tid <- [t.tripId], Just rideId <- [t.bppRideId]]
  found <- forM (Map.toList byTrip) $ \(tid, rideId) ->
    fmap (\ride -> (tid, TripRun {runDriver = ride.driverName, runVehicle = ride.vehicleNumber, runStatus = show ride.status})) <$> QRide.findByBPPRideId (Id.Id rideId)
  pure (Map.fromList (catMaybes found))

-- | When each trip's driver arrived at its stops, as they said in the driver app: kept for every stop but the last, which is
-- reached when the ride ends: the last one a rider who rode got off at, as the driver is not
-- sent to the ones after it.
stopArrivals :: [DShuttleTrip.ShuttleTrip] -> Environment.Flow [ShuttleAPI.ShuttleStopArrival]
stopArrivals trips = concat <$> everyInParallel ofRun (Map.toList (Map.fromList [(tid, rideId) | t <- trips, t.status /= DShuttleTrip.CANCELLED, Just tid <- [t.tripId], Just rideId <- [t.bppRideId]]))
  where
    ofRun (tid, rideId) =
      Seats.ridesOnRun (Id.Id rideId) >>= \case
        [] -> pure []
        rides@((_, anySeat) : _) -> do
          stops <- Seats.runStops anySeat
          rows <- QSI.findAllByRideId (Id.cast (Seats.runBookingId anySeat))
          let takenAt = minimum [ride.createdAt | (ride, _) <- rides]
              -- this driver's only: the run may have had one before
              reached = [(stop, row.waitingTimeStart) | row <- rows, row.waitingTimeStart >= takenAt, Just stop <- [find (\DLoc.Location {id = stopId} -> stopId == row.stopId) stops]]
              over = all (\(ride, _) -> ride.status `elem` [DRide.COMPLETED, DRide.CANCELLED]) rides
              endedAts = [endedAt | over, (ride, _) <- rides, ride.status == DRide.COMPLETED, Just endedAt <- [ride.rideEndTime]]
              endStop = find (\stop -> any (\(ride, seat) -> ride.status == DRide.COMPLETED && Seats.seatAlightsAt stop seat) rides) (reverse stops)
              atEnd = [(stop, maximum endedAts) | not (null endedAts), Just stop <- [endStop]]
              firstAt = Map.fromListWith min [(code, reachedAt) | (stop, reachedAt) <- reached <> atEnd, Just code <- [Seats.stopCodeOf stop]]
          pure [ShuttleAPI.ShuttleStopArrival {ShuttleAPI.tripId = tid, ShuttleAPI.stopCode = code, ShuttleAPI.arrivedAt = reachedAt} | (code, reachedAt) <- Map.toList firstAt]

-- | One plan for the control centre: its routes (map), one row per trip with what changed against the base routes
-- (route table), and its metrics. legs: the riders' legs on this plan (with their buffers and shifts).
planView :: SShuttleConfig.Vehicles -> SessionReplanConfig -> Map.Map Text TripRun -> Text -> Plan -> Plan -> Map.Map Text [Text] -> [ShuttleAPI.ShuttleAnalysisLeg] -> ShuttleAPI.ShuttlePlanView
planView vehicles cfg runs planName base plan sources legs =
  ShuttleAPI.ShuttlePlanView
    { ShuttleAPI.plan = planName,
      ShuttleAPI.routes = [mkPublishedRoute vehicles (\_ _ -> Nothing) (\_ _ -> Nothing) (const Nothing) r ts | (r, ts) <- plan],
      ShuttleAPI.routeInfo = rows <> notRun,
      ShuttleAPI.metrics = metrics
    }
  where
    -- the seats of the route's vehicle; a shuttle's for a vehicle the city does not list
    seatsOf r = SShuttleConfig.vehicleSeats vehicles (Just (routeTier vehicles r))
    baseByCode = Map.fromList [(r.routeCode, r) | (r, _) <- base]
    stopCodes r = [st.stopCode | st <- r.stops, not st.isOffice]
    -- the base routes each plan route came from
    fromOf r = case planName of
      "DR" -> Map.findWithDefault [r.routeCode] r.routeCode sources
      _ -> [r.routeCode]
    -- how many plan routes took riders from each base route (more than one: the base route was split)
    usedBy = Map.fromListWith (+) [(c, 1 :: Int) | (r, _) <- plan, c <- nubOrd (fromOf r)]
    changeOf r = case fromOf r of
      _ | planName == "BASE" -> "UNCHANGED"
      [c] | Map.findWithDefault 0 c usedBy > 1 -> "SPLIT"
      [c]
        | Just b <- Map.lookup c baseByCode ->
          if stopCodes b == stopCodes r
            then "UNCHANGED"
            else if all (`elem` stopCodes b) (stopCodes r) then "SHORTENED" else "RESHAPED"
      (_ : _ : _) -> "MERGED"
      _ -> "NEW"
    hhmm m = minutesToHHMM (m `mod` 1440)
    bufferOf code tid = [b | l <- legs, l.routeCode == code, l.tripId == Just tid, Just b <- [l.bufferMinutes]]
    rows =
      [ ShuttleAPI.ShuttlePlanRouteInfo
          { ShuttleAPI.routeCode = r.routeCode,
            ShuttleAPI.change = changeOf r,
            ShuttleAPI.fromBaseRoutes = fromOf r,
            ShuttleAPI.slot = Just slot,
            ShuttleAPI.direction = Just direction,
            ShuttleAPI.tripId = Just tid,
            ShuttleAPI.riders = onTrip,
            ShuttleAPI.seats = seatsOf r,
            ShuttleAPI.distanceMeters = r.distanceMeters,
            ShuttleAPI.driveMinutes = maybe 0 (.minutesFromStart) (lastMay r.stops),
            ShuttleAPI.firstPickup = (\st -> hhmm (dep + st.minutesFromStart)) <$> find (not . (.isOffice)) r.stops,
            ShuttleAPI.officeTime = (\st -> hhmm (dep + st.minutesFromStart)) <$> find (.isOffice) (if direction == "TO_OFFICE" then reverse r.stops else r.stops),
            ShuttleAPI.skippedStops = [st.name | c <- fromOf r, Just b <- [Map.lookup c baseByCode], st <- b.stops, not st.isOffice, st.stopCode `notElem` stopCodes r, length (fromOf r) == 1],
            ShuttleAPI.avgBufferMinutes = average (bufferOf r.routeCode tid),
            ShuttleAPI.maxBufferMinutes = maxOf (bufferOf r.routeCode tid),
            ShuttleAPI.driverName = (.runDriver) <$> Map.lookup tid runs,
            ShuttleAPI.vehicleNo = (.runVehicle) <$> Map.lookup tid runs,
            ShuttleAPI.runStatus = (.runStatus) <$> Map.lookup tid runs
          }
        | (r, _) <- plan,
          (tid, (slot, direction)) <- Map.toList r.tripSlots,
          let dep = tripDeparture r tid
              onTrip = length (nubOrd (concat [ids | ((t, _), ids) <- Map.toList r.tripRiders, t == tid]))
      ]
    planCodes = Set.fromList [r.routeCode | (r, _) <- plan]
    taken = Set.fromList (concat [fromOf r | (r, _) <- plan])
    notRun =
      [ ShuttleAPI.ShuttlePlanRouteInfo
          { ShuttleAPI.routeCode = b.routeCode,
            ShuttleAPI.change = "NOT_RUN",
            ShuttleAPI.fromBaseRoutes = [b.routeCode],
            ShuttleAPI.slot = fst <$> listToMaybe (Map.elems b.tripSlots),
            ShuttleAPI.direction = snd <$> listToMaybe (Map.elems b.tripSlots),
            ShuttleAPI.tripId = Nothing,
            ShuttleAPI.riders = 0,
            ShuttleAPI.seats = 0,
            ShuttleAPI.distanceMeters = 0,
            ShuttleAPI.driveMinutes = 0,
            ShuttleAPI.firstPickup = Nothing,
            ShuttleAPI.officeTime = Nothing,
            ShuttleAPI.skippedStops = [st.name | st <- b.stops, not st.isOffice],
            ShuttleAPI.avgBufferMinutes = Nothing,
            ShuttleAPI.maxBufferMinutes = Nothing,
            ShuttleAPI.driverName = Nothing,
            ShuttleAPI.vehicleNo = Nothing,
            ShuttleAPI.runStatus = Nothing
          }
        | planName /= "BASE",
          (b, _) <- base,
          Set.notMember b.routeCode planCodes,
          Set.notMember b.routeCode taken
      ]
    buffers = sortOn identity (mapMaybe (.bufferMinutes) legs)
    shifts = map abs (mapMaybe (.pickupShiftMinutes) legs)
    vans = length rows
    carried = sum (map (.riders) rows)
    km = fromIntegral (sum (map (.distanceMeters) rows)) / 1000 :: Double
    servedStops = Set.fromList [st.stopCode | (r, _) <- plan, st <- r.stops, not st.isOffice]
    baseStops = Set.fromList [st.stopCode | (r, _) <- base, st <- r.stops, not st.isOffice]
    metrics =
      ShuttleAPI.ShuttlePlanMetrics
        { ShuttleAPI.vans = vans,
          ShuttleAPI.totalKm = fromIntegral (round (km * 10) :: Int) / 10,
          ShuttleAPI.totalDriveMinutes = sum (map (.driveMinutes) rows),
          ShuttleAPI.ridersCarried = carried,
          ShuttleAPI.seatUtilisationPct = if vans == 0 then 0 else (carried * 100) `div` max 1 (sum (map (.seats) rows)),
          ShuttleAPI.kmPerRider = if carried == 0 then Nothing else Just (fromIntegral (round (km / fromIntegral carried * 10) :: Int) / 10),
          ShuttleAPI.avgBufferMinutes = average buffers,
          ShuttleAPI.p90BufferMinutes = listToMaybe (drop ((length buffers * 9) `div` 10) buffers) <|> lastMay buffers,
          ShuttleAPI.maxBufferMinutes = lastMay buffers,
          ShuttleAPI.ridersOverBuffer = length (filter (> bufferMaxOf cfg) buffers),
          ShuttleAPI.ridersNearBuffer = length (filter (\b -> b > bufferWarnOf cfg && b <= bufferMaxOf cfg) buffers),
          ShuttleAPI.avgPickupShiftMinutes = average shifts,
          ShuttleAPI.ridersShiftedOverLimit = length (filter (> maxPickupShiftOf cfg) shifts),
          ShuttleAPI.stopsSkipped = Set.size (Set.difference baseStops servedStops),
          ShuttleAPI.routesNotRun = length notRun,
          ShuttleAPI.routesChanged = length (filter (\x -> x.change /= "UNCHANGED") rows)
        }
    average xs = if null xs then Nothing else Just (round (fromIntegral (sum xs) / fromIntegral (length xs) :: Double))
    maxOf xs = if null xs then Nothing else Just (maximum xs)

-- | A rider's leg on a plan: the walk from home to their stop (along the streets, at 4.5 km/h) and the ride from
-- the stop to the office (morning) or from the office to the stop (evening), from the route's stop times.
analysisLeg :: DShuttleTrip.ShuttleSession -> PlannedRoute -> Text -> PlannedStop -> Maybe Int -> ShuttleAPI.ShuttleAnalysisLeg
analysisLeg session r tid st mbWalk =
  let walkM = fromMaybe 0 mbWalk
      walkMin = round (fromIntegral walkM / 75 :: Double) :: Int
      (before, after) = break (\s -> not s.isOffice && s.stopCode == st.stopCode) r.stops
      ride = case session of
        DShuttleTrip.MORNING -> (\o -> o.minutesFromStart - st.minutesFromStart) <$> find (.isOffice) (drop 1 after)
        DShuttleTrip.EVENING -> (\o -> st.minutesFromStart - o.minutesFromStart) <$> lastMay (filter (.isOffice) before)
   in ShuttleAPI.ShuttleAnalysisLeg
        { ShuttleAPI.routeCode = r.routeCode,
          ShuttleAPI.tripId = Just tid,
          ShuttleAPI.stopCode = st.stopCode,
          ShuttleAPI.stopName = st.name,
          ShuttleAPI.walkMeters = walkM,
          ShuttleAPI.walkMinutes = walkMin,
          ShuttleAPI.rideMinutes = ride,
          ShuttleAPI.totalMinutes = (+ walkMin) <$> ride,
          ShuttleAPI.pickupTime = Just (minutesToHHMM ((tripDeparture r tid + st.minutesFromStart) `mod` 1440)),
          ShuttleAPI.pickupShiftMinutes = Nothing,
          ShuttleAPI.bufferMinutes = Nothing
        }

-- Session re-planning: fixed (FR) and dynamic (DR) routes --------------------------------------------------------------
-- Once a session's cancellation window closes, two plans are made for the riders coming, over the same stops:
--   FR  every base route as it is, the same stops in the same order, a stop nobody is coming to skipped
--   DR  the same stops (those with riders coming), the shuttles filled again within each company, slot and direction
--       (RoutePlanner.fillWithAutos, the config's limits): routes merge, split and reorder, no rider moves to another
--       stop or slot. Each dynamic route takes one of the base route codes its riders came from, so the vehicle bound to
--       that route (vehicle_route_mapping) drives it.
-- Both keep the base route codes; their trip ids carry the date and the plan (CORP-NY-1-0830-D20261202-FR), so they are never
-- taken for the base trips, which run again on every other date. They are in the trips (Storage.Queries.ShuttleTrip), not in GIMS.

-- | One session's plans: the base routes as they run that session (everyone subscribed), FR and DR for the riders
-- coming, per dynamic route the base routes its riders came from, and the riders DR could not seat within its limits
-- (they keep their fixed route).
data SessionPlans = SessionPlans
  { basePlan :: Plan,
    fixedPlan :: Plan,
    dynamicPlan :: Plan,
    dynamicSources :: Map.Map Text [Text],
    dynamicFallback :: [Text]
  }
  deriving (Generic, ToJSON, FromJSON)

-- | The riders on a route, on any of its trips.
ridersOnRoute :: PlannedRoute -> [Text]
ridersOnRoute r = nubOrd (concat (Map.elems r.tripRiders))

-- | A plan's trip ids for one date: <trip>-D<yyyymmdd>-<tag>.
stampTrips :: Day -> Text -> (PlannedRoute, [DPlanTrip.PlanTrip]) -> (PlannedRoute, [DPlanTrip.PlanTrip])
stampTrips date tag (r, rows) =
  ( r {tripSlots = Map.mapKeys re r.tripSlots, tripRiders = Map.mapKeys (\(t, d) -> (re t, d)) r.tripRiders},
    [row {DPlanTrip.tripId = re row.tripId} | row <- rows]
  )
  where
    re t = t <> "-D" <> T.pack (formatTime defaultTimeLocale "%Y%m%d" date) <> "-" <> tag

sessionPlans :: SessionReplanConfig -> DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow SessionPlans
sessionPlans cfg merchantOperatingCity date session = do
  planned <- maybe [] (.savedPlan) <$> sessionBase merchantOperatingCity date session
  (riders, chosen) <- sessionRiders merchantOperatingCity date session
  moved <- rescheduledTrips merchantOperatingCity.id date session
  let dir = sessionDirection session
      day = T.toLower (show (dayOfWeek date))
      full = withChosenTrips day dir moved (withChosenStops dir chosen planned)
      inSession :: PlannedRoute -> (Text, Text) -> Bool
      inSession route (tid, d) = d == day && (snd <$> Map.lookup tid route.tripSlots) == Just dir
      isComing route key r = inSession route key && Set.member r riders
      base =
        [ (r {tripSlots = Map.filterWithKey (\tid _ -> Set.member tid tids) r.tripSlots, tripRiders = trips}, [row | row <- rows, row.day == day, Set.member row.tripId tids])
          | (r, rows) <- full,
            let trips = Map.filterWithKey (\k _ -> inSession r k) r.tripRiders
                tids = Set.fromList (map fst (Map.keys trips)),
            not (Map.null trips)
        ]
  fixed0 <- comingPlan merchantOperatingCity isComing full
  let fixedRoutes = [p | p@(r, _) <- fixed0, length (ridersOnRoute r) >= minRidersToRunOf cfg]
  (dynamicRoutes, sources, fallback) <- dynamicRoutePlan cfg merchantOperatingCity day dir full isComing fixedRoutes
  pure
    SessionPlans
      { basePlan = base,
        fixedPlan = map (stampTrips date "FR") fixedRoutes,
        dynamicPlan = map (stampTrips date "DR") dynamicRoutes,
        dynamicSources = sources,
        dynamicFallback = fallback
      }

-- | One company's riders in one slot, as DR fills them: the stops (by index from 1; 0 is the office), the riders at
-- each, the fixed route each rider came from, and the shuttles filled (stops in driving order, riders) and the riders
-- left over.
data DrGroup = DrGroup
  { grpOrg :: Id.Id DPassOrganization.PassOrganization,
    grpSlot :: Text,
    grpOffice :: Maybe PlannedStop,
    grpStops :: IntMap.IntMap PlannedStop,
    grpRidersAt :: IntMap.IntMap [Text],
    grpFrom :: Map.Map Text Text,
    -- | the vehicle of the base route the riders came from
    grpTier :: Maybe DVST.ServiceTierType,
    grpShuttles :: [([Int], [Text])],
    grpLeft :: [Text]
  }

dynamicRoutePlan ::
  SessionReplanConfig ->
  DMOC.MerchantOperatingCity ->
  Text ->
  Text ->
  Plan ->
  (PlannedRoute -> (Text, Text) -> Text -> Bool) ->
  Plan ->
  Environment.Flow (Plan, Map.Map Text [Text], [Text])
dynamicRoutePlan cfg merchantOperatingCity day dir full isComing fixedRoutes = do
  now <- getCurrentTime
  planner <- getPlannerConfig merchantOperatingCity
  vehicles <- SShuttleConfig.getVehicles merchantOperatingCity.id
  officeOf <- riderOffices merchantOperatingCity.id
  let lim = dynamicLimits planner cfg
      kind = if dir == "TO_OFFICE" then RP.ToOffice else RP.FromOffice
      -- every rider coming: their company, slot, fixed route and stop
      seated =
        [ ((r.passOrganizationId, slot), [(r, st, rider)])
          | (r, _) <- fixedRoutes,
            ((tid, _), ids) <- Map.toList r.tripRiders,
            Just (slot, _) <- [Map.lookup tid r.tripSlots],
            rider <- ids,
            st <- take 1 [s | s <- r.stops, not s.isOffice, rider `elem` s.stopRiders]
        ]
  solved <- forM (Map.toList (Map.fromListWith (flip (<>)) seated)) $ \((org, slot), xs) -> do
    let stopsHere = Map.elems (Map.fromList [(st.stopCode, st {stopRiders = []}) | (_, st, _) <- xs])
        stopIndex = Map.fromList (zip (map (.stopCode) stopsHere) [1 :: Int ..])
        ridersIn = [(stopIndex Map.! st.stopCode, rider) | (_, st, rider) <- xs]
        grp =
          DrGroup
            { grpOrg = org,
              grpSlot = slot,
              grpOffice = listToMaybe [s | (r, _, _) <- xs, s <- r.stops, s.isOffice],
              grpStops = IntMap.fromList (zip [1 ..] stopsHere),
              grpRidersAt = IntMap.fromListWith (flip (<>)) [(p, [rider]) | (p, rider) <- ridersIn],
              grpFrom = Map.fromList [(rider, r.routeCode) | (r, _, rider) <- xs],
              grpTier = listToMaybe xs >>= \(r, _, _) -> r.vehicleServiceTier,
              grpShuttles = [],
              grpLeft = map snd ridersIn
            }
    case grp.grpOffice of
      Nothing -> pure grp
      Just office -> do
        matrix <- roadMatrix merchantOperatingCity (Maps.LatLong office.lat office.lon : [Maps.LatLong s.lat s.lon | s <- stopsHere])
        let placeOf p = maybe (Maps.LatLong office.lat office.lon) (\st -> Maps.LatLong st.lat st.lon) (IntMap.lookup p grp.grpStops)
            inTime limits = fillInTime planner merchantOperatingCity limits placeOf kind
        (shs, leftOver) <- inTime lim (\l -> RP.fillWithAutos l matrix kind ridersIn)
        -- whoever no shuttle or auto took still rides, in an auto of their own: still their own stop and slot
        (shs2, left2) <- inTime lim {RP.limitSeats = lim.limitAutoSeats, RP.limitMinSeats = 1} (\l -> RP.fillShuttlesWith l matrix kind [(p, rider) | (p, rider) <- ridersIn, rider `elem` leftOver])
        -- but only when no other run can take them
        let those ids = [x | x@(_, rider) <- ridersIn, rider `elem` ids]
            fillAgain l ids = (\(runs, off) -> runs <> [([p], [rider]) | (p, rider) <- those off]) <$> inTime l (\l' -> RP.fillWithAutos l' matrix kind (those ids))
        runs <- withinFleet vehicles lim fillAgain (RP.shareLoneRides lim {RP.limitExtraSecs = planner.rules.loneRideExtraSecs} matrix kind ridersIn (shs <> shs2))
        pure grp {grpShuttles = runs, grpLeft = left2}
  -- a rider DR could not seat at all keeps their fixed route
  let fallback = nubOrd (concatMap (.grpLeft) solved)
      fallbackSet = Set.fromList fallback
  fallbackRoutes <-
    if null fallback
      then pure []
      else comingPlan merchantOperatingCity (\route key r -> isComing route key r && Set.member r fallbackSet) full
  let codesOf org = nubOrd [r.routeCode | (r, _) <- fixedRoutes, r.passOrganizationId == org]
      -- the fullest shuttles choose first: the base route most of their riders came from, else another of the company's
      -- base routes this session, else a new code (no vehicle is bound to it yet)
      shuttles = sortOn (\(_, (_, ids)) -> negate (length ids)) [(g, sh) | g <- solved, sh <- g.grpShuttles]
      assign (used, free, acc) (g, (ps, ids)) =
        let votes = map fst (sortOn (\(c, n) -> (negate n, c)) (Map.toList (Map.fromListWith (+) [(c, 1 :: Int) | i <- ids, Just c <- [Map.lookup i g.grpFrom]])))
            c0 = fromMaybe "CORP-DR" (listToMaybe votes)
            fresh = fromMaybe c0 (find (`Set.notMember` used) [c0 <> "-DR" <> show n | n <- [1 :: Int .. 99]])
            code = fromMaybe fresh (find (`Set.notMember` used) (votes <> codesOf g.grpOrg))
            -- the base route's vehicle when it takes them, else the smallest free in the slot that does
            (tier, rest) = fromMaybe (SShuttleConfig.vehicleFor vehicles (length ids), here) (TripRules.takeVehicle g.grpTier (length ids) here)
            here = Map.findWithDefault (NE.toList vehicles) g.grpSlot free
         in (Set.insert code used, Map.insert g.grpSlot rest free, acc <> [(code, tier, g, ps, ids, votes)])
      (_, _, assigned) = foldl assign (Set.fromList (map ((.routeCode) . fst) fallbackRoutes), Map.empty, []) shuttles
  built <- fmap catMaybes . forM assigned $ \(code, tier, g, ps, ids, votes) -> case g.grpOffice of
    Nothing -> pure Nothing
    Just office -> do
      let idSet = Set.fromList ids
          inOrder = [st {stopRiders = filter (`Set.member` idSet) (IntMap.findWithDefault [] p g.grpRidersAt)} | p <- ps, Just st <- [IntMap.lookup p g.grpStops]]
          -- the offices of its riders' companies, from the routes they came from (a route with riders of more companies has each)
          officesThere = nubOrdOn (.stopCode) [st {stopRiders = []} | (r, _) <- fixedRoutes, r.routeCode `elem` Map.elems g.grpFrom, st <- r.stops, st.isOffice]
          nearestOffice (lat, lon) = take 1 (sortOn (RP.metersBetween (Maps.LatLong lat lon) . stopPlace) officesThere)
          theirs = nubOrdOn (.stopCode) [o | i <- ids, Just at' <- [officeOf i], o <- nearestOffice at']
          ordered = throughOffices (kind == RP.ToOffice) inOrder (if null theirs then [office {stopRiders = []}] else theirs)
      (sts, shape, meters) <- retimeAt ((kind == RP.ToOffice,) <$> parseHHMM g.grpSlot) planner merchantOperatingCity ordered
      let atOffice = maybe 0 (.minutesFromStart) (lastMay sts)
          slotAt = fromMaybe 0 (parseHHMM g.grpSlot)
          dep = if kind == RP.ToOffice then max 0 (slotAt - atOffice) else slotAt
          tid = tripIdOf code dep
          route =
            PlannedRoute
              { routeCode = code,
                routeKind = RP.routeKindText kind,
                passOrganizationId = g.grpOrg,
                name = routeName sts,
                vehicleServiceTier = Just tier,
                stops = sts,
                shape,
                distanceMeters = meters,
                tripSlots = Map.singleton tid (g.grpSlot, dir),
                tripRiders = Map.singleton (tid, day) ids
              }
      pure (Just ((route, [mkTripRow merchantOperatingCity now code tid day dep (length ids)]), (code, votes)))
  pure
    ( map fst built <> fallbackRoutes,
      Map.fromList (map snd built <> [(r.routeCode, [r.routeCode]) | (r, _) <- fallbackRoutes]),
      fallback
    )

-- | Ops confirm a closed session on FR or DR from the control centre (confirmSession). It cannot be changed afterwards.
selectSessionPlan :: Id.ShortId DMerchant.Merchant -> Context.City -> Day -> DShuttleTrip.ShuttleSession -> Text -> Environment.Flow APISuccess
selectSessionPlan merchantShortId opCity serviceDate session planName = do
  merchantOperatingCity <- findCity merchantShortId opCity
  choice <- parsePlan planName & fromMaybeM (InvalidRequest "plan must be FR or DR")
  confirmedNow <- confirmSession merchantOperatingCity serviceDate session choice "by ops"
  unless confirmedNow $ do
    chosen <- chosenPlanOf <$> Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession merchantOperatingCity.id serviceDate session
    throwError (InvalidRequest ("This session is already confirmed" <> maybe "" (" on " <>) chosen <> ": it cannot be changed"))
  pure Success

-- | Test mode only: the session as if it was never finalised (its runs dropped on the driver platform, its riders' rows
-- back to no route, its plan forgotten), so the control centre can finalise the same date and session again.
resetSessionPlan :: Id.ShortId DMerchant.Merchant -> Context.City -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow APISuccess
resetSessionPlan merchantShortId opCity serviceDate session = do
  merchantOperatingCity <- findCity merchantShortId opCity
  cfg <- replanConfigOf merchantOperatingCity
  unless (testModeOf cfg) $ throwError (InvalidRequest "Resetting a session needs planner.testMode in the city's corporateShuttleConfig")
  let cityId = merchantOperatingCity.id
  Redis.withWaitAndLockRedis (sessionLockKey cityId serviceDate session) 300 100000 $ do
    trips <- Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId serviceDate session
    -- the runs sent for the session go on the driver platform first: the riders' trips and both plans' (FR and DR,
    -- an ops switch can leave the other's runs), so the plan confirmed next is what Driver Assignment shows
    storedPlans <- Redis.safeGet (sessionPlansKey cityId serviceDate session) :: Environment.Flow (Maybe SessionPlans)
    finalised <- fromMaybe [] <$> finalisedPlan cityId serviceDate session
    let planTrips plan = [row.tripId | (_, rows) <- plan, row <- rows]
        sentTrips = nubOrd $ mapMaybe (.tripId) trips <> concatMap planTrips (finalised : maybe [] (\p -> [p.fixedPlan, p.dynamicPlan]) storedPlans)
    Trips.dropSessionRuns merchantOperatingCity serviceDate sentTrips
    -- everyone back to their base route (below), the cancelled ones too
    allInParallel (\t -> changeTrip merchantOperatingCity serviceDate session t.personId (\x -> Just (withLeg Nothing x) {DShuttleTrip.status = DShuttleTrip.SCHEDULED, DShuttleTrip.chosenPlan = Nothing, DShuttleTrip.bppRideId = Nothing})) trips
    forM_ [sessionKey, partKey, sessionPlansKey, Trips.crewKey] $ \k -> void (Redis.del (k cityId serviceDate session))
    logEvent merchantOperatingCity serviceDate session "RESET" Nothing ("Test reset: " <> show (length trips) <> " riders back on their base route, the session's plans forgotten") Nothing
  pure Success

-- History ---------------------------------------------------------------------------------------------------------------

-- | One thing that happened to a date and session (shuttle_session_event).
logEvent :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Text -> Maybe Text -> Text -> Maybe Text -> Environment.Flow ()
logEvent merchantOperatingCity date session event plan summary _details =
  logInfo ("Corporate shuttle " <> merchantOperatingCity.id.getId <> " " <> show date <> " " <> show session <> " " <> event <> maybe "" (" " <>) plan <> ": " <> summary)

-- | What ops do with the city's routes. BASE: sync them from GIMS, refused with what would change when GIMS differs from the
-- routes shown (gimsDiffersMessage); BASE_ALLOWED: sync them, the changes seen.
markSessionInGims :: Id.ShortId DMerchant.Merchant -> Context.City -> Day -> DShuttleTrip.ShuttleSession -> Text -> Environment.Flow APISuccess
markSessionInGims merchantShortId opCity serviceDate session what = do
  merchantOperatingCity <- findCity merchantShortId opCity
  case what of
    "BASE" -> readBaseFromGims merchantOperatingCity serviceDate session False
    "BASE_ALLOWED" -> readBaseFromGims merchantOperatingCity serviceDate session True
    _ -> throwError (InvalidRequest "what must be BASE or BASE_ALLOWED")
  pure Success

-- | Who the riders are and their stops, for ops (the first few).
describeUnplaced :: Plan -> [TS.RiderPlace] -> Environment.Flow Text
describeUnplaced plan unplaced = do
  let few = take 10 unplaced
      stopNames = Map.fromList [(st.stopCode, st.name) | (r, _) <- plan, st <- r.stops]
  persons <- QPerson.findAllByIds (map (\p -> Id.Id p.rider) few)
  let names = Map.fromList [(person.id.getId, T.unwords (catMaybes [person.firstName, person.lastName])) | person <- persons]
      describe p = fromMaybe p.rider (mfilter (not . T.null) (Map.lookup p.rider names)) <> " (" <> Map.findWithDefault p.stop p.stop stopNames <> ", " <> p.plannedTrip <> ")"
  pure (T.intercalate "; " (map describe few) <> (if length unplaced > length few then "; and " <> show (length unplaced - length few) <> " more" else ""))

-- | The company, way and slot (minutes at the office) of each of the plan's trips.
tripKinds :: Plan -> [(Text, (Text, Bool, Int))]
tripKinds plan = [(tid, (r.passOrganizationId.getId, dir == "TO_OFFICE", fromMaybe 0 (parseHHMM slot))) | (r, _) <- plan, (tid, (slot, dir)) <- Map.toList r.tripSlots]

-- | These trips (id, company, to the office or from it) as GIMS serves them now, and the ids of those it does not have; or why
-- GIMS could not be read (one trip is asked first: when GIMS is down that says so at once). The office is where a trip to the
-- office ends and a trip from it starts.
tripsFromGims :: DMOC.MerchantOperatingCity -> [(Text, (Text, Bool))] -> Environment.Flow (Either Text ([TS.ShuttleTripStops], [Text]))
tripsFromGims merchantOperatingCity wanted = do
  baseUrl <- MM.getOTPRestServiceReq merchantOperatingCity.merchantId merchantOperatingCity.id
  let feedKey = SShuttleConfig.corpFeedKey merchantOperatingCity
  -- the vehicle ops set on each route in GIMS: its route tag, a service tier (another tag, or none: the planner's)
  routes <- withTryCatch "corporateShuttle:gimsRoutes" (NandiFlow.getRoutesByGtfsId baseUrl feedKey) >>= either (\err -> [] <$ logError ("corporateShuttle: GIMS routes not read: " <> show err)) pure
  let tagOf = Map.fromList [(T.takeWhileEnd (/= ':') r.id, tier) | (r :: NandiTypes.RouteInfoNandi) <- routes, Just tier <- [r.routeTag >>= readMaybe . T.unpack]]
      fetch k@(tid, _) = (k,) <$> withTryCatch "corporateShuttle:gimsTrip" (FeedTrip.getFeedTrip baseUrl feedKey tid)
      toTrip ((tid, (company, toOffice)), found) =
        let officeCode = (.stopCode) <$> (if toOffice then lastMay found.stops else listToMaybe found.stops)
            routeCode = fromMaybe found.routeId (lastMay (T.splitOn ":" found.routeId))
            calls =
              [ TS.TripStop {code = st.stopCode, name = st.stopName, lat = st.lat, lon = st.lon, minutes = secs `div` 60, office = Just st.stopCode == officeCode}
                | (i, st, call) <- zip3 [0 :: Int ..] found.stops found.schedule,
                  -- the first stop is left, every other one reached
                  Just secs <- [if i == 0 then call.departureTime <|> call.arrivalTime else call.arrivalTime <|> call.departureTime]
              ]
            trip = TS.ShuttleTripStops {tripId = tid, routeCode, company, toOffice, slot = 0, calls, vehicleServiceTier = Map.lookup routeCode tagOf}
         in case TS.officeMinutes trip of
              Just m | length calls == length found.stops && length calls >= 2 -> Right trip {TS.slot = TS.slotOf m}
              _ -> Left tid
  firstAnswer <- mapM fetch (take 1 wanted)
  answers <- case firstAnswer of
    [(_, Left _)] -> pure firstAnswer
    _ -> (firstAnswer <>) <$> inParallel fetch (drop 1 wanted)
  let failures = [show err :: Text | (_, Left err) <- answers]
      read' = [toTrip (k, found) | (k, Right (Just found)) <- answers]
      untimed = [tid | Left tid <- read']
      trips = [t | Right t <- read']
      -- FR and DR treat a route as one line of stops, whichever of its trips runs
      uneven = [code | (code, lines') <- Map.toList (Map.fromListWith (<>) [(t.routeCode, [map (.code) t.calls]) | t <- trips]), length (nubOrd lines') > 1]
  pure $ case (failures, untimed, uneven) of
    (err : _, _, _) -> Left ("GIMS could not be read: " <> err)
    _ | length answers /= length wanted -> Left "GIMS could not be read: some trips got no answer"
    (_, _ : _, _) -> Left ("GIMS has no stop times for " <> T.intercalate ", " untimed)
    (_, _, _ : _) -> Left ("These routes have trips with different stops in GIMS; every trip of a route must have the same stops: " <> T.intercalate ", " uneven)
    _ -> Right (trips, [tid | ((tid, _), Right Nothing) <- answers])

-- | Every trip of the city's feed as GIMS serves it now, the routes' road lines there, and what of it could not be read. GIMS lists its routes, with one
-- trip and the number of trips of each: a route's trips are that one and those of the routes known (shown here, or in the
-- feed last downloaded). A route taken out in the editor is not listed, so its trips are left out.
cityTripsFromGims :: DMOC.MerchantOperatingCity -> Plan -> Environment.Flow (Either Text ([TS.ShuttleTripStops], Map.Map Text RoadLine, [Text]))
cityTripsFromGims merchantOperatingCity known = do
  baseUrl <- MM.getOTPRestServiceReq merchantOperatingCity.merchantId merchantOperatingCity.id
  let feedKey = SShuttleConfig.corpFeedKey merchantOperatingCity
      codeOf (route :: NandiTypes.RouteInfoNandi) = T.takeWhileEnd (/= ':') route.id
  withTryCatch "corporateShuttle:gimsRoutes" (NandiFlow.getRoutesByGtfsId baseUrl feedKey) >>= \case
    Left err -> pure (Left ("GIMS could not be read: " <> show err))
    Right routes -> do
      companies <- Riders.corporateCompanies merchantOperatingCity.id
      examples <- inParallel (\route -> (codeOf route,) <$> withTryCatch "corporateShuttle:gimsExampleTrip" (NandiFlow.getExampleTrip baseUrl feedKey (codeOf route))) routes
      let codes = Set.fromList (map codeOf routes)
          listed = [r | (r, _) <- known, Set.member r.routeCode codes]
          knownKinds = Map.fromList [(r.routeCode, (r.passOrganizationId.getId, dir == "TO_OFFICE")) | r <- listed, (_, dir) <- Map.elems r.tripSlots]
          knownTrips = Map.fromList [(tid, (r.passOrganizationId.getId, dir == "TO_OFFICE")) | r <- listed, (tid, (_, dir)) <- Map.toList r.tripSlots]
          exampleTrips = [(code, fromMaybe found.tripId (T.stripPrefix (feedKey <> ":") found.tripId), Map.lookup code knownKinds <|> newRouteKind companies code found) | (code, Right (Just found)) <- examples]
          wanted = Map.toList (Map.union knownTrips (Map.fromList [(tid, kind) | (_, tid, Just kind) <- exampleTrips]))
          unnamed = [code | (code, _, Nothing) <- exampleTrips]
      if length examples /= length routes
        then pure (Left "GIMS could not be read: some routes got no answer")
        else
          tripsFromGims merchantOperatingCity wanted <&> \case
            Left err -> Left err
            Right (found, _) ->
              let trips = filter (\t -> Set.member t.routeCode codes) found
                  readOn code = length (filter ((== code) . (.routeCode)) trips)
                  drawn = Map.fromList [(codeOf route, points) | route <- routes, Just line <- [route.encodedPolyline], let points = PolyLinePoints.decode line, length points > 1]
                  roadLines = Map.fromList [(t.routeCode, RoadLine {lineStops = lineSpots (callStops t), lineShape = [[p.lat, p.lon] | p <- points], lineMeters = round (sum (zipWith RP.metersBetween points (drop 1 points)))}) | t <- trips, Just points <- [Map.lookup t.routeCode drawn]]
                  short = [(codeOf route, n) | route <- routes, codeOf route `notElem` unnamed, Just n <- [route.tripCount], readOn (codeOf route) < n]
               in Right
                    ( trips,
                      roadLines,
                      [code <> " is left out: its company is not known (its id must start with CORP-<company>- and the company needs an office location)" | code <- unnamed]
                        <> [code <> ": GIMS has " <> show n <> " trips on it but only " <> show (readOn code) <> " could be read" | (code, n) <- short]
                    )

-- | A GTFS-editor route's company and way: the company in its id (CORP-<ORG>-...), else the office nearest its start
-- or end; it goes to the office when its trip ends nearer the office than it starts.
newRouteKind :: [DPassOrganization.PassOrganization] -> Text -> NandiTypes.TripDetails -> Maybe (Text, Bool)
newRouteKind companies code found = do
  first' <- listToMaybe found.stops
  last' <- lastMay found.stops
  let officeOf c = Maps.LatLong <$> c.officeLat <*> c.officeLon
      nearEnd c = maybe 1e12 (\o -> min (distanceBetweenInMeters (Maps.LatLong first'.lat first'.lon) o) (distanceBetweenInMeters (Maps.LatLong last'.lat last'.lon) o)) (officeOf c)
      named = find (\c -> ("CORP-" <> orgCode c.name <> "-") `T.isPrefixOf` code) companies
  company <- named <|> listToMaybe (sortOn nearEnd (filter (isJust . officeOf) companies))
  office <- officeOf company
  let away (st :: NandiTypes.TripStopDetail) = distanceBetweenInMeters (Maps.LatLong st.lat st.lon) office
      loops = away first' < 300 && away last' < 300
  pure (company.id.getId, if loops then first'.scheduledDeparture < 12 * 3600 else away last' < away first')

-- Base -----------------------------------------------------------------------------------------------------------------
-- The base routes are in GIMS (as ops left them in the GTFS editor). Who rides which is on the interest forms' rows (their
-- base route, trip and stop each way), because GIMS does not know the people: written when ops save the base, from the plan
-- the base feed was made from, and by nothing else. Every session is computed from the two, so a new or edited form moves
-- nobody until the base is saved again.

-- | The base put together: as a plan (what FR and DR are made from), its trips with their exact times, when they were read
-- from GIMS, and the planned routes GIMS did not serve when the base was saved.
-- (savedPlan: the routes and trips someone rides, for the sessions; savedShown: every route and trip in GIMS, for ops)
data SavedBase = SavedBase {savedPlan :: Plan, savedShown :: Plan, savedTrips :: [TS.ShuttleTripStops], savedAt :: UTCTime, savedNotInGims :: [Text]}

-- | GIMS's base as it was last read, and who was placed on it: used between sessions, and when GIMS cannot be read. copyLines:
-- each route's road line (a maps call to make) with the stops it goes through. copyTiers: the vehicle each route was planned with, for the routes ops gave none in GIMS.
data BaseCopy = BaseCopy {copyTrips :: [TS.ShuttleTripStops], copyRiders :: [(Bool, TS.RiderPlace)], copyLines :: Map.Map Text RoadLine, copyAt :: UTCTime, copyNotInGims :: [Text], copyTiers :: Maybe (Map.Map Text DVST.ServiceTierType)}
  deriving (Generic, ToJSON, FromJSON)

data RoadLine = RoadLine {lineStops :: [(Text, Int, Int)], lineShape :: [[Double]], lineMeters :: Int}
  deriving (Generic, ToJSON, FromJSON)

-- | The draft is the last base feed downloaded.
baseCopyKey, baseDraftKey :: Id.Id DMOC.MerchantOperatingCity -> Text
baseCopyKey cityId = "CorporateShuttle:BaseCopy:" <> plannerVersion <> ":" <> cityId.getId
baseDraftKey cityId = "CorporateShuttle:BaseDraft:" <> plannerVersion <> ":" <> cityId.getId

savedBaseTtl :: Redis.ExpirationTime
savedBaseTtl = 30 * 24 * 3600

-- | One change of the base at a time: a copy read again for a session never replaces one ops saved meanwhile. Taken inside a
-- session's lock, never the other way round.
withBaseLock :: DMOC.MerchantOperatingCity -> Environment.Flow a -> Environment.Flow a
withBaseLock merchantOperatingCity = Redis.withWaitAndLockRedis ("CorporateShuttle:SaveBase:Lock:" <> merchantOperatingCity.id.getId) 300 100000

-- | The routes every session is computed from: the base, none until it is first saved.
basePlanned :: DMOC.MerchantOperatingCity -> Environment.Flow Plan
basePlanned merchantOperatingCity = maybe [] (.savedPlan) <$> loadBase merchantOperatingCity

-- | The base as a date and session runs it: with the routes ops changed or made for it, the riders they added, and the
-- vehicles they chose before it is finalised.
sessionBase :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow (Maybe SavedBase)
sessionBase merchantOperatingCity date session = do
  chosen <- Trips.sessionVehicles merchantOperatingCity.id date session
  dayRoutes <- dayRoutesOf merchantOperatingCity.id date session
  places <- uncurry (Map.intersectionWith (,)) <$> rowPlaces merchantOperatingCity.id date session
  now <- getCurrentTime
  fmap (withSessionVehicles chosen . withDayRoutes (mkTripRow merchantOperatingCity now) date session dayRoutes places) <$> loadBase merchantOperatingCity

withSessionVehicles :: Map.Map Text DVST.ServiceTierType -> SavedBase -> SavedBase
withSessionVehicles chosen base =
  base
    { savedPlan = [(maybe r (\tier -> r {vehicleServiceTier = Just tier}) (Map.lookup r.routeCode chosen), rows) | (r, rows) <- base.savedPlan],
      savedTrips = [maybe t (\tier -> t {TS.vehicleServiceTier = Just tier}) (Map.lookup t.routeCode chosen) | t <- base.savedTrips]
    }

-- | The base with a session's own routes (dayRoutes) in the place of those of their codes, or beside them: their riders are
-- off every other route that way. A rider with a place for the day (places: trip and stop, as their row says) whom the base
-- has on no trip then is put there. The runs ops typed in are left out: they are sent already, and are no base route.
withDayRoutes :: (Text -> Text -> Text -> Int -> Int -> DPlanTrip.PlanTrip) -> Day -> DShuttleTrip.ShuttleSession -> [PlannedRoute] -> Map.Map Text (Text, Text) -> SavedBase -> SavedBase
withDayRoutes mkRow date session dayRoutes places base
  | null own && null added = base
  | otherwise = base {savedPlan = map withAdded (others <> [(r, recount mkRow r []) | r <- own]), savedTrips = filter ((`notElem` codes) . (.routeCode)) base.savedTrips <> concatMap tripStopsOf own}
  where
    day = dayName date
    dir = sessionDirection session
    own = map withBaseRiders (filter (not . isManualRoute . (,[])) dayRoutes)
    codes = [r.routeCode | r <- dayRoutes]
    aboard = Set.fromList (concat [ids | r <- dayRoutes, not (isManualRoute (r, [])), ids <- Map.elems r.tripRiders])
    others = [if r.routeKind == dir then (off r, recount mkRow (off r) rows) else (r, rows) | (r, rows) <- base.savedPlan, r.routeCode `notElem` codes]
    off :: PlannedRoute -> PlannedRoute
    off r = r {stops = [st {stopRiders = filter (`Set.notMember` aboard) st.stopRiders} | st <- r.stops], tripRiders = Map.filter (not . null) (Map.map (filter (`Set.notMember` aboard)) r.tripRiders)}
    -- the riders the base has on the route who are on none of the session's own (they cancelled, or were put on it since),
    -- at their stop while it has it
    withBaseRiders :: PlannedRoute -> PlannedRoute
    withBaseRiders r = case find ((== r.routeCode) . (.routeCode) . fst) base.savedPlan of
      Nothing -> r
      Just (was, _) ->
        let sameTrip tid = if Map.member tid r.tripSlots then tid else fromMaybe tid (listToMaybe [t | (t, slot) <- Map.toList r.tripSlots, Just slot == Map.lookup tid was.tripSlots])
         in foldl seat r [(rider, (sameTrip tid, st.stopCode)) | ((tid, d), ids) <- Map.toList was.tripRiders, d == day, rider <- ids, Set.notMember rider aboard, st <- was.stops, not st.isOffice, rider `elem` st.stopRiders]
    seat :: PlannedRoute -> (Text, (Text, Text)) -> PlannedRoute
    seat r (rider, (tid, stop))
      | Map.member tid r.tripSlots && any (\st -> not st.isOffice && st.stopCode == stop) r.stops =
        r {stops = [if not st.isOffice && st.stopCode == stop then st {stopRiders = nubOrd (st.stopRiders <> [rider])} else st | st <- r.stops], tripRiders = Map.insertWith (\new old -> nubOrd (old <> new)) (tid, day) [rider] r.tripRiders}
      | otherwise = r
    seated = Set.fromList [rider | (r, _) <- others <> map (,[]) own, r.routeKind == dir, ((_, d), ids) <- Map.toList r.tripRiders, d == day, rider <- ids]
    added = filter ((`Set.notMember` seated) . fst) (Map.toList places)
    withAdded (r, rows) = let r' = foldl seat r added in if Map.map length r'.tripRiders == Map.map length r.tripRiders then (r, rows) else (r', recount mkRow r' rows)

-- | The routes of a date and session ops changed or made for it alone (the runs they typed in too).
dayRoutesOf :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow [PlannedRoute]
dayRoutesOf cityId date session = mapMaybe decodeFromText . Map.elems <$> Trips.sessionEntries Trips.routeEntry cityId date session

saveDayRoutes :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> [PlannedRoute] -> Environment.Flow ()
saveDayRoutes cityId date session routes = Trips.saveEntries Trips.routeEntry cityId date session (Map.fromList [(r.routeCode, Just (encodeToText r)) | r <- routes])

-- | A trip ops cancelled, as it ran: its route with that trip alone and who rode it, and whether its run had been sent.
-- Who was moved to another trip as it was cancelled, with the stop they had, is kept apart: restoring it leaves them there.
data CancelledRun = CancelledRun {cancelledRoute :: PlannedRoute, cancelledTrip :: Text, cancelledSent :: Bool, cancelledAt :: UTCTime, cancelledMoved :: Maybe [(Text, Text)]}
  deriving (Generic, ToJSON, FromJSON)

-- | The trips ops cancelled of a date and session, by trip id without its session tag, until they are restored.
cancelledRunsOf :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow (Map.Map Text CancelledRun)
cancelledRunsOf cityId date session = Map.mapMaybe decodeFromText <$> Trips.sessionEntries Trips.cancelledEntry cityId date session

-- | The trip of the plan as it is kept once cancelled, with the riders still riding and those moved off it.
cancelledRunOf :: UTCTime -> Day -> Bool -> Set.Set Text -> Set.Set Text -> Plan -> (Text, Text) -> Maybe CancelledRun
cancelledRunOf now date sent riding moved plan (code, tid) = do
  (route, _) <- find ((== code) . (.routeCode) . fst) plan
  let onIt = Map.findWithDefault [] (tid, dayName date) route.tripRiders
      aboard = filter (`Set.member` riding) onIt
      movedOff = [(rider, st.stopCode) | st <- route.stops, rider <- nubOrd st.stopRiders, rider `elem` onIt, Set.member rider moved]
      alone = routeThrough route [st {stopRiders = filter (`elem` aboard) st.stopRiders} | st <- route.stops] route.shape route.distanceMeters (Map.singleton (tid, dayName date) aboard)
  pure CancelledRun {cancelledRoute = alone {tripSlots = Map.filterWithKey (\t _ -> t == tid) route.tripSlots}, cancelledTrip = tid, cancelledSent = sent, cancelledAt = now, cancelledMoved = Just movedOff}

saveCancelledRuns :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> [CancelledRun] -> [Text] -> Environment.Flow ()
saveCancelledRuns cityId date session cancelled restored =
  Trips.saveEntries Trips.cancelledEntry cityId date session (Map.fromList ([(baseTripId tid, Nothing) | tid <- restored] <> [(baseTripId run.cancelledTrip, Just (encodeToText run)) | run <- cancelled]))

-- | The base: as last read from GIMS, else read now. Nothing until it is first saved.
loadBase :: DMOC.MerchantOperatingCity -> Environment.Flow (Maybe SavedBase)
loadBase merchantOperatingCity = do
  shuttleRiders <- Riders.corporateRiders merchantOperatingCity
  kept <- savedCopy
  case (kept, baseRidersOf shuttleRiders) of
    (Just copy, _) -> Just <$> putTogether merchantOperatingCity shuttleRiders copy
    (Nothing, []) -> pure Nothing
    (Nothing, riders) -> do
      copy <-
        withBaseLock merchantOperatingCity $
          savedCopy >>= \case
            Just copy -> pure copy
            Nothing -> do
              (read', unplaced) <- copyFromGims merchantOperatingCity shuttleRiders riders Nothing >>= either (throwError . InvalidRequest) pure
              -- kept with their place, so reading the base again for a session finds and names them
              let copy = read' {copyRiders = read'.copyRiders <> [r | r@(_, p) <- riders, p `elem` unplaced]}
              unless (null unplaced) $ do
                who <- describeUnplaced [] unplaced
                logError ("Corporate shuttle: the base in GIMS has no trip with a free seat for " <> who)
              Redis.setExp (baseCopyKey merchantOperatingCity.id) copy savedBaseTtl
              pure copy
      Just <$> putTogether merchantOperatingCity shuttleRiders copy
  where
    savedCopy :: Environment.Flow (Maybe BaseCopy)
    savedCopy = Redis.safeGet (baseCopyKey merchantOperatingCity.id)

-- | Who is on the base, from the riders' legs: to the office or from it, their trip and stop.
baseRidersOf :: [Riders.ShuttleRider] -> [(Bool, TS.RiderPlace)]
baseRidersOf riders =
  [ (toOffice, TS.RiderPlace {rider = Riders.riderKey r, plannedTrip = tid, stop})
    | r <- riders,
      (toOffice, session) <- [(True, DShuttleTrip.MORNING), (False, DShuttleTrip.EVENING)],
      Just (_, tid, stop) <- [Riders.basePlaceOn session r]
  ]

-- | The riders' trips read from GIMS now, with every rider on them, and the riders no trip can take. old: the last copy, whose
-- trips keep their company and whose road lines are used again.
copyFromGims :: DMOC.MerchantOperatingCity -> [Riders.ShuttleRider] -> [(Bool, TS.RiderPlace)] -> Maybe BaseCopy -> Environment.Flow (Either Text (BaseCopy, [TS.RiderPlace]))
copyFromGims merchantOperatingCity shuttleRiders riders old = do
  let companyOf = Map.fromList [(Riders.riderKey r, r.companyId.getId) | r <- shuttleRiders]
      -- a trip is its company's whoever rides it: someone who changed company is still on their old one's trip here
      tripCompany = Map.union (Map.fromList [(t.tripId, t.company) | t <- maybe [] (.copyTrips) old]) (Map.fromList [(p.plannedTrip, c) | (_, p) <- riders, Just c <- [Map.lookup p.rider companyOf]])
      -- who needs a place: the others (no form, or with another company now) are only kept, a list can miss a row written a
      -- moment ago
      (known, others) = partition (\(_, p) -> isJust (Map.lookup p.rider companyOf) && Map.lookup p.rider companyOf == Map.lookup p.plannedTrip tripCompany) riders
      wanted = Map.toList (Map.fromList [(p.plannedTrip, (company, toOffice)) | (toOffice, p) <- known, Just company <- [Map.lookup p.plannedTrip tripCompany]])
  tripsFromGims merchantOperatingCity wanted >>= \case
    Left err -> pure (Left err)
    Right ([], _) | not (null wanted) -> pure (Left ("GIMS serves none of the base trips of " <> SShuttleConfig.corpFeedKey merchantOperatingCity))
    Right (trips, _) -> do
      let kinds = [(t.tripId, (t.company, t.toOffice, t.slot)) | t <- trips]
      (copy, unplaced) <- placeOnBase merchantOperatingCity kinds trips known (maybe Map.empty (.copyLines) old) (maybe [] (.copyNotInGims) old)
      pure (Right (copy {copyRiders = copy.copyRiders <> others, copyTiers = old >>= (.copyTiers)}, unplaced))

-- | The riders placed on the base trips (each way on its own), with the routes' road lines: a route's old line while its
-- stops are the same, else driven again.
placeOnBase :: DMOC.MerchantOperatingCity -> [(Text, (Text, Bool, Int))] -> [TS.ShuttleTripStops] -> [(Bool, TS.RiderPlace)] -> Map.Map Text RoadLine -> [Text] -> Environment.Flow (BaseCopy, [TS.RiderPlace])
placeOnBase merchantOperatingCity kinds trips riders oldLines notInGims = do
  now <- getCurrentTime
  planner <- getPlannerConfig merchantOperatingCity
  vehicles <- SShuttleConfig.getVehicles merchantOperatingCity.id
  officeOf <- riderOffices merchantOperatingCity.id
  clusterOf <- cityClusterOf merchantOperatingCity
  let (morning, morningLeft) = placeWay clusterOf officeOf planner vehicles kinds trips riders True
      (evening, eveningLeft) = placeWay clusterOf officeOf planner vehicles kinds trips riders False
      placed = [(way, TS.RiderPlace {rider, plannedTrip = leg.trip.tripId, stop = leg.atStop.code}) | (way, legs) <- [(True, morning), (False, evening)], (rider, leg) <- Map.toList legs]
      routes = Map.toList (Map.fromList [(t.routeCode, t) | t <- trips])
      lineOf (code, t) = case Map.lookup code oldLines of
        Just line | line.lineStops == lineSpots (callStops t) -> pure (code, line)
        _ -> (\(_, shape, meters) -> (code, RoadLine {lineStops = lineSpots (callStops t), lineShape = shape, lineMeters = meters})) <$> retime planner merchantOperatingCity (callStops t)
  roadLines <- inParallel lineOf routes
  when (length roadLines /= length routes) $ throwError (InternalError "Corporate shuttle: some base routes' road lines could not be made")
  pure (BaseCopy {copyTrips = trips, copyRiders = placed, copyLines = Map.fromList roadLines, copyAt = now, copyNotInGims = notInGims, copyTiers = Nothing}, morningLeft <> eveningLeft)

-- | Places one way's riders on the trips (up to the vehicle's seats). A rider whose trip no longer stops at their stop
-- moves to another trip of their office cluster (clusterOf), of any company.
placeWay :: (Text -> Text) -> TS.OfficeOf -> RP.PlannerConfig -> SShuttleConfig.Vehicles -> [(Text, (Text, Bool, Int))] -> [TS.ShuttleTripStops] -> [(Bool, TS.RiderPlace)] -> Bool -> (Map.Map Text TS.RiderLeg, [TS.RiderPlace])
placeWay clusterOf officeOf planner vehicles kinds trips riders way =
  let (legs, unplaced) = TS.placeRiders officeOf seatsOf [(tid, (clusterOf c, w, slot)) | (tid, (c, w, slot)) <- kinds] [t {TS.company = clusterOf t.company} | t <- trips] [p | (w, p) <- riders, w == way]
   in (Map.map asGiven legs, unplaced)
  where
    seatsOf (t :: TS.ShuttleTripStops) = maybe planner.seats (SShuttleConfig.vehicleSeats vehicles . Just) t.vehicleServiceTier
    byId = Map.fromList [(t.tripId, t) | t <- trips]
    -- the leg on the trip as it was given (its own company)
    asGiven leg = maybe leg (\t -> leg {TS.trip = t}) (Map.lookup leg.trip.tripId byId)

-- | Each office's (company organisation's) cluster in the city: the one ops set, else the one its place falls in.
cityClusterOf :: DMOC.MerchantOperatingCity -> Environment.Flow (Text -> Text)
cityClusterOf merchantOperatingCity = do
  companies <- Riders.corporateCompanies merchantOperatingCity.id
  shuttleCfg <- SShuttleConfig.getShuttleConfig merchantOperatingCity.id
  let clusters = SCorporate.officeClusters (SShuttleConfig.officeClusterMeters (Just shuttleCfg)) companies
  pure (\oid -> Map.findWithDefault oid oid clusters)

lineSpots :: [PlannedStop] -> [(Text, Int, Int)]
lineSpots sts = [(st.stopCode, round (st.lat * 1e5), round (st.lon * 1e5)) | st <- sts]

-- | A trip's stops as a planned route's, nobody on them.
callStops :: TS.ShuttleTripStops -> [PlannedStop]
callStops t = [PlannedStop {stopCode = c.code, name = c.name, lat = c.lat, lon = c.lon, minutesFromStart = c.minutes - startsAt, isOffice = c.office, stopRiders = []} | c <- t.calls]
  where
    startsAt = maybe 0 (.minutes) (listToMaybe t.calls)

-- | The base as a plan, with the riders' days and ways as their forms have them now. A rider who left the company is not on it.
putTogether :: DMOC.MerchantOperatingCity -> [Riders.ShuttleRider] -> BaseCopy -> Environment.Flow SavedBase
putTogether merchantOperatingCity riders copy = do
  vehicles <- SShuttleConfig.getVehicles merchantOperatingCity.id
  now <- getCurrentTime
  let riderOf = Map.fromList [(Riders.riderKey r, r) | r <- riders]
      rides way r = Riders.ridesWay (if way then DShuttleTrip.MORNING else DShuttleTrip.EVENING) r
      ridersOn t = [(p, nubOrd (map (T.toLower . show) r.trip.trip.daysOfWeek)) | (way, p) <- copy.copyRiders, p.plannedTrip == t.tripId, isJust (TS.legAt Nothing p.stop t), Just r <- [Map.lookup p.rider riderOf], rides way r]
      build code ts t =
        let dirText = if t.toOffice then "TO_OFFICE" else "FROM_OFFICE"
            riding = [(x, ridersOn x) | x <- ts]
            sts = [st {stopRiders = if st.isOffice then [] else nubOrd [p.rider | (_, ps) <- riding, (p, _) <- ps, p.stop == st.stopCode]} | st <- callStops t]
            onTrips = Map.fromListWith (flip (<>)) [((x.tripId, d), [p.rider]) | (x, ps) <- riding, (p, days) <- ps, d <- days]
            departs = Map.fromList [(x.tripId, maybe 0 (.minutes) (listToMaybe x.calls)) | x <- ts]
            line = Map.lookup code copy.copyLines
            load = maximum (0 : map length (Map.elems onTrips))
            plannedTier = mfilter (maybe False (>= load) . SShuttleConfig.seatsOf vehicles) (Map.lookup code =<< copy.copyTiers)
            route =
              PlannedRoute
                { routeCode = code,
                  routeKind = dirText,
                  passOrganizationId = Id.Id t.company,
                  name = routeName sts,
                  -- the vehicle ops set on the route in GIMS (its tag), else the one it was planned with while that seats
                  -- its fullest trip, else the smallest that does
                  vehicleServiceTier = listToMaybe (mapMaybe (.vehicleServiceTier) ts) <|> plannedTier <|> Just (SShuttleConfig.vehicleFor vehicles load),
                  stops = sts,
                  shape = maybe [] (.lineShape) line,
                  distanceMeters = maybe 0 (.lineMeters) line,
                  tripSlots = Map.fromList [(x.tripId, (minutesToHHMM x.slot, dirText)) | x <- ts],
                  tripRiders = onTrips
                }
         in (route, [mkTripRow merchantOperatingCity now code tid d (Map.findWithDefault 0 tid departs) (length ids) | ((tid, d), ids) <- Map.toList onTrips])
      routes = Map.toList (Map.fromListWith (flip (<>)) [(t.routeCode, [t]) | t <- copy.copyTrips])
      built = [(ts, build code ts t) | (code, ts@(t : _)) <- routes]
      plan = [x | (_, x@(r, _)) <- built, not (Map.null r.tripRiders)]
      -- a trip nobody rides runs, as shown, on its route's days (the working days when nobody rides the route)
      withEmpty (ts :: [TS.ShuttleTripStops]) (r :: PlannedRoute, rows) =
        let days = fromMaybe (take 5 weekDays) (mfilter (not . null) (Just (nubOrd (map snd (Map.keys r.tripRiders)))))
         in (r, rows <> [mkTripRow merchantOperatingCity now r.routeCode x.tripId d (maybe 0 (.minutes) (listToMaybe x.calls)) 0 | x <- ts, x.tripId `notElem` map fst (Map.keys r.tripRiders), d <- days])
      -- a trip whose route has no tag in GIMS gets the route's planned vehicle
      tierByCode = Map.fromList [(r.routeCode, routeTier vehicles r) | (r, _) <- plan]
  pure
    SavedBase
      { savedPlan = plan,
        savedShown = [withEmpty ts x | (ts, x) <- built],
        savedTrips = [t {TS.vehicleServiceTier = t.vehicleServiceTier <|> Map.lookup t.routeCode tierByCode} | t <- copy.copyTrips],
        savedAt = copy.copyAt,
        savedNotInGims = copy.copyNotInGims
      }

-- | What a sync from GIMS says, before what would change, when GIMS is not as the routes shown (the control centre matches on
-- it, shows the lines after it and asks to allow them).
gimsDiffersMessage :: Text
gimsDiffersMessage = "GIMS is different from the current routes"

-- | Sync from GIMS: every route, stop and trip GIMS serves now becomes the base, and the riders on the routes shown get their
-- base route, trip and stop on their form's row. A rider follows their stop: they stay on their trip while it stops there,
-- else go to the trip that way that does, the nearest their time. An approved rider on no route whose stop (on their form's
-- row) GIMS has gets it back. One whose stop is on no trip that can take them has no stop any more: ops see them in the
-- requests. Unless allowed, nothing is saved when GIMS differs from the routes shown: the answer says how.
readBaseFromGims :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Bool -> Environment.Flow ()
readBaseFromGims merchantOperatingCity serviceDate session allowed = do
  officeOf <- riderOffices merchantOperatingCity.id
  clusterOf <- cityClusterOf merchantOperatingCity
  let cityId = merchantOperatingCity.id
  current <- planCity merchantOperatingCity False
  edited <- fromMaybe [] <$> (Redis.safeGet (baseDraftKey cityId) :: Environment.Flow (Maybe Plan))
  planner <- getPlannerConfig merchantOperatingCity
  vehicles <- SShuttleConfig.getVehicles cityId
  (trips, gimsLines, unread) <- cityTripsFromGims merchantOperatingCity (current <> edited) >>= either (throwError . InvalidRequest) pure
  when (null trips) $ throwError (InvalidRequest ("GIMS has no shuttle trips in " <> SShuttleConfig.corpFeedKey merchantOperatingCity <> ": load the GTFS feed into GIMS and commit it first"))
  riders <- Riders.corporateRiders merchantOperatingCity
  onBase <- isJust <$> loadBase merchantOperatingCity
  let ways = [(DShuttleTrip.MORNING, True), (DShuttleTrip.EVENING, False)]
      seated = Set.fromList [(way, p.rider) | (way, p) <- planned]
      -- the approved riders on no route, at the stop their form's row has, as on a trip of their own time
      returning =
        [ ((way, TS.RiderPlace {rider = Riders.riderKey r, plannedTrip = ownTrip, stop}), (ownTrip, (r.companyId.getId, way, slot)))
          | r <- riders,
            (way', way) <- ways,
            Set.notMember (way, Riders.riderKey r) seated,
            Just slot <- [Riders.minutesOn way' r],
            Just stop <- [Riders.stopCodeOn way' r],
            any (\t -> clusterOf t.company == clusterOf r.companyId.getId && t.toOffice == way && isJust (TS.legAt Nothing stop t)) trips,
            let ownTrip = "own-" <> show way' <> "-" <> Riders.riderKey r
        ]
      -- a change approved at another place: they ride their old stop until ops assign one, and stay in the requests
      waiting = Set.fromList [(way, Riders.riderKey r) | onBase, r <- riders, (way', way) <- ways, Set.member (way, Riders.riderKey r) seated, isNothing (Riders.basePlaceOn way' r), isNothing (Riders.opsPlaceOn way' r)]
      kinds = tripKinds edited <> tripKinds current <> map snd returning
      planned = placesBothWays current
      -- a stop ops took out in the feed downloaded: its riders are at the stop the feed gave them
      stopsInFeed = Set.fromList [st.stopCode | (r, _) <- edited, st <- r.stops]
      editedPlaces = Map.fromList [((way, p.rider), p) | (way, p) <- placesBothWays edited]
      inGims way (p :: TS.RiderPlace) = any (\t -> t.toOffice == way && isJust (TS.legAt Nothing p.stop t)) trips
      placeNow (way, p)
        | not (inGims way p), Set.notMember p.stop stopsInFeed, Just e <- Map.lookup (way, p.rider) editedPlaces, inGims way e = (way, e)
        | otherwise = (way, p)
      places = map placeNow planned <> map fst returning
      atOtherStop = length (filter (\((_, p), (_, e)) -> p.stop /= e.stop) (zip planned places))
      legs = Map.fromList [((way, rider), leg) | way <- [True, False], (rider, leg) <- Map.toList (fst (placeWay clusterOf officeOf planner vehicles kinds trips places way))]
  unless allowed $ do
    names <- Riders.employeeNames [Id.Id p.rider | (_, p) <- places]
    let changes =
          gimsChanges vehicles current trips
            <> [counted atOtherStop "rider" <> " of a stop taken out in the downloaded GTFS move to the nearest stop kept" | atOtherStop > 0]
            <> riderChanges (\rider -> Map.findWithDefault rider (Id.Id rider) names) (Map.fromList kinds) (routeOfTrips (edited <> current)) places legs
            <> unread
    unless (null changes) $ throwError (InvalidRequest (T.intercalate "\n" (gimsDiffersMessage : changes)))
  -- the road lines are GIMS's own; a route without one there keeps its line, or is driven again when its stops changed
  (placed, unplaced) <- placeOnBase merchantOperatingCity kinds trips places (Map.unions [gimsLines, linesOf edited, linesOf current]) []
  let copy = placed {copyTiers = Just (Map.union (tiersOf current) (tiersOf edited))}
  withBaseLock merchantOperatingCity $ do
    saveBasePlaces Nothing waiting riders copy
    followBase riders copy
    Redis.setExp (baseCopyKey cityId) copy savedBaseTtl
  -- a finalised session keeps its routes: the new base counts from the next session to be finalised
  leftOff <- if null unplaced then pure "" else describeUnplaced current unplaced
  let count way = length (filter ((== way) . fst) copy.copyRiders)
  logEvent
    merchantOperatingCity
    serviceDate
    session
    "BASE_IN_GIMS"
    Nothing
    ( "Base saved from GIMS: " <> show (length trips) <> " trips, " <> show (count True) <> " morning and " <> show (count False) <> " evening riders"
        <> (if null unread then "" else "; not read: " <> T.intercalate "; " unread)
        <> (if null unplaced then "" else "; without a stop now: " <> leftOff)
    )
    Nothing

-- | How GIMS differs from the routes shown, a line for each change of a route: added, taken out, its stops, trips, times or
-- vehicle changed. Nothing when they are the same.
gimsChanges :: SShuttleConfig.Vehicles -> Plan -> [TS.ShuttleTripStops] -> [Text]
gimsChanges vehicles current trips =
  concat [maybe [route.routeCode <> " is not in GIMS: the route will be removed"] (changesOf route rows) (Map.lookup route.routeCode inGims) | (route, rows) <- before]
    <> [ "New route " <> code <> " will be added: " <> counted (length (callsOf ts)) "stop" <> " (" <> named (callsOf ts) <> ")"
         | (code, ts) <- Map.toList inGims,
           code `notElem` map ((.routeCode) . fst) before
       ]
  where
    before = [x | x@(_, rows) <- current, not (null rows)]
    inGims = Map.fromListWith (flip (<>)) [(t.routeCode, [t]) | t <- trips]
    named = T.intercalate ", " . map snd
    -- every trip of a route has the same stops
    callsOf :: [TS.ShuttleTripStops] -> [(Text, Text)]
    callsOf ts = [(c.code, c.name) | t <- take 1 ts, c <- t.calls, not c.office]
    pickupsOf :: PlannedRoute -> [(Text, Text)]
    pickupsOf route = [(st.stopCode, st.name) | st <- route.stops, not st.isOffice]
    -- the route that way which had the stop and has it no more
    cameFrom :: PlannedRoute -> Text -> Maybe Text
    cameFrom route stop =
      listToMaybe
        [ other.routeCode
          | (other, _) <- before,
            other.routeCode /= route.routeCode,
            other.routeKind == route.routeKind,
            stop `elem` map fst (pickupsOf other),
            stop `notElem` map fst (callsOf (Map.findWithDefault [] other.routeCode inGims))
        ]
    changesOf :: PlannedRoute -> [DPlanTrip.PlanTrip] -> [TS.ShuttleTripStops] -> [Text]
    changesOf route rows ts =
      let old = pickupsOf route
          new = callsOf ts
          added = filter ((`notElem` map fst old) . fst) new
          removed = filter ((`notElem` map fst new) . fst) old
          reordered = [c | (c, _) <- old, c `elem` map fst new] /= [c | (c, _) <- new, c `elem` map fst old]
          oldTimes = Map.fromList [(row.tripId, [(st.stopCode, leaves + st.minutesFromStart) | st <- route.stops]) | row <- rows, Just leaves <- [parseHHMM row.departure]]
          newTimes = Map.fromList [(t.tripId, [(c.code, c.minutes) | c <- t.calls]) | t <- ts]
          sameStops = null added && null removed && not reordered
          retimed = sameStops && or (Map.elems (Map.intersectionWith (/=) oldTimes newTimes))
          onMap = [st.name | st <- route.stops, c <- take 1 [c | t <- take 1 ts, c <- t.calls, c.code == st.stopCode], distanceBetweenInMeters (Maps.LatLong st.lat st.lon) (Maps.LatLong c.lat c.lon) > 20]
          newTrips = Map.keys (Map.difference newTimes oldTimes)
          goneTrips = Map.keys (Map.difference oldTimes newTimes)
          tierNow = routeTier vehicles route
          tierInGims = listToMaybe (mapMaybe (.vehicleServiceTier) ts)
          line what = route.routeCode <> ": " <> what
       in [line (counted (length sts) "stop" <> " added" <> maybe "" (" from " <>) origin <> " (" <> named sts <> ")") | (origin, sts) <- Map.toList (Map.fromListWith (flip (<>)) [(cameFrom route (fst st), [st]) | st <- added])]
            <> [line (counted (length removed) "stop" <> " removed (" <> named removed <> ")") | not (null removed)]
            <> [line "stops in another order" | reordered]
            <> [line "stop times changed" | retimed]
            <> [line ("moved on the map: " <> T.intercalate ", " onMap) | not (null onMap)]
            <> [line (counted (length newTrips) "trip" <> " added (" <> T.intercalate ", " newTrips <> ")") | not (null newTrips)]
            <> [line (counted (length goneTrips) "trip" <> " removed (" <> T.intercalate ", " goneTrips <> ")") | not (null goneTrips)]
            <> [line ("vehicle changes from " <> show tierNow <> " to " <> show tier) | Just tier <- [tierInGims], tier /= tierNow]

-- | The riders the sync moves to another route with their stop, those who get their stop back or ride at another time, and
-- those left without a stop, by name. kindOf: the company, way and slot of each trip riders are on; routeOf: its route (none
-- for a rider on no route).
riderChanges :: (Text -> Text) -> Map.Map Text (Text, Bool, Int) -> Map.Map Text Text -> [(Bool, TS.RiderPlace)] -> Map.Map (Bool, Text) TS.RiderLeg -> [Text]
riderChanges nameOf kindOf routeOf places legs =
  [counted n "rider" <> " move from " <> from <> " to " <> to <> " with their stop" | ((from, to), n) <- Map.toList moved]
    <> [counted (length back) "rider" <> " without a route get their stop back: " <> listed back | not (null back)]
    <> [counted (length retimed) "rider" <> " ride at another time: " <> listed retimed | not (null retimed)]
    <> [counted (length lost) "rider" <> " will have no stop and go back to Requests: " <> listed lost | not (null lost)]
  where
    moved = Map.fromListWith (+) [((from, leg.trip.routeCode), 1 :: Int) | (way, p) <- places, Just leg <- [Map.lookup (way, p.rider) legs], Just from <- [Map.lookup p.plannedTrip routeOf], from /= leg.trip.routeCode]
    listed who = T.intercalate ", " (take 10 who) <> (if length who > 10 then " and " <> show (length who - 10) <> " more" else "")
    wayText way = if way then "morning" else "evening" :: Text
    onRoute (p :: TS.RiderPlace) = Map.member p.plannedTrip routeOf
    back = [nameOf p.rider <> " (" <> wayText way <> ", " <> leg.trip.routeCode <> ")" | (way, p) <- places, not (onRoute p), Just leg <- [Map.lookup (way, p.rider) legs]]
    retimed = [nameOf p.rider <> " (" <> wayText way <> ", " <> minutesToHHMM slot <> " to " <> minutesToHHMM leg.trip.slot <> ")" | (way, p) <- places, Just leg <- [Map.lookup (way, p.rider) legs], leg.trip.tripId /= p.plannedTrip, Just (_, _, slot) <- [Map.lookup p.plannedTrip kindOf], slot /= leg.trip.slot]
    lost = [nameOf p.rider <> " (" <> wayText way <> ")" | (way, p) <- places, onRoute p, Map.notMember (way, p.rider) legs]

-- | Who rides where on the plan, each way (to the office or from it).
placesBothWays :: Plan -> [(Bool, TS.RiderPlace)]
placesBothWays plan = [(way == "TO_OFFICE", p) | way <- ["TO_OFFICE", "FROM_OFFICE"], p <- planPlaces (filter (\(r, _) -> way `elem` map snd (Map.elems r.tripSlots)) plan)]

-- | Each route's vehicle, and its road line with the stops it goes through, as a base copy keeps them.
tiersOf :: Plan -> Map.Map Text DVST.ServiceTierType
tiersOf plan = Map.fromList [(r.routeCode, tier) | (r, _) <- plan, Just tier <- [r.vehicleServiceTier]]

linesOf :: Plan -> Map.Map Text RoadLine
linesOf plan = Map.fromList [(r.routeCode, RoadLine {lineStops = lineSpots r.stops, lineShape = r.shape, lineMeters = r.distanceMeters}) | (r, _) <- plan]

-- | The route of each of the plan's trips.
routeOfTrips :: Plan -> Map.Map Text Text
routeOfTrips plan = Map.fromList [(tid, r.routeCode) | (r, _) <- plan, tid <- Map.keys r.tripSlots]

counted :: Int -> Text -> Text
counted n what = show n <> " " <> what <> (if n == 1 then "" else "s")

-- | Where ops put riders by hand follows the base: on the route their stop is on now, or nowhere once they are off the base
-- (else the hand placement would put the old stop back on the old route).
followBase :: [Riders.ShuttleRider] -> BaseCopy -> Environment.Flow ()
followBase riders copy = allInParallel follow [(r, way) | r <- riders, way <- [DShuttleTrip.MORNING, DShuttleTrip.EVENING]]
  where
    routeOf = Map.fromList [(t.tripId, t.routeCode) | t <- copy.copyTrips]
    placeOf = Map.fromList [((toOffice, p.rider), (route, p.stop)) | (toOffice, p) <- copy.copyRiders, Just route <- [Map.lookup p.plannedTrip routeOf]]
    follow (r, way) =
      forM_ ((,) <$> Riders.legOn way r <*> Riders.opsPlaceOn way r) $ \(l, (route, stop)) ->
        case Map.lookup (way == DShuttleTrip.MORNING, Riders.riderKey r) placeOf of
          Just (baseRoute, baseStop)
            | baseStop == stop -> unless (baseRoute == route) $ Store.setOpsPlacement l (Just (baseRoute, stop))
            | otherwise -> setHandPlace r.personId (way == DShuttleTrip.MORNING) (Just (HandLeg baseRoute baseStop Nothing))
          Nothing -> setHandPlace r.personId (way == DShuttleTrip.MORNING) Nothing

-- | Every rider's legs get their base route, trip and stop (none when they are not on the base that way). Only legs whose
-- place changes are written. mbMoved: the riders this change moved; with it only they, and those listed at another place
-- than the base has them, are read again (none: everyone is). waiting: the legs left as they are (to the office, rider).
saveBasePlaces :: Maybe (Set.Set Text) -> Set.Set (Bool, Text) -> [Riders.ShuttleRider] -> BaseCopy -> Environment.Flow ()
saveBasePlaces mbMoved waiting riders copy = allInParallel save (filter mayChange riders)
  where
    ways = [(True, DShuttleTrip.MORNING), (False, DShuttleTrip.EVENING)]
    mayChange r = case mbMoved of
      Nothing -> True
      Just moved -> Set.member (Riders.riderKey r) moved || or [Riders.basePlaceOn session r /= place way r | (way, session) <- ways, Riders.ridesWay session r]
    routeOf = Map.fromList [(t.tripId, t.routeCode) | t <- copy.copyTrips]
    placeOf = Map.fromList [((way, p.rider), p) | (way, p) <- copy.copyRiders]
    place way r = do
      p <- Map.lookup (way, Riders.riderKey r) placeOf
      route <- Map.lookup p.plannedTrip routeOf
      pure (route, p.plannedTrip, p.stop)
    save listed = do
      -- the rider's legs as they are now: a list can miss a change written a moment ago
      r <- fromMaybe listed <$> Riders.riderOf listed.personId
      forM_ ways $ \(way, session) ->
        forM_ (Riders.legOn session r) $ \l -> do
          let new = place way r
          unless (Set.member (way, Riders.riderKey r) waiting || Riders.basePlaceOn session r == new) $ Store.setBasePlacement l new

-- | The history of every date and session from one date to another (at most 62 days), newest first: what the trips
-- keeps of it, rider by rider (their status, the plan the session was confirmed on, their trip and whether its run has a
-- driver). Dates and sessions without a trip are left out.
sessionHistory :: Id.ShortId DMerchant.Merchant -> Context.City -> Day -> Day -> Environment.Flow ShuttleAPI.ShuttleHistoryResp
sessionHistory merchantShortId opCity fromDay toDay = do
  merchantOperatingCity <- findCity merchantShortId opCity
  when (toDay < fromDay || diffDays toDay fromDay > 62) $ throwError (InvalidRequest "from must be before to, at most 62 days apart")
  let slots = [(d, s') | d <- reverse [fromDay .. toDay], s' <- [DShuttleTrip.EVENING, DShuttleTrip.MORNING]]
  rowsOf <- inParallel (\(d, s') -> ((d, s'),) <$> Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession merchantOperatingCity.id d s') slots
  let found = [(slot, rows) | (slot, rows) <- rowsOf, not (null rows)]
  persons <- QPerson.findAllByIds (nubOrd [t.personId | (_, rows) <- found, t <- rows])
  let names = Map.fromList [(person.id, name) | person <- persons, let name = T.unwords (catMaybes [person.firstName, person.lastName]), not (T.null name)]
  pure ShuttleAPI.ShuttleHistoryResp {ShuttleAPI.sessions = [historyOf names slot rows | (slot, rows) <- found]}
  where
    historyOf names (date, session) rows =
      let count st = length (filter ((== st) . (.status)) rows)
          confirmedRows = filter ((== DShuttleTrip.CONFIRMED) . (.status)) rows
       in ShuttleAPI.ShuttleHistorySession
            { ShuttleAPI.serviceDate = date,
              ShuttleAPI.session = session,
              ShuttleAPI.plan = listToMaybe (mapMaybe (.chosenPlan) confirmedRows),
              ShuttleAPI.confirmed = length confirmedRows,
              ShuttleAPI.cancelled = count DShuttleTrip.CANCELLED,
              ShuttleAPI.scheduled = count DShuttleTrip.SCHEDULED,
              ShuttleAPI.withDriver = length (filter (isJust . (.bppRideId)) confirmedRows),
              ShuttleAPI.riders =
                [ ShuttleAPI.ShuttleHistoryRider
                    { ShuttleAPI.personId = t.personId.getId,
                      ShuttleAPI.name = Map.lookup t.personId names,
                      ShuttleAPI.status = show t.status,
                      ShuttleAPI.plan = t.chosenPlan,
                      ShuttleAPI.tripId = t.tripId,
                      ShuttleAPI.stopName = t.stopName,
                      ShuttleAPI.stopTime = t.stopTime,
                      ShuttleAPI.officeTime = t.officeTime,
                      ShuttleAPI.driverAssigned = isJust t.bppRideId
                    }
                  | t <- sortOn (\t -> (t.status, t.tripId, t.stopTime)) rows
                ]
            }

-- | Plan these riders and nobody else, for ops to look at before they save it (saveRequestDecisions takes the answer as it
-- is); a rider's open request stands in for their trip. Each way they have no stop (needsStop), or ask for a time or days
-- the route they are on does not suit (asksForAnother):
-- at a stop of the routes, else at a stop added to a route (fitOnRoutes), else on a route of their own with the vehicles
-- given (ownRoutes). replan: new routes are made
-- for the riders both ways from nothing instead, in place of the routes only they are on; the other routes stay, without
-- them. A city with no base yet is not planned for it.
gimsCheckRequests :: Id.ShortId DMerchant.Merchant -> Context.City -> ShuttleAPI.ShuttleStopGimsCheckReq -> Environment.Flow ShuttleAPI.ShuttleStopGimsCheckResp
gimsCheckRequests merchantShortId opCity req = do
  when (null req.personIds) $ throwError (InvalidRequest "Pick the riders to plan")
  merchantOperatingCity <- findCity merchantShortId opCity
  shuttleCfg <- SShuttleConfig.getShuttleConfig merchantOperatingCity.id
  let asked = nubOrd (map (.getId) req.personIds)
      fromZero = req.replan == Just True
      counts = [(x.serviceTier, x.count) | x <- fromMaybe [] req.vehicles]
      fleet = [limitedTo fromZero n v | v <- fromMaybe [] shuttleCfg.vehicles, Just n <- [lookup v.serviceTier counts], n > 0]
  onBase <- isJust <$> loadBase merchantOperatingCity
  current <- if fromZero && not onBase then pure [] else planCity merchantOperatingCity False
  riders <- concatMap snd <$> Riders.ridersByCompanyWithTrial merchantOperatingCity (Set.fromList asked)
  inForce <- Riders.corporateRiders merchantOperatingCity
  planner <- getPlannerConfig merchantOperatingCity
  vehicles <- SShuttleConfig.getVehicles merchantOperatingCity.id
  clusterOf <- cityClusterOf merchantOperatingCity
  let inClusterOf r = [x | x@(route, _) <- current, clusterOf route.passOrganizationId.getId == clusterOf r.companyId.getId]
      chosen = [r | who <- asked, r <- riders, Riders.riderKey r == who]
      again = if fromZero then Just [route | (route, _) <- current, let aboard = ridersOnRoute route, not (null aboard), all (`elem` asked) aboard] else Nothing
      wanted = [(r, session) | session <- [DShuttleTrip.MORNING, DShuttleTrip.EVENING], r <- chosen, if fromZero then Riders.ridesWay session r else needsStop onBase current session r || asksForAnother session r]
      ways = [(r, session) | not fromZero, r <- chosen, session <- [DShuttleTrip.MORNING, DShuttleTrip.EVENING], Riders.ridesWay session r, not (needsStop onBase current session r)]
      -- how far the route they are on is from the time asked, while it can take them on the days asked
      seatGap session r = listToMaybe [gap | (gap, route) <- openRoutes planner vehicles (inClusterOf r) (r, session), Riders.riderKey r `elem` ridersOnRoute route]
      keeps = Set.fromList [(Riders.riderKey r, session) | (r, session) <- ways, sameSeat session r || isJust (seatGap session r)]
      sameTime session r = or [Riders.minutesOn session x == Riders.minutesOn session r | x <- inForce, x.personId == r.personId]
      -- the time that way is not changed, and their trip has a seat on every day asked: whatever its gap, they keep it
      sameSeat session r = sameTime session r && or [all (hasSeat route tid) (map (T.toLower . show) r.trip.trip.daysOfWeek) | (route, _) <- current, tid <- nubOrd [tid | ((tid, _), ids) <- Map.toList route.tripRiders, Riders.riderKey r `elem` ids], (snd <$> Map.lookup tid route.tripSlots) == Just (sessionDirection session)]
        where
          hasSeat route tid day = length (filter (/= Riders.riderKey r) (Map.findWithDefault [] (tid, day) route.tripRiders)) < SShuttleConfig.vehicleSeats vehicles (Just (routeTier vehicles route))
      -- a waiting change their route does not suit, or of a time that another route is nearer to
      asksForAnother session r = r.trip.trip.status == DRT.REQUESTED && Riders.ridesWay session r && not (sameSeat session r) && maybe True (\gap -> not (sameTime session r) && any ((< gap) . fst) (openRoutes planner vehicles (inClusterOf r) (r, session))) (seatGap session r)
  let madeFrom = show (asked, show req.replan :: Text, show counts :: Text, map Riders.fingerprint chosen, [(Riders.riderKey r, show session :: Text) | (r, session) <- wanted], [(r.routeCode, show (routeState r) :: Text) | (r, _) <- current]) :: Text
      failed = ShuttleAPI.ShuttleStopGimsCheckResp {ShuttleAPI.results = [ShuttleAPI.ShuttleStopGimsCheckItem {ShuttleAPI.personId = Id.Id who, ShuttleAPI.served = False, ShuttleAPI.routes = [], ShuttleAPI.reason = Just "PLANNING_FAILED", ShuttleAPI.detail = Nothing, ShuttleAPI.options = [], ShuttleAPI.waysLeft = Nothing} | who <- asked], ShuttleAPI.routes = [], ShuttleAPI.groups = Nothing}
  planTrial merchantOperatingCity madeFrom $
    withTryCatch "shuttleRoutes:planRiders" (planChosenRiders merchantOperatingCity shuttleCfg fleet riders current again asked keeps wanted) >>= \case
      Right made -> pure made
      Left err -> failed <$ logError ("Corporate shuttle: could not plan the riders picked: " <> show err)

-- | Refuses riders put on a route of another office cluster: (rider, route, the route's company). One whose company is not
-- known (a guest) can go on any.
ownClusterOnly :: DMOC.MerchantOperatingCity -> (Text -> Maybe DPassOrganization.PassOrganization) -> [(Text, Text, Text)] -> Environment.Flow ()
ownClusterOnly _ _ [] = pure ()
ownClusterOnly merchantOperatingCity companyOf seats = do
  clusterOf <- cityClusterOf merchantOperatingCity
  let others = nubOrd [(rider, code) | (rider, code, company) <- seats, not (T.null company), Just c <- [companyOf rider], clusterOf c.id.getId /= clusterOf company]
  unless (null others) $ do
    names <- Riders.employeeNames (map (Id.Id . fst) others)
    throwError (InvalidRequest (T.intercalate "\n" ["Cannot put " <> Map.findWithDefault rider (Id.Id rider) names <> " on " <> code <> ": it is a route of another office cluster" | (rider, code) <- others]))

-- | A city vehicle capped at n for this plan; its minRiders is kept only for plans from zero, else 1.
limitedTo :: Bool -> Int -> DRC.ShuttleVehicle -> DRC.ShuttleVehicle
limitedTo keepFewest n v = v {DRC.count = Just n, DRC.minRiders = if keepFewest then v.minRiders else 1}

-- | gimsCheckRequests' plan. again: new routes are made for the riders in place of these (none: riders are put on the
-- routes there are). keeps: who can stay where they are when no other route takes them.
planChosenRiders :: DMOC.MerchantOperatingCity -> DRC.CorporateShuttleConfig -> [DRC.ShuttleVehicle] -> [Riders.ShuttleRider] -> Plan -> Maybe [PlannedRoute] -> [Text] -> Set.Set (Text, DShuttleTrip.ShuttleSession) -> [(Riders.ShuttleRider, DShuttleTrip.ShuttleSession)] -> Environment.Flow ShuttleAPI.ShuttleStopGimsCheckResp
planChosenRiders merchantOperatingCity shuttleCfg fleet riders current again asked keeps wanted = do
  companies <- Riders.corporateCompanies merchantOperatingCity.id
  vehicles <- SShuttleConfig.getVehicles merchantOperatingCity.id
  let planner = plannerConfigOf shuttleCfg
  (fitted, notFitted, spots) <- if isNothing again then fitOnRoutes merchantOperatingCity companies riders current wanted else pure ([], wanted, Map.empty)
  let unfit = [x | x@(r, session) <- notFitted, Set.notMember (Riders.riderKey r, session) keeps]
  options <- if isNothing again then stretchOptions merchantOperatingCity shuttleCfg planner companies riders current spots unfit else pure Map.empty
  -- a route found for them that changes nothing (within the city's settings) is where they go
  let asIs (r, session) = listToMaybe [o | o <- Map.findWithDefault [] (Riders.riderKey r) options, o.place.session == session, all not [isJust o.walkMeters, isJust o.extraRidePercent, isJust o.vehicle, isJust o.time]]
      legOf o = HandLeg o.place.routeCode o.place.stopCode (if o.place.kind == "NEW_STOP" then Just (o.place.stopName, o.place.lat, o.place.lon) else Nothing)
      -- each was looked at alone: they go there while the route's vehicle has a seat for them with the others put on it
      hasSeat taken code = or [fullestTrip route + length [() | (_, _, leg) <- taken, leg.handRoute == code] < SShuttleConfig.vehicleSeats vehicles (Just (routeTier vehicles route)) | (route, _) <- current, route.routeCode == code]
      seat (taken, rest) x@(r, session) = case asIs x of
        Just o | hasSeat taken o.place.routeCode -> (taken <> [(Riders.riderKey r, session == DShuttleTrip.MORNING, legOf o)], rest)
        _ -> (taken, rest <> [x])
      (legs, others) = foldl seat (fitted, []) unfit
  (made, unserved) <- ownRoutes merchantOperatingCity shuttleCfg fleet companies current (fromMaybe [] again) others
  after <- changedRoutes merchantOperatingCity riders current [] made legs
  let wayOf (session :: DShuttleTrip.ShuttleSession) = sessionDirection session
      -- the seat they ride now is no place for the change
      noPlace = Set.fromList [(Riders.riderKey r, session) | isNothing again, (r, session) <- others]
      isMade route = route.routeCode `elem` map (.routeCode) made
      found = [(Riders.riderKey r, session, route, st) | (r, session) <- wanted, (route, _) <- after, route.routeKind == wayOf session, isMade route || Set.notMember (Riders.riderKey r, session) noPlace, Riders.riderKey r `elem` ridersOnRoute route, st <- take 1 [x | x <- route.stops, not x.isOffice, Riders.riderKey r `elem` x.stopRiders]]
      homes = Map.fromList [((Riders.riderKey r, session), home) | (r, session) <- wanted, Just home <- [Riders.homeOn session r]]
      stopsNow = Set.fromList [(route.routeCode, st.stopCode) | (route, _) <- current, st <- route.stops]
      reasons = Map.fromList [(u.unservedRider, u) | u <- unserved]
  -- base routes made from zero: whoever they leave out gets the same suggestions, on the routes as they now stand
  let leftOut = [x | x@(r, session) <- wanted, (Riders.riderKey r, session) `notElem` [(who, s') | (who, s', _, _) <- found]]
  baseOptions <- if isJust again then stretchOptions merchantOperatingCity shuttleCfg planner companies riders after Map.empty leftOut else pure Map.empty
  -- riders still left out one way who could share a route: what it takes to put them on it together
  let placedWays = Set.fromList [(who, s') | (who, s', _, _) <- found]
      stillOpen = Map.filter (not . null) (Map.mapWithKey (\who os -> [o | o <- os, Set.notMember (who, o.place.session) placedWays]) (Map.unionWith (<>) options baseOptions))
  groups <- groupOptions merchantOperatingCity shuttleCfg planner riders after stillOpen
  walks <- flip everyInParallel found $ \(who, session, _, st) -> case Map.lookup (who, session) homes of
    Just home -> listToMaybe <$> walkDistances Nothing merchantOperatingCity [(home, stopPlace st)]
    Nothing -> pure Nothing
  let places =
        [ ( who,
            ShuttleAPI.ShuttleStopGimsRoute
              { ShuttleAPI.session = session,
                ShuttleAPI.kind = if isMade route then "NEW_ROUTE" else if Set.member (route.routeCode, st.stopCode) stopsNow then "EXISTING_STOP" else "NEW_STOP",
                ShuttleAPI.routeCode = route.routeCode,
                ShuttleAPI.routeName = route.name,
                ShuttleAPI.stopCode = st.stopCode,
                ShuttleAPI.stopName = st.name,
                ShuttleAPI.lat = st.lat,
                ShuttleAPI.lon = st.lon,
                ShuttleAPI.walkMeters = round <$> walk,
                ShuttleAPI.slots = sort (nubOrd [slot | ((tid, _), ids) <- Map.toList route.tripRiders, who `elem` ids, Just (slot, _) <- [Map.lookup tid route.tripSlots]])
              }
          )
          | ((who, session, route, st), walk) <- zip found walks
        ]
      resultOf who =
        let its = [place | (x, place) <- places, x == who]
            ways = length [() | (r, _) <- wanted, Riders.riderKey r == who]
            u = Map.lookup who reasons
            known = who `elem` map Riders.riderKey riders
            -- a rider served only one of the ways keeps the planner's reason for the other
            (reason, detail)
              | not known = (Just "FORM_INCOMPLETE", Just "No approved trip or open request")
              | ways == 0 = (Nothing, Just "Already has a stop every way they ride")
              | length its == ways = (Nothing, Nothing)
              | otherwise = (((.unservedReason) <$> u) <|> Just "NOT_PLANNED", (.unservedDetail) <$> u)
            served = known && length its == ways
            -- the ways they have no place yet
            unplaced = [session | (r, session) <- wanted, Riders.riderKey r == who, session `notElem` map (.session) its]
            open = [o | not served, o <- Map.findWithDefault [] who (Map.unionWith (<>) options baseOptions), o.place.session `notElem` map (.session) its]
         in ShuttleAPI.ShuttleStopGimsCheckItem {ShuttleAPI.personId = Id.Id who, ShuttleAPI.served = served, ShuttleAPI.routes = its, ShuttleAPI.reason = reason, ShuttleAPI.detail = detail, ShuttleAPI.options = open, ShuttleAPI.waysLeft = if known && not served then Just unplaced else Nothing}
  pure ShuttleAPI.ShuttleStopGimsCheckResp {ShuttleAPI.results = map resultOf asked, ShuttleAPI.routes = made, ShuttleAPI.groups = Just groups}

-- | The riders put on the routes there are, one after the other, no route planned again: everyone who can at a stop there is
-- (stopInReach), then the rest at a stop added to a route (stopOnTheWay): on the road it drives, else of
-- their own. Where they go, who fits nowhere, and where a stop of their own would be for each of the rest (stopPlacesFor).
fitOnRoutes :: DMOC.MerchantOperatingCity -> [DPassOrganization.PassOrganization] -> [Riders.ShuttleRider] -> Plan -> [(Riders.ShuttleRider, DShuttleTrip.ShuttleSession)] -> Environment.Flow ([(Text, Bool, HandLeg)], [(Riders.ShuttleRider, DShuttleTrip.ShuttleSession)], OwnSpots)
fitOnRoutes merchantOperatingCity companies riders current wanted = do
  officeOf <- riderOffices merchantOperatingCity.id
  planner <- getPlannerConfig merchantOperatingCity
  vehicles <- SShuttleConfig.getVehicles merchantOperatingCity.id
  shuttleCfg <- SShuttleConfig.getShuttleConfig merchantOperatingCity.id
  now <- getCurrentTime
  let byId = Map.fromList [(x.riderId, x) | x <- Riders.plannerRiders riders]
      -- a rider is offered only the routes of their office's cluster: riders of two clusters never share a route
      clusters = SCorporate.officeClusters (SShuttleConfig.officeClusterMeters (Just shuttleCfg)) companies
      clusterOfId oid = Map.findWithDefault oid oid clusters
      inClusterOf r plan = [x | x@(route, _) <- plan, clusterOfId route.passOrganizationId.getId == clusterOfId r.companyId.getId]
      put :: Plan -> (Text, Bool, HandLeg) -> Environment.Flow (Maybe Plan)
      put = placeByHandOn planner vehicles merchantOperatingCity now byId
      attempt :: (Plan -> (Riders.ShuttleRider, DShuttleTrip.ShuttleSession) -> Environment.Flow (Maybe HandLeg)) -> (Plan, [(Text, Bool, HandLeg)], [(Riders.ShuttleRider, DShuttleTrip.ShuttleSession)]) -> (Riders.ShuttleRider, DShuttleTrip.ShuttleSession) -> Environment.Flow (Plan, [(Text, Bool, HandLeg)], [(Riders.ShuttleRider, DShuttleTrip.ShuttleSession)])
      attempt search (plan, legs, unfit) who@(r, session) = do
        mbLeg <- search (inClusterOf r plan) who
        case mbLeg of
          Nothing -> pure (plan, legs, unfit <> [who])
          Just leg -> do
            let place = (Riders.riderKey r, session == DShuttleTrip.MORNING, leg)
            maybe (plan, legs, unfit <> [who]) (,legs <> [place],unfit) <$> put plan place
      atStop = stopInReach merchantOperatingCity planner vehicles
  (withStops, atStops, others) <- foldM (attempt atStop) (current, [], []) wanted
  -- a stop on the road a route drives already comes first: only who has none in reach has a stop looked for
  let onRoute spots plan who = atStop plan who >>= maybe (stopOnTheWay officeOf merchantOperatingCity planner vehicles companies spots put plan who) (pure . Just)
  (withLines, onLines, offLine) <- foldM (attempt (onRoute Map.empty)) (withStops, [], []) others
  spots <- stopPlacesFor merchantOperatingCity planner companies offLine
  (_, added, unfit) <- if null offLine then pure (withLines, [], []) else foldM (attempt (onRoute spots)) (withLines, [], []) offLine
  pure (atStops <> onLines <> added, unfit, spots)

-- | The routes that way (of any company: a route stops at each of its riders' offices) whose trip nearest their time (within slotGapMinutes) has a seat left, with
-- how far that trip is from their time.
openRoutes :: RP.PlannerConfig -> SShuttleConfig.Vehicles -> Plan -> (Riders.ShuttleRider, DShuttleTrip.ShuttleSession) -> [(Int, PlannedRoute)]
openRoutes planner vehicles plan (r, session) =
  [ (gap, route)
    | Just time <- [Riders.minutesOn session r],
      (route, _) <- plan,
      Just tid <- [nearestTrip (sessionDirection session) time route],
      Just tripAt <- [Map.lookup tid route.tripSlots >>= parseHHMM . fst],
      let gap = abs (tripAt - time),
      gap < planner.rules.slotGapMinutes,
      let aboard = maximum (0 : [length (filter (/= Riders.riderKey r) ids) | ((t, _), ids) <- Map.toList route.tripRiders, t == tid]),
      aboard < SShuttleConfig.vehicleSeats vehicles (Just (routeTier vehicles route))
  ]

-- | The stop of an open route the rider walks least to, within the city's limit; the trip nearest their time first.
stopInReach :: DMOC.MerchantOperatingCity -> RP.PlannerConfig -> SShuttleConfig.Vehicles -> Plan -> (Riders.ShuttleRider, DShuttleTrip.ShuttleSession) -> Environment.Flow (Maybe HandLeg)
stopInReach merchantOperatingCity planner vehicles plan who@(r, session) = case Riders.pointOn session r of
  Nothing -> pure Nothing
  Just home -> do
    let near = take 8 (sortOn (\(gap, away, _, _) -> (gap, away)) [(gap, away, route.routeCode, st) | (gap, route) <- openRoutes planner vehicles plan who, st <- route.stops, not st.isOffice, let away = RP.metersBetween home (stopPlace st), away <= planner.walkMeters])
    walks <- walkDistances Nothing merchantOperatingCity [(home, stopPlace st) | (_, _, _, st) <- near]
    pure (listToMaybe [HandLeg code st.stopCode Nothing | (_, _, code, st) <- sortOn (\(gap, walk, _, _) -> (gap, walk)) [(gap, walk, code, st) | ((gap, _, code, st), walk) <- zip near walks, walk <= planner.walkMeters]])

-- | Google's traffic for a few riders' plan, as the base has it: the next weekday's at the first slot each way (to the
-- office, morningLeadMinutes before it), billed under the city's units key.
googleTraffic :: DMOC.MerchantOperatingCity -> RP.PlannerConfig -> Seconds -> UTCTime -> DaySlots -> Bool -> Maybe Traffic
googleTraffic merchantOperatingCity planner timeDiff now slots morning = case (if morning then slots.morningSlots else slots.eveningSlots) of
  t : _ -> Just Traffic {departAt = nextDeparture timeDiff now (if morning then t - planner.rules.morningLeadMinutes else t), unitsKey = "CorporateShuttle:GoogleUnits:" <> merchantOperatingCity.id.getId}
  [] -> Nothing

-- | Where a stop of their own would be for each rider and way (their name and place): the one they chose, else on a road a
-- shuttle can stop on within their walk, shared by riders near each other. A rider dropped where they are picked up is
-- looked at once: the evening is at the morning's stop, on its side of the road.
stopPlacesFor :: DMOC.MerchantOperatingCity -> RP.PlannerConfig -> [DPassOrganization.PassOrganization] -> [(Riders.ShuttleRider, DShuttleTrip.ShuttleSession)] -> Environment.Flow OwnSpots
stopPlacesFor merchantOperatingCity planner companies wanted = do
  timeDiff <- SShuttleConfig.cityTimeDiff merchantOperatingCity.id
  now <- getCurrentTime
  let own = [((Riders.riderKey r, session == DShuttleTrip.MORNING), (name, lat, lon)) | (r, session) <- wanted, isJust (Riders.chosenStopOn session r), Just l <- [Riders.legOn session r], Just name <- [l.leg.stopName <|> l.leg.stopCode], Just lat <- [l.leg.stopLat], Just lon <- [l.leg.stopLon]]
      ownKeys = Set.fromList (map fst own)
      toFind = Set.fromList [key | (r, session) <- wanted, let key = (Riders.riderKey r, session == DShuttleTrip.MORNING), Set.notMember key ownKeys]
      -- picked up and dropped at one place, both looked for
      sameBothWays :: Rider -> Bool
      sameBothWays x = x.home.lat == x.eveningHome.lat && x.home.lon == x.eveningHome.lon && Set.member (x.riderId, True) toFind && Set.member (x.riderId, False) toFind
      groups = [(company, morning) | company <- companies, morning <- [True, False]]
  made <- forM groups $ \(company, morning) -> do
    let those = [x {home = if morning then x.home else x.eveningHome} | (r, session) <- wanted, (session == DShuttleTrip.MORNING) == morning, r.companyId == company.id, Set.member (Riders.riderKey r, morning) toFind, x <- Riders.plannerRiders [r], morning || not (sameBothWays x)]
        bothWays = Set.fromList [x.riderId | morning, x <- those, sameBothWays x]
    case (those, company.officeLat, company.officeLon) of
      (_ : _, Just lat, Just lon) -> do
        let office = Maps.LatLong lat lon
            times = mapMaybe (if morning then (.toOffice) else (.fromOffice)) those
            trafficFor = googleTraffic merchantOperatingCity planner timeDiff now (DaySlots {morningSlots = if morning then RP.twoSlots planner.rules times else [], eveningSlots = if morning then [] else RP.twoSlots planner.rules times})
        officeAt <- fromMaybe office <$> nearestRoad merchantOperatingCity office
        known <- noRoadsYet
        pickups <- pickupPoints known planner trafficFor merchantOperatingCity officeAt those
        fmap concat . flip everyInParallel [(p, way, whose) | p <- pickups, (way, whose) <- (morning, p.pickupRiders) : [(False, both) | let { both = filter (`Set.member` bothWays) p.pickupRiders }, not (null both)]] $ \(p, way, whose) -> do
          let spot = if way then p.pickupAt else p.pickupEveningAt
          label <- placeLabel Nothing merchantOperatingCity spot
          let name = if label == unnamedStop then fromMaybe label p.pickupRoad else label
          pure [((who, way), (name, spot.lat, spot.lon)) | who <- whose]
      _ -> pure []
  pure (Map.fromList (own <> concat made))

-- | Where a stop of their own would be, by rider and way (True to the office): its name and place.
type OwnSpots = Map.Map (Text, Bool) (Text, Double, Double)

-- | The rider's own stop (spots), or without one a stop on the road a route drives already, on the open route it lengthens
-- least, of the three it is nearest to: one where, with it,
-- nobody rides longer than the city's limits (ridesOver) and the route keeps to its longest ride.
stopOnTheWay :: TS.OfficeOf -> DMOC.MerchantOperatingCity -> RP.PlannerConfig -> SShuttleConfig.Vehicles -> [DPassOrganization.PassOrganization] -> OwnSpots -> (Plan -> (Text, Bool, HandLeg) -> Environment.Flow (Maybe Plan)) -> Plan -> (Riders.ShuttleRider, DShuttleTrip.ShuttleSession) -> Environment.Flow (Maybe HandLeg)
stopOnTheWay officeOf merchantOperatingCity planner vehicles companies spots put plan who@(r, session) =
  case ((own <&> \(_, lat, lon) -> Maps.LatLong lat lon) <|> Riders.homeOn session r, find ((== r.companyId) . (.id)) companies) of
    (Just nearTo, Just company) -> do
      let detour :: PlannedRoute -> Double
          detour route =
            let n = length route.stops
             in fst (RP.cheapestInsertion (map stopPlace route.stops) (if morning then 0 else 1) (if morning then n - 1 else n) nearTo)
          tries = take 3 (sortOn (\(gap, route) -> (gap, detour route)) (openRoutes planner vehicles plan who))
      fits <- flip everyInParallel tries $ \(_, route) -> do
        -- a stop looked for is tried once no road a route drives is near enough; one the rider chose is tried before those
        onLine <- if isJust own == isJust (Riders.chosenStopOn session r) then lineSpot route else pure Nothing
        fmap concat . forM (maybeToList own <> maybeToList onLine) $ \(name', lat', lon') -> do
          let leg = HandLeg route.routeCode (spotCode (orgCode company.name) lat' lon') (Just (name', lat', lon'))
          placed <- put plan (rider, morning, leg)
          case placed >>= find ((== route.routeCode) . (.routeCode) . fst) of
            Nothing -> pure []
            Just (route', _) -> do
              over <- ridesOver officeOf planner merchantOperatingCity (Just route) route'
              let (was, takes) = (routeMinutes route, routeMinutes route')
              pure [(takes - was, leg) | null over, takes <= max was (round (planner.maxRideSecs / 60))]
      pure (snd <$> listToMaybe (sortOn fst (concat fits)))
    _ -> pure Nothing
  where
    rider = Riders.riderKey r
    morning = session == DShuttleTrip.MORNING
    own = Map.lookup (rider, morning) spots
    -- the point of the route's road line nearest the rider's home, when they walk there within the limit
    lineSpot :: PlannedRoute -> Environment.Flow (Maybe (Text, Double, Double))
    lineSpot route = case (Riders.homeOn session r, [Maps.LatLong a b | [a, b] <- route.shape]) of
      (Just home, line@(_ : _ : _)) -> case sortOn (RP.metersBetween home) [closestOn a b home | (a, b) <- zip line (drop 1 line)] of
        q : _ | RP.metersBetween home q <= planner.walkMeters -> do
          walk <- walkDistances Nothing merchantOperatingCity [(home, q)]
          if all (<= planner.walkMeters) walk
            then (\label -> Just (label, q.lat, q.lon)) <$> placeLabel Nothing merchantOperatingCity q
            else pure Nothing
        _ -> pure Nothing
      _ -> pure Nothing

-- | Where riders the city's limits fit on no route there is could still go, up to the city's caps (maxWalkMetersCap,
-- extraRidePercentCap): each of their company's five routes that way nearest them, at its stop nearest them, a stop on its
-- road line, or their own stop added to it, placed as ops would place them (placeByHandOn) and checked as their save is.
-- With what it takes: a longer walk, a larger extra ride share, a larger vehicle (one free), or their time moved to the
-- route's trip. Each route once (the place that takes least), those that take least first. The route's longest ride is
-- kept to, as in stopOnTheWay.
stretchOptions :: DMOC.MerchantOperatingCity -> DRC.CorporateShuttleConfig -> RP.PlannerConfig -> [DPassOrganization.PassOrganization] -> [Riders.ShuttleRider] -> Plan -> OwnSpots -> [(Riders.ShuttleRider, DShuttleTrip.ShuttleSession)] -> Environment.Flow (Map.Map Text [ShuttleAPI.ShuttleStopGimsOption])
stretchOptions _ _ _ _ _ _ _ [] = pure Map.empty
stretchOptions merchantOperatingCity shuttleCfg planner companies riders current spots unfit = do
  officeOf <- riderOffices merchantOperatingCity.id
  vehicles <- SShuttleConfig.getVehicles merchantOperatingCity.id
  now <- getCurrentTime
  let byId = Map.fromList [(x.riderId, x) | x <- Riders.plannerRiders riders]
      put = placeByHandOn planner vehicles merchantOperatingCity now byId
      -- only the routes of the rider's office cluster: riders of two clusters never share a route
      clusters = SCorporate.officeClusters (SShuttleConfig.officeClusterMeters (Just shuttleCfg)) companies
      clusterOfId oid = Map.findWithDefault oid oid clusters
      walkCap = max planner.walkMeters (maybe 1000 fromIntegral (shuttleCfg.planner >>= (.maxWalkMetersCap)))
      shareNow = planner.rules.extraRideShare
      shareCap = max shareNow (maybe 0.6 ((/ 100) . fromIntegral) (shuttleCfg.planner >>= (.extraRidePercentCap)))
      lineOf route = [Maps.LatLong a b | [a, b] <- route.shape]
      onLine home route = [closestOn a b home | let line = lineOf route, (a, b) <- zip line (drop 1 line)]
      pickups route = [st | st <- route.stops, not st.isOffice]
      shareFor = shareNeeded officeOf planner shareCap merchantOperatingCity
  -- a few riders at a time: each tries several routes at once
  found <- fmap concat . forM (chunksOf 4 unfit) . everyInParallel $ \(r, session) -> do
    let rider = Riders.riderKey r
        morning = session == DShuttleTrip.MORNING
        dir = sessionDirection session
    case (Riders.homeOn session r, Riders.minutesOn session r, find ((== r.companyId) . (.id)) companies) of
      (Just home, Just time, Just company) -> do
        let nearest route = minimum (1e9 : map (RP.metersBetween home) (map stopPlace (pickups route) <> onLine home route))
            sameCluster route = clusterOfId route.passOrganizationId.getId == clusterOfId company.id.getId
            routes = take 5 (sortOn nearest [route | (route, _) <- current, route.routeKind == dir, sameCluster route, isJust (nearestTrip dir time route)])
        options <- flip everyInParallel routes $ \route -> do
          let tid = nearestTrip dir time route
              slot = tid >>= \t -> fst <$> Map.lookup t route.tripSlots
              moved = do
                s <- slot
                tripAt <- parseHHMM s
                guard (abs (tripAt - time) >= planner.rules.slotGapMinutes)
                pure s
              atStops = [(st.stopCode, st.name, st.lat, st.lon, True) | st <- take 2 (sortOn (RP.metersBetween home . stopPlace) (pickups route)), RP.metersBetween home (stopPlace st) <= walkCap]
              atLine = [q | q <- take 1 (sortOn (RP.metersBetween home) (onLine home route)), RP.metersBetween home q <= walkCap]
          lineNamed <- forM atLine $ \q -> (\label -> (spotCode (orgCode company.name) q.lat q.lon, label, q.lat, q.lon, False)) <$> placeLabel Nothing merchantOperatingCity q
          let own = [(spotCode (orgCode company.name) lat lon, name, lat, lon, False) | Just (name, lat, lon) <- [Map.lookup (rider, morning) spots]]
              places = nubOrdOn (\(code, _, _, _, _) -> code) (atStops <> lineNamed <> own)
          walks <- walkDistances Nothing merchantOperatingCity [(home, Maps.LatLong lat lon) | (_, _, lat, lon, _) <- places]
          tried <- forM [(p, walk) | (p, walk) <- zip places walks, walk <= walkCap] $ \((code, name, lat, lon, existing), walk) -> do
            let leg = HandLeg route.routeCode code (if existing then Nothing else Just (name, lat, lon))
            placed <- put current (rider, morning, leg)
            case placed >>= find ((== route.routeCode) . (.routeCode) . fst) of
              Nothing -> pure Nothing
              Just (route', _) -> do
                let (was, takes) = (routeMinutes route, routeMinutes route')
                    fullest = maximum (0 : [length ids | ((t, _), ids) <- Map.toList route'.tripRiders, Just t == tid])
                    -- the vehicle placing them gives the route, else the city's smallest that seats them all (ops choose)
                    tier = if fullest <= SShuttleConfig.vehicleSeats vehicles (Just (routeTier vehicles route')) then Just (routeTier vehicles route') else (.serviceTier) <$> find ((>= fullest) . (.seats)) (sortOn (.seats) (foldr (:) [] vehicles))
                case tier of
                  _ | takes > max was (round (planner.maxRideSecs / 60)) -> pure Nothing
                  Nothing -> pure Nothing
                  Just tier' -> do
                    share <- shareFor route route'
                    pure $
                      share <&> \need ->
                        let option =
                              ShuttleAPI.ShuttleStopGimsOption
                                { ShuttleAPI.place =
                                    ShuttleAPI.ShuttleStopGimsRoute
                                      { ShuttleAPI.session = session,
                                        ShuttleAPI.kind = if existing then "EXISTING_STOP" else "NEW_STOP",
                                        ShuttleAPI.routeCode = route.routeCode,
                                        ShuttleAPI.routeName = route.name,
                                        ShuttleAPI.stopCode = code,
                                        ShuttleAPI.stopName = name,
                                        ShuttleAPI.lat = lat,
                                        ShuttleAPI.lon = lon,
                                        ShuttleAPI.walkMeters = Just (ceiling walk),
                                        ShuttleAPI.slots = maybeToList slot
                                      },
                                  ShuttleAPI.walkMeters = if walk > planner.walkMeters then Just (ceiling walk) else Nothing,
                                  ShuttleAPI.extraRidePercent = if need > shareNow then Just (round (need * 100)) else Nothing,
                                  ShuttleAPI.vehicle = if tier' /= routeTier vehicles route then Just tier' else Nothing,
                                  ShuttleAPI.riders = if tier' /= routeTier vehicles route then Just fullest else Nothing,
                                  ShuttleAPI.time = moved
                                }
                         in ((changes option, takes - was), option)
          pure (listToMaybe (sortOn fst (catMaybes tried)))
        pure (rider, map snd (sortOn fst (catMaybes options)))
      _ -> pure (Riders.riderKey r, [])
  pure (Map.fromListWith (flip (<>)) found)
  where
    changes :: ShuttleAPI.ShuttleStopGimsOption -> Int
    changes o = length (filter (== True) [isJust o.walkMeters, isJust o.extraRidePercent, isJust o.vehicle, isJust o.time])

-- | Left-out riders (one way) who could share one route: each route two or more of them have a suggestion on, with
-- all of them put on it, and what that takes: riders on the fullest trip, a bigger vehicle if needed, extra ride
-- share (within the cap). A route no city vehicle seats them on is still shown (seated: no) for ops to drop riders.
groupOptions :: DMOC.MerchantOperatingCity -> DRC.CorporateShuttleConfig -> RP.PlannerConfig -> [Riders.ShuttleRider] -> Plan -> Map.Map Text [ShuttleAPI.ShuttleStopGimsOption] -> Environment.Flow [ShuttleAPI.ShuttleStopGimsGroup]
groupOptions merchantOperatingCity shuttleCfg planner riders plan options = do
  officeOf <- riderOffices merchantOperatingCity.id
  vehicles <- SShuttleConfig.getVehicles merchantOperatingCity.id
  now <- getCurrentTime
  let byId = Map.fromList [(x.riderId, x) | x <- Riders.plannerRiders riders]
      put = placeByHandOn planner vehicles merchantOperatingCity now byId
      shareNow = planner.rules.extraRideShare
      shareCap = max shareNow (maybe 0.6 ((/ 100) . fromIntegral) (shuttleCfg.planner >>= (.extraRidePercentCap)))
      legOf o = HandLeg o.place.routeCode o.place.stopCode (if o.place.kind == "NEW_STOP" then Just (o.place.stopName, o.place.lat, o.place.lon) else Nothing)
      -- who could go on each route each way: one suggestion each (a rider has one a route)
      onRoute = Map.fromListWith (flip (<>)) [((o.place.session, o.place.routeCode), [(who, o)]) | (who, os) <- Map.toList options, o <- nubOrdOn (\x -> (x.place.session, x.place.routeCode)) os]
      biggest = maximum (0 : map (.seats) (foldr (:) [] vehicles))
  fmap catMaybes . forM [(k, members) | (k, members) <- Map.toList onRoute, length members >= 2] $ \((session, code), members) -> do
    let morning = session == DShuttleTrip.MORNING
        putOne (p, inIt) (who, o) = put p (who, morning, legOf o) <&> maybe (p, inIt) (,inIt <> [(who, o)])
    (placed, inIt) <- foldM putOne (plan, []) members
    case (find ((== code) . (.routeCode) . fst) plan, find ((== code) . (.routeCode) . fst) placed) of
      (Just (route, _), Just (route', _)) | length inIt >= 2 -> do
        let ids = map fst inIt
            onTrip = maximum (0 : [length tripIds | tripIds <- Map.elems route'.tripRiders, any (`elem` tripIds) ids])
            ownSeats = SShuttleConfig.vehicleSeats vehicles (Just (routeTier vehicles route))
            larger = (.serviceTier) <$> find ((>= onTrip) . (.seats)) (sortOn (.seats) (foldr (:) [] vehicles))
        share <- shareNeeded officeOf planner shareCap merchantOperatingCity route route'
        pure $ do
          need <- share
          guard (routeMinutes route' <= max (routeMinutes route) (round (planner.maxRideSecs / 60)))
          pure
            ShuttleAPI.ShuttleStopGimsGroup
              { ShuttleAPI.session = session,
                ShuttleAPI.routeCode = code,
                ShuttleAPI.routeName = route.name,
                ShuttleAPI.riders = [ShuttleAPI.ShuttleStopGimsGroupRider {ShuttleAPI.personId = Id.Id who, ShuttleAPI.option = o} | (who, o) <- inIt],
                ShuttleAPI.ridersOnTrip = onTrip,
                ShuttleAPI.vehicle = if onTrip > ownSeats then larger else Nothing,
                ShuttleAPI.seated = onTrip <= max ownSeats biggest,
                ShuttleAPI.extraRidePercent = if need > shareNow then Just (round (need * 100)) else Nothing
              }
      _ -> pure Nothing

-- | Extra ride share the route's longest ride needs after the change (route'), up to the cap; Nothing when over it.
shareNeeded :: TS.OfficeOf -> RP.PlannerConfig -> Double -> DMOC.MerchantOperatingCity -> PlannedRoute -> PlannedRoute -> Environment.Flow (Maybe Double)
shareNeeded officeOf planner shareCap merchantOperatingCity route route' = do
  over <- ridesOver officeOf planner {RP.rules = planner.rules {RP.extraRideShare = 0}} merchantOperatingCity (Just route) route'
  if null over
    then pure (Just 0)
    else
      if any (\(_, _, direct) -> direct <= 0) over
        then pure Nothing
        else do
          -- ridesOver gives the straight drive in whole minutes: the share is between what it is half a minute either way
          let need d = maximum [(fromIntegral ride - wait - 1) / d direct - 1 | (_, ride, direct) <- over]
              pctAt x = fromIntegral (ceiling (x * 100) :: Int) / 100
              (low, high) = (pctAt (need (\x -> fromIntegral x + 0.5)), pctAt (need (\x -> fromIntegral x - 0.5)))
          fits <- if low > shareCap then pure False else null <$> ridesOver officeOf planner {RP.rules = planner.rules {RP.extraRideShare = low}} merchantOperatingCity (Just route) route'
          pure (if fits then Just low else if high <= shareCap then Just high else Nothing)
  where
    wait = planner.stopSecs / 60

routeMinutes :: PlannedRoute -> Int
routeMinutes route = fromMaybe 0 (lastMay (map (.minutesFromStart) route.stops))

-- | Routes of their own for these riders, with these vehicles only: planned as the city is, by the road network's times.
-- Each trip is a route (GIMS shows one trip of a route), under the codes of the routes planned again (again), then new ones;
-- a route planned again whose code is left over is taken out. And the riders with no vehicle, with why.
ownRoutes :: DMOC.MerchantOperatingCity -> DRC.CorporateShuttleConfig -> [DRC.ShuttleVehicle] -> [DPassOrganization.PassOrganization] -> Plan -> [PlannedRoute] -> [(Riders.ShuttleRider, DShuttleTrip.ShuttleSession)] -> Environment.Flow ([ShuttleAPI.ShuttleRoutePlan], [Unserved])
ownRoutes merchantOperatingCity shuttleCfg fleet companies current again wanted = case SShuttleConfig.vehiclesOf limited of
  Nothing -> pure ([], [Unserved (Riders.riderKey r) "NO_VEHICLE" "Fits on no current route, and no vehicle was given for a new one" | (r, _) <- wanted])
  Just vehicles -> do
    now <- getCurrentTime
    timeDiff <- SShuttleConfig.cityTimeDiff merchantOperatingCity.id
    let planner = plannerConfigOf limited
        ridesIn session r = or [x == session && Riders.riderKey y == Riders.riderKey r | (y, x) <- wanted]
        ridersOfCompany company = [only r x | r <- nubOrdOn Riders.riderKey (map fst wanted), r.companyId == company, x <- Riders.plannerRiders [r]]
        only r x = x {toOffice = if ridesIn DShuttleTrip.MORNING r then x.toOffice else Nothing, fromOffice = if ridesIn DShuttleTrip.EVENING r then x.fromOffice else Nothing}
        -- each office cluster is planned on its own: all its riders (any company) together in the best planner.slotCount slots,
        -- stopping at each rider's office. Riders of two clusters never share a route; an office needs a location
        withOffice = [c | c <- companies, isJust c.officeLat, isJust c.officeLon]
        companyOf rid = listToMaybe [c | (r, _) <- wanted, Riders.riderKey r == rid, c <- withOffice, c.id == r.companyId]
        clusterOf = SCorporate.clusterIn (SCorporate.officeClusters (SShuttleConfig.officeClusterMeters (Just shuttleCfg)) companies)
        clusters = [[c | c <- withOffice, clusterOf c == k] | k <- nubOrd (map clusterOf withOffice)]
        noOffice = [Unserved x.riderId "NO_OFFICE_LOCATION" (c.name <> " has no office location set") | c <- companies, c.id `notElem` map (.id) withOffice, x <- ridersOfCompany c.id]
        planCluster (made, nextNo) offices = do
          let those = concatMap (ridersOfCompany . (.id)) offices
              lead = listToMaybe (sortOn (\c -> negate (length (ridersOfCompany c.id))) offices)
              slots = DaySlots {morningSlots = RP.twoSlots planner.rules (mapMaybe (.toOffice) those), eveningSlots = RP.twoSlots planner.rules (mapMaybe (.fromOffice) those)}
          case lead of
            Just company | not (null those) -> do
              one <- planCompany merchantOperatingCity planner vehicles slots (googleTraffic merchantOperatingCity planner timeDiff now slots) companyOf nextNo company those
              pure (made <> [one], nextNo + length (fst one))
            _ -> pure (made, nextNo)
    planned <- fst <$> foldM planCluster ([], 1) clusters
    let (routes, noVehicle) = assignVehicles (mkTripRow merchantOperatingCity now) vehicles (concatMap fst planned)
        againCodes = map (.routeCode) again
        trips = [(route, slot, dir, nubOrd (concat [ids | ((t, _), ids) <- Map.toList route.tripRiders, t == tid])) | (route, _) <- routes, (tid, (slot, dir)) <- Map.toList route.tripSlots]
        -- a replanned route keeps its code: each new trip takes the code of the old route holding most of its riders, so the
        -- route's permanent driver stays with the same riders. Others get the leftover codes, then new ones
        sharing = sortOn (\(n, _, _) -> Down n) [(n, i, old.routeCode) | (i, (_, _, dir, ids)) <- zip [0 :: Int ..] trips, old <- again, old.routeKind == dir, let n = length (filter (`elem` ridersOnRoute old) ids), n > 0]
        keptCode = fst (foldl (\(m, taken) (_, i, c) -> if Map.member i m || Set.member c taken then (m, taken) else (Map.insert i c m, Set.insert c taken)) (Map.empty, Set.empty :: Set.Set Text) sharing)
        coded = snd (foldl code (Set.fromList ([c | (route, _) <- current, let { c = route.routeCode }, c `notElem` againCodes] <> Map.elems keptCode), []) (zip [0 :: Int ..] trips))
        code (used, done) (i, trip) =
          let prefix = shuttleRoutePrefix
              -- never a number a route has or had just now: one past the highest
              free = fromMaybe (head' (TripRules.nextOwnCode prefix (Set.toList used <> againCodes)) (filter (`Set.notMember` used) (filter (prefix `T.isPrefixOf`) againCodes))) (Map.lookup i keptCode)
           in (Set.insert free used, done <> [(free, trip)])
        head' whenNone = fromMaybe whenNone . listToMaybe
        made =
          [ ShuttleAPI.ShuttleRoutePlan
              { ShuttleAPI.routeCode = c,
                ShuttleAPI.passOrganizationId = route.passOrganizationId,
                ShuttleAPI.session = if dir == "TO_OFFICE" then DShuttleTrip.MORNING else DShuttleTrip.EVENING,
                ShuttleAPI.slot = slot,
                ShuttleAPI.vehicle = routeTier vehicles route,
                ShuttleAPI.stops =
                  [ ShuttleAPI.ShuttleRoutePlanStop {ShuttleAPI.stopCode = st.stopCode, ShuttleAPI.name = st.name, ShuttleAPI.lat = st.lat, ShuttleAPI.lon = st.lon, ShuttleAPI.riders = map Id.Id here}
                    | st <- route.stops,
                      not st.isOffice,
                      let here = filter (`elem` ids) st.stopRiders,
                      not (null here)
                  ]
              }
            | (c, (route, slot, dir, ids)) <- coded
          ]
        takenOut =
          [ ShuttleAPI.ShuttleRoutePlan
              { ShuttleAPI.routeCode = route.routeCode,
                ShuttleAPI.passOrganizationId = route.passOrganizationId,
                ShuttleAPI.session = if route.routeKind == "TO_OFFICE" then DShuttleTrip.MORNING else DShuttleTrip.EVENING,
                ShuttleAPI.slot = maybe "" fst (listToMaybe (Map.elems route.tripSlots)),
                ShuttleAPI.vehicle = routeTier vehicles route,
                ShuttleAPI.stops = []
              }
            | route <- again,
              route.routeCode `notElem` map fst coded
          ]
    pure (made <> takenOut, noOffice <> concatMap snd planned <> noVehicle)
  where
    limited = shuttleCfg {DRC.vehicles = Just fleet}

-- | Each company's stop mode in the dashboard's city: any location or GIMS stops, and whether it follows the city's.
companyStopModes :: Id.ShortId DMerchant.Merchant -> Context.City -> Environment.Flow ShuttleAPI.ShuttleCompanyStopModeListResp
companyStopModes merchantShortId opCity = do
  merchantOperatingCity <- findCity merchantShortId opCity
  mbCfg <- SShuttleConfig.findShuttleConfig merchantOperatingCity.id
  -- shuttle offices: those with email domains, plus disabled ones (they have a company code) so they can be re-enabled
  companies <- filter (\c -> not (null c.emailDomains) || isJust c.companyCode) <$> QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id DPassType.RegularPass
  let clusters = SCorporate.officeClusters (SShuttleConfig.officeClusterMeters mbCfg) (filter (not . null . (.emailDomains)) companies)
  pure
    ShuttleAPI.ShuttleCompanyStopModeListResp
      { ShuttleAPI.companies =
          [ ShuttleAPI.ShuttleCompanyStopModeItem
              { ShuttleAPI.passOrganizationId = c.id,
                ShuttleAPI.companyName = c.name,
                ShuttleAPI.allowAnyLocation = SShuttleConfig.allowsAnyLocation mbCfg c,
                ShuttleAPI.cityDefault = isNothing c.shuttleAllowAnyLocation,
                ShuttleAPI.personId = c.personId,
                ShuttleAPI.address = c.address,
                ShuttleAPI.officeLat = c.officeLat,
                ShuttleAPI.officeLon = c.officeLon,
                ShuttleAPI.emailDomains = c.emailDomains,
                ShuttleAPI.companyCode = c.companyCode,
                ShuttleAPI.clusterCode = SCorporate.clusterIn clusters c
              }
            | c <- sortOn (.name) companies
          ]
      }

-- | Ops set a company's stop mode: its employees pick any location, or one of its GIMS stops (none: the city's default).
-- Requests already sent keep their review: only the next form follows the new mode.
setCompanyStopMode :: Id.ShortId DMerchant.Merchant -> Context.City -> ShuttleAPI.ShuttleCompanyStopModeReq -> Environment.Flow APISuccess
setCompanyStopMode merchantShortId opCity req = do
  merchantOperatingCity <- findCity merchantShortId opCity
  company <- QPassOrganization.findById req.passOrganizationId >>= fromMaybeM (InvalidRequest ("No company " <> req.passOrganizationId.getId))
  unless (company.merchantOperatingCityId == merchantOperatingCity.id && not (null company.emailDomains)) $ throwError (InvalidRequest "That is not a corporate shuttle company of this city")
  QPassOrganization.updateShuttleAllowAnyLocation req.allowAnyLocation company.id
  logInfo ("Corporate shuttle: stop mode of " <> company.name <> " set to " <> maybe "the city default" (\b -> if b then "any location" else "GIMS stops") req.allowAnyLocation)
  pure Success

-- Manual mode ---------------------------------------------------------------------------------------------------------
-- Ops type a run in (control centre): its stops, the riders each stop serves (by mobile number) and the driver who drives
-- it, on any date and session. The riders' trips are written CONFIRMED on it (chosenPlan MANUAL) and it goes to the driver
-- platform at once, handed to that driver; from then on it is tracked as any other. It runs beside the session's own
-- trips: those are planned, finalised and sent as ever, without the riders of a manual run.

manualPlan :: Text
manualPlan = Trips.manualPlan

-- | Whether the rider's trip is on a run ops typed in.
isManualTrip :: DShuttleTrip.ShuttleTrip -> Bool
isManualTrip t = t.chosenPlan == Just manualPlan

-- | The runs ops typed in of a date and session, as routes of a plan.
manualRoutesOf :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow Plan
manualRoutesOf cityId date session = filter isManualRoute . fromMaybe [] <$> planFromRows cityId date session

isManualRoute :: (PlannedRoute, [DPlanTrip.PlanTrip]) -> Bool
isManualRoute (route, _) = any ((manualPlan <> "-") `T.isPrefixOf`) (Map.keys route.tripSlots)

runManualSession :: Id.ShortId DMerchant.Merchant -> Context.City -> ShuttleAPI.ShuttleManualRunsReq -> Environment.Flow ShuttleAPI.ShuttleManualRunsResp
runManualSession merchantShortId opCity req = do
  merchantOperatingCity <- findCity merchantShortId opCity
  vehicles <- SShuttleConfig.getVehicles merchantOperatingCity.id
  let date = req.serviceDate
      session = req.session
      routes =
        [ ShuttleAPI.ShuttleManualRoute
            { routeCode = T.toUpper (T.strip r.routeCode),
              driverName = T.strip r.driverName,
              driverMobileNumber = T.strip r.driverMobileNumber,
              officeTime = T.strip r.officeTime,
              vehicle = r.vehicle,
              stops =
                [ ShuttleAPI.ShuttleManualStop
                    { name = st.name,
                      lat = st.lat,
                      lon = st.lon,
                      time = st.time,
                      riders = [ShuttleAPI.ShuttleManualRider {name = T.strip rd.name, personId = rd.personId, mobileNumber = T.strip rd.mobileNumber} | rd <- st.riders]
                    }
                  | st <- r.stops
                ]
            }
          | r <- req.routes
        ]
      codes = map (.routeCode) routes
      manualTripId code = "MANUAL-" <> code <> (case session of DShuttleTrip.MORNING -> "-AM"; DShuttleTrip.EVENING -> "-PM")
      -- a rider picked from the requests is their account; one typed in is found by their number
      riderNumbers = [rd.mobileNumber | r <- routes, st <- r.stops, rd <- st.riders, isNothing rd.personId]
      nameOf = Map.fromList [(rd.mobileNumber, rd.name) | r <- routes, st <- r.stops, rd <- st.riders, isNothing rd.personId]
  when (null routes) $ throwError (InvalidRequest "Add at least one route")
  when (any ("CORP-" `T.isPrefixOf`) codes) $ throwError (InvalidRequest "A route name cannot start with CORP-: the planned routes have those")
  when (any T.null codes || length (nubOrd codes) /= length codes) $ throwError (InvalidRequest "Every route needs its own route code")
  forM_ routes $ \r -> do
    when (T.null r.driverName || T.null r.driverMobileNumber) $ throwError (InvalidRequest $ "Route " <> r.routeCode <> " needs its driver's name and mobile number")
    when (isNothing (parseHHMM r.officeTime)) $ throwError (InvalidRequest $ "Route " <> r.routeCode <> ": office time " <> r.officeTime <> " is not HH:MM")
    void (vehicleOf vehicles r.vehicle)
    when (null r.stops) $ throwError (InvalidRequest $ "Route " <> r.routeCode <> " has no stop")
    forM_ r.stops $ \st -> do
      when (isNothing (parseHHMM st.time)) $ throwError (InvalidRequest $ "Route " <> r.routeCode <> ", stop " <> st.name <> ": time " <> st.time <> " is not HH:MM")
      when (null st.riders) $ throwError (InvalidRequest $ "Route " <> r.routeCode <> ", stop " <> st.name <> " has no rider")
      forM_ st.riders $ \rd ->
        when (T.null rd.name || (isNothing rd.personId && T.null rd.mobileNumber)) $ throwError (InvalidRequest $ "Route " <> r.routeCode <> ", stop " <> st.name <> ": every rider needs a name and a mobile number")
  merchant <- QMerchant.findById merchantOperatingCity.merchantId >>= fromMaybeM (MerchantNotFound merchantOperatingCity.merchantId.getId)
  -- every rider must already have an app account: a number with none rejects the request before any trip is written
  found <- forM (nubOrd riderNumbers) $ \n -> do
    numberHash <- getDbHash n
    (,) n <$> QPerson.findByMobileNumberAndMerchantId "+91" numberHash merchant.id
  let missing = [Map.findWithDefault n n nameOf <> " (" <> n <> ")" | (n, Nothing) <- found]
  unless (null missing) $ throwError (InvalidRequest $ "No rider account for: " <> T.intercalate ", " missing)
  forM_ [(rd, pid) | r <- routes, st <- r.stops, rd <- st.riders, Just pid <- [rd.personId]] $ \(rd, pid) -> do
    person <- QPerson.findById pid >>= fromMaybeM (InvalidRequest $ "No rider account for: " <> rd.name)
    unless (person.merchantId == merchant.id) $ throwError (InvalidRequest $ "No rider account for: " <> rd.name)
  let personOf = Map.fromList [(n, p.id) | (n, Just p) <- found]
      accountOf rd = rd.personId <|> Map.lookup rd.mobileNumber personOf
  let legs =
        [ (pid, r, stopCode, st)
          | r <- routes,
            (i, st) <- zip [1 :: Int ..] r.stops,
            let stopCode = r.routeCode <> "-S" <> show i,
            rd <- st.riders,
            Just pid <- [accountOf rd]
        ]
      riding = Set.fromList [pid | (pid, _, _, _) <- legs]
      ourTrips = map manualTripId codes
      nameOfRider = Map.fromList [(pid, rd.name) | r <- routes, st <- r.stops, rd <- st.riders, Just pid <- [accountOf rd]]
      repeated = Map.keys (Map.filter (> (1 :: Int)) (Map.fromListWith (+) [(pid, 1) | (pid, _, _, _) <- legs]))
  unless (null repeated) $ throwError (InvalidRequest $ "Riders on more than one stop: " <> T.intercalate ", " (mapMaybe (`Map.lookup` nameOfRider) repeated))
  res <- Redis.withWaitAndLockRedis (sessionLockKey merchantOperatingCity.id date session) 300 100000 $ do
    rows <- Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession merchantOperatingCity.id date session
    sent <- filter (`elem` ourTrips) <$> Trips.tripsWithRuns merchantOperatingCity.id date session
    unless (null sent) $ throwError (InvalidRequest "A run with this name is already with its driver this session: give the new one another name")
    let busy = [name <> " (" <> tid <> ")" | t <- rows, t.status == DShuttleTrip.CONFIRMED, Just tid <- [t.tripId], tid `notElem` ourTrips, Just name <- [Map.lookup t.personId nameOfRider]]
    let moving = req.moveRiders == Just True
        busyIds = [t.personId | t <- rows, t.status == DShuttleTrip.CONFIRMED, maybe False (`notElem` ourTrips) t.tripId, Set.member t.personId riding]
    unless (null busy || moving) $ throwError (InvalidRequest $ "Already on another trip this session: " <> T.intercalate ", " busy)
    seatsBefore <- Trips.seatsOnRuns merchantOperatingCity.id date session busyIds
    refuseStarted seatsBefore
    -- the runs' road lines, for the map: their times are those typed in
    lines' <- everyInParallel (manualRouteOf merchantOperatingCity) routes
    saveDayRoutes merchantOperatingCity.id date session lines'
    finalised <- finalisedPlan merchantOperatingCity.id date session
    -- the same run typed again after it could not be sent: whoever is no longer on it is planned as ever
    allInParallel
      (\t -> changeTrip merchantOperatingCity date session t.personId (\x -> Just (withLeg Nothing x) {DShuttleTrip.status = DShuttleTrip.SCHEDULED, DShuttleTrip.chosenPlan = Nothing, DShuttleTrip.bppRideId = Nothing}))
      [t | t <- rows, t.status == DShuttleTrip.CONFIRMED, maybe False (`elem` ourTrips) t.tripId, not (Set.member t.personId riding)]
    -- the rows written, by id: the runs are made from them, read back by their key (seen at once, before they reach
    -- the database)
    seatIds <-
      catMaybes
        <$> writeAllInParallel
          ( \(pid, r, stopCode, st) -> writeTripAs (if pid `elem` busyIds then Trips.Moved else Trips.Swapped) merchantOperatingCity date session pid $ \x ->
              let tripId = manualTripId r.routeCode
               in Just
                    x
                      { DShuttleTrip.status = DShuttleTrip.CONFIRMED,
                        DShuttleTrip.stopCode = Just stopCode,
                        DShuttleTrip.stopName = Just st.name,
                        DShuttleTrip.stopLat = Just st.lat,
                        DShuttleTrip.stopLon = Just st.lon,
                        DShuttleTrip.stopTime = Just st.time,
                        DShuttleTrip.officeStopCode = Just "OFFICE",
                        DShuttleTrip.officeName = Just req.officeName,
                        DShuttleTrip.officeLat = Just req.officeLat,
                        DShuttleTrip.officeLon = Just req.officeLon,
                        DShuttleTrip.officeTime = Just r.officeTime,
                        DShuttleTrip.timeSlot = Just r.officeTime,
                        DShuttleTrip.routeId = Just r.routeCode,
                        DShuttleTrip.tripId = Just tripId,
                        DShuttleTrip.vehicleServiceTier = Just r.vehicle,
                        DShuttleTrip.chosenPlan = Just manualPlan,
                        -- the run they were on stays theirs while their trip is the same
                        DShuttleTrip.bppRideId = if x.tripId == Just tripId then x.bppRideId else Nothing
                      }
          )
          legs
    Trips.tellRunsSeatsLeft merchantOperatingCity seatsBefore seatIds
    -- a session finalised already shows its plan as kept: the run joins it, and its riders are off the trips they left
    whenJust finalised $ \plan -> do
      made <- manualRoutesOf merchantOperatingCity.id date session
      let planLeft = foldl (\kept t -> maybe kept (\(rid, tid, stop) -> reseat t.personId.getId (dayName date) stop (Just (rid, tid)) Nothing kept) (tripPlace t)) plan [t | t <- rows, t.personId `elem` busyIds]
      savePlan merchantOperatingCity.id date session (filter ((`notElem` codes) . (.routeCode) . fst) planLeft <> filter ((`elem` codes) . (.routeCode) . fst) made)
    -- kept for when the session's runs are sent again: this run stays its driver's
    Trips.saveCrew merchantOperatingCity.id date session (Map.fromList [(manualTripId r.routeCode, r.driverMobileNumber) | r <- routes])
    Trips.sendManualTrips merchantOperatingCity date session seatIds [(manualTripId r.routeCode, r.driverMobileNumber) | r <- routes]
  pure
    ShuttleAPI.ShuttleManualRunsResp
      { trips = [ShuttleAPI.ShuttleManualTrip {routeCode = r.routeCode, tripId = manualTripId r.routeCode, driverName = r.driverName, riders = length [() | (_, lr, _, _) <- legs, lr.routeCode == r.routeCode]} | r <- routes],
        created = res.created,
        existing = res.existing,
        newRiders = [],
        failures = res.failures
      }
  where
    -- the run as a route: its stops in the order of their times, the office at its end
    manualRouteOf merchantOperatingCity r = do
      planner <- getPlannerConfig merchantOperatingCity
      let office = PlannedStop {stopCode = "OFFICE", name = req.officeName, lat = req.officeLat, lon = req.officeLon, minutesFromStart = fromMaybe 0 (parseHHMM r.officeTime), isOffice = True, stopRiders = []}
          pickups = sortOn (.minutesFromStart) [PlannedStop {stopCode = r.routeCode <> "-S" <> show i, name = st.name, lat = st.lat, lon = st.lon, minutesFromStart = fromMaybe 0 (parseHHMM st.time), isOffice = False, stopRiders = []} | (i, st) <- zip [1 :: Int ..] r.stops]
          inOrder = if req.session == DShuttleTrip.MORNING then pickups <> [office] else office : pickups
          start = maybe 0 (.minutesFromStart) (listToMaybe inOrder)
          sts = [st {minutesFromStart = st.minutesFromStart - start} | st <- inOrder]
      (shape, meters) <- either (const ([], 0)) (\(_, line, metres) -> (line, metres)) <$> withTryCatch "corporateShuttle:manualLine" (retime planner merchantOperatingCity sts)
      pure
        PlannedRoute
          { routeCode = r.routeCode,
            routeKind = sessionDirection req.session,
            passOrganizationId = Id.Id "",
            name = routeName sts,
            stops = sts,
            shape,
            distanceMeters = meters,
            tripSlots = Map.singleton (manualPlan <> "-" <> r.routeCode <> (case req.session of DShuttleTrip.MORNING -> "-AM"; DShuttleTrip.EVENING -> "-PM")) (r.officeTime, sessionDirection req.session),
            tripRiders = Map.empty,
            vehicleServiceTier = Just r.vehicle
          }

-- | Riders whose shuttle is on its way with them, or has been, cannot be moved.
refuseStarted :: [(DBooking.Booking, Maybe DRide.Ride)] -> Environment.Flow ()
refuseStarted seats = do
  let started = [booking.riderId | (booking, Just ride) <- seats, ride.status `elem` [DRide.INPROGRESS, DRide.COMPLETED]]
  unless (null started) $ do
    names <- Riders.employeeNames started
    throwError (InvalidRequest ("The trip has started, so it can no longer change for its riders: " <> T.intercalate ", " [Map.findWithDefault "a rider" rider names | rider <- started]))

-- Routes as GIMS has them ------------------------------------------------------------------------------------------------
-- Ops edit a route's stops in the GIMS editor, and set the vehicle it runs with as its route tag (a service tier); the base
-- read from GIMS carries both.

-- | A session plan's route code without the session's tag (CORP-NY-1-AM -> CORP-NY-1).
baseRouteCode :: Text -> Text
baseRouteCode code = fromMaybe code (T.stripSuffix "-AM" code <|> T.stripSuffix "-PM" code)

-- | A session plan's trip id without the session's tag (CORP-NY-1-AM-0830 -> CORP-NY-1-0830).
baseTripId :: Text -> Text
baseTripId tid
  | (manualPlan <> "-") `T.isPrefixOf` tid = tid
  | otherwise = T.replace "-PM-" "-" (T.replace "-AM-" "-" tid)

-- | A vehicle ops name for a route or a run: one the city's shuttles run with.
vehicleOf :: SShuttleConfig.Vehicles -> DVST.ServiceTierType -> Environment.Flow DVST.ServiceTierType
vehicleOf vehicles tier
  | isJust (SShuttleConfig.seatsOf vehicles tier) = pure tier
  | otherwise = throwError (InvalidRequest ("The city's shuttles do not run with " <> show tier <> ": one of " <> T.intercalate ", " (map (show . (.serviceTier)) (NE.toList vehicles))))

-- | The route with these stops, road line and riders on its trips; the rest as it was.
routeThrough :: PlannedRoute -> [PlannedStop] -> [[Double]] -> Int -> Map.Map (Text, Text) [Text] -> PlannedRoute
routeThrough route sts shape meters trips =
  PlannedRoute
    { routeCode = route.routeCode,
      routeKind = route.routeKind,
      passOrganizationId = route.passOrganizationId,
      name = routeName sts,
      vehicleServiceTier = route.vehicleServiceTier,
      stops = sts,
      shape,
      distanceMeters = meters,
      tripSlots = route.tripSlots,
      tripRiders = trips
    }

-- Ops' decisions on requests (control centre, Requests view) ------------------------------------------------------------

-- | A rider ops put on a route's stop one way, by hand. handPlace: the stop is one ops made themselves (its name and where
-- it is), put on the route when the route does not have it (withHandStop).
data HandLeg = HandLeg {handRoute :: Text, handStop :: Text, handPlace :: Maybe (Text, Double, Double)}
  deriving (Generic, Show, Eq, ToJSON, FromJSON)

-- | Every rider ops put on a route by hand, each way (rider, to the office, where), from their legs (opsRouteCode,
-- opsStopCode): laid over every plan of the city (planCity), so the feed and the base made from it keep them, and written
-- on the saved base at once when there is one.
handPlacedOf :: DMOC.MerchantOperatingCity -> Environment.Flow [(Text, Bool, HandLeg)]
handPlacedOf merchantOperatingCity = concatMap placesOf <$> Riders.corporateRiders merchantOperatingCity
  where
    placesOf r = [(Riders.riderKey r, session == DShuttleTrip.MORNING, HandLeg route stop (ownStop l stop)) | session <- [DShuttleTrip.MORNING, DShuttleTrip.EVENING], Just l <- [Riders.legOn session r], Just (route, stop) <- [Riders.opsPlaceOn session r]]
    -- the rider's stop is the one ops placed them at: where it is is known, so a plan without it gets it
    ownStop l stop = do
      guard (l.leg.stopCode == Just stop)
      (,,) <$> (l.leg.stopName <|> Just stop) <*> l.leg.stopLat <*> l.leg.stopLon

-- | Ops put a rider on a route's stop one way by hand, on their leg that way; Nothing: the planner places them that way again.
-- A stop ops made is the rider's stop that way (as one they chose in the app is: the planner plans them there and keeps
-- it); one made before, when they are put elsewhere, goes (the planner gives them a stop again).
setHandPlace :: Id.Id DPerson.Person -> Bool -> Maybe HandLeg -> Environment.Flow ()
setHandPlace personId toOffice leg = do
  r <- Riders.riderOf personId >>= fromMaybeM (InvalidRequest ("No approved recurring trip for " <> personId.getId))
  l <- Riders.legOn (if toOffice then DShuttleTrip.MORNING else DShuttleTrip.EVENING) r & fromMaybeM (InvalidRequest (personId.getId <> " does not ride that way"))
  let opsMade = isJust l.leg.opsStopCode && l.leg.stopCode == l.leg.opsStopCode && l.leg.stopSource == Just DRTL.CHOSEN
  Store.setOpsPlacement l ((\h -> (h.handRoute, h.handStop)) <$> leg)
  case leg >>= \h -> (h.handStop,) <$> h.handPlace of
    Just (code, (name, lat, lon)) -> Store.setStop l (Just Store.StopInput {code, name, lat, lon, source = DRTL.CHOSEN})
    Nothing -> when opsMade (Store.setStop l Nothing)

-- | The plan with the stop ops made on its route, when the route does not have it yet: between the two stops in a row
-- where it lengthens the route least (by straight lines), never before an office the route starts from nor after one it
-- ends at; the route is driven again through it. A route the plan does not have, or that has the stop, leaves the plan as
-- it is.
withHandStop :: RP.PlannerConfig -> DMOC.MerchantOperatingCity -> Plan -> HandLeg -> Environment.Flow Plan
withHandStop planner merchantOperatingCity plan leg = case (leg.handPlace, find ((== leg.handRoute) . (.routeCode) . fst) plan) of
  (Just (name, lat, lon), Just (route, rows)) | all ((/= leg.handStop) . (.stopCode)) route.stops -> do
    now <- getCurrentTime
    let new = PlannedStop {stopCode = leg.handStop, name, lat, lon, minutesFromStart = 0, isOffice = False, stopRiders = []}
    (timed, shape, meters) <- retimeAt (routeSlot route) planner merchantOperatingCity (insertCheapest new route.stops)
    let route' = routeThrough route timed shape meters route.tripRiders
    logInfo ("Corporate shuttle: " <> route.routeCode <> " gets ops' stop " <> leg.handStop <> " (" <> name <> ")")
    pure [if r.routeCode == route.routeCode then (route', [mkTripRow merchantOperatingCity now route.routeCode row.tripId row.day (tripDeparture route' row.tripId) row.riders | row <- rows]) else x | x@(r, _) <- plan]
  _ -> pure plan

-- | The stop among the stops where it adds the least straight-line distance, after an office the stops start at and before
-- one they end at.
insertCheapest :: PlannedStop -> [PlannedStop] -> [PlannedStop]
insertCheapest new sts = take place sts <> [new] <> drop place sts
  where
    n = length sts
    firstAt = if maybe False (.isOffice) (listToMaybe sts) then 1 else 0
    lastAt = if maybe False (.isOffice) (lastMay sts) then n - 1 else n
    apart (a :: PlannedStop) (b :: PlannedStop) = distanceBetweenInMeters (Maps.LatLong a.lat a.lon) (Maps.LatLong b.lat b.lon)
    cost i =
      let before = listToMaybe (drop (i - 1) (take i sts))
          after = listToMaybe (drop i sts)
       in maybe 0 (apart new) before + maybe 0 (apart new) after - fromMaybe 0 (apart <$> before <*> after)
    place = fromMaybe n (listToMaybe (sortOn cost [firstAt .. lastAt]))

-- | The plan with one rider placed by hand (placeByHand), the stop ops made put on the route first (withHandStop); Nothing
-- when they do not ride that way or the route has no such stop or trip.
placeByHandOn :: RP.PlannerConfig -> SShuttleConfig.Vehicles -> DMOC.MerchantOperatingCity -> UTCTime -> Map.Map Text Rider -> Plan -> (Text, Bool, HandLeg) -> Environment.Flow (Maybe Plan)
placeByHandOn planner vehicles merchantOperatingCity now riders plan x@(_, _, leg) = do
  withStop <- withHandStop planner merchantOperatingCity plan leg
  pure (placeByHand vehicles (mkTripRow merchantOperatingCity now) riders withStop x)

-- | The plan with the riders ops placed by hand on their route and stop, each way they ride.
withHandPlacedFor :: DMOC.MerchantOperatingCity -> [(Text, Bool, HandLeg)] -> Plan -> Environment.Flow Plan
withHandPlacedFor _ [] plan = pure plan
withHandPlacedFor merchantOperatingCity placed plan = do
  riders <- Riders.plannerRiders <$> Riders.corporateRiders merchantOperatingCity
  vehicles <- SShuttleConfig.getVehicles merchantOperatingCity.id
  planner <- getPlannerConfig merchantOperatingCity
  now <- getCurrentTime
  let byId = Map.fromList [(r.riderId, r) | r <- riders]
  foldM (\p x -> fromMaybe p <$> placeByHandOn planner vehicles merchantOperatingCity now byId p x) plan placed

-- | One rider on the route's trip that way nearest the time they asked for, at the stop, on every day they ride; off the
-- other trips that way. Nothing when the rider does not ride that way, or the route has no such stop (a stop ops made is put
-- on it first, withHandStop) or trip. The route keeps its vehicle (ops may have set it in GIMS) while it seats them, else it
-- gets the smallest larger one still free in each of its slots; with none free it keeps its own, over its seats: ops decide
-- (routeWarnings tells them before it is saved).
placeByHand :: SShuttleConfig.Vehicles -> (Text -> Text -> Text -> Int -> Int -> DPlanTrip.PlanTrip) -> Map.Map Text Rider -> Plan -> (Text, Bool, HandLeg) -> Maybe Plan
placeByHand vehicles mkRow riders plan (rider, toOffice, leg) = do
  r <- Map.lookup rider riders
  wanted <- if toOffice then r.toOffice else r.fromOffice
  (route, _) <- find ((== leg.handRoute) . (.routeCode) . fst) plan
  guard (any (\st -> not st.isOffice && st.stopCode == leg.handStop) route.stops)
  tid <- nearestTrip dir wanted route
  -- only the days they ride count
  let aboard = maximum (0 : [length (filter (/= rider) ids) | ((t, d), ids) <- Map.toList route.tripRiders, t == tid, d `elem` r.riderDays])
  let tier = fromMaybe route.vehicleServiceTier (vehicleWith route (aboard + 1))
  pure (map (move tier tid r.riderDays) plan)
  where
    dir = if toOffice then "TO_OFFICE" else "FROM_OFFICE"
    vehicleWith route load
      | load <= SShuttleConfig.vehicleSeats vehicles route.vehicleServiceTier = Just route.vehicleServiceTier
      | otherwise = Just . (.serviceTier) <$> find (\v -> v.seats >= load && maybe True (freeFor route v.serviceTier) v.count) vehicles
    freeFor :: PlannedRoute -> DVST.ServiceTierType -> Int -> Bool
    freeFor route tier count =
      let slots = Map.elems route.tripSlots
          -- a trip nobody rides does not run
          inUse = [s | (x, _) <- plan, x.routeCode /= route.routeCode, x.vehicleServiceTier == Just tier, (t, s) <- Map.toList x.tripSlots, t `elem` map fst (Map.keys x.tripRiders)]
       in all (\s -> length (filter (== s) (slots <> inUse)) <= count) slots
    move tier tid days (x, rows) =
      let inDir t = (snd <$> Map.lookup t x.tripSlots) == Just dir
          isTarget = x.routeCode == leg.handRoute
          rode = or [rider `elem` ids | ((t, _), ids) <- Map.toList x.tripRiders, inDir t]
          off = Map.mapWithKey (\(t, _) ids -> if inDir t then filter (/= rider) ids else ids) x.tripRiders
          trips = Map.filter (not . null) (if isTarget then foldr (\d -> Map.insertWith (\new old -> nubOrd (old <> new)) (tid, d) [rider]) off days else off)
          atStop st
            | st.isOffice = st
            | isTarget && st.stopCode == leg.handStop = st {stopRiders = nubOrd (rider : st.stopRiders)}
            | otherwise = st {stopRiders = filter (/= rider) st.stopRiders}
          moved = routeThrough x (map atStop x.stops) x.shape x.distanceMeters trips
          x' = if isTarget then moved {vehicleServiceTier = tier, tripRiders = trips} else moved
       in if rode || isTarget then (x', recount mkRow x' rows) else (x, rows)

-- | The route's trip that way whose slot is nearest the minutes, the emptiest of those.
nearestTrip :: Text -> Int -> PlannedRoute -> Maybe Text
nearestTrip dir minutes route = fst <$> listToMaybe (sortOn snd [(t, (abs (s - minutes), load t)) | (t, (slot, d)) <- Map.toList route.tripSlots, d == dir, Just s <- [parseHHMM slot]])
  where
    load t = maximum (0 : [length ids | ((x, _), ids) <- Map.toList route.tripRiders, x == t])

-- | The route's timetable rows for its trips' riders as they are now: one per trip and day with riders.
recount :: (Text -> Text -> Text -> Int -> Int -> DPlanTrip.PlanTrip) -> PlannedRoute -> [DPlanTrip.PlanTrip] -> [DPlanTrip.PlanTrip]
recount mkRow route rows =
  [ maybe (mkRow route.routeCode tid day (tripDeparture route tid) (length ids)) (\row -> row {DPlanTrip.riders = length ids}) (find (\row -> row.tripId == tid && row.day == day) rows)
    | ((tid, day), ids) <- Map.toList route.tripRiders
  ]

-- | Ops' decisions on riders' requests, saved together: routes picked by hand (each the rider's place one way), requests
-- rejected (the rider sees the note), rejections taken back, trips edited by ops (times, days, vehicle), and leaves. And
-- what ops change of the routes: stops and vehicles edited, riders put on a stop, routes made or planned again. That goes on
-- the base at once (saveRoutes), so the routes, the rides and the GTFS feed all have it, and nothing else is planned again.
-- When it breaks a limit (routeWarnings) nothing is saved, and the answer says what, until ops allow it.
saveRequestDecisions :: Id.ShortId DMerchant.Merchant -> Context.City -> ShuttleAPI.ShuttleRequestDecisionsReq -> Environment.Flow APISuccess
saveRequestDecisions merchantShortId opCity req = do
  merchantOperatingCity <- findCity merchantShortId opCity
  let cityId = merchantOperatingCity.id
      rejected = Set.fromList (map (.personId) req.rejections)
      contradictory = nubOrd [p | p <- req.reconsiders <> map (.personId) req.assignments, Set.member p rejected]
  unless (null contradictory) $ throwError (InvalidRequest ("Rejected and also put on a route or reconsidered: " <> T.intercalate ", " (map (.getId) contradictory)))
  forM_ req.rejections $ \r -> when (T.null (T.strip r.note)) $ throwError (InvalidRequest "Say why each request is rejected: the rider sees it")
  timeDiff <- SShuttleConfig.cityTimeDiff cityId
  now <- getCurrentTime
  let today = TripRules.localDay timeDiff now
  forM_ req.leaves $ \l -> do
    when (l.toDate < l.fromDate) $ throwError (InvalidRequest "A leave cannot end before it starts")
    when (l.toDate < today) $ throwError (InvalidRequest "A leave cannot end in the past")
  let -- the rider's trip in force, in this city
      inForce pid = do
        r <- Riders.riderOf pid >>= fromMaybeM (InvalidRequest ("No approved recurring trip for " <> pid.getId))
        unless (r.trip.trip.merchantOperatingCityId == cityId) $ throwError (InvalidRequest (pid.getId <> " rides in another city"))
        pure r
      -- the rider's request waiting for ops, or rejected, or their trip that ops ended
      openRequest pid = do
        t <- (\versions -> Store.endedByOps versions <|> Store.riderRequest versions) <$> Store.riderTrips pid >>= fromMaybeM (InvalidRequest ("No open request of " <> pid.getId))
        unless (t.trip.merchantOperatingCityId == cityId) $ throwError (InvalidRequest (pid.getId <> " rides in another city"))
        pure t
      -- what a rejection ends: the rider's open request, else (an approved rider in the list) their trip in force, which
      -- takes them off the programme
      rejectionTarget pid = do
        versions <- Store.riderTrips pid
        t <-
          (Left <$> mfilter (not . Store.withdrawn . (.trip)) (Store.riderRequest versions)) <|> (Right <$> find ((== DRT.APPROVED) . (.trip.status)) versions)
            & fromMaybeM (InvalidRequest ("No request or approved trip of " <> pid.getId))
        unless ((either (.trip) (.trip) t).merchantOperatingCityId == cityId) $ throwError (InvalidRequest (pid.getId <> " rides in another city"))
        pure t
  -- every decision's target is resolved before anything is written, so one bad id saves nothing
  changes <- forM req.preferences $ \p -> (p.personId,) <$> preferenceChange p
  changeTargets <- forM changes $ \(pid, change) -> (pid,change,) <$> inForce pid
  let edits = fromMaybe [] req.edits
      routePlans = fromMaybe [] req.routes
      changing = not (null req.assignments && null edits && null routePlans)
  let onRoutes = nubOrd (map (.personId) req.assignments <> concat [st.riders | p <- routePlans, st <- p.stops])
  -- a change waiting for ops is what its rider is put on a route by; it is approved below, once nothing stops the save
  waiting <- fmap catMaybes . forM onRoutes $ \pid -> do
    trips <- Store.riderTrips pid
    pure $ Riders.riderOfTrip =<< find (Store.awaitsOps . (.trip)) trips
  forM_ waiting $ \r -> unless (r.trip.trip.merchantOperatingCityId == cityId) $ throwError (InvalidRequest (r.personId.getId <> " rides in another city"))
  let isWaiting pid = pid `elem` map (.personId) waiting
  assigned <- (waiting <>) <$> everyInParallel inForce (filter (not . isWaiting) onRoutes)
  legs <- handLegsOf merchantOperatingCity (Map.fromList [(r.personId, r) | r <- assigned]) req.assignments
  rejections <- forM req.rejections $ \r -> (r,) <$> rejectionTarget r.personId
  reconsiders <- forM req.reconsiders openRequest
  leaves <- forM req.leaves $ \l -> (l,) <$> inForce l.personId
  -- the base before the routes made from it, so one saved in between is noticed (saveRoutes)
  readAt <- if changing then fmap (.savedAt) <$> loadBase merchantOperatingCity else pure Nothing
  -- the first routes ops planned from nothing are the base as they are: the city is not planned for them
  let firstRoutes = isNothing readAt && not (null routePlans) && null edits && null legs
  current <- if changing && not firstRoutes then planCity merchantOperatingCity False else pure []
  riders <- if changing then (waiting <>) . filter (not . isWaiting . (.personId)) <$> Riders.corporateRiders merchantOperatingCity else pure []
  after <- if changing then changedRoutes merchantOperatingCity riders current edits routePlans legs else pure []
  let placed = Set.fromList ([(way, rider) | (rider, way, _) <- legs] <> [(p.session == DShuttleTrip.MORNING, rider.getId) | p <- routePlans, st <- p.stops, rider <- st.riders])
  when changing $ do
    vehicles <- SShuttleConfig.getVehicles merchantOperatingCity.id
    let full = overSeats vehicles current after
    unless (null full) $ throwError (InvalidRequest (T.intercalate "\n" ("Too many riders for the vehicle: move some to another route" : full)))
  when (changing && req.allowed /= Just True) $ do
    warnings <- routeWarnings merchantOperatingCity riders placed (Set.fromList [T.strip e.routeCode | e <- edits, isJust e.vehicle]) current after
    unless (null warnings) $ throwError (InvalidRequest (T.intercalate "\n" (checkFirstMessage : warnings)))
  toSave <- if changing then withMovedStopsRecoded merchantOperatingCity edits current after else pure []
  forM_ changeTargets $ \(pid, change, r) -> do
    change r
    resetOpenTrips pid
  let tellReviewed pid approved t = do
        let asked = Store.legIn DRTL.TO_HUB t <|> listToMaybe t.legs
        withTryCatch "shuttleRequest:notify" (QPerson.findById pid >>= mapM_ (\person -> Notify.notifyShuttleStopReviewed person approved (asked >>= (.leg.stopCode)) (asked >>= (.leg.stopName)))) >>= \case
          Right () -> pure ()
          Left err -> logError ("Corporate shuttle: could not tell " <> pid.getId <> " about their request: " <> show err)
  forM_ waiting $ \r -> do
    void (Store.approve r.trip Nothing)
    resetOpenTrips r.personId
    tellReviewed r.personId True r.trip
  forM_ rejections $ \(r, target) -> do
    let note = T.strip r.note
    t <- case target of
      Left request -> Store.reject request note $> request
      Right approved -> do
        Store.endByOps approved note
        resetOpenTrips r.personId
        pure approved
    tellReviewed r.personId False t
  forM_ reconsiders $ \t -> do
    -- a trip ops ended was on a route: it starts again with no stop
    when (t.trip.status == DRT.ENDED) $ do
      Store.clearOpsPlacements t
      forM_ t.legs $ \l -> Store.setBasePlacement l Nothing
    when (t.trip.status `elem` [DRT.REJECTED, DRT.ENDED]) $ Store.reconsider t
  forM_ (map fst leaves) $ \l -> do
    -- read again: a change approved above is the trip in force now
    r <- inForce l.personId
    Store.pause r.trip l.fromDate (Just l.toDate)
    person <- QPerson.findById l.personId >>= fromMaybeM (PersonNotFound l.personId.getId)
    (cancelled, kept) <- cancelTripsInPause person (max today l.fromDate) (Just l.toDate)
    logInfo ("Corporate shuttle: " <> l.personId.getId <> " on leave " <> show l.fromDate <> " to " <> show l.toDate <> " (" <> l.reason <> "): " <> show cancelled <> " trips cancelled, " <> show kept <> " kept")
  when changing $ do
    saveRoutes merchantOperatingCity readAt legs placed current toSave
    askMovedWalks merchantOperatingCity current (map fst toSave)
  logInfo $
    "Corporate shuttle: decisions saved: " <> show (length legs) <> " riders put on a stop, " <> show (length edits) <> " routes edited, " <> show (length routePlans) <> " routes planned, " <> show (length req.rejections) <> " rejected, " <> show (length req.reconsiders) <> " reconsidered, "
      <> show (length changes)
      <> " trips changed, "
      <> show (length req.leaves)
      <> " leaves"
  pure Success

-- | What ops change of a rider's trip in force: only the fields given (a time changes the leg that way, when they ride it).
preferenceChange :: ShuttleAPI.ShuttlePreferenceEdit -> Environment.Flow (Riders.ShuttleRider -> Environment.Flow ())
preferenceChange p = do
  pickup <- forM p.pickupTime (timeOf "pickup")
  dropOff <- forM p.dropTime (timeOf "drop")
  days <- forM p.daysOfWeek $ \ds -> do
    parsed <- forM ds $ \d -> find ((== T.toLower (T.strip d)) . T.toLower . show) allDays & fromMaybeM (InvalidRequest ("Unknown day " <> d))
    when (null parsed) $ throwError (InvalidRequest "A rider rides on at least one day")
    pure (nubOrdOn fromEnum parsed)
  pure $ \r -> do
    when (p.clearVehicle == Just True || isJust p.vehicle) $ Store.setVehiclePreference r.trip (if p.clearVehicle == Just True then Nothing else p.vehicle)
    forM_ days $ Store.setDays r.trip
    forM_ ((,) <$> pickup <*> Riders.legOn DShuttleTrip.MORNING r) $ \(t, l) -> Store.setLegTime l t
    forM_ ((,) <$> dropOff <*> Riders.legOn DShuttleTrip.EVENING r) $ \(t, l) -> Store.setLegTime l t
  where
    allDays = map toEnum [1 .. 7] :: [DayOfWeek]
    timeOf what t = case parseHHMM (T.strip t) of
      Just m | m < 1440 -> pure (TimeOfDay (m `div` 60) (m `mod` 60) 0)
      _ -> throwError (InvalidRequest ("The " <> what <> " time " <> t <> " is not HH:MM"))

-- | Each route picked by hand as the rider's place one way. A stop ops make themselves gets its code from where it is
-- (spotCode) and its name from its road when ops give none. Whether the route has the stop is seen when they are put on it
-- (changedRoutes).
handLegsOf :: DMOC.MerchantOperatingCity -> Map.Map (Id.Id DPerson.Person) Riders.ShuttleRider -> [ShuttleAPI.ShuttleRouteAssignment] -> Environment.Flow [(Text, Bool, HandLeg)]
handLegsOf _ _ [] = pure []
handLegsOf merchantOperatingCity riders assignments = do
  companies <- Riders.corporateCompanies merchantOperatingCity.id
  names <- Riders.employeeNames (map (.personId) assignments)
  forM assignments $ \a -> do
    r <- Map.lookup a.personId riders & fromMaybeM (InvalidRequest ("No approved recurring trip for " <> a.personId.getId))
    let code = T.strip a.routeCode
        bad :: Text -> Environment.Flow b
        bad why = throwError (InvalidRequest ("Cannot put " <> Map.findWithDefault a.personId.getId a.personId names <> " on " <> code <> ": " <> why))
    unless (Riders.ridesWay a.session r) $ bad "their trip has no leg that way"
    leg <- case (mfilter (not . T.null) (T.strip <$> a.stopCode), a.newStop) of
      (Just stop, Nothing) -> pure (HandLeg code stop Nothing)
      (Nothing, Just s) -> do
        unless (abs s.lat <= 90 && abs s.lon <= 180) $ bad "the new stop is not on the map"
        company <- find ((== r.companyId) . (.id)) companies & fromMaybeM (InvalidRequest (a.personId.getId <> " rides for a company this city does not have"))
        name <- maybe (placeLabel Nothing merchantOperatingCity (Maps.LatLong s.lat s.lon)) pure (mfilter (not . T.null) (T.strip <$> s.name))
        pure (HandLeg code (spotCode (orgCode company.name) s.lat s.lon) (Just (name, s.lat, s.lon)))
      _ -> bad "name one of its stops, or place a new one"
    pure (a.personId.getId, a.session == DShuttleTrip.MORNING, leg)

-- | The routes with ops' changes on them, nothing else planned again: the stops and vehicles edited, then the routes made or
-- planned again, then the riders put on a stop, each off the one they had that way. A route whose riders
-- change drops its stops nobody uses (one with no riders left keeps them: it does not run). A vehicle ops choose stands.
changedRoutes :: DMOC.MerchantOperatingCity -> [Riders.ShuttleRider] -> Plan -> [ShuttleAPI.ShuttleRouteEdit] -> [ShuttleAPI.ShuttleRoutePlan] -> [(Text, Bool, HandLeg)] -> Environment.Flow Plan
changedRoutes merchantOperatingCity riders current edits routePlans legs = do
  planner <- getPlannerConfig merchantOperatingCity
  vehicles <- SShuttleConfig.getVehicles merchantOperatingCity.id
  companies <- Riders.corporateCompanies merchantOperatingCity.id
  now <- getCurrentTime
  let byId = Map.fromList [(x.riderId, x) | x <- Riders.plannerRiders riders]
      companyOfRider rider = Map.lookup rider companyOf >>= \cid -> find ((== cid) . (.id)) companies
      companyOf = Map.fromList [(Riders.riderKey r, r.companyId) | r <- riders]
      vehicleChosen = Map.fromList [(T.strip e.routeCode, tier) | e <- edits, Just tier <- [e.vehicle]]
      refuse :: Text -> Text -> Text -> Environment.Flow b
      refuse rider code why = do
        names <- Riders.employeeNames [Id.Id rider]
        throwError (InvalidRequest ("Cannot put " <> Map.findWithDefault rider (Id.Id rider) names <> " on " <> code <> ": " <> why))
      -- a rider of another company on a route: it stops at their office too
      put plan x@(rider, _, leg) = do
        when (isNothing (find ((== leg.handRoute) . (.routeCode) . fst) plan)) $ refuse rider leg.handRoute "there is no such route"
        placed' <-
          placeByHandOn planner vehicles merchantOperatingCity now byId plan x
            >>= maybe (refuse rider leg.handRoute ("the route has no trip that way stopping at " <> leg.handStop <> " on their days")) pure
        forM placed' $ \(route, rows) ->
          if route.routeCode /= leg.handRoute
            then pure (route, rows)
            else do
              offices <- officesFor merchantOperatingCity placed' companyOfRider Nothing [rider | Just c <- [companyOfRider rider], not (hasOfficeOf route c)]
              pure (route {stops = throughOffices (route.routeKind == "TO_OFFICE") (filter (not . (.isOffice)) route.stops) (filter (.isOffice) route.stops <> offices)}, rows)
  ownClusterOnly merchantOperatingCity companyOfRider $
    [(rider, p.routeCode, p.passOrganizationId.getId) | p <- routePlans, st <- p.stops, rider <- map (.getId) st.riders]
      <> [(rider, leg.handRoute, company) | (rider, _, leg) <- legs, company <- take 1 ([p.passOrganizationId.getId | p <- routePlans, p.routeCode == leg.handRoute] <> [route.passOrganizationId.getId | (route, _) <- current, route.routeCode == leg.handRoute])]
  edited <- withRouteEdits merchantOperatingCity edits current
  planned <- foldM (withRoutePlan merchantOperatingCity planner companies companyOfRider byId) edited routePlans
  placed <- foldM put planned legs
  trimmed <- forM placed $ \(route, rows) -> do
    let -- an office stays while the route's company or a rider on it has it (a route keeps one at least)
        ofCompanies = maybeToList (find ((== route.passOrganizationId) . (.id)) companies) <> mapMaybe companyOfRider (concatMap (.stopRiders) route.stops)
        needed st = length (filter (.isOffice) route.stops) == 1 || any (isOfficeOf st) ofCompanies
        used = filter (\st -> if st.isOffice then needed st else not (null st.stopRiders)) route.stops
        was = fst <$> find ((== route.routeCode) . (.routeCode) . fst) current
        sameRiders = (ridersAt <$> was) == Just (ridersAt route)
        sameOffices = maybe True ((== officeCodes route) . officeCodes) was
    if sameRiders || (length used == length route.stops && sameOffices) || all (.isOffice) used
      then pure (route, rows)
      else do
        (timed, shape, meters) <- retimeAt (routeSlot route) planner merchantOperatingCity used
        let route' = routeThrough route timed shape meters route.tripRiders
        pure (route', [mkTripRow merchantOperatingCity now route.routeCode row.tripId row.day (tripDeparture route' row.tripId) row.riders | row <- rows])
  pure [(maybe route (\tier -> route {vehicleServiceTier = Just tier}) (Map.lookup route.routeCode vehicleChosen), rows) | (route, rows) <- trimmed]
  where
    ridersAt :: PlannedRoute -> [(Text, [Text])]
    ridersAt route = [(st.stopCode, sort st.stopRiders) | st <- route.stops, not (null st.stopRiders)]
    officeCodes :: PlannedRoute -> [Text]
    officeCodes route = [st.stopCode | st <- route.stops, st.isOffice]

-- | The routes as they are saved, each stop ops moved under the code and the name of where it is now (the name ops gave it,
-- when they did): a code is a place (spotCode), so whoever has the stop (the riders' legs, their open trips, the app)
-- follows it there. before: the routes ops changed. A moved stop gets one code on every route that stops there.
withMovedStopsRecoded :: DMOC.MerchantOperatingCity -> [ShuttleAPI.ShuttleRouteEdit] -> Plan -> Plan -> Environment.Flow Plan
withMovedStopsRecoded merchantOperatingCity edits before after = do
  companies <- Riders.corporateCompanies merchantOperatingCity.id
  let org :: PlannedRoute -> Text
      org route = maybe "OPS" (orgCode . (.name)) (find ((== route.passOrganizationId) . (.id)) companies)
      placesBefore = Map.fromList [(st.stopCode, spotOf st) | (route, _) <- before, st <- route.stops, not st.isOffice]
      isMoved :: PlannedStop -> Bool
      isMoved st = not st.isOffice && maybe False (/= spotOf st) (Map.lookup st.stopCode placesBefore)
      movedStops = Map.fromList [((st.stopCode, spotOf st), (org route, st)) | (route, _) <- after, st <- route.stops, isMoved st]
      namedByOps = Set.fromList [T.strip st.stopCode | e <- edits, st <- e.stops, isJust (mfilter (not . T.null) (T.strip <$> st.name))]
      labelOf :: (Text, PlannedStop) -> Environment.Flow (Text, Text)
      labelOf (company, st) = do
        name <- if Set.member st.stopCode namedByOps then pure st.name else placeLabel Nothing merchantOperatingCity (stopPlace st)
        pure (spotCode company st.lat st.lon, name)
  labels <- mapM labelOf movedStops
  forM after $ \(route, rows) ->
    if not (any isMoved route.stops)
      then pure (route, rows)
      else do
        let stops' = map (recoded labels) route.stops
            codes = [st.stopCode | st <- stops', not st.isOffice]
        when (length (nubOrd codes) /= length codes) $ throwError (InvalidRequest ("Route " <> route.routeCode <> ": two of its stops are at the same place"))
        pure (routeThrough route stops' route.shape route.distanceMeters route.tripRiders, rows)
  where
    spotOf :: PlannedStop -> (Integer, Integer)
    spotOf st = (round (st.lat * 1e5), round (st.lon * 1e5))
    recoded :: Map.Map (Text, (Integer, Integer)) (Text, Text) -> PlannedStop -> PlannedStop
    recoded labels st = case mfilter (const (not st.isOffice)) (Map.lookup (st.stopCode, spotOf st) labels) of
      Just (code, label) -> PlannedStop {stopCode = code, name = label, lat = st.lat, lon = st.lon, minutesFromStart = st.minutesFromStart, isOffice = st.isOffice, stopRiders = st.stopRiders}
      Nothing -> st

-- | The plan with this route in the place of the one of its code (or added; taken out when it has no stops), its riders off
-- every other route that way.
withRoutePlan :: DMOC.MerchantOperatingCity -> RP.PlannerConfig -> [DPassOrganization.PassOrganization] -> (Text -> Maybe DPassOrganization.PassOrganization) -> Map.Map Text Rider -> Plan -> ShuttleAPI.ShuttleRoutePlan -> Environment.Flow Plan
withRoutePlan merchantOperatingCity planner companies companyOf byId plan new
  | null new.stops = pure others
  | otherwise = do
    company <- find ((== new.passOrganizationId) . (.id)) companies & fromMaybeM (InvalidRequest ("Route " <> new.routeCode <> " is for a company this city does not have"))
    slot <- parseHHMM new.slot & fromMaybeM (InvalidRequest ("Route " <> new.routeCode <> ": its time must be HH:MM"))
    now <- getCurrentTime
    offices <- officesFor merchantOperatingCity plan companyOf (Just company) boarding
    (timed, shape, meters) <- retimeAt (Just (toOffice, slot)) planner merchantOperatingCity (throughOffices toOffice pickups offices)
    let leaves = if toOffice then max 0 (slot - fromMaybe 0 (lastMay (map (.minutesFromStart) timed))) else slot
        tid = tripIdOf new.routeCode leaves
        route =
          PlannedRoute
            { routeCode = new.routeCode,
              routeKind = dir,
              passOrganizationId = company.id,
              name = routeName timed,
              stops = timed,
              shape,
              distanceMeters = meters,
              tripSlots = Map.singleton tid (minutesToHHMM slot, dir),
              tripRiders = Map.fromListWith (flip (<>)) [((tid, day), [rider]) | rider <- boarding, Just x <- [Map.lookup rider byId], day <- x.riderDays],
              vehicleServiceTier = Just new.vehicle
            }
    pure ([if x.routeKind == dir then (off x, rows) else (x, rows) | (x, rows) <- others] <> [(route, recount (mkTripRow merchantOperatingCity now) route [])])
  where
    toOffice = new.session == DShuttleTrip.MORNING
    dir = sessionDirection new.session
    others = filter ((/= new.routeCode) . (.routeCode) . fst) plan
    -- a stop ops made has no code yet: it gets the one of its place
    codeOf st = if T.null (T.strip st.stopCode) then spotCode (maybe "OPS" (orgCode . (.name)) (find ((== new.passOrganizationId) . (.id)) companies)) st.lat st.lon else st.stopCode
    pickups = [PlannedStop {stopCode = codeOf st, name = st.name, lat = st.lat, lon = st.lon, minutesFromStart = 0, isOffice = False, stopRiders = map (.getId) st.riders} | st <- new.stops]
    boarding = nubOrd (concatMap (.stopRiders) pickups)
    off :: PlannedRoute -> PlannedRoute
    off x = x {stops = [st {stopRiders = filter (`notElem` boarding) st.stopRiders} | st <- x.stops], tripRiders = Map.filter (not . null) (Map.map (filter (`notElem` boarding)) x.tripRiders)}

-- | The company's office stop on its routes, else one on the road at its office.
officeStopOf :: DMOC.MerchantOperatingCity -> Plan -> DPassOrganization.PassOrganization -> Environment.Flow PlannedStop
officeStopOf merchantOperatingCity plan company = case [st | (x, _) <- plan, st <- x.stops, isOfficeOf st company] <> [st | (x, _) <- plan, x.passOrganizationId == company.id, [st] <- [filter (.isOffice) x.stops]] of
  st : _ -> pure (st {minutesFromStart = 0, stopRiders = []})
  [] -> do
    office <- Maps.LatLong <$> company.officeLat <*> company.officeLon & fromMaybeM (InvalidRequest (company.name <> " has no office location set"))
    spot <- fromMaybe office <$> nearestRoad merchantOperatingCity office
    pure PlannedStop {stopCode = spotCode (orgCode company.name) spot.lat spot.lon, name = officeLabel company, lat = spot.lat, lon = spot.lon, minutesFromStart = 0, isOffice = True, stopRiders = []}

-- | What of a route a change changes: its stops, who is at each, its trips and who is on them, its vehicle.
routeState :: PlannedRoute -> ([(Text, Int, Int)], [[Text]], Map.Map Text (Text, Text), Map.Map (Text, Text) [Text], Maybe DVST.ServiceTierType)
routeState route = (lineSpots route.stops, map (sort . (.stopRiders)) route.stops, route.tripSlots, Map.map sort route.tripRiders, route.vehicleServiceTier)

-- | The most riders any trip of the route has on a day.
fullestTrip :: PlannedRoute -> Int
fullestTrip route = maximum (0 : map length (Map.elems route.tripRiders))

-- | The routes ops' changes put more riders on than their vehicle seats, a line each: never saved. One that was too full
-- before may still be changed, as long as it does not get worse.
overSeats :: SShuttleConfig.Vehicles -> Plan -> Plan -> [Text]
overSeats vehicles before after =
  [ route.routeCode <> ": " <> counted (fullestTrip route) "rider" <> ", but " <> show (routeTier vehicles route) <> " has " <> counted (seatsOn route) "seat"
    | (route, _) <- after,
      over route > maximum (0 : [over old | (old, _) <- before, old.routeCode == route.routeCode])
  ]
  where
    seatsOn route = SShuttleConfig.vehicleSeats vehicles (Just (routeTier vehicles route))
    over route = fullestTrip route - seatsOn route

-- | What saving ops' changes says, before what they break (the control centre matches on it, shows the lines after it and
-- asks to proceed).
checkFirstMessage :: Text
checkFirstMessage = "Check these before saving"

-- | What ops' changes break of the city's settings, a line each: only what the changes make so or make worse. placed: the
-- riders ops put somewhere (to the office, rider); chosen: the routes ops chose the vehicle of.
routeWarnings :: DMOC.MerchantOperatingCity -> [Riders.ShuttleRider] -> Set.Set (Bool, Text) -> Set.Set Text -> Plan -> Plan -> Environment.Flow [Text]
routeWarnings merchantOperatingCity riders placed chosen before after = do
  officeOf <- riderOffices merchantOperatingCity.id
  planner <- getPlannerConfig merchantOperatingCity
  vehicles <- SShuttleConfig.getVehicles merchantOperatingCity.id
  let beforeBy = Map.fromList [(route.routeCode, route) | (route, _) <- before]
      touched = [(old, route) | (route, _) <- after, let old = Map.lookup route.routeCode beforeBy, maybe True ((/= routeState route) . routeState) old]
      seated plan = Set.fromList [(way, p.rider) | (way, p) <- placesBothWays plan]
      lost = Set.toList (Set.difference (seated before) (seated after))
      byKey = Map.fromList [(Riders.riderKey r, r) | r <- riders]
      loadOf, fullest :: PlannedRoute -> Int
      loadOf route = maximum (0 : map length (Map.elems route.tripRiders))
      fullest route = maybe 0 loadOf (Map.lookup route.routeCode beforeBy)
      seatsOf tier = SShuttleConfig.vehicleSeats vehicles (Just tier)
      fewest tier = maybe 1 (.minRiders) (find ((== tier) . (.serviceTier)) vehicles)
      limitText = show (round (planner.rules.extraRideShare * 100) :: Int) <> "%"
      longest = round (planner.maxRideSecs / 60) :: Int
      -- the trips that run at each time with a vehicle
      running :: Plan -> DVST.ServiceTierType -> Map.Map (Text, Text) Int
      running plan tier = Map.fromListWith (+) [(slot, 1) | (route, _) <- plan, routeTier vehicles route == tier, (tid, slot) <- Map.toList route.tripSlots, tid `elem` map fst (Map.keys route.tripRiders)]
      onVehicle (old, route) =
        let tier = routeTier vehicles route
            load = loadOf route
            line what = route.routeCode <> ": " <> what
            changedFrom = [oldTier | Just o <- [old], let oldTier = routeTier vehicles o, oldTier /= tier, Set.notMember route.routeCode chosen]
         in [line ("the vehicle changes from " <> show oldTier <> " to " <> show tier <> " to seat " <> counted load "rider") | oldTier <- changedFrom]
              <> [line (counted load "rider" <> ", but " <> show tier <> " has " <> counted (seatsOf tier) "seat") | load > seatsOf tier]
              <> [line ("only " <> counted load "rider" <> ", and " <> show tier <> " runs with at least " <> show (fewest tier)) | load > 0, load < fewest tier, isNothing old || load < fullest route]
              <> [line "nobody is left on it, so it does not run" | load == 0, fullest route > 0]
              <> [line ("takes " <> show (routeMinutes route) <> " min, over the limit of " <> show longest <> " min") | routeMinutes route > longest, maybe True ((< routeMinutes route) . routeMinutes) old]
      fleetShort =
        [ slot <> (if dir == "TO_OFFICE" then " to the office" else " from the office") <> ": " <> show n <> " " <> show v.serviceTier <> " needed, and the city has " <> show most <> ". Increase the number in Settings, or choose another vehicle"
          | v <- NE.toList vehicles,
            Just most <- [v.count],
            ((slot, dir), n) <- Map.toList (running after v.serviceTier),
            n > most,
            n > Map.findWithDefault 0 (slot, dir) (running before v.serviceTier)
        ]
      gone = [route.routeCode <> " is taken out" | (route, _) <- before, route.routeCode `notElem` map ((.routeCode) . fst) after]
      seats = [(way, p, route, st) | (way, p) <- placesBothWays after, Set.member (way, p.rider) placed, (route, _) <- after, Map.member p.plannedTrip route.tripSlots, st <- take 1 (filter ((== p.stop) . (.stopCode)) route.stops)]
      sessionOf way = if way then DShuttleTrip.MORNING else DShuttleTrip.EVENING
  names <- Riders.employeeNames (map Id.Id (nubOrd (map snd (Set.toList placed <> lost))))
  let nameOf rider = Map.findWithDefault rider (Id.Id rider) names
      wayText way = if way then "morning" else "evening" :: Text
  rides <- flip everyInParallel [(old, route) | (old, route) <- touched, maybe True ((/= lineSpots route.stops) . lineSpots . (.stops)) old] $ \(old, route) -> do
    over <- ridesOver officeOf planner merchantOperatingCity old route
    pure [route.routeCode <> ": the ride between " <> st.name <> " and the office is " <> show ride <> " min, more than " <> limitText <> " over driving straight (" <> show direct <> " min)" | (st, ride, direct) <- over]
  walks <- flip everyInParallel seats $ \(way, p, _, st) -> case Map.lookup p.rider byKey >>= Riders.homeOn (sessionOf way) of
    Nothing -> pure []
    Just home -> do
      walk <- walkDistances Nothing merchantOperatingCity [(home, stopPlace st)]
      pure [nameOf p.rider <> " (" <> wayText way <> ") walks " <> show (round metres :: Int) <> " m to " <> st.name <> ", over the limit of " <> show (round planner.walkMeters :: Int) <> " m" | metres <- walk, metres > planner.walkMeters]
  let times =
        [ nameOf p.rider <> " (" <> wayText way <> ") asked for " <> minutesToHHMM asked <> ", and " <> route.routeCode <> " is at " <> slot
          | (way, p, route, _) <- seats,
            Just asked <- [Map.lookup p.rider byKey >>= Riders.minutesOn (sessionOf way)],
            Just (slot, _) <- [Map.lookup p.plannedTrip route.tripSlots],
            Just tripAt <- [parseHHMM slot],
            abs (tripAt - asked) > 30
        ]
      unseated = [nameOf rider <> " (" <> wayText way <> ") will have no stop and goes back to Requests" | (way, rider) <- lost]
  pure (nubOrd (concatMap onVehicle touched <> fleetShort <> concat rides <> concat walks <> times <> gone <> unseated))

-- | The stops of a route whose riders ride longer between it and the office than the city allows over driving straight there
-- (as the planner holds its own routes to), with the ride and the straight drive in minutes. Both by the city's maps: the
-- share is the same however slow the roads are. A stop whose ride is no longer than it was (before) is left out. On a route
-- with more offices each ride is to its rider's own office (officeOf), else the route's first.
ridesOver :: TS.OfficeOf -> RP.PlannerConfig -> DMOC.MerchantOperatingCity -> Maybe PlannedRoute -> PlannedRoute -> Environment.Flow [(PlannedStop, Int, Int)]
ridesOver officeOf planner merchantOperatingCity before route = case filter (.isOffice) route.stops of
  [] -> pure []
  offices@(firstOffice : _) -> do
    rideNow <- ridesOf route
    rideWas <- maybe (pure (\_ _ -> Nothing)) ridesOf before
    let officeFor rider = fromMaybe firstOffice (officeOf rider >>= \(lat, lon) -> listToMaybe (sortOn (RP.metersBetween (Maps.LatLong lat lon) . stopPlace) offices))
    fmap catMaybes . flip everyInParallel [(st, office) | st <- route.stops, not st.isOffice, office <- nubOrdOn (.stopCode) (map officeFor st.stopRiders)] $ \(st, office) -> do
      let ride = fromMaybe 0 (rideNow office st)
      (offsets, _, _) <- driveThrough planner osrmDriving merchantOperatingCity (map stopPlace (if route.routeKind == "TO_OFFICE" then [st, office] else [office, st]))
      let wait = planner.stopSecs / 60
          direct = fromIntegral (fromMaybe 0 (lastMay offsets)) - wait
          -- the times are whole minutes: one more is not longer
          tooLong = fromIntegral ride - wait > direct * (1 + planner.rules.extraRideShare) + 1
      pure (if tooLong && maybe True (< ride) (rideWas office st) then Just (st, ride, round direct) else Nothing)
  where
    -- each stop's ride to or from an office of the route (its first, when it has not that one), driven by the city's maps
    ridesOf :: PlannedRoute -> Environment.Flow (PlannedStop -> PlannedStop -> Maybe Int)
    ridesOf r = do
      (offsets, _, _) <- driveThrough planner osrmDriving merchantOperatingCity (map stopPlace r.stops)
      let minutesAt = Map.fromList (zip (map (.stopCode) r.stops) offsets)
          firstAt = find (.isOffice) r.stops >>= \o -> Map.lookup o.stopCode minutesAt
      pure (\office st -> (\o m -> abs (o - m)) <$> (Map.lookup office.stopCode minutesAt <|> firstAt) <*> Map.lookup st.stopCode minutesAt)

-- | The routes as ops changed them become the base (the first one, when there is none yet): the routes changed with their new
-- trips, the others exactly as they were, and every rider's base route, trip and stop on their form's row. readAt: when the
-- base the changes were made on was saved; one saved since is not overwritten. placed: the riders ops put somewhere; someone
-- else whose change waits for a stop stays in the requests.
saveRoutes :: DMOC.MerchantOperatingCity -> Maybe UTCTime -> [(Text, Bool, HandLeg)] -> Set.Set (Bool, Text) -> Plan -> Plan -> Environment.Flow ()
saveRoutes merchantOperatingCity readAt legs placed before after = do
  let cityId = merchantOperatingCity.id
      byPlace plan = Map.fromList [((way, p.rider), p) | (way, p) <- placesBothWays plan]
      (had, has) = (byPlace before, byPlace after)
      moved = nubOrd [rider | key@(_, rider) <- Map.keys (Map.union has had), Map.lookup key has /= Map.lookup key had]
      beforeBy = Map.fromList [(route.routeCode, route) | (route, _) <- before]
  withBaseLock merchantOperatingCity $ do
    old :: Maybe BaseCopy <- Redis.safeGet (baseCopyKey cityId)
    unless (((.copyAt) <$> old) == readAt) $ throwError (InvalidRequest "The routes changed meanwhile: refresh, look at them again and save again")
    now <- getCurrentTime
    let tripsOf :: PlannedRoute -> [TS.ShuttleTripStops]
        tripsOf route = case (Map.lookup route.routeCode beforeBy, filter ((== route.routeCode) . (.routeCode)) (maybe [] (.copyTrips) old)) of
          (Just was, kept@(_ : _))
            | routeState was == routeState route -> map (namedAs route) kept
            | lineSpots was.stops == lineSpots route.stops && was.tripSlots == route.tripSlots -> [(namedAs route t) {TS.vehicleServiceTier = route.vehicleServiceTier} | t <- kept]
          _ -> tripStopsOf route
        -- the trip's stops by the names the route has for them (ops may have renamed one)
        namedAs :: PlannedRoute -> TS.ShuttleTripStops -> TS.ShuttleTripStops
        namedAs route t =
          let nameOf = Map.fromList [(st.stopCode, st.name) | st <- route.stops]
           in t {TS.calls = [c {TS.name = Map.findWithDefault c.name c.code nameOf} | c <- t.calls]}
        -- a rider on the base the routes do not show (off the programme now, say) is kept as they are
        unseen = [x | x@(way, p) <- maybe [] (.copyRiders) old, Map.notMember (way, p.rider) had, Map.notMember (way, p.rider) has]
        copy =
          BaseCopy
            { copyTrips = concatMap (tripsOf . fst) after,
              copyRiders = placesBothWays after <> unseen,
              copyLines = linesOf after,
              copyAt = now,
              copyNotInGims = maybe [] (.copyNotInGims) old,
              copyTiers = Just (tiersOf after)
            }
    forM_ legs $ \(rider, way, leg) -> setHandPlace (Id.Id rider) way (Just leg)
    -- a stop that moved (its old code is on no route now) moves on the legs of the riders who have it as their own too
    let stopsNow = Map.fromList [(st.stopCode, st) | (route, _) <- after, st <- route.stops]
        movedWith = [(rider, way, was.stop, st) | ((way, rider), p) <- Map.toList has, Just was <- [Map.lookup (way, rider) had], was.stop /= p.stop, Map.notMember was.stop stopsNow, Set.notMember (way, rider) placed, Just st <- [Map.lookup p.stop stopsNow]]
    allInParallel moveOwnStop movedWith
    riders <- Riders.corporateRiders merchantOperatingCity
    let waiting =
          Set.fromList
            [ (way, Riders.riderKey r)
              | isJust old,
                r <- riders,
                (session, way) <- [(DShuttleTrip.MORNING, True), (DShuttleTrip.EVENING, False)],
                Map.member (way, Riders.riderKey r) has,
                Set.notMember (way, Riders.riderKey r) placed,
                isNothing (Riders.basePlaceOn session r),
                isNothing (Riders.opsPlaceOn session r)
            ]
    saveBasePlaces (Just (Set.fromList moved)) waiting riders copy
    followBase riders copy
    Redis.setExp (baseCopyKey cityId) copy savedBaseTtl
  -- their open trips are placed again from the new routes
  allInParallel (resetOpenTrips . Id.Id) moved
  where
    moveOwnStop :: (Text, Bool, Text, PlannedStop) -> Environment.Flow ()
    moveOwnStop (rider, way, was, st) = do
      found <- Riders.riderOf (Id.Id rider)
      forM_ (found >>= Riders.legOn (if way then DShuttleTrip.MORNING else DShuttleTrip.EVENING)) $ \l ->
        forM_ (mfilter (const (l.leg.stopCode == Just was)) l.leg.stopSource) $ \source ->
          Store.setStop l (Just Store.StopInput {code = st.stopCode, name = st.name, lat = st.lat, lon = st.lon, source})

-- Ops' changes to a session's rides (control centre, Rides view) --------------------------------------------------------
-- Before the session's plan is confirmed its riders are on their base routes (SCHEDULED): ops can take riders off (absent,
-- a company's day off), cancel a trip for them, and move a rider to another base trip or stop for the day (kept beside the
-- session, as a rider's reschedule is, so FR and DR keep it). Once confirmed, the plan is changed in place: riders off and
-- on its trips (guests too), a trip's time or driver changed, a trip not run, a route's vehicle changed, no-shows marked; a trip whose time, driver or vehicle
-- changes after its run was sent gets a new run (the old one is dropped on the driver platform), handed to the driver ops
-- named. A rider's seat taken off a run already sent is cancelled here only (cancelling it there would cancel the run).

-- | A trip as ops name it: its route and trip id, or the route's trip at a slot (HH:MM).
data TripRef = TripRef {refRoute :: Text, refTrip :: Maybe Text, refSlot :: Maybe Text}

tripRefOf :: Text -> Maybe Text -> Maybe Text -> TripRef
tripRefOf code tid slot = TripRef {refRoute = T.strip code, refTrip = mfilter (not . T.null) (T.strip <$> tid), refSlot = mfilter (not . T.null) (T.strip <$> slot)}

describeRef :: TripRef -> Text
describeRef ref = ref.refRoute <> maybe "" (" " <>) (ref.refTrip <|> ref.refSlot)

replanSessionRides :: Id.ShortId DMerchant.Merchant -> Context.City -> ShuttleAPI.ShuttleRideChangesReq -> Environment.Flow ShuttleAPI.ShuttleRideChangesResp
replanSessionRides merchantShortId opCity req = do
  merchantOperatingCity <- findCity merchantShortId opCity
  let cityId = merchantOperatingCity.id
      date = req.serviceDate
      session = req.session
      onlyNoShows = null req.absent && null req.reschedules && null req.placements && null req.crew && null req.cancellations && null req.offDays && null newVehicles && null routes && null restores
      routes = fromMaybe [] req.routes
      restores = fromMaybe [] req.restores
      newVehicles = fromMaybe [] req.vehicles
  timeDiff <- SShuttleConfig.cityTimeDiff cityId
  now <- getCurrentTime
  when (date < TripRules.localDay timeDiff now && not onlyNoShows) $ throwError (InvalidRequest "A past session's rides cannot be changed, only its no-shows marked")
  reschedules <- forM req.reschedules $ \r -> (tripRefOf r.routeCode r.tripId r.slot,) <$> (parseHHMM (T.strip r.firstPickup) & fromMaybeM (InvalidRequest ("A trip's new start " <> r.firstPickup <> " is not HH:MM")))
  forM_ reschedules $ \(ref, m) -> when (TripRules.departureAt timeDiff date (m * 60) <= now) $ throwError (InvalidRequest ("Trip " <> describeRef ref <> " cannot start at " <> minutesToHHMM m <> ": that time has passed"))
  forM_ req.crew $ \c -> unless (validMobile c.driverMobileNumber && not (T.null (T.strip c.driverName))) $ throwError (InvalidRequest ("A trip's driver needs their name and a 10-digit mobile number: " <> describeRef (tripRefOf c.routeCode c.tripId c.slot)))
  forM_ req.placements $ \p -> when (isNothing p.personId && not (maybe False (not . T.null . T.strip) p.guestName && maybe False validMobile p.guestMobileNumber)) $ throwError (InvalidRequest "A guest needs a name and a 10-digit mobile number")
  vehicles <- SShuttleConfig.getVehicles cityId
  forM_ newVehicles $ \v -> vehicleOf vehicles v.vehicle
  off <- offDayRidersOf merchantOperatingCity req.offDays
  let named = Set.fromList (concat [map (.getId) st.riders | r <- routes, st <- r.stops] <> [pid.getId | p <- req.placements, Just pid <- [p.personId]])
      twice = [rider | (rider, n) <- Map.toList (Map.fromListWith (+) [(rider, 1 :: Int) | r <- routes, rider <- nubOrd (concatMap (map (.getId) . (.riders)) r.stops)]), n > 1]
  unless (null twice) $ do
    names <- Riders.employeeNames (map Id.Id twice)
    throwError (InvalidRequest ("Put each rider on one route only: " <> T.intercalate ", " [Map.findWithDefault rider (Id.Id rider) names | rider <- twice]))
  Redis.withWaitAndLockRedis (sessionLockKey cityId date session) 300 100000 $
    finalisedPlan cityId date session >>= \case
      Just plan -> replanFixed merchantOperatingCity timeDiff now vehicles req reschedules off named True plan
      Nothing -> do
        -- the runs sent ahead of the session (those ops typed in, and the routes finalised early that ops change here) are
        -- changed as a finalised session's, the rest as an open one's
        part <- fromMaybe [] <$> planFromRows cityId date session
        gone <- cancelledRunsOf cityId date session
        rows <- if null part then pure [] else Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session
        let edited = map baseRouteCode (map (T.strip . (.routeCode)) routes <> map ((.refRoute) . fst) reschedules <> map (T.strip . (.routeCode)) req.crew)
            sentCodes = [code | x@(r, _) <- part, let code = baseRouteCode r.routeCode, isManualRoute x || code `elem` edited]
            onSent code = baseRouteCode (T.strip code) `elem` sentCodes
            sentBefore r = maybe False (.cancelledSent) (Map.lookup (baseTripId (T.strip r.tripId)) gone)
            -- a restored trip's new time goes with its restoring
            timeOnSent code mbTrip = maybe (onSent code) sentBefore (find (\x -> Just (baseTripId (T.strip x.tripId)) == (baseTripId . T.strip <$> mbTrip)) restores)
            aboardSent = Set.fromList [t.personId | t <- rows, t.status == DShuttleTrip.CONFIRMED, maybe False onSent t.routeId]
            ofSent keepSent r =
              r
                { ShuttleAPI.absent = filter ((== keepSent) . (`Set.member` aboardSent)) r.absent,
                  ShuttleAPI.reschedules = filter (\x -> timeOnSent x.routeCode x.tripId == keepSent) r.reschedules,
                  ShuttleAPI.placements = filter ((== keepSent) . onSent . (.routeCode)) r.placements,
                  ShuttleAPI.crew = filter ((== keepSent) . onSent . (.routeCode)) r.crew,
                  ShuttleAPI.cancellations = filter ((== keepSent) . onSent . (.routeCode)) r.cancellations,
                  ShuttleAPI.vehicles = filter ((== keepSent) . onSent . (.routeCode)) <$> r.vehicles,
                  ShuttleAPI.routes = filter ((== keepSent) . onSent . (.routeCode)) <$> r.routes,
                  ShuttleAPI.restores = filter ((== keepSent) . sentBefore) <$> r.restores,
                  ShuttleAPI.noShow = if keepSent then [] else r.noShow,
                  ShuttleAPI.offDays = if keepSent then [] else r.offDays
                }
            (sentReq, openReq) = (ofSent True req, ofSent False req)
            hasChanges r = not (null r.absent && null r.noShow && null r.reschedules && null r.placements && null r.crew && null r.cancellations && null r.offDays && null (fromMaybe [] r.vehicles) && null (fromMaybe [] r.routes) && null (fromMaybe [] r.restores))
        sent <- if hasChanges sentReq then Just <$> replanFixed merchantOperatingCity timeDiff now vehicles sentReq (filter (\(ref, _) -> timeOnSent ref.refRoute ref.refTrip) reschedules) (Just []) named False part else pure Nothing
        open <- if hasChanges openReq then Just <$> replanOpen merchantOperatingCity timeDiff now vehicles openReq (filter (\(ref, _) -> not (timeOnSent ref.refRoute ref.refTrip)) reschedules) off named else pure Nothing
        let answers = catMaybes [sent, open]
        pure ShuttleAPI.ShuttleRideChangesResp {ShuttleAPI.failures = concatMap (.failures) answers, ShuttleAPI.newRiders = concatMap (.newRiders) answers}
  where
    validMobile n = let n' = T.strip n in T.length n' == 10 && T.all isDigit n'

-- | The riders of the companies named (by name or email domain); Nothing when a day off names no company.
offDayRidersOf :: DMOC.MerchantOperatingCity -> [ShuttleAPI.ShuttleOffDay] -> Environment.Flow (Maybe [Text])
offDayRidersOf _ [] = pure (Just [])
offDayRidersOf merchantOperatingCity offDays
  | any (T.null . T.strip . (.company)) offDays = pure Nothing
  | otherwise = do
    companies <- Riders.corporateCompanies merchantOperatingCity.id
    let named o = let n = T.toLower (T.strip o.company) in [c.id | c <- companies, T.toLower c.name == n || n `elem` map T.toLower c.emailDomains]
    forM_ offDays $ \o -> when (null (named o)) $ throwError (InvalidRequest ("No corporate shuttle company " <> o.company <> " in this city"))
    let ids = Set.fromList (concatMap named offDays)
    riders <- Riders.corporateRiders merchantOperatingCity
    pure (Just [Riders.riderKey r | r <- riders, Set.member r.companyId ids])

-- | The rider's row cancelled, still saying the trip and stop they had (as when they cancel in the app), so ops see them
-- struck out there and can put them back; a cancelled one is left as it is.
cancelRow :: DShuttleTrip.ShuttleTrip -> Maybe DShuttleTrip.ShuttleTrip
cancelRow t = if t.status == DShuttleTrip.CANCELLED then Nothing else Just t {DShuttleTrip.status = DShuttleTrip.CANCELLED}

-- | A route of the session as ops changed it, or a new one.
data DayRoute = DayRoute {dayRoute :: PlannedRoute, dayTrip :: Text, isNew :: Bool}

-- | The routes ops changed or made for a date and session, on its routes as they are (current). off: the riders not riding;
-- named: those the changes put somewhere. Every stop given is kept, with or without riders. A route whose stops are the same
-- keeps its times and road line; else it is driven again through them, reaching the office (or leaving it) at the same time.
dayRoutesFrom :: DMOC.MerchantOperatingCity -> SShuttleConfig.Vehicles -> Day -> DShuttleTrip.ShuttleSession -> Set.Set Text -> Set.Set Text -> Map.Map Text CancelledRun -> Plan -> [ShuttleAPI.ShuttleRoutePlan] -> Environment.Flow [DayRoute]
dayRoutesFrom _ _ _ _ _ _ _ _ [] = pure []
dayRoutesFrom merchantOperatingCity vehicles date session off named gone current changes = do
  planner <- getPlannerConfig merchantOperatingCity
  companies <- Riders.corporateCompanies merchantOperatingCity.id
  companyOf <- riderCompanies merchantOperatingCity.id
  taken <- map (.routeCode) <$> dayRoutesOf merchantOperatingCity.id date session
  let codesNow = taken <> map (baseRouteCode . (.routeCode) . fst) current <> map (baseRouteCode . (.cancelledRoute.routeCode)) (Map.elems gone)
      add (codes, done) change = do
        made <- dayRouteOf planner companies companyOf codes change
        pure (made.dayRoute.routeCode : codes, done <> [made])
  snd <$> foldM add (codesNow, []) changes
  where
    day = dayName date
    dir = sessionDirection session
    toOffice = session == DShuttleTrip.MORNING
    dayRouteOf planner companies companyOf codes change = do
      let code = T.strip change.routeCode
          label = if T.null code then "The new route" else baseRouteCode code
          refuse :: Text -> Environment.Flow b
          refuse why = throwError (InvalidRequest (label <> ": " <> why))
          company = find ((== change.passOrganizationId) . (.id)) companies
          old = find ((== baseRouteCode code) . baseRouteCode . (.routeCode)) (map fst current)
      unless (change.session == session) $ refuse "it is another session's route"
      tier <- vehicleOf vehicles change.vehicle
      when (null change.stops) $ refuse "it needs at least one stop"
      pickups <- forM change.stops $ \st -> do
        unless (abs st.lat <= 90 && abs st.lon <= 180) $ refuse "one of its stops is not on the map"
        let given = T.strip st.stopCode
        name <- if T.null (T.strip st.name) then placeLabel Nothing merchantOperatingCity (Maps.LatLong st.lat st.lon) else pure (T.strip st.name)
        pure PlannedStop {stopCode = if T.null given then spotCode (maybe "OPS" (orgCode . (.name)) company) st.lat st.lon else given, name, lat = st.lat, lon = st.lon, minutesFromStart = 0, isOffice = False, stopRiders = nubOrd (map (.getId) st.riders)}
      let stopCodes = map (.stopCode) pickups
          here = concatMap (.stopRiders) pickups
      when (length (nubOrd stopCodes) /= length stopCodes) $ refuse "two of its stops are at the same place"
      when (length (nubOrd here) /= length here) $ refuse "a rider is at two of its stops"
      ownClusterOnly merchantOperatingCity companyOf [(rider, label, maybe change.passOrganizationId.getId (.passOrganizationId.getId) old) | rider <- here, rider `notElem` maybe [] ridersOnRoute old]
      made <- case old of
        Just route -> do
          let slots = [t | (t, (slot, d)) <- Map.toList route.tripSlots, d == dir, slot == T.strip change.slot]
          tid <- listToMaybe (slots <> [t | [t] <- [Map.keys route.tripSlots]]) & maybe (refuse ("it has no trip at " <> change.slot)) pure
          when (Map.member (baseTripId tid) gone) $ refuse "it is cancelled: restore it first"
          let staying = [(rider, t, st.stopCode) | ((t, d), ids) <- Map.toList route.tripRiders, d == day, rider <- ids, rider `notElem` here, Set.notMember rider off, Set.notMember rider named, st <- take 1 [x | x <- route.stops, not x.isOffice, rider `elem` x.stopRiders]]
              stranded = [rider | (rider, _, stop) <- staying, stop `notElem` stopCodes]
          unless (null stranded) $ do
            names <- Riders.employeeNames (map Id.Id stranded)
            refuse ("a stop taken off still has riders. Move them or take them off first: " <> T.intercalate ", " [Map.findWithDefault rider (Id.Id rider) names | rider <- stranded])
          unless (any (.isOffice) route.stops) $ refuse "it has no office stop"
          -- its offices, and the office of each company whose riders the change puts on it
          added <- officesFor merchantOperatingCity current companyOf Nothing [rider | rider <- here, Just c <- [companyOf rider], not (hasOfficeOf route c)]
          let withStaying = [st {stopRiders = st.stopRiders <> [rider | (rider, _, stop) <- staying, stop == st.stopCode]} | st <- pickups]
              sts = throughOffices toOffice withStaying (filter (.isOffice) route.stops <> added)
              trips = Map.fromListWith (flip (<>)) ([((t, day), []) | t <- Map.keys route.tripSlots] <> [((tid, day), here)] <> [((t, day), [rider]) | (rider, t, _) <- staying])
          (timed, shape, meters) <-
            if lineSpots sts == lineSpots route.stops
              then pure (zipWith (\st was -> st {minutesFromStart = was.minutesFromStart}) sts route.stops, route.shape, route.distanceMeters)
              else do
                retimeAt (routeSlot route) planner merchantOperatingCity sts
          pure DayRoute {dayRoute = (routeThrough route timed shape meters trips) {vehicleServiceTier = Just tier}, dayTrip = tid, isNew = False}
        Nothing -> do
          when (or [baseRouteCode run.cancelledRoute.routeCode == baseRouteCode code | not (T.null code), run <- Map.elems gone]) $ refuse "it is cancelled: restore it first"
          org <- company & maybe (refuse "it is for a company this city does not have") pure
          slot <- parseHHMM (T.strip change.slot) & maybe (refuse "its time at the office must be HH:MM") pure
          when (null here) $ refuse "it needs at least one rider"
          offices <- officesFor merchantOperatingCity current companyOf (Just org) here
          (timed, shape, meters) <- retimeAt (Just (toOffice, slot)) planner merchantOperatingCity (throughOffices toOffice pickups offices)
          -- a session's own route is numbered apart from the base's, which may take the next number any day
          let newCode = if T.null code then TripRules.nextOwnCode (shuttleRoutePrefix <> "X") codes else baseRouteCode code
              leaves = if toOffice then max 0 (slot - fromMaybe 0 (lastMay (map (.minutesFromStart) timed))) else slot
              tid = tripIdOf newCode leaves
              route =
                PlannedRoute
                  { routeCode = newCode,
                    routeKind = dir,
                    passOrganizationId = org.id,
                    name = routeName timed,
                    stops = timed,
                    shape,
                    distanceMeters = meters,
                    tripSlots = Map.singleton tid (minutesToHHMM slot, dir),
                    tripRiders = Map.singleton (tid, day) here,
                    vehicleServiceTier = Just tier
                  }
          pure DayRoute {dayRoute = route, dayTrip = tid, isNew = True}
      let load = fullestTrip made.dayRoute
          seats = SShuttleConfig.vehicleSeats vehicles (Just tier)
      when (load > seats && load > maybe 0 fullestTrip old) $ refuse (counted load "rider" <> ", but " <> show tier <> " has " <> counted seats "seat")
      pure made

-- | Every rider of a route with their trip and stop.
seatsOfRoute :: PlannedRoute -> [(Text, (Text, Text, Text))]
seatsOfRoute route = [(p.rider, (route.routeCode, p.plannedTrip, p.stop)) | p <- planPlaces [(route, [])]]

-- | The riders of a cancelled trip who go back to it: those still off, whose row names no other trip.
ridersBack :: Map.Map Text DShuttleTrip.ShuttleTrip -> CancelledRun -> [(Text, (Text, Text, Text))]
ridersBack rowOf run = [x | x@(rider, _) <- seatsOfRoute run.cancelledRoute, Just t <- [Map.lookup rider rowOf], t.status == DShuttleTrip.CANCELLED, maybe True (\tid -> baseTripId tid == baseTripId run.cancelledTrip) t.tripId]

-- | Before the plan is confirmed: riders off, trips cancelled for their riders, riders moved to a base trip and stop for the
-- day, trips given another start, routes given another vehicle for it (what they are finalised with).
-- Some routes may be finalised already (finaliseRoutes): their riders have a seat, so they can be marked no-shows, a rider
-- placed on one is confirmed and joins its run at once, and its run is made again for another vehicle until it has a driver.
replanOpen :: DMOC.MerchantOperatingCity -> Seconds -> UTCTime -> SShuttleConfig.Vehicles -> ShuttleAPI.ShuttleRideChangesReq -> [(TripRef, Int)] -> Maybe [Text] -> Set.Set Text -> Environment.Flow ShuttleAPI.ShuttleRideChangesResp
replanOpen merchantOperatingCity timeDiff now vehicles req reschedules off named = do
  officeOf <- riderOffices merchantOperatingCity.id
  let cityId = merchantOperatingCity.id
      date = req.serviceDate
      session = req.session
      refused = [what | (what, True) <- [("drivers", not (null req.crew)), ("guests", any (isNothing . (.personId)) req.placements)]]
  unless (null refused) $ throwError (InvalidRequest ("Confirm the session's plan first: its " <> T.intercalate ", " refused <> " are set on its runs"))
  base <- loadBase merchantOperatingCity >>= fromMaybeM (InvalidRequest "The base is not saved from GIMS yet: a session's rides start from it")
  rows <- Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session
  let seatless = [rider | rider <- req.noShow, null [() | t <- rows, t.personId == rider, t.status `elem` [DShuttleTrip.CONFIRMED, DShuttleTrip.CANCELLED, DShuttleTrip.NO_SHOW]]]
  unless (null seatless) $ do
    names <- Riders.employeeNames seatless
    throwError (InvalidRequest ("Only riders on a finalised trip can be marked a no-show. Mark these absent, or finalise their trip first: " <> T.intercalate ", " [Map.findWithDefault rider.getId rider names | rider <- seatless]))
  dayRoutes <- dayRoutesOf cityId date session
  sessionTiers <- Trips.sessionVehicles cityId date session
  places <- uncurry (Map.intersectionWith (,)) <$> rowPlaces cityId date session
  gone <- cancelledRunsOf cityId date session
  (subscribed, chosen) <- sessionSubscribers merchantOperatingCity date session
  let rowOf = Map.fromList [(t.personId.getId, t) | t <- rows]
      mkRow = mkTripRow merchantOperatingCity now
      moved = Map.map fst places
      before = withSessionVehicles sessionTiers (withDayRoutes mkRow date session dayRoutes places base)
      notRiding = Set.fromList [rider | (rider, t) <- Map.toList rowOf, t.status `elem` [DShuttleTrip.CANCELLED, DShuttleTrip.NO_SHOW]]
      current = keptRoutes mkRow date session subscribed (Set.difference subscribed notRiding) chosen moved before.savedPlan
      legsBefore = Map.restrictKeys (baseLegs officeOf before date session chosen moved) subscribed
      offNow = Set.fromList (map (.getId) (req.absent <> req.noShow) <> fromMaybe (Set.toList subscribed) off)
  edited <- dayRoutesFrom merchantOperatingCity vehicles date session (Set.union notRiding offNow) named gone current (fromMaybe [] req.routes)
  let elsewhere = Set.unions [notRiding, offNow, named]
      restoring tid = baseTripId tid `elem` map (baseTripId . T.strip . (.tripId)) (fromMaybe [] req.restores)
      -- a trip at another time makes its route one of the session's own, with the riders and vehicle it has
      withNewTime done (ref, m) = do
        let sameRoute :: PlannedRoute -> Bool
            sameRoute r = r.routeCode == baseRouteCode ref.refRoute
            changed = find (sameRoute . (.dayRoute)) done
            asItIs r = (routeThrough r [st {stopRiders = filter (`Set.notMember` elsewhere) st.stopRiders} | st <- r.stops] r.shape r.distanceMeters (Map.map (filter (`Set.notMember` elsewhere)) r.tripRiders)) {vehicleServiceTier = Just (routeTier vehicles r)}
            tripsOf r = [tid | (tid, (slot, d)) <- Map.toList r.tripSlots, d == sessionDirection session, maybe (Just slot == ref.refSlot) (\x -> baseTripId x == baseTripId tid) ref.refTrip]
            -- a trip restored in these changes, whose riders are all on other trips: as it ran, with nobody on it yet
            bare run = routeThrough run.cancelledRoute [st {stopRiders = []} | st <- run.cancelledRoute.stops] run.cancelledRoute.shape run.cancelledRoute.distanceMeters (Map.map (const []) run.cancelledRoute.tripRiders)
            asRestored = listToMaybe [(bare run) {tripSlots = run.cancelledRoute.tripSlots} | run <- Map.elems gone, sameRoute run.cancelledRoute, restoring run.cancelledTrip]
        route <- ((.dayRoute) <$> changed) <|> (asItIs <$> find sameRoute (map fst current)) <|> asRestored & fromMaybeM (InvalidRequest ("The session has no route " <> ref.refRoute))
        tid <- listToMaybe (tripsOf route) & fromMaybeM (InvalidRequest ("The session has no trip " <> describeRef ref))
        when (Map.member (baseTripId tid) gone && not (restoring tid)) $ throwError (InvalidRequest ("Trip " <> tid <> " is cancelled: restore it first"))
        let retimedRoute = maybe route fst (listToMaybe (retimeTrip (dayName date) route.routeCode tid m [(route, [])]))
        pure $
          if isJust changed
            then [if sameRoute d.dayRoute then DayRoute {dayRoute = retimedRoute, dayTrip = d.dayTrip, isNew = d.isNew} else d | d <- done]
            else done <> [DayRoute {dayRoute = retimedRoute, dayTrip = tid, isNew = False}]
  made <- foldM withNewTime edited reschedules
  let madeCodes = map (.dayRoute.routeCode) made
      ownRoutes' = map (.dayRoute) made <> filter ((`notElem` madeCodes) . (.routeCode)) dayRoutes
      -- a route changed here runs with the vehicle given with it
      plain = withDayRoutes mkRow date session ownRoutes' places base
      after = withSessionVehicles (Map.withoutKeys sessionTiers (Set.fromList madeCodes)) plain
      tiersOn planned = Map.fromList [(route.routeCode, routeTier vehicles route) | (route, _) <- planned.savedPlan]
      baseTrip ref = find (\t -> t.routeCode == baseRouteCode ref.refRoute && maybe (Just (minutesToHHMM t.slot) == ref.refSlot) (\x -> x == t.tripId || baseTripId x == t.tripId) ref.refTrip) after.savedTrips
      need ref = baseTrip ref & fromMaybeM (InvalidRequest ("The base has no trip " <> describeRef ref))
  cancelled <- forM req.cancellations $ \c -> (.tripId) <$> need (tripRefOf c.routeCode c.tripId c.slot)
  given <- forM [(pid, p) | p <- req.placements, Just pid <- [p.personId]] $ \(pid, p) -> do
    let ref = tripRefOf p.routeCode p.tripId p.slot
    t <- need ref
    pure (pid.getId, t, T.strip p.stopCode)
  companyOf <- riderCompanies cityId
  ownClusterOnly merchantOperatingCity companyOf [(rider, t.routeCode, t.company) | (rider, t, _) <- given, rider `notElem` concat [ridersOnRoute route | (route, _) <- current, route.routeCode == t.routeCode]]
  back <- fmap concat . forM (fromMaybe [] req.restores) $ \r -> do
    run <- Map.lookup (baseTripId (T.strip r.tripId)) gone & fromMaybeM (InvalidRequest ("Trip " <> r.tripId <> " is not cancelled"))
    t <- need (tripRefOf r.routeCode (Just r.tripId) Nothing)
    when (maybe True (\call -> TripRules.departureAt timeDiff date (call.minutes * 60) <= now) (listToMaybe t.calls)) $ throwError (InvalidRequest ("Trip " <> t.tripId <> " was to have left by now: give it a new start time to restore it"))
    let coming = [(rider, t, stop) | (rider, (_, _, stop)) <- ridersBack rowOf run]
    -- all its riders are on other trips: with nobody on it, it would not be run
    when (null coming && null [() | (_, to, _) <- given, to.tripId == t.tripId] && null [() | (_, trips) <- current, row <- trips, row.tripId == t.tripId]) $
      throwError (InvalidRequest ("Trip " <> t.tripId <> " has no riders left: they are on other trips. Move at least one back to it as you restore it"))
    pure coming
  let wasAt rider = (\leg -> (leg.trip.routeCode, leg.trip.tripId, leg.atStop.code)) <$> Map.lookup rider legsBefore
      -- a rider of a changed route who has a row has their times on it, and one who was elsewhere gets one
      onMade = [(rider, t, stop) | m <- made, (rider, place@(_, tid, stop)) <- seatsOfRoute m.dayRoute, maybe False (isJust . (.tripId)) (Map.lookup rider rowOf) || wasAt rider /= Just place || Set.member rider notRiding, Just t <- [find ((== tid) . (.tripId)) after.savedTrips]]
  placements <- forM (nubOrdOn (\(rider, _, _) -> rider) (given <> onMade <> back)) $ \(rider, t, stop) -> do
    leg <- TS.legAt (officeOf rider) stop t & fromMaybeM (InvalidRequest ("Trip " <> t.tripId <> " does not stop at " <> stop))
    pure (rider, t.tripId, stop, leg)
  -- a day off for everyone: also those with no row for the date yet, who would get their seat when it is finalised
  sentTrips <- if null cancelled then pure [] else Trips.tripsWithRuns cityId date session
  let everyone = if isNothing off then Set.toList subscribed else []
      placedRiders = Set.fromList [rider | (rider, _, _, _) <- placements]
      offRiders = Set.fromList (map (.getId) req.absent <> fromMaybe (everyone <> Map.keys rowOf) off)
      onCancelled = [t.personId.getId | t <- rows, maybe False (`elem` cancelled) t.tripId] <> [rider | (rider, leg) <- Map.toList legsBefore, leg.trip.tripId `elem` cancelled, isNothing (Map.lookup rider rowOf >>= (.tripId))]
      leaving = filter (`Set.notMember` placedRiders) (Set.toList offRiders <> onCancelled)
      -- the riders who keep their seat on a route finalised already
      goneOrPlaced = Set.unions [Set.fromList leaving, Set.fromList (map (.getId) req.noShow), placedRiders]
      staying = [t | t <- rows, t.status == DShuttleTrip.CONFIRMED, not (isManualTrip t), Set.notMember t.personId.getId goneOrPlaced]
      sentTiers = Map.fromList [(baseRouteCode code, t.vehicleServiceTier) | t <- staying, Just code <- [t.routeId]]
      -- a trip everyone leaves in this request ends its run under whoever joins: they wait for it to be finalised again
      joinsRun leg = Map.member (baseRouteCode leg.trip.routeCode) sentTiers && (any ((== Just leg.trip.tripId) . (.tripId)) staying || null [() | t <- rows, t.status == DShuttleTrip.CONFIRMED, t.tripId == Just leg.trip.tripId])
  newVehicles <- if null (fromMaybe [] req.vehicles) then pure Map.empty else openVehicles (tiersOn plain)
  let tierNow code = maybe (Map.lookup code (tiersOn after)) (<|> Map.lookup code (tiersOn plain)) (Map.lookup code newVehicles)
      off' = Set.fromList (leaving <> Set.toList notRiding)
      stays = Map.withoutKeys (Map.restrictKeys (baseLegs officeOf after date session chosen moved) subscribed) off'
      aboardOf legs = Map.fromListWith (+) [(tid, 1 :: Int) | tid <- Map.elems legs]
      aboard = aboardOf (Map.union (Map.fromList [(rider, tid) | (rider, tid, _, _) <- placements]) (Map.map (.trip.tripId) stays))
      aboardBefore = aboardOf (Map.map (.trip.tripId) (Map.withoutKeys legsBefore notRiding))
      changedTrips = nubOrd ([(leg.trip.routeCode, tid) | (_, tid, _, leg) <- placements] <> [(t.routeCode, t.tripId) | t <- after.savedTrips, Map.member t.routeCode newVehicles, t.toOffice == (session == DShuttleTrip.MORNING)])
      tooFull =
        [ code <> " has " <> show n <> ", " <> show tier <> " seats " <> show seats
          | (code, tid) <- changedTrips,
            Just tier <- [tierNow code],
            let n = Map.findWithDefault 0 tid aboard
                seats = SShuttleConfig.vehicleSeats vehicles (Just tier),
            n > seats,
            Map.member code newVehicles || n > Map.findWithDefault 0 tid aboardBefore
        ]
  unless (null tooFull) $ throwError (InvalidRequest ("The vehicle is too small for its riders: " <> T.intercalate "; " tooFull))
  let retiers = Map.fromList [(code, v.vehicle) | v <- fromMaybe [] req.vehicles, let code = baseRouteCode (T.strip v.routeCode), Just tier <- [Map.lookup code sentTiers], tier /= Just v.vehicle]
      tierOn code = (Just <$> Map.lookup code retiers) <|> Map.lookup code sentTiers
      retiered = [t | t <- staying, maybe False ((`Map.member` retiers) . baseRouteCode) t.routeId]
  -- a run changing vehicle is made again for the driver who has it, who keeps it (as a run whose stops changed does,
  -- replanFixed); one under way can no longer change
  retieredSeats <- if null retiered then pure [] else Trips.seatsOnRuns cityId date session (map (.personId) retiered)
  refuseStarted retieredSeats
  seatsHeld <- Trips.seatsOnRuns cityId date session (map Id.Id (nubOrd (leaving <> Set.toList placedRiders)))
  -- a trip its driver has started can no longer change: nobody goes off it, is moved from it or joins it
  seatsJoined <- Trips.seatsOnRuns cityId date session (nubOrd [t.personId | (_, tid, _, leg) <- placements, joinsRun leg, t <- staying, t.tripId == Just tid])
  let changing = Set.unions [placedRiders, Set.fromList onCancelled, Set.fromList (map (.getId) req.absent)]
  refuseStarted ([seat | seat@(b, _) <- seatsHeld, Set.member b.riderId.getId changing] <> seatsJoined)
  let droppedRuns = nubOrd (mapMaybe (.tripId) retiered)
      seatsBefore = [seat | seat@(b, _) <- seatsHeld, b.bppEstimateId `notElem` droppedRuns]
  -- first, so nothing is written when the driver platform cannot drop them
  Trips.dropSessionRuns merchantOperatingCity date droppedRuns
  -- the run made again with the other vehicle goes to the driver who had it ('sendAgain' reads the crew)
  Trips.saveCrew cityId date session (Map.fromList [(b.bppEstimateId, number) | (b, Just ride) <- retieredSeats, Just number <- [ride.driverMobileNumber]])
  -- a rider with no row yet is struck out at the stop they were planned at
  let atTheirStop rider t = if isNothing t.tripId then withLeg (Map.lookup rider legsBefore) t else t
  allInParallel (\rider -> void (writeTripAs Trips.Moved merchantOperatingCity date session (Id.Id rider) (cancelRow . atTheirStop rider))) (nubOrd leaving)
  Trips.markNoShows cityId date session req.noShow
  let place leg t
        | joinsRun leg = (withLeg (Just leg) t) {DShuttleTrip.status = DShuttleTrip.CONFIRMED, DShuttleTrip.vehicleServiceTier = fromMaybe leg.trip.vehicleServiceTier (tierOn (baseRouteCode leg.trip.routeCode))}
        | otherwise = (withLeg (Just leg) t) {DShuttleTrip.status = DShuttleTrip.SCHEDULED}
  placedIds <- writeAllInParallel (\(rider, _, _, leg) -> writeTripAs Trips.Moved merchantOperatingCity date session (Id.Id rider) (Just . place leg)) placements
  retieredIds <- writeAllInParallel (\t -> writeTrip merchantOperatingCity date session t.personId (\now' -> Just now' {DShuttleTrip.status = DShuttleTrip.CONFIRMED, DShuttleTrip.vehicleServiceTier = t.routeId >>= join . tierOn . baseRouteCode})) retiered
  Trips.tellRunsSeatsLeft merchantOperatingCity seatsBefore (nubOrd (map (.id) rows <> catMaybes placedIds))
  Trips.saveVehicles cityId date session (Map.union newVehicles (Map.fromList [(code, Nothing) | code <- madeCodes]))
  saveDayRoutes cityId date session (map (.dayRoute) made)
  askMovedWalks merchantOperatingCity current (map (.dayRoute) made)
  -- the session is finalised by its first trip, which may leave at another time now
  unless (null made) $ void $ Redis.del (sessionTimesKey cityId date session)
  Trips.saveEntries Trips.riderEntry cityId date session (Map.fromList [(rider, Just "1") | rider <- Set.toList placedRiders, Set.notMember rider subscribed])
  let cancelledRuns = mapMaybe (\tid -> do t <- find ((== tid) . (.tripId)) after.savedTrips; cancelledRunOf now date (tid `elem` sentTrips) (Set.difference subscribed (Set.union notRiding placedRiders)) placedRiders current (t.routeCode, tid)) cancelled
  -- a trip someone is put on runs again
  saveCancelledRuns cityId date session cancelledRuns [tid | (_, tid, _, _) <- placements]
  saveCancelledRuns cityId date session [] (map (T.strip . (.tripId)) (fromMaybe [] req.restores))
  let joined = [leg.trip.tripId | (_, _, _, leg) <- placements, joinsRun leg]
      toSend = nubOrd (catMaybes (placedIds <> retieredIds) <> [t.id | t <- staying, maybe False (`elem` joined) t.tripId])
  -- a run dropped for another vehicle is ending on the driver platform meanwhile, which refuses the new one until then
  failures <- if null joined && null retiered then pure [] else sendAgain merchantOperatingCity date session toSend (if null retiered then 1 else 10 :: Int)
  -- told: the riders moved, and those staying on a route whose vehicle or time changed, when their ride did change
  when req.notify $ do
    rowsNow <- Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session
    let wasRow rider = (\t -> if isJust t.tripId then t else withLeg (Map.lookup rider legsBefore) t) <$> Map.lookup rider rowOf
        candidates = Map.union (Map.fromList [(rider, leg) | (rider, _, _, leg) <- placements]) (Map.restrictKeys stays (Set.fromList [t.personId.getId | t <- retiered]))
    tellRiders merchantOperatingCity date session (changedLegs wasRow rowsNow candidates)
  logEvent merchantOperatingCity date session "RIDES_CHANGED" Nothing (show (length (nubOrd leaving)) <> " riders off, " <> show (length req.noShow) <> " no-shows, " <> show (length placements) <> " moved, " <> show (length cancelled) <> " trips cancelled, routes changed " <> show madeCodes <> ", restored " <> show (map (.tripId) (fromMaybe [] req.restores)) <> ", vehicles " <> show (Map.toList newVehicles) <> ", joined runs " <> show joined <> ", runs made again " <> show droppedRuns) Nothing
  pure ShuttleAPI.ShuttleRideChangesResp {ShuttleAPI.failures = failures, ShuttleAPI.newRiders = []}
  where
    sendAgain moc date session tripIds tries = do
      sent <- Trips.sendTripsByIds moc date session tripIds
      if null sent.failures || tries <= 1
        then pure sent.failures
        else threadDelayMilliSec 500 >> sendAgain moc date session tripIds (tries - 1)
    -- the vehicles named, by base route code (Nothing: the route's own again)
    openVehicles routes = fmap Map.fromList . forM (fromMaybe [] req.vehicles) $ \v -> do
      let code = baseRouteCode (T.strip v.routeCode)
      tier <- Map.lookup code routes & fromMaybeM (InvalidRequest ("The session has no route " <> code))
      pure (code, if tier == v.vehicle then Nothing else Just v.vehicle)

-- | Once the plan is confirmed: the plan changed in place and every rider's row on it, the runs re-sent as needed.
replanFixed :: DMOC.MerchantOperatingCity -> Seconds -> UTCTime -> SShuttleConfig.Vehicles -> ShuttleAPI.ShuttleRideChangesReq -> [(TripRef, Int)] -> Maybe [Text] -> Set.Set Text -> Bool -> Plan -> Environment.Flow ShuttleAPI.ShuttleRideChangesResp
replanFixed merchantOperatingCity timeDiff now vehicles req reschedules off named finalised given = do
  officeOf <- riderOffices merchantOperatingCity.id
  let cityId = merchantOperatingCity.id
      date = req.serviceDate
      session = req.session
      day = dayName date
      mkRow = mkTripRow merchantOperatingCity now
  rows <- Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session
  runsNow <- runsOfTrips rows
  gone <- cancelledRunsOf cityId date session
  let rowOf = Map.fromList [(t.personId.getId, t) | t <- rows]
      riding = Map.mapMaybe (\t -> if t.status `elem` [DShuttleTrip.CANCELLED, DShuttleTrip.NO_SHOW] then Nothing else tripPlace t) rowOf
      -- the plan still has riders who cancelled in the app since: they are off it
      notRiding = Set.fromList [rider | (_, ids) <- concatMap (Map.toList . (.tripRiders) . fst) given, rider <- ids, Map.notMember rider riding]
  restored <- forM (fromMaybe [] req.restores) $ \r -> do
    run <- Map.lookup (baseTripId (T.strip r.tripId)) gone & fromMaybeM (InvalidRequest ("Trip " <> r.tripId <> " is not cancelled"))
    let newTime = or [baseTripId tid == baseTripId run.cancelledTrip | (ref, _) <- reschedules, Just tid <- [ref.refTrip]]
    when (not newTime && TripRules.departureAt timeDiff date (tripDeparture run.cancelledRoute run.cancelledTrip * 60) <= now) $ throwError (InvalidRequest ("Trip " <> run.cancelledTrip <> " was to have left by now: give it a new start time to restore it"))
    pure run
  let withRestored = foldl putBack given restored
      -- the trip as it was, with nobody on it: its riders go back below
      putBack kept run =
        let tid = run.cancelledTrip
            bare = (routeThrough run.cancelledRoute [st {stopRiders = []} | st <- run.cancelledRoute.stops] run.cancelledRoute.shape run.cancelledRoute.distanceMeters (Map.singleton (tid, day) [])) {tripSlots = run.cancelledRoute.tripSlots}
            sameRoute (r, _) = r.routeCode == bare.routeCode
         in case find sameRoute kept of
              Just (r, trips) | not (null trips) -> [if sameRoute x then (r {tripSlots = Map.union bare.tripSlots r.tripSlots}, trips <> recount mkRow bare []) else x | x <- kept]
              _ -> filter (not . sameRoute) kept <> [(bare, recount mkRow bare [])]
      stillGone = Map.withoutKeys gone (Set.fromList [baseTripId run.cancelledTrip | run <- restored])
      offNow = Set.fromList (map (.getId) (req.absent <> req.noShow) <> fromMaybe (Map.keys rowOf) off)
  made <- dayRoutesFrom merchantOperatingCity vehicles date session (Set.union notRiding offNow) named stillGone withRestored (fromMaybe [] req.routes)
  let changedNow = [m | m <- made, not m.isNew]
      plan = foldl (\kept m -> if m.isNew then kept <> [(m.dayRoute, recount mkRow m.dayRoute [])] else [if r.routeCode == m.dayRoute.routeCode then (m.dayRoute, changedRows m.dayRoute trips) else x | x@(r, trips) <- kept]) withRestored made
      -- the trips the route runs, at the times it now has
      changedRows route trips = [row {DPlanTrip.departure = minutesToHHMM (tripDeparture route row.tripId), DPlanTrip.riders = length (Map.findWithDefault [] (row.tripId, row.day) route.tripRiders)} | row <- trips]
      planTrip ref =
        listToMaybe
          [ (r.routeCode, tid)
            | (r, _) <- plan,
              r.routeCode == ref.refRoute || baseRouteCode r.routeCode == baseRouteCode ref.refRoute,
              (tid, (slot, _)) <- Map.toList r.tripSlots,
              maybe (Just slot == ref.refSlot) (\x -> x == tid || baseTripId x == baseTripId tid) ref.refTrip
          ]
      need ref = planTrip ref & fromMaybeM (InvalidRequest ("The session's plan has no trip " <> describeRef ref))
      leavesAt (code, tid) = do
        -- as it stood before these changes
        (r, _) <- find ((== code) . (.routeCode) . fst) (withRestored <> plan)
        pure (TripRules.departureAt timeDiff date (tripDeparture r tid * 60))
      -- a trip changes until its driver starts it, also when its planned start has passed
      startedTrips = [tid | (tid, TripRun {runStatus = status}) <- Map.toList runsNow, status `elem` [show DRide.INPROGRESS, show DRide.COMPLETED]]
      notStarted what (_, tid) = when (tid `elem` startedTrips) $ throwError (InvalidRequest ("Trip " <> tid <> " has started: its " <> what <> " can no longer change"))
  cancelledTrips <- forM req.cancellations $ \c -> need (tripRefOf c.routeCode c.tripId c.slot)
  retimed <- forM reschedules $ \(ref, m) -> (,m) <$> need ref
  crew <- forM req.crew $ \c -> (,T.strip c.driverMobileNumber) <$> need (tripRefOf c.routeCode c.tripId c.slot)
  -- the routes given another vehicle, and their trips still to leave
  newTiers <- forM (fromMaybe [] req.vehicles) $ \v -> do
    (route, _) <- find (\(r, _) -> baseRouteCode r.routeCode == baseRouteCode (T.strip v.routeCode)) plan & fromMaybeM (InvalidRequest ("The session's plan has no route " <> v.routeCode))
    pure (route, v.vehicle)
  let tierOf = Map.fromList [(r.routeCode, tier) | (r, tier) <- newTiers, routeTier vehicles r /= tier]
      retiered = [trip | (r, _) <- plan, Map.member r.routeCode tierOf, tid <- Map.keys r.tripSlots, let trip = (r.routeCode, tid), trip `notElem` cancelledTrips, maybe False (> now) (leavesAt trip)]
  forM_ (Map.keys tierOf) $ \code -> when (code `notElem` map fst (retiered <> cancelledTrips)) $ throwError (InvalidRequest ("The trips of " <> code <> " have left: their vehicle can no longer change"))
  mapM_ (notStarted "riders") cancelledTrips
  mapM_ (\m -> notStarted "stops" (m.dayRoute.routeCode, m.dayTrip)) made
  mapM_ (notStarted "time" . fst) retimed
  mapM_ (notStarted "driver" . fst) crew
  targets <- forM req.placements $ \p -> do
    let ref = tripRefOf p.routeCode p.tripId p.slot
        stop = T.strip p.stopCode
    trip@(code, _) <- need ref
    unless (any (\(r, _) -> r.routeCode == code && any (\st -> not st.isOffice && st.stopCode == stop) r.stops) plan) $ throwError (InvalidRequest ("Trip " <> describeRef ref <> " does not stop at " <> stop))
    notStarted "riders" trip
    pure (p, trip, stop)
  companyOf <- riderCompanies cityId
  ownClusterOnly merchantOperatingCity companyOf [(rider.getId, baseRouteCode code, route.passOrganizationId.getId) | (p, (code, _), _) <- targets, Just rider <- [p.personId], (route, _) <- plan, route.routeCode == code, rider.getId `notElem` ridersOnRoute route]
  guests <- forM [(p, name, number) | (p, _, _) <- targets, isNothing p.personId, Just name <- [T.strip <$> p.guestName], Just number <- [T.strip <$> p.guestMobileNumber]] $ \(_, name, number) -> (number,) <$> guestRider merchantOperatingCity name number
  let guestOf number = fst <$> lookup number guests
      placed = [(rider.getId, trip, stop) | (p, trip, stop) <- targets, Just rider <- [p.personId <|> (p.guestMobileNumber >>= guestOf . T.strip)]] <> [x | x@(rider, _, _) <- onMade <> back, rider `notElem` mapMaybe (fmap (.getId) . (.personId)) req.placements]
      placeOf (rider, (code, tid, stop)) = (rider, (code, tid), stop)
      onMade = [placeOf x | m <- made, x@(rider, place) <- seatsOfRoute m.dayRoute, Map.lookup rider riding /= Just place]
      back = [placeOf x | run <- restored, x@(rider, _) <- ridersBack rowOf run, Set.notMember rider named]
      placedRiders = Set.fromList [rider | (rider, _, _) <- placed]
      offRiders = filter (`Set.notMember` placedRiders) (nubOrd (map (.getId) req.absent <> fromMaybe (Map.keys rowOf) off))
      onCancelled = [rider | (rider, (rid, tid, _)) <- Map.toList riding, (rid, tid) `elem` cancelledTrips, Set.notMember rider placedRiders]
      leaving = nubOrd (offRiders <> onCancelled)
      takeOff p rider = maybe p (\(rid, tid, stop) -> reseat rider day stop (Just (rid, tid)) Nothing p) (Map.lookup rider riding)
      plan1 = foldl takeOff plan leaving
      plan2 = [(r, [row | row <- rows', not ((r.routeCode, row.tripId) `elem` cancelledTrips && row.day == day)]) | (r, rows') <- plan1]
      plan3 = foldl (\p (rider, (code, tid), stop) -> reseat rider day stop Nothing (Just (code, tid)) (takeOff p rider)) plan2 placed
      plan4 = [(maybe r (\tier -> r {vehicleServiceTier = Just tier}) (Map.lookup r.routeCode tierOf), rows') | (r, rows') <- foldl (\p ((code, tid), m) -> retimeTrip day code tid m p) plan3 retimed]
  sentTrips <- Trips.tripsWithRuns cityId date session
  held <- if null sentTrips then pure [] else Trips.seatsOnRuns cityId date session (map Id.Id (Map.keys riding))
  let editedTrips = [(m.dayRoute.routeCode, row.tripId) | m <- changedNow, (r, trips) <- plan, r.routeCode == m.dayRoute.routeCode, row <- trips]
      restoredTrips = [(run.cancelledRoute.routeCode, run.cancelledTrip) | run <- restored]
      underWay = startedTrips <> [tid | (b, Just ride) <- held, ride.status `elem` [DRide.INPROGRESS, DRide.COMPLETED], let tid = b.bppEstimateId]
      -- every trip these changes touch: once its driver has started it, also early, only no-shows can be marked on it
      touched = editedTrips <> cancelledTrips <> map fst retimed <> map fst crew <> retiered <> [trip | (_, trip, _) <- placed] <> [(rid, tid) | rider <- req.absent, Just (rid, tid, _) <- [Map.lookup rider.getId riding]]
      startedCodes = nubOrd [code | (code, tid) <- touched, tid `elem` underWay]
  unless (null startedCodes) $ throwError (InvalidRequest ("The trip of " <> T.intercalate ", " startedCodes <> " has started: it can no longer change"))
  refuseStarted [seat | seat@(b, _) <- held, Set.member b.riderId.getId placedRiders]
  crewBefore <- Trips.sessionCrew cityId date session
  let runsSent = not (null sentTrips)
      staysPut rider = rider `notElem` leaving && rider `notElem` map (.getId) req.noShow && and [Map.lookup rider riding == Just (code, tid, stop) | (r, (code, tid), stop) <- placed, r == rider]
      -- riders staying on the same trip at another stop while a driver has the run: the run is kept, not remade
      restopped =
        Set.fromList
          [ rider
            | (rider, trip@(_, tid), stop) <- placed,
              Just (code', tid', was) <- [Map.lookup rider riding],
              (code', tid') == trip,
              was /= stop,
              tid `elem` sentTrips,
              rider `notElem` leaving,
              rider `notElem` map (.getId) req.noShow,
              any (\(b, mbRide) -> b.riderId.getId == rider && b.bppEstimateId == tid && maybe False ((`elem` [DRide.NEW, DRide.UPCOMING]) . (.status)) mbRide) held
          ]
      -- the sent trips no rider stays on while others join: their run ends, or has ended, under the riders joining it
      wouldBeTakenOver = [trip | trip@(_, tid) <- nubOrd [trip | (_, trip, _) <- placed], tid `elem` sentTrips, not (any staysPut [b.riderId.getId | (b, _) <- held, b.bppEstimateId == tid])]
      -- runs kept with their driver because a rider only moved stop on them
      keptRestopped = [trip | trip@(_, tid) <- wouldBeTakenOver, any (\(b, _) -> b.bppEstimateId == tid && Set.member b.riderId.getId restopped) held]
      takenOver = filter (`notElem` keptRestopped) wouldBeTakenOver
      -- a trip's stops as its driver has them: those with riders, and when it is at each
      stopsFor aboard kept (code, tid) =
        [ (st.stopCode, st.name, tripDeparture r tid + st.minutesFromStart)
          | (r, _) <- kept,
            r.routeCode == code,
            let ids = filter aboard (Map.findWithDefault [] (tid, day) r.tripRiders),
            st <- r.stops,
            not st.isOffice,
            any (`elem` ids) st.stopRiders
        ]
      startOf kept (code, tid) stops'
        | session == DShuttleTrip.MORNING = maybe 0 (\(_, _, m) -> m) (listToMaybe stops')
        | otherwise = maybe 0 (\(r, _) -> tripDeparture r tid) (find ((== code) . (.routeCode) . fst) kept)
      remade =
        [ trip
          | trip <- editedTrips,
            let was = stopsFor (`Map.member` riding) given trip
                is = stopsFor (\rider -> (Map.member rider riding || Set.member rider placedRiders) && rider `notElem` leaving) plan4 trip,
            TripRules.runRemade was is (startOf given trip was) (startOf plan4 trip is)
        ]
      changedTrips = nubOrd (map fst retimed <> map fst crew <> retiered <> takenOver <> remade <> restoredTrips)
      -- a trip whose run was sent gets a new run for a new time, driver or vehicle (the driver platform fixes them when
      -- it makes a run), or when it is taken over
      renamed = [(trip, nextRunId tid) | trip@(_, tid) <- changedTrips, tid `elem` sentTrips || tid `elem` [run.cancelledTrip | run <- restored, run.cancelledSent]]
      -- the driver a run made again goes to: the one who has it now, else the one ops named for it (a run changing
      -- vehicle too: its driver keeps it, and ops name another with crew when the vehicle goes to someone else)
      driverOf (_, tid) = listToMaybe [number | (b, Just ride) <- held, b.bppEstimateId == tid, Just number <- [ride.driverMobileNumber]] <|> Map.lookup tid crewBefore
      -- (a restored trip is not, though it is remade too: it comes back awaiting a driver, as it stood before it had one)
      keepsDriver = [(newId, number) | (trip, newId) <- renamed, trip `elem` (takenOver <> remade <> retiered <> map fst retimed), trip `notElem` restoredTrips, Just number <- [driverOf trip]]
      newIdOf trip@(_, tid) = fromMaybe tid (lookup trip renamed)
      plan5 = foldl renameTrip plan4 renamed
      legs = planLegs officeOf plan5
      onTrips ts = [rider | (rider, (rid, tid, _)) <- Map.toList riding, (rid, tid) `elem` ts, rider `notElem` leaving, Set.notMember rider placedRiders]
      -- a rider marked a no-show in this request keeps their cancelled seat: not written as confirmed again
      moved = filter (`notElem` map (.getId) req.noShow) (nubOrd ([rider | (rider, _, _) <- placed] <> onTrips (map fst retimed) <> onTrips retiered <> onTrips editedTrips <> onTrips (map fst renamed)))
      lost = filter (`Map.notMember` legs) moved
      tooFull =
        [ snd trip <> ": " <> show aboard <> " riders, " <> show tier <> " has " <> show seats <> " seats"
          | trip@(code, _) <- nubOrd (retiered <> [trip | (_, trip, _) <- placed]),
            Just tier <- [Map.lookup code tierOf <|> (routeTier vehicles . fst <$> find ((== code) . (.routeCode) . fst) plan)],
            let aboard = length (onTrips [trip]) + length (nubOrd [rider | (rider, t, _) <- placed, t == trip])
                seats = SShuttleConfig.vehicleSeats vehicles (Just tier),
            aboard > seats
        ]
  unless (null tooFull) $ throwError (InvalidRequest ("The vehicle is too small for its riders: " <> T.intercalate "; " tooFull))
  unless (null lost) $ throwError (InternalError ("Corporate shuttle: no stop and office on the new trip for " <> T.intercalate ", " lost))
  -- the runs that go first, so nothing is written when the driver platform cannot drop them
  let droppedRuns = nubOrd (map snd cancelledTrips <> map (snd . fst) renamed)
      seatsLeaving = [seat | seat@(b, _) <- held, b.bppEstimateId `notElem` droppedRuns, b.riderId.getId `elem` (leaving <> moved)]
      -- a seat moving stop on a run its driver keeps leaves it after its new seat is on it (deferredSeatsLeft)
      (seatsDeferred, seatsBefore) = partition (\(b, _) -> Set.member b.riderId.getId restopped && b.bppEstimateId `elem` map snd keptRestopped) seatsLeaving
  when runsSent $ Trips.dropSessionRuns merchantOperatingCity date droppedRuns
  allInParallel (\rider -> void (writeTripAs Trips.Moved merchantOperatingCity date session (Id.Id rider) cancelRow)) leaving
  Trips.markNoShows cityId date session req.noShow
  written <- writeAllInParallel (\rider -> writeTripAs Trips.Moved merchantOperatingCity date session (Id.Id rider) (\t -> Just (withLeg (Map.lookup rider legs) t) {DShuttleTrip.status = DShuttleTrip.CONFIRMED})) moved
  let tripIds = catMaybes written <> [t.id | t <- rows, Map.member t.personId.getId legs, t.personId.getId `notElem` leaving]
  Trips.tellRunsSeatsLeft merchantOperatingCity seatsBefore tripIds
  let ownCodes = nubOrd (map (.dayRoute.routeCode) made <> map fst restoredTrips <> [code | not finalised, ((code, _), _) <- renamed] <> (if finalised then [] else Map.keys tierOf))
      dropped = mapMaybe (\trip@(_, tid) -> cancelledRunOf now date (tid `elem` sentTrips) (Set.fromList [rider | rider <- Map.keys riding, Set.notMember rider placedRiders]) placedRiders withRestored trip) cancelledTrips
  -- an open session has no plan of its own yet: its routes sent already are kept as changed, for the rest to be planned with
  if finalised then savePlan cityId date session plan5 else Trips.saveVehicles cityId date session (Map.fromList [(baseRouteCode code, Nothing) | code <- ownCodes])
  saveDayRoutes cityId date session [route {routeCode = baseRouteCode route.routeCode} | (route, _) <- plan5, route.routeCode `elem` ownCodes]
  askMovedWalks merchantOperatingCity given (map (.dayRoute) made)
  Trips.saveEntries Trips.riderEntry cityId date session (Map.fromList [(rider, Just "1") | not finalised, (rider, _, _) <- placed])
  saveCancelledRuns cityId date session dropped [run.cancelledTrip | run <- restored]
  Trips.saveCrew cityId date session (Map.fromList (keepsDriver <> [(newIdOf trip, number) | (trip, number) <- crew]))
  -- a run handed back to the driver who had it waits for the old one to end there, or they cannot take it
  unless (null keepsDriver || null droppedRuns) $ threadDelayMilliSec 2000
  sent <-
    if runsSent || not finalised
      then Just <$> Trips.sendTripsByIds merchantOperatingCity date session tripIds
      else pure Nothing
  unless (null seatsDeferred) $ fork "corporateShuttle:deferredSeatsLeft" $ deferredSeatsLeft merchantOperatingCity date session seatsDeferred tripIds
  when req.notify $ do
    rowsNow <- Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session
    tellRiders merchantOperatingCity date session (changedLegs (`Map.lookup` rowOf) rowsNow (Map.restrictKeys legs (Set.fromList moved)))
  logEvent
    merchantOperatingCity
    date
    session
    "RIDES_CHANGED"
    Nothing
    ( show (length leaving) <> " riders off, " <> show (length req.noShow) <> " no-shows, " <> show (length placed) <> " placed (" <> show (length [() | (_, (_, True)) <- guests]) <> " new guests), "
        <> show (length cancelledTrips)
        <> " trips cancelled, "
        <> show (map (.dayRoute.routeCode) made)
        <> " routes changed, "
        <> show (map snd restoredTrips)
        <> " restored, "
        <> show (length retimed)
        <> " retimed, "
        <> show (length crew)
        <> " given a driver ("
        <> T.intercalate "; " [c.routeCode <> ": " <> c.driverName <> ", " <> c.vehicleNo <> ", " <> c.reason | c <- req.crew]
        <> "), vehicles ("
        <> T.intercalate "; " [code <> ": " <> show tier | (code, tier) <- Map.toList tierOf]
        <> "), new runs "
        <> show (map snd renamed)
    )
    Nothing
  pure
    ShuttleAPI.ShuttleRideChangesResp
      { ShuttleAPI.failures = maybe [] (.failures) sent,
        ShuttleAPI.newRiders = [number | (number, (_, True)) <- guests]
      }

-- | Seats whose rider's stop moved on a run the driver keeps: each old seat leaves the run only after the new one has
-- joined it (TRIP_ASSIGNED), so the run never drops to no passengers. After 60s the old seat is left on it.
deferredSeatsLeft :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> [(DBooking.Booking, Maybe DRide.Ride)] -> [Id.Id DShuttleTrip.ShuttleTrip] -> Environment.Flow ()
deferredSeatsLeft merchantOperatingCity date session seats tripIds = go (60 :: Int) seats
  where
    go _ [] = pure ()
    go tries waiting = do
      onRuns <- Trips.seatsOnRuns merchantOperatingCity.id date session (nubOrd (map ((.riderId) . fst) waiting))
      let joined (old, _) = any (\(b, mbRide) -> b.id /= old.id && b.riderId == old.riderId && b.bppEstimateId == old.bppEstimateId && b.status == DBooking.TRIP_ASSIGNED && isJust mbRide) onRuns
          (ready, notYet) = partition joined waiting
      Trips.tellRunsSeatsLeft merchantOperatingCity ready tripIds
      if null notYet
        then pure ()
        else
          if tries <= 1
            then logError ("corporate shuttle " <> show date <> " " <> show session <> ": the new seats of " <> show (map ((.getId) . (.id) . fst) notYet) <> " did not join their runs in time: their old seats are left on the driver platform")
            else threadDelayMilliSec 1000 >> go (tries - 1) notYet

-- | The trip leaving at another time (minutes after midnight): to the office its slot (at the office) moves with it; from
-- the office it leaves at its slot, which moves.
retimeTrip :: Text -> Text -> Text -> Int -> Plan -> Plan
retimeTrip day code tid firstPickup = map retimed
  where
    retimed (r, rows)
      | r.routeCode /= code = (r, rows)
      | otherwise = case Map.lookup tid r.tripSlots of
        Nothing -> (r, rows)
        Just (_, dir) ->
          let atOffice = maybe 0 (.minutesFromStart) (find (.isOffice) (reverse r.stops))
              slot = if dir == "TO_OFFICE" then firstPickup + atOffice else firstPickup
              r' = (routeThrough r r.stops r.shape r.distanceMeters r.tripRiders) {tripSlots = Map.insert tid (minutesToHHMM slot, dir) r.tripSlots}
           in (r', [if row.tripId == tid && row.day == day then row {DPlanTrip.departure = minutesToHHMM firstPickup} else row | row <- rows])

-- | The plan with a trip under a new id (its run's new identity).
renameTrip :: Plan -> ((Text, Text), Text) -> Plan
renameTrip plan ((code, old), new) = map renamed plan
  where
    rename t = if t == old then new else t
    renamed (r, rows)
      | r.routeCode /= code = (r, rows)
      | otherwise =
        ( (routeThrough r r.stops r.shape r.distanceMeters (Map.mapKeys (\(t, d) -> (rename t, d)) r.tripRiders)) {tripSlots = Map.mapKeys rename r.tripSlots},
          [row {DPlanTrip.tripId = rename row.tripId} | row <- rows]
        )

-- | The trip's next run id: CORP-NY-1-AM-0830 -> CORP-NY-1-AM-0830-R2 -> CORP-NY-1-AM-0830-R3.
nextRunId :: Text -> Text
nextRunId tid = case T.breakOnEnd "-R" tid of
  (before, n) | not (T.null before), not (T.null n), T.all isDigit n, Just k <- readMaybe (T.unpack n) -> T.dropEnd 2 before <> "-R" <> show (k + 1 :: Int)
  _ -> tid <> "-R2"

-- | A guest's rider account by mobile number, made under their name when they have none; and whether it was made.
guestRider :: DMOC.MerchantOperatingCity -> Text -> Text -> Environment.Flow (Id.Id DPerson.Person, Bool)
guestRider merchantOperatingCity name number = do
  numberHash <- getDbHash number
  QPerson.findByMobileNumberAndMerchantId "+91" numberHash merchantOperatingCity.merchantId >>= \case
    Just person -> pure (person.id, False)
    Nothing -> do
      personId <- Registration.createPersonWithPhoneNumber merchantOperatingCity.merchantId number Nothing
      person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
      QPerson.updateByPrimaryKey person {DPerson.firstName = Just name}
      when (person.merchantOperatingCityId /= merchantOperatingCity.id) $ CQPerson.updateCityInfoById personId merchantOperatingCity.merchantId merchantOperatingCity.city merchantOperatingCity.id
      logInfo ("Corporate shuttle: guest " <> name <> " given a rider account " <> personId.getId)
      pure (personId, True)
