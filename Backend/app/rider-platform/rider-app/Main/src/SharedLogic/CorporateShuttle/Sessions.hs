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
    resetOpenTrips,
    companyGimsStops,
    companyGimsMappings,
    splitOfficeStop,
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
    isManualSession,
    saveRequestDecisions,
    replanSessionRides,
  )
where

import qualified API.Types.Dashboard.AppManagement.CorporateShuttle as ShuttleAPI
import qualified Codec.Archive.Zip as Zip
import Control.Applicative ((<|>))
import qualified Data.Aeson as A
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
import Data.Time (Day, DayOfWeek, TimeOfDay (..), addDays, dayOfWeek, defaultTimeLocale, diffDays, diffUTCTime, formatTime, utctDay)
import qualified Domain.Action.UI.Registration as Registration
import qualified Domain.Types.Booking as DBooking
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
import qualified Environment
import Kernel.External.Encryption (getDbHash)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess (APISuccess (Success))
import qualified Kernel.Types.Beckn.Context as Context
import qualified Kernel.Types.Id as Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common (Price, Seconds (..), fork, fromMaybeM, generateGUID, getCurrentTime, logError, logInfo, throwError, withTryCatch)
import Lib.ShuttleRoutePlanner.RoutePlanner (ReplanPlan (..), SessionReplanConfig, bufferMaxOf, bufferWarnOf, dynamicLimits, maxPickupShiftOf, minRidersToRunOf, parsePlan, planText, selectedPlanOf, testModeOf)
import qualified Lib.ShuttleRoutePlanner.RoutePlanner as RP
import qualified SharedLogic.CorporateShuttle.Config as SShuttleConfig
import qualified SharedLogic.CorporateShuttle.PlanTrip as DPlanTrip
import SharedLogic.CorporateShuttle.Planning (Driving (..), Pickup (..), Rider (..), Sides (..), Traffic (..), Unserved (..), chunksOf, driveThrough, fillInTime, fleetLimits, googleRoutes, inParallel, legRiders, matrixChunk, nearestRoad, nextDeparture, onTheWay, osrmDriving, pickupPoints, placeLabel, plannerConfigOf, riderOfLeg, roadDistances, roadMatrix, sessionReplanConfigOf, sideOf, trafficMatrix, unnamedStop, walkDistances)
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
import qualified Storage.Queries.SearchRequest as QSR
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
  let day = mfilter (not . T.null) (T.toLower . T.strip <$> (mbDay <|> (show . dayOfWeek <$> mbServiceDate)))
      shown = [(r, ts) | (r, all') <- planned, let ts = filter (\t -> maybe True (== t.day) day) all', not (null ts)]
  unserved <- unservedRiders merchantOperatingCity
  planner <- getPlannerConfig merchantOperatingCity
  vehicles <- SShuttleConfig.getVehicles merchantOperatingCity.id
  riders <- Riders.corporateRiders merchantOperatingCity
  let homesOn session = Map.fromList [(Riders.riderKey r, h) | r <- riders, Just h <- [Riders.homeOn session r]]
      (morningHomes, eveningHomes) = (homesOn DShuttleTrip.MORNING, homesOn DShuttleTrip.EVENING)
      -- the riders' homes the way a route goes
      homesFor r = if r.routeKind == RP.routeKindText RP.ToOffice then morningHomes else eveningHomes
  walkOf <- walksTo merchantOperatingCity [(h, st) | (r, _) <- shown, st <- r.stops, not st.isOffice, rider <- st.stopRiders, Just h <- [Map.lookup rider (homesFor r)]]
  directOf <- directDrives merchantOperatingCity homesFor (map fst planned)
  pure
    ShuttleAPI.ShuttlePublishedRoutesResp
      { ShuttleAPI.feedKey = Just (SShuttleConfig.corpFeedKey merchantOperatingCity),
        ShuttleAPI.maxWalkMeters = Just (round planner.walkMeters),
        ShuttleAPI.routes = [mkPublishedRoute vehicles (\rider st -> (`walkOf` st) =<< Map.lookup rider (homesFor r)) (directOf r) r ts | (r, ts) <- shown],
        ShuttleAPI.unserved = unserved
      }

-- | The latest base plan's unserved riders, with their names, companies and homes.
unservedRiders :: DMOC.MerchantOperatingCity -> Environment.Flow [ShuttleAPI.ShuttleUnservedRider]
unservedRiders merchantOperatingCity = do
  placedByHand <- Set.fromList . map (\(rider, _, _) -> rider) <$> handPlacedOf merchantOperatingCity
  cacheKey <- planKeyNow merchantOperatingCity
  kept :: Maybe CityPlan <- Redis.safeGet cacheKey
  let unserved = filter (\u -> Set.notMember u.unservedRider placedByHand) (maybe [] (.cityUnserved) kept)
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

-- | The walks from homes to stops, in metres along the streets (walkDistances): Google's while the plan's are kept, else
-- OSRM's; looking at the routes bills nothing.
walksTo :: DMOC.MerchantOperatingCity -> [(Maps.LatLong, PlannedStop)] -> Environment.Flow (Maps.LatLong -> PlannedStop -> Maybe Int)
walksTo merchantOperatingCity pairs = do
  let key :: Maps.LatLong -> PlannedStop -> (Int, Int, Int, Int)
      key h st = (round (h.lat * 1e5), round (h.lon * 1e5), round (st.lat * 1e5), round (st.lon * 1e5))
      wanted = Map.toList (Map.fromList [(key h st, (h, Maps.LatLong st.lat st.lon)) | (h, st) <- pairs])
  walks <- walkDistances Nothing merchantOperatingCity (map snd wanted)
  let known = Map.fromList (zip (map fst wanted) (map round walks))
  pure (\h st -> Map.lookup (key h st) known)

-- | The minutes each rider would drive straight between home and the office the way a route goes, with the traffic the plan
-- was made with: Google's while the plan's are kept (from home, else from their stop), none else; looking bills nothing.
directDrives :: DMOC.MerchantOperatingCity -> (PlannedRoute -> Map.Map Text Maps.LatLong) -> [PlannedRoute] -> Environment.Flow (PlannedRoute -> Text -> PlannedStop -> Maybe Int)
directDrives merchantOperatingCity homesFor routes = do
  planner <- getPlannerConfig merchantOperatingCity
  timeDiff <- SShuttleConfig.cityTimeDiff merchantOperatingCity.id
  now <- getCurrentTime
  let toOffice route = route.routeKind == RP.routeKindText RP.ToOffice
      -- as the plan asked for them (planCity): the first slot each way, morningLeadMinutes before it to the office
      slotsTo morning = sort [t | r <- routes, toOffice r == morning, (slot, _) <- Map.elems r.tripSlots, Just t <- [parseHHMM slot]]
      departAt morning = (\t -> nextDeparture timeDiff now (if morning then t - planner.rules.morningLeadMinutes else t)) <$> listToMaybe (slotsTo morning)
      placeOf st = Maps.LatLong st.lat st.lon
      -- the drive from home, then the one from the stop
      drivesOf route rider st = [if toOffice route then (p, placeOf office) else (placeOf office, p) | office <- take 1 (filter (.isOffice) route.stops), p <- maybeToList (Map.lookup rider (homesFor route)) <> [placeOf st]]
      key (a, b) = [round (x * 1e5) :: Int | x <- [a.lat, a.lon, b.lat, b.lon]]
      wanted morning = [pair | r <- routes, toOffice r == morning, st <- r.stops, not st.isOffice, rider <- st.stopRiders, pair <- drivesOf r rider st]
  known <- forM [True, False] $ \morning -> case departAt morning of
    Nothing -> pure []
    Just t -> do
      let pairs = Map.elems (Map.fromList [(key pair, pair) | pair <- wanted morning])
      drives <- googleRoutes Nothing (Just t) merchantOperatingCity pairs
      pure [((morning, key pair), round (fromIntegral secs / 60 :: Double)) | (pair, Just (secs, _, _)) <- zip pairs drives]
  let minutesOf = Map.fromList (concat known)
  pure (\route rider st -> listToMaybe (mapMaybe (\pair -> Map.lookup (toOffice route, key pair) minutesOf) (drivesOf route rider st)))

-- | A planned route as the dashboard shows it, with the vehicle it runs with ('routeTier'). walkOf: a rider's walk to a
-- stop, when it is known; directOf: their drive straight there, when it is.
mkPublishedRoute :: SShuttleConfig.Vehicles -> (Text -> PlannedStop -> Maybe Int) -> (Text -> PlannedStop -> Maybe Int) -> PlannedRoute -> [DPlanTrip.PlanTrip] -> ShuttleAPI.ShuttlePublishedRoute
mkPublishedRoute vehicles walkOf directOf route timetable =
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
          ShuttleAPI.riderWalkMeters = if stop.isOffice then Nothing else mapM (`walkOf` stop) stop.stopRiders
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
        ShuttleAPI.direction = snd <$> Map.lookup tripId slots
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

-- | A planned route: one company's, in the city's corp feed: one direction (a morning route and an evening route are two
-- routes, two route ids).
-- tripSlots: per trip id, the slot time its employees asked for (HH:MM) and its direction (TO_OFFICE / FROM_OFFICE).
-- tripRiders: per trip id and day, the riders on it (the plan for the riders coming keeps every route and trip id).
-- vehicleServiceTier: the vehicle the route runs with: the one ops set on the route in GIMS (its route tag) when the base
-- was read from there, else the planner's (by its fullest trip); Nothing only in a plan kept before routes had one. Read
-- it with 'routeTier'.
data PlannedRoute = PlannedRoute {routeCode :: Text, routeKind :: Text, passOrganizationId :: Id.Id DPassOrganization.PassOrganization, name :: Text, stops :: [PlannedStop], shape :: [[Double]], distanceMeters :: Int, tripSlots :: Map.Map Text (Text, Text), tripRiders :: Map.Map (Text, Text) [Text], vehicleServiceTier :: Maybe DVST.ServiceTierType}
  deriving (Generic, ToJSON, FromJSON)

-- | The vehicle a route runs with: the one ops set on it in GIMS (the route's tag, a service tier), else the planner's,
-- the smallest of the city's shuttle vehicles (corporate_shuttle_config.vehicles) that seats its fullest trip. Its seats are sold and its run made with
-- this service tier (the driver platform's SharedRoute fare product of the tier). The route decides: a rider's own
-- vehicle preference is a hint for ops only.
routeTier :: SShuttleConfig.Vehicles -> PlannedRoute -> DVST.ServiceTierType
routeTier vehicles route = fromMaybe (SShuttleConfig.vehicleFor vehicles (maximum (0 : map length (Map.elems route.tripRiders)))) route.vehicleServiceTier

-- | stopRiders: the route's riders who board or leave at the stop (none at the office).
data PlannedStop = PlannedStop {stopCode :: Text, name :: Text, lat :: Double, lon :: Double, minutesFromStart :: Int, isOffice :: Bool, stopRiders :: [Text]}
  deriving (Generic, ToJSON, FromJSON)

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
      fingerprint = hash (show (Set.toList coming, [(r.routeCode, map (.stopCode) r.stops, Map.keys r.tripSlots) | (r, _) <- full]) :: Text)
      cacheKey = "CorporateShuttle:Plan:" <> planVersion <> ":coming:" <> merchantOperatingCity.id.getId <> ":" <> settingsKey shuttleCfg <> ":" <> show fingerprint
  Redis.safeGet cacheKey >>= \case
    Just cached -> pure cached
    Nothing -> do
      planned <- comingPlan merchantOperatingCity isComing full
      Redis.setExp cacheKey planned (24 * 3600)
      pure planned
planCity merchantOperatingCity False = do
  planned <- plannedCity merchantOperatingCity
  placed <- handPlacedOf merchantOperatingCity
  if null placed then pure planned else withHandPlacedFor merchantOperatingCity placed planned

-- | The city's routes as the planner made them from the interest forms, before ops' edits and hand placements
-- ('planCity' lays those over them).
plannedCity :: DMOC.MerchantOperatingCity -> Environment.Flow [(PlannedRoute, [DPlanTrip.PlanTrip])]
plannedCity merchantOperatingCity = do
  planner <- getPlannerConfig merchantOperatingCity
  companies <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id DPassType.RegularPass
  let corporate = filter (\c -> not (null c.emailDomains)) companies
  forM_ corporate $ \c ->
    when (any (\o -> o.id /= c.id && orgCode o.name == orgCode c.name) corporate) $
      throwError $
        InvalidRequest ("Two companies in this city get the same route code " <> orgCode c.name <> "; rename one of them")
  -- the plan only changes when a form (or a company's office) does: it is kept until then, so showing the routes again
  -- is instant
  cacheKey <- planKeyNow merchantOperatingCity
  -- planning takes longer than one request may (a minute or two the first time, while the road network is asked about
  -- every stop): it runs on its own, once, and the request waits a few seconds for it, else says it is still planning
  -- (the control centre asks again until the plan is there)
  -- the base saved from it in GIMS stands for the plan (the rides are made from the base, so the routes shown are the
  -- ones that run), the plan itself while the base is not saved yet: nothing is planned again for the same forms and
  -- settings
  kept <- baseMadeFrom merchantOperatingCity cacheKey >>= maybe (fmap (.cityRoutes) <$> (Redis.safeGet cacheKey :: Environment.Flow (Maybe CityPlan))) (pure . Just)
  case kept of
    Just known -> pure known
    Nothing -> do
      let lockKey = "CorporateShuttle:Planning:" <> cacheKey
      started <- Redis.tryLockRedis lockKey 900
      when started . fork "corporateShuttle:plan" $ do
        result <- withTryCatch "shuttleRoutes:plan" (plan planner cacheKey)
        either (\err -> logError ("Corporate shuttle: planning failed: " <> show err)) pure result
        Redis.unlockRedis lockKey
      waitForPlan cacheKey (20 :: Int)
  where
    waitForPlan cacheKey n =
      Redis.safeGet cacheKey >>= \case
        Just (cached :: CityPlan) -> pure cached.cityRoutes
        Nothing
          | n <= 0 -> throwError (InvalidRequest planningMessage)
          | otherwise -> liftIO (threadDelay 500000) >> waitForPlan cacheKey (n - 1)
    plan planner cacheKey = do
      byCompany <- Riders.ridersByCompany merchantOperatingCity
      let ridersByCompany = [(c, filter (\r -> isJust r.toOffice || isJust r.fromOffice) (Riders.plannerRiders rs)) | (c, rs) <- byCompany]
          -- the city's two slots each way, from everyone's times: the same two filters for every company and day
          everyone = concatMap snd ridersByCompany
          slots = DaySlots {morningSlots = RP.twoSlots planner.rules (mapMaybe (.toOffice) everyone), eveningSlots = RP.twoSlots planner.rules (mapMaybe (.fromOffice) everyone)}
      -- the traffic each way is the next weekday's at the first slot (to the office: morningLeadMinutes before it);
      -- what the plan bills is counted under its units key
      timeDiff <- SShuttleConfig.cityTimeDiff merchantOperatingCity.id
      now <- getCurrentTime
      let trafficFor morning = case (if morning then slots.morningSlots else slots.eveningSlots) of
            t : _ -> Just Traffic {departAt = nextDeparture timeDiff now (if morning then t - planner.rules.morningLeadMinutes else t), unitsKey = "CorporateShuttle:GoogleUnits:" <> cacheKey}
            [] -> Nothing
      results <- forM ridersByCompany $ \(c, rs) ->
        withTryCatch "shuttleRoutes:planCompany" (planCompany merchantOperatingCity planner slots trafficFor c rs) >>= \case
          Right res -> pure res
          Left err -> do
            logError ("Corporate shuttle: could not plan " <> c.name <> "'s routes: " <> show err)
            pure ([], [Unserved r.riderId "PLANNING_FAILED" ("Planning " <> c.name <> "'s routes failed") | r <- rs])
      vehicles <- SShuttleConfig.getVehicles merchantOperatingCity.id
      let (planned, noVehicle) = assignVehicles (mkTripRow merchantOperatingCity now) vehicles (concatMap fst results)
          withTimes = Set.fromList [r.riderId | (_, rs) <- ridersByCompany, r <- rs]
          noTimes = [Unserved (Riders.riderKey r) "FORM_INCOMPLETE" "The trip has no days, or no time to reach or leave the office" | (_, rs) <- byCompany, r <- rs, not (Set.member (Riders.riderKey r) withTimes)]
      -- kept as long as the base made from it
      Redis.setExp cacheKey CityPlan {cityRoutes = planned, cityUnserved = noTimes <> concatMap snd results <> noVehicle} savedBaseTtl
      logInfo ("Corporate shuttle: planned " <> show (length planned) <> " routes")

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

-- | The city's plan as kept under its key: its routes, and the riders it does not serve (no times on the form, or
-- planning their company failed), shown beside the routes.
data CityPlan = CityPlan {cityRoutes :: Plan, cityUnserved :: [Unserved]}
  deriving (Generic, ToJSON, FromJSON)

-- | The base plan's cache key for the city as the riders' trips are now: it changes with any approved trip (places, stops,
-- times, days) or company office.
planKeyNow :: DMOC.MerchantOperatingCity -> Environment.Flow Text
planKeyNow merchantOperatingCity = do
  shuttleCfg <- SShuttleConfig.getShuttleConfig merchantOperatingCity.id
  byCompany <- Riders.ridersByCompany merchantOperatingCity
  let fingerprint = hash (show [(c.id.getId, c.name, c.officeLat, c.officeLon, map Riders.fingerprint rs) | (c, rs) <- byCompany] :: Text)
  pure ("CorporateShuttle:Plan:" <> planVersion <> ":" <> merchantOperatingCity.id.getId <> ":" <> settingsKey shuttleCfg <> ":" <> show fingerprint)

-- | A trial plan for Run GIMS on stop requests: the city planned from the interest forms as if the trial riders' stop
-- requests were approved, with the riders it does not serve. It is kept under its own key, so the base plan, its
-- unserved riders and the GTFS feed are left as they are. Like the base plan it is planned on its own (a minute or two
-- the first time); meanwhile the request says it is still planning and the control centre asks again.
planTrial :: DMOC.MerchantOperatingCity -> Set.Set Text -> Environment.Flow ([(PlannedRoute, [DPlanTrip.PlanTrip])], [Unserved])
planTrial merchantOperatingCity trial = do
  shuttleCfg <- SShuttleConfig.getShuttleConfig merchantOperatingCity.id
  let planner = plannerConfigOf shuttleCfg
  corporate <- Riders.corporateCompanies merchantOperatingCity.id
  forM_ corporate $ \c ->
    when (any (\o -> o.id /= c.id && orgCode o.name == orgCode c.name) corporate) $
      throwError $
        InvalidRequest ("Two companies in this city get the same route code " <> orgCode c.name <> "; rename one of them")
  -- the trial riders' requests stand in for their trips in force, so what they asked for is planned
  byCompany <- Riders.ridersByCompanyWithTrial merchantOperatingCity trial
  -- kept until a form, an office or the trial riders change
  let fingerprint = hash (show [(c.id.getId, c.name, c.officeLat, c.officeLon, map Riders.fingerprint rs) | (c, rs) <- byCompany] :: Text)
      cacheKey = "CorporateShuttle:Trial:" <> planVersion <> ":" <> merchantOperatingCity.id.getId <> ":" <> settingsKey shuttleCfg <> ":" <> show fingerprint
  Redis.safeGet cacheKey >>= \case
    Just cached -> pure cached
    Nothing -> do
      let lockKey = "CorporateShuttle:Planning:" <> cacheKey
      started <- Redis.tryLockRedis lockKey 900
      when started . fork "corporateShuttle:trialPlan" $ do
        result <- withTryCatch "shuttleRoutes:trialPlan" (planIt planner cacheKey byCompany)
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
    planIt planner cacheKey byCompany = do
      let ridersByCompany = [(c, filter (\r -> isJust r.toOffice || isJust r.fromOffice) (Riders.plannerRiders rs)) | (c, rs) <- byCompany]
          everyone = concatMap snd ridersByCompany
          slots = DaySlots {morningSlots = RP.twoSlots planner.rules (mapMaybe (.toOffice) everyone), eveningSlots = RP.twoSlots planner.rules (mapMaybe (.fromOffice) everyone)}
      -- the same traffic as the base plan asks for (planCity), billed under the trial's own units key
      timeDiff <- SShuttleConfig.cityTimeDiff merchantOperatingCity.id
      now <- getCurrentTime
      let trafficFor morning = case (if morning then slots.morningSlots else slots.eveningSlots) of
            t : _ -> Just Traffic {departAt = nextDeparture timeDiff now (if morning then t - planner.rules.morningLeadMinutes else t), unitsKey = "CorporateShuttle:GoogleUnits:" <> cacheKey}
            [] -> Nothing
      results <- forM ridersByCompany $ \(c, rs) ->
        withTryCatch "shuttleRoutes:trialPlanCompany" (planCompany merchantOperatingCity planner slots trafficFor c rs) >>= \case
          Right res -> pure res
          Left err -> do
            logError ("Corporate shuttle: could not trial-plan " <> c.name <> "'s routes: " <> show err)
            pure ([], [Unserved r.riderId "PLANNING_FAILED" ("Planning " <> c.name <> "'s routes failed") | r <- rs])
      vehicles <- SShuttleConfig.getVehicles merchantOperatingCity.id
      let (planned, noVehicle) = assignVehicles (mkTripRow merchantOperatingCity now) vehicles (concatMap fst results)
          withTimes = Set.fromList [r.riderId | (_, rs) <- ridersByCompany, r <- rs]
          noTimes = [Unserved (Riders.riderKey r) "FORM_INCOMPLETE" "The trip has no days, or no time to reach or leave the office" | (_, rs) <- byCompany, r <- rs, not (Set.member (Riders.riderKey r) withTimes)]
      Redis.setExp cacheKey (planned, noTimes <> concatMap snd results <> noVehicle) (24 * 3600)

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
planVersion = "v45"

-- | The version of what is kept beside the plans (the sessions and the saved base): a new planner leaves them as they are.
plannerVersion :: Text
plannerVersion = "v15"

-- | The slot times each way (minutes after midnight).
data DaySlots = DaySlots {morningSlots :: [Int], eveningSlots :: [Int]}

-- | One company's routes. Each rider is planned at their own place each way (legRiders): one dropped in the evening where
-- they are picked up in the morning has one pickup point both ways, one dropped elsewhere a point each way. The routes'
-- riders are the employees.
planCompany :: DMOC.MerchantOperatingCity -> RP.PlannerConfig -> DaySlots -> (Bool -> Maybe Traffic) -> DPassOrganization.PassOrganization -> [Rider] -> Environment.Flow ([(PlannedRoute, [DPlanTrip.PlanTrip])], [Unserved])
planCompany merchantOperatingCity planner slots trafficFor company riders = do
  vehicles <- SShuttleConfig.getVehicles merchantOperatingCity.id
  (routes, unserved) <- planEachWay merchantOperatingCity planner vehicles slots trafficFor company (legRiders riders)
  pure
    ( [(asEmployees r, rows) | (r, rows) <- routes],
      nubOrdOn (\u -> (u.unservedRider, u.unservedReason)) [u {unservedRider = riderOfLeg u.unservedRider} | u <- unserved]
    )
  where
    asEmployees r = r {stops = [st {stopRiders = nubOrd (map riderOfLeg st.stopRiders)} | st <- r.stops], tripRiders = Map.map (nubOrd . map riderOfLeg) r.tripRiders}

-- | planCompany for riders with one place each (legRiders).
planEachWay :: DMOC.MerchantOperatingCity -> RP.PlannerConfig -> SShuttleConfig.Vehicles -> DaySlots -> (Bool -> Maybe Traffic) -> DPassOrganization.PassOrganization -> [Rider] -> Environment.Flow ([(PlannedRoute, [DPlanTrip.PlanTrip])], [Unserved])
planEachWay merchantOperatingCity planner vehicles slots trafficFor company riders = case (company.officeLat, company.officeLon) of
  (Just lat, Just lon) | not (null riders) -> planRiders (Maps.LatLong lat lon)
  _ -> pure ([], [Unserved r.riderId "NO_OFFICE_LOCATION" (company.name <> " has no office location set") | r <- riders])
  where
    org = orgCode company.name
    planRiders office = do
      officeAt <- fromMaybe office <$> nearestRoad merchantOperatingCity office
      -- everyone has a pickup and a ride, however far from the others they live
      pickups <- pickupPoints planner trafficFor merchantOperatingCity officeAt riders
      let nodes = IntMap.fromList (zip [0 ..] (Sides officeAt officeAt : map (\p -> Sides p.pickupAt p.pickupEveningAt) pickups))
          nodeAt morning n = sideOf morning (nodes IntMap.! n)
          nodeOf = Map.fromList [(rid, k) | (k, p) <- zip [1 :: Int ..] pickups, rid <- p.pickupRiders]
      -- each way with its traffic (Google's, when there is a Traffic), else OSRM's
      let withTraffic morning kind = do
            let places = map (sideOf morning) (IntMap.elems nodes)
            matrix <- roadMatrix merchantOperatingCity places
            maybe (pure (matrix, 1)) (\t -> trafficMatrix planner.rules t merchantOperatingCity kind places matrix) (trafficFor morning)
      (toOfficeMatrix, toOfficeSlowdown) <- withTraffic True RP.ToOffice
      (fromOfficeMatrix, fromOfficeSlowdown) <- withTraffic False RP.FromOffice
      let matrixOf morning = if morning then toOfficeMatrix else fromOfficeMatrix
          drivingOf morning = Driving {traffic = trafficFor morning, slowdown = if morning then toOfficeSlowdown else fromOfficeSlowdown}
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
          groupAndPlace rounds tooLong = do
            filled <- forM [(morning, wave) | morning <- [True, False], wave <- waves] $ \(morning, wave) -> do
              let kind = if morning then RP.ToOffice else RP.FromOffice
                  lim = (RP.baseLimits planner) {RP.limitDriven = Map.fromList [(ps, 1e9) | (k, ps) <- Set.toList tooLong, k == kind]}
                  slotRiders = [(nodeOf Map.! r.riderId, r.riderId) | r <- riders, (slotIndex morning <$> dirOf morning r) == Just wave]
                  inTime limits = fillInTime planner (drivingOf morning) merchantOperatingCity limits (nodeAt morning) kind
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
            placedAt <- onTheWay planner trafficFor merchantOperatingCity nodes homesAt [(kind == RP.ToOffice, RP.nodesOf kind ps) | ((kind, ps), _) <- sortOn (\((kind, _), _) -> kind /= RP.ToOffice) routes]
            let placeAt morning n = sideOf morning (IntMap.findWithDefault (nodes IntMap.! n) n placedAt)
                minutesThrough kind ns = (\(offsets, _, _) -> offsets) <$> driveThrough planner (drivingOf (kind == RP.ToOffice)) merchantOperatingCity (map (placeAt (kind == RP.ToOffice)) ns)
                wait = planner.stopSecs / 60
                -- the stops whose riders ride more than extraRideShare longer than straight there, as the route is really driven
                -- (the times are whole minutes: one more is not longer). Both times have one wait in them that is not riding
                ridingTooLong (kind, ps)
                  | length ps < 2 = pure []
                  | otherwise = do
                    offsets <- minutesThrough kind (RP.nodesOf kind ps)
                    let rideOf k = if kind == RP.ToOffice then fromMaybe 0 (lastMay offsets) - fromMaybe 0 (listToMaybe (drop k offsets)) else fromMaybe 0 (listToMaybe (drop (k + 1) offsets))
                    fmap catMaybes . forM (zip [0 ..] ps) $ \(k, p) -> do
                      straight <- fromMaybe 0 . lastMay <$> minutesThrough kind (RP.nodesOf kind [p])
                      let direct = fromIntegral straight - wait
                          longest = max (direct * (1 + planner.rules.extraRideShare)) (if Set.member (kind, ps) forLone then direct + planner.rules.loneRideExtraSecs / 60 else 0)
                      pure (if fromIntegral (rideOf k) - wait > longest + 1 then Just p else Nothing)
            late <- filter (not . null . snd) <$> forM (map fst routes) (\route -> (route,) <$> ridingTooLong route)
            if null late
              then pure (routes, placedAt)
              else
                if rounds > (0 :: Int)
                  then groupAndPlace (rounds - 1) (Set.union tooLong (Set.fromList (map fst late)))
                  else do
                    let apart (route@(kind, ps), runs) = case lookup route late of
                          Nothing -> [(route, runs)]
                          Just out -> [((kind, stay), [(slot, onBoard) | (slot, ids) <- runs, let onBoard = [rid | rid <- ids, Map.lookup rid nodeOf `elem` map Just stay], not (null onBoard)]) | stay <- [filter (`notElem` out) ps] <> map pure out, not (null stay)]
                    pure (Map.toList (Map.fromListWith (flip (<>)) (concatMap apart routes)), placedAt)
      (routes, placedAt) <- groupAndPlace 3 Set.empty
      let pointOf morning n = sideOf morning (IntMap.findWithDefault (nodes IntMap.! n) n placedAt)
      -- one name both ways, unless the two sides are places of their own
      let nameOf morning (k, p) = do
            let place = pointOf morning k
                road = if place /= p.pickupAt then Nothing else p.pickupRoad
            (\n -> if n == unnamedStop then fromMaybe n road else n) <$> placeLabel ((.unitsKey) <$> (trafficFor True <|> trafficFor False)) merchantOperatingCity place
      names <- fmap Map.fromList . forM (zip [1 ..] pickups) $ \(k, p) -> do
        morningName <- nameOf True (k, p)
        eveningName <- if RP.metersBetween (pointOf True k) (pointOf False k) > 100 then nameOf False (k, p) else pure morningName
        pure (k, (morningName, eveningName))
      driven <- forM routes $ \((kind, ps), runs) -> do
        let ns = RP.nodesOf kind ps
            -- the route's riders at each stop: a stop nobody coming uses can go
            routeRiders = nubOrd (concatMap snd runs)
            labelOf n = if n == 0 then company.name <> " office" else maybe unnamedStop (if kind == RP.ToOffice then fst else snd) (Map.lookup n names)
        (offsets, shape, meters) <- driveThrough planner (drivingOf (kind == RP.ToOffice)) merchantOperatingCity (map (pointOf (kind == RP.ToOffice)) ns)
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
        pure (kind, [(pointOf (kind == RP.ToOffice) n, labelOf n, n == 0, [rid | n /= 0, rid <- routeRiders, Map.lookup rid nodeOf == Just n]) | n <- ns], offsets, shape, meters, trips)
      let planned = sortOn (\(kind, _, _, _, _, trips) -> (kind, minimum (1440 : [d | (_, _, d, _, _) <- trips]))) (filter (\(_, _, _, _, _, trips) -> not (null trips)) driven)
          stopCodeOf (point, _, _, _) = spotCode org point.lat point.lon
      now <- getCurrentTime
      pure . (,[]) $
        [ ( PlannedRoute {routeCode, routeKind = RP.routeKindText kind, passOrganizationId = company.id, name = routeName named, stops = named, shape, distanceMeters = meters, tripSlots = Map.fromList [(routeCode <> tid, (minutesToHHMM t, d)) | (_, tid, _, (t, d), _) <- trips], tripRiders = Map.fromList [((routeCode <> tid, day), ids) | (day, tid, _, _, ids) <- trips], vehicleServiceTier = Just (SShuttleConfig.vehicleFor vehicles (maximum (0 : [length ids | (_, _, _, _, ids) <- trips])))},
            [mkTripRow merchantOperatingCity now routeCode (routeCode <> tid) day dep (length ids) | (day, tid, dep, _, ids) <- trips]
          )
          | (n, (kind, sts, offsets, shape, meters, trips)) <- zip [1 :: Int ..] planned,
            let routeCode = "CORP-" <> org <> "-" <> show n
                named =
                  [ PlannedStop {stopCode = stopCodeOf st, name = stopLabel, lat = point.lat, lon = point.lon, minutesFromStart = offset, isOffice = officeStop, stopRiders = rs}
                    | (st@(point, stopLabel, officeStop, rs), offset) <- zip sts offsets
                  ]
        ]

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
        else retime planner merchantOperatingCity kept
    let route' = (routeThrough route sts shape meters trips) {tripSlots = Map.filterWithKey (\tid _ -> any ((== tid) . fst) (Map.keys trips)) route.tripSlots}
        atOffice = maybe 0 (.minutesFromStart) (lastMay sts)
        -- to the office: leave so as to arrive at the slot time on the route as it is now; from it: at the slot time
        departs tid = case Map.lookup tid route.tripSlots of
          Just (slot, "TO_OFFICE") | Just t <- parseHHMM slot -> max 0 (t - atOffice)
          Just (slot, _) | Just t <- parseHHMM slot -> t
          _ -> 0
    pure (route', [mkTripRow merchantOperatingCity now route.routeCode tid day (departs tid) (length ids) | ((tid, day), ids) <- Map.toList trips])

-- | A route through these stops (where they are), driven again: the stops with their minutes from the first, the road
-- line and metres.
retime :: RP.PlannerConfig -> DMOC.MerchantOperatingCity -> [PlannedStop] -> Environment.Flow ([PlannedStop], [[Double]], Int)
retime planner merchantOperatingCity sts = do
  (offsets, shape, meters) <- driveThrough planner osrmDriving merchantOperatingCity [Maps.LatLong st.lat st.lon | st <- sts]
  pure (zipWith (\st o -> st {minutesFromStart = o}) sts offsets, shape, meters)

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
  -- until the session is finalised a rider has no row (or, after a test reset, one with no route): their trip is the leg
  -- the base gives them, the one finalisation books, so ops see who is planned on each trip before the seats exist
  now <- getCurrentTime
  plannedLegs <- case tripOf of
    Just (date, session) | not finalised -> do
      -- a session whose first shuttle has left unfinalised did not run: nobody is planned on it any more
      departure <- fmap snd <$> sessionTimesOf merchantOperatingCity.id date session
      if maybe True (<= now) departure
        then pure Map.empty
        else
          loadBase merchantOperatingCity >>= \case
            Nothing -> pure Map.empty
            Just base -> do
              (subscribed, chosen) <- sessionSubscribers merchantOperatingCity date session
              moved <- rescheduledTrips merchantOperatingCity.id date session
              pure (Map.restrictKeys (baseLegs base date session chosen moved) subscribed)
    _ -> pure Map.empty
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
                  leg = if isJust row then Nothing else plannedOf r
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

sessionKey, sessionLockKey :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Text
sessionKey cityId date session = "CorporateShuttle:Session:" <> plannerVersion <> ":" <> cityId.getId <> ":" <> show date <> ":" <> show session
sessionLockKey cityId date session = "CorporateShuttle:SessionLock:" <> cityId.getId <> ":" <> show date <> ":" <> show session

-- | Where a session's riders ride while it is open, as their trip rows say: their base trip and stop (rider -> trip id,
-- rider -> stop code). A rider's reschedule and ops moving them for the day are both written on the row, and the plan
-- keeps each rider there while a trip still serves it (withChosenTrips, withChosenStops), placing them afresh otherwise
-- (or when their form changed: resetOpenTrips).
rowPlaces :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow (Map.Map Text Text, Map.Map Text Text)
rowPlaces cityId date session = do
  rows <- filter ((== DShuttleTrip.SCHEDULED) . (.status)) <$> Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session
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

type Plan = [(PlannedRoute, [DPlanTrip.PlanTrip])]

-- | The plan the session is confirmed on: as fixed (kept in Redis while the session lives), else as its confirmed trip
-- rows say (planFromRows); Nothing until it is confirmed.
finalisedPlan :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow (Maybe Plan)
finalisedPlan cityId date session =
  Redis.safeGet (sessionKey cityId date session) >>= \case
    Just plan -> pure (Just plan)
    Nothing -> planFromRows cityId date session

-- | The fixed plan as the confirmed trip rows say: each route's trips, their stops in the order reached (the office last
-- to the office, first from it), riders and vehicle. The road line comes from the saved base's route when it has one,
-- else the route has no shape. Nothing while no trip is confirmed.
planFromRows :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow (Maybe Plan)
planFromRows cityId date session = do
  rows <- filter (\t -> t.status `elem` [DShuttleTrip.CONFIRMED, DShuttleTrip.NO_SHOW] && isJust t.routeId && isJust t.tripId) <$> Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session
  if null rows
    then pure Nothing
    else do
      merchantOperatingCity <- QMerchantOperatingCity.findById cityId >>= fromMaybeM (MerchantOperatingCityNotFound cityId.getId)
      now <- getCurrentTime
      copy :: Maybe BaseCopy <- Redis.safeGet (baseCopyKey cityId)
      companyOf <- Map.fromList . map (\r -> (Riders.riderKey r, r.companyId)) <$> Riders.corporateRiders merchantOperatingCity
      let dir = sessionDirection session
          day = dayName date
          morning = session == DShuttleTrip.MORNING
          minutes = fromMaybe 0 . (>>= parseHHMM)
          -- when a rider's trip leaves its first stop: their stop to the office, the office from it
          departureOf t = minutes (if morning then t.stopTime else t.officeTime)
          byRoute = Map.toList (Map.fromListWith (flip (<>)) [(code, [t]) | t <- rows, Just code <- [t.routeId]])
          route (code, ts) =
            let trips = Map.fromListWith (flip (<>)) [(tid, [t]) | t <- ts, Just tid <- [t.tripId]]
                departure tid = maybe 0 (minimum . map departureOf) (Map.lookup tid trips)
                offsetOf t = minutes t.stopTime - departure (fromMaybe "" t.tripId)
                officeOffset = minimum [minutes t.officeTime - departure (fromMaybe "" t.tripId) | t <- ts]
                office = listToMaybe [PlannedStop {stopCode = fromMaybe "OFFICE" t.officeStopCode, name = fromMaybe "Office" t.officeName, lat = fromMaybe 0 t.officeLat, lon = fromMaybe 0 t.officeLon, minutesFromStart = max 0 officeOffset, isOffice = True, stopRiders = []} | t <- ts]
                pickups =
                  [ PlannedStop {stopCode = stop, name = fromMaybe stop (listToMaybe (mapMaybe (.stopName) here)), lat = fromMaybe 0 (listToMaybe (mapMaybe (.stopLat) here)), lon = fromMaybe 0 (listToMaybe (mapMaybe (.stopLon) here)), minutesFromStart = max 0 (minimum (map offsetOf here)), isOffice = False, stopRiders = map (.personId.getId) here}
                    | (stop, here) <- Map.toList (Map.fromListWith (flip (<>)) [(stop, [t]) | t <- ts, Just stop <- [t.stopCode]])
                  ]
                stops = sortOn (.minutesFromStart) pickups
                sts = if morning then stops <> maybeToList office else maybeToList office <> stops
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
  let cacheKey = "CorporateShuttle:SessionTimes:" <> cityId.getId <> ":" <> show date <> ":" <> show session
  cached :: Maybe [(UTCTime, UTCTime)] <- Redis.safeGet cacheKey
  case cached of
    Just known -> pure (listToMaybe known)
    Nothing -> do
      cfg <- SShuttleConfig.getShuttleConfig cityId
      firsts <- sessionFirstDepartures cityId [date]
      let times = [(TripRules.finaliseAt cfg departure, departure) | (d, s', departure) <- firsts, d == date, s' == session]
      -- nothing is kept while the base is still being planned (basePlanned answers nothing meanwhile), or the next five
      -- minutes would say no shuttle runs
      unless (null times) $ Redis.setExp cacheKey times 300
      pure (listToMaybe times)

-- | The plan a session is confirmed on, as its confirmed trips say (their ids carry it: <trip>-D<yyyymmdd>-<FR|DR>).
chosenPlanOf :: [DShuttleTrip.ShuttleTrip] -> Maybe Text
chosenPlanOf trips = listToMaybe (mapMaybe (.chosenPlan) (filter ((== DShuttleTrip.CONFIRMED) . (.status)) trips))

-- | The base stops nobody coming uses that session: left out of its fixed plan.
droppedStopsOf :: DShuttleTrip.ShuttleSession -> Plan -> Plan -> [Text]
droppedStopsOf session base fixed = filter (`notElem` stopsOf fixed) (stopsOf base)
  where
    dir = sessionDirection session
    stopsOf routes = nubOrd [st.stopCode | (r, _) <- routes, dir `elem` map snd (Map.elems r.tripSlots), st <- r.stops, not st.isOffice]

-- | The session's plan: the fixed one once fixed, else for the riders coming so far.
sessionPlan :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow Plan
sessionPlan merchantOperatingCity date session =
  finalisedPlan merchantOperatingCity.id date session >>= maybe (livePlan merchantOperatingCity date session) pure

-- | The base routes (their stops fixed) for the riders of that date and session: subscribed on the date, riding
-- that session that weekday and not cancelled it. Stops nobody boards or leaves at drop out and the routes are driven
-- again (comingPlan). Route and trip ids get the session's tag (CORP-NY-1-AM, CORP-NY-1-AM-0830), so a date's morning
-- and evening plans go in one feed.
livePlan :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow Plan
livePlan merchantOperatingCity date session = do
  (riders, chosen) <- sessionRiders merchantOperatingCity date session
  planForRiders merchantOperatingCity date session riders chosen

-- | livePlan for the given riders (by person id) and their chosen pickup stops: the control centre's analysis also plans
-- for every subscribed rider, cancelled or not, to compare with.
planForRiders :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Set.Set Text -> Map.Map Text Text -> Environment.Flow Plan
planForRiders merchantOperatingCity date session riders chosen = do
  planned <- basePlanned merchantOperatingCity
  moved <- rescheduledTrips merchantOperatingCity.id date session
  let day = T.toLower (show (dayOfWeek date))
      full = withChosenTrips day (sessionDirection session) moved (withChosenStops (sessionDirection session) chosen planned)
      isComing route (tid, d) r = d == day && Set.member r riders && (snd <$> Map.lookup tid route.tripSlots) == Just (sessionDirection session)
  map tag <$> comingPlan merchantOperatingCity isComing full
  where
    suffix = case session of DShuttleTrip.MORNING -> "-AM"; DShuttleTrip.EVENING -> "-PM"
    tag :: (PlannedRoute, [DPlanTrip.PlanTrip]) -> (PlannedRoute, [DPlanTrip.PlanTrip])
    tag (r, rows) =
      let code = r.routeCode <> suffix
          retag tid = code <> T.drop (T.length r.routeCode) tid
       in ( r {routeCode = code, tripSlots = Map.mapKeys retag r.tripSlots, tripRiders = Map.mapKeys (\(tid, d) -> (retag tid, d)) r.tripRiders},
            [t {DPlanTrip.tripId = retag t.tripId, DPlanTrip.routeCode = code} | t <- rows]
          )

-- | The riders of a date and session (confirmed for that day (enrolledOn), riding that session that weekday, not paused
-- and not cancelled it), and each one's stop that way: the one on their form, else the one their pass term was bought for.
sessionRiders :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow (Set.Set Text, Map.Map Text Text)
sessionRiders merchantOperatingCity date session = do
  (riders, chosen) <- sessionSubscribers merchantOperatingCity date session
  cancelled <- Set.fromList . map (.personId.getId) . filter ((== DShuttleTrip.CANCELLED) . (.status)) <$> Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession merchantOperatingCity.id date session
  pure (Set.difference riders cancelled, Map.withoutKeys chosen cancelled)

-- | sessionRiders with the riders who cancelled.
sessionSubscribers :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow (Set.Set Text, Map.Map Text Text)
sessionSubscribers merchantOperatingCity date session = do
  shuttleCfg <- SShuttleConfig.getShuttleConfig merchantOperatingCity.id
  riding <- filter (Riders.ridesOn date session) <$> Riders.corporateRiders merchantOperatingCity
  riders <- enrolledOn shuttleCfg date riding
  -- the stop a rider is at now (ops moved them for the day, or the plan put them there) wins over their leg's
  opsStops <- dayStopsOf merchantOperatingCity.id date session
  pure
    ( Set.fromList [Riders.riderKey r | (r, _) <- riders],
      Map.union opsStops (Map.fromList [(Riders.riderKey r, stop) | (r, term) <- riders, Just stop <- [Riders.stopCodeOn session r <|> (term >>= (.sourceStopCode))]])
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
-- (Trips.cancelSeatOrRun). Before the session is finalised there is no seat: a change goes through the recurring trip.
cancelSeat :: DPerson.Person -> DBooking.Booking -> Environment.Flow ()
cancelSeat person booking = do
  now <- getCurrentTime
  trip <- tripOfSeat person booking >>= fromMaybeM (BookingDoesNotExist booking.id.getId)
  unless (trip.status == DShuttleTrip.CONFIRMED) $ throwError (InvalidRequest "This shuttle ride is not booked")
  mbRide <- QRide.findActiveByRBId booking.id
  unless (changeOpen now (Just (booking.startTime, booking.startTime)) mbRide) $
    throwError (InvalidRequest "The shuttle is at your stop or on its way with you: this ride can no longer be cancelled")
  merchantOperatingCity <- QMerchantOperatingCity.findById person.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound person.merchantOperatingCityId.getId)
  Redis.withWaitAndLockRedis (sessionLockKey merchantOperatingCity.id trip.serviceDate trip.session) 300 100000 $
    Trips.cancelSeatOrRun merchantOperatingCity booking mbRide
  logInfo $ "Corporate shuttle: " <> show trip.serviceDate <> " " <> show trip.session <> ": " <> person.id.getId <> " cancelled their seat " <> booking.id.getId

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
writeTrip merchantOperatingCity date session personId change =
  Trips.findByPersonIdAndServiceDateAndSession personId date session >>= \case
    Just t -> forM (change t) $ \t' -> t'.id <$ Trips.updateByPrimaryKey t'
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
baseLegs :: SavedBase -> Day -> DShuttleTrip.ShuttleSession -> Map.Map Text Text -> Map.Map Text Text -> Map.Map Text TS.RiderLeg
baseLegs base date session chosen moved =
  Map.fromList
    [ (p.rider, leg)
      | p <- planPlaces (sessionBaseOf (dayName date) dir (withChosenTrips (dayName date) dir moved (withChosenStops dir chosen base.savedPlan))),
        Just leg <- [Map.lookup p.plannedTrip trips >>= TS.legAt p.stop]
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
-- office then their stop in the evening. A time earlier on the clock than the boarding is the next day.
rowTimes :: Seconds -> DShuttleTrip.ShuttleTrip -> Maybe (UTCTime, UTCTime)
rowTimes timeDiff t = do
  stopAt <- t.stopTime >>= parseHHMM
  officeAt <- t.officeTime >>= parseHHMM
  let (board, alight) = if t.session == DShuttleTrip.MORNING then (stopAt, officeAt) else (officeAt, stopAt)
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
  taken <- if open then seatsTaken <$> Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session else pure Map.empty
  let options = case (plan, mbLeg, place) of
        (Just p, Just leg, Just where') | open -> tripOptions vehicles timeDiff now date session p taken leg where'
        _ -> []
  pure
    RiderTripView
      { viewTrip = mbTrip,
        viewFinalised = isJust plan,
        viewLeg = mbLeg,
        viewTimes = times,
        viewCanCancel = open,
        viewCanReschedule = not (null options),
        viewDriverRide = driverRide,
        viewFare = fare
      }

-- | The rider paused the shuttle from fromDate (through mbUntil, or on): their seats on finalised sessions in those dates
-- are cancelled (a session not finalised yet just leaves them out). Gives (cancelled, kept: seats that could no longer be).
cancelTripsInPause :: DPerson.Person -> Day -> Maybe Day -> Environment.Flow (Int, Int)
cancelTripsInPause person fromDate mbUntil = do
  now <- getCurrentTime
  trips <- filter (\t -> t.status == DShuttleTrip.CONFIRMED && fromDate <= t.serviceDate && maybe True (t.serviceDate <=) mbUntil) <$> Trips.findAllOpenByPersonId person.id now
  results <- forM trips $ \trip ->
    Trips.seatBookingIdOf trip >>= \case
      Nothing -> pure False
      Just bookingId ->
        QRB.findById bookingId >>= \case
          Nothing -> pure False
          Just booking -> either (const False) (const True) <$> withTryCatch "shuttlePause:cancel" (cancelSeat person booking)
  pure (length (filter (== True) results), length (filter not results))

-- | The rider's trip a seat booking is: the trip of the seat's search (a seat is the booking of its trip's search).
-- Nothing when the booking is not a seat of the rider's.
tripOfSeat :: DPerson.Person -> DBooking.Booking -> Environment.Flow (Maybe DShuttleTrip.ShuttleTrip)
tripOfSeat person booking
  | booking.riderId /= person.id || not (Seats.isSeat booking) = pure Nothing
  | otherwise = do
    timeDiff <- SShuttleConfig.cityTimeDiff person.merchantOperatingCityId
    QSR.findById (Id.Id booking.transactionId) >>= \case
      Nothing -> pure Nothing
      Just sr -> fmap (.trip) . listToMaybe <$> Trips.loadRows timeDiff [sr]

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

-- | When the first shuttle of each session of these dates leaves, from the base routes: the session is finalised
-- finaliseBeforeSec before that.
sessionFirstDepartures :: Id.Id DMOC.MerchantOperatingCity -> [Day] -> Environment.Flow [(Day, DShuttleTrip.ShuttleSession, UTCTime)]
sessionFirstDepartures cityId dates = do
  merchantOperatingCity <- QMerchantOperatingCity.findById cityId >>= fromMaybeM (InvalidRequest ("City not found: " <> cityId.getId))
  timeDiff <- SShuttleConfig.cityTimeDiff cityId
  full <- basePlanned merchantOperatingCity
  pure
    [ (date, session, TripRules.departureAt timeDiff date (earliest * 60))
      | date <- dates,
        session <- [DShuttleTrip.MORNING, DShuttleTrip.EVENING],
        let departures =
              [ m
                | (r, rows) <- full,
                  row <- rows,
                  row.day == dayName date,
                  (snd <$> Map.lookup row.tripId r.tripSlots) == Just (sessionDirection session),
                  Just m <- [parseHHMM row.departure]
              ],
        earliest <- take 1 (sort departures)
    ]

-- | Finalise a session: everyone enrolled that day (committed, riding that weekday, not paused, covered where the city
-- requires a subscription) gets their seat on their base leg of the GIMS routes (CONFIRMED), is told their stop and time,
-- and the trips go to the driver platform as runs (Trips.sendConfirmedTrips). Once: a finalised session is left as it is.
-- Needs the base saved from GIMS and a session whose first shuttle has not left. Gives whether this call finalised it.
finaliseSession :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow Bool
finaliseSession cityId date session = do
  merchantOperatingCity <- QMerchantOperatingCity.findById cityId >>= fromMaybeM (InvalidRequest ("City not found: " <> cityId.getId))
  mbLegs <- Redis.withWaitAndLockRedis (sessionLockKey cityId date session) 300 100000 $ do
    done <- isFinalised cityId date session
    if done
      then pure Nothing
      else do
        now <- getCurrentTime
        departure <- fmap snd <$> sessionTimesOf cityId date session
        case departure of
          Nothing -> throwError (InvalidRequest "No shuttle runs this session: the GIMS routes have no trip then")
          Just leaves | leaves <= now -> throwError (InvalidRequest "This session's first shuttle has left: it can no longer be finalised")
          _ -> pure ()
        base <- loadBase merchantOperatingCity >>= fromMaybeM (InvalidRequest "Save the base from GIMS first: the riders' seats are made from it")
        (subscribed, chosen) <- sessionSubscribers merchantOperatingCity date session
        moved <- rescheduledTrips cityId date session
        let legs = Map.restrictKeys (baseLegs base date session chosen moved) subscribed
            -- a rider whose row for the date is cancelled stays off it
            confirmed leg t
              | t.status == DShuttleTrip.CANCELLED = Nothing
              | otherwise = Just (withLeg (Just leg) t) {DShuttleTrip.status = DShuttleTrip.CONFIRMED}
        allInParallel (\(rider, leg) -> changeTrip merchantOperatingCity date session (Id.Id rider) (confirmed leg)) (Map.toList legs)
        plan <- fromMaybe [] <$> planFromRows cityId date session
        Redis.setExp (sessionKey cityId date session) plan sessionTtl
        logEvent merchantOperatingCity date session "FINALISED" Nothing (show (Map.size legs) <> " riders on " <> show (length plan) <> " routes " <> show (map ((.routeCode) . fst) plan)) Nothing
        pure (Just legs)
  -- outside the session's lock, and not awaited: a push per rider, and the trips become the drivers' runs
  whenJust mbLegs $ \legs -> fork "corporateShuttle:tellRiders" $ tellRiders merchantOperatingCity date session legs
  whenJust mbLegs $ \_ -> fork "corporateShuttle:sendConfirmedTrips" $ sendRunsIfUnsent cityId date session
  pure (isJust mbLegs)

-- | Ops finalise a session from the control centre before its time: to test, or to get the runs to the drivers early.
finaliseSessionNow :: Id.ShortId DMerchant.Merchant -> Context.City -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow APISuccess
finaliseSessionNow merchantShortId opCity serviceDate session = do
  merchantOperatingCity <- findCity merchantShortId opCity
  done <- finaliseSession merchantOperatingCity.id serviceDate session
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
  whenJust mbLegs $ \legs -> fork "corporateShuttle:tellRiders" $ tellRiders merchantOperatingCity date session legs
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
tellRiders merchantOperatingCity date session legs = unless (Map.null legs) $ do
  timeDiff <- SShuttleConfig.cityTimeDiff merchantOperatingCity.id
  forM_ (Map.toList legs) $ \(rider, leg) ->
    withTryCatch "shuttleSession:notify" (tell timeDiff (Id.Id rider) leg) >>= \case
      Right () -> pure ()
      Left err -> logError ("Corporate shuttle: could not tell " <> rider <> " their trip: " <> show err)
  where
    tell timeDiff personId leg = do
      person <- QPerson.findById personId >>= fromMaybeM (InvalidRequest ("Person not found: " <> personId.getId))
      -- the ride's booking, for the app to open it as a scheduled ride
      mbBookingId <- Trips.findByPersonIdAndServiceDateAndSession personId date session >>= maybe (pure Nothing) Trips.seatBookingIdOf
      Notify.notifyShuttleTripPlanned person date (show session) leg.trip.tripId leg.atStop.name (TripRules.departureAt timeDiff date (boardingMinutes leg * 60)) mbBookingId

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
  let cityId = merchantOperatingCity.id
      plan = planOf choice plans
      emptyStops = droppedStopsOf session plans.basePlan plan
      legs = planLegs plan
  hasBase <- isJust <$> loadBase merchantOperatingCity
  when hasBase $ do
    let lost = [p.rider | p <- planPlaces plan, Map.notMember p.rider legs]
    unless (null lost) $ throwError (InternalError ("Corporate shuttle: " <> show (length lost) <> " riders of the " <> planText choice <> " plan have no stop and office on their trip"))
    existing <- Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session
    let gone = [t.personId | t <- existing, t.status /= DShuttleTrip.CANCELLED, isJust t.tripId, Map.notMember t.personId.getId legs]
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
planLegs :: Plan -> Map.Map Text TS.RiderLeg
planLegs plan = Map.fromList [(p.rider, leg) | p <- planPlaces plan, Just leg <- [Map.lookup p.plannedTrip trips >>= TS.legAt p.stop]]
  where
    trips =
      Map.fromList
        [ ( tid,
            TS.ShuttleTripStops
              { tripId = tid,
                routeCode = r.routeCode,
                company = r.passOrganizationId.getId,
                toOffice = dir == "TO_OFFICE",
                slot = fromMaybe 0 (parseHHMM slot),
                calls = [TS.TripStop {code = st.stopCode, name = st.name, lat = st.lat, lon = st.lon, minutes = tripDeparture r tid + st.minutesFromStart, office = st.isOffice} | st <- r.stops],
                vehicleServiceTier = r.vehicleServiceTier
              }
          )
          | (r, _) <- plan,
            (tid, (slot, dir)) <- Map.toList r.tripSlots
        ]

-- Publishing ----------------------------------------------------------------------------------------------------------

-- | Plan the city's routes from the interest forms and give them as the city's GTFS feed (corp_<city>), to load into the
-- GIMS editor: a new feed from the zip the first time, a reload of the feed after that.
-- Ops' edits from the console's Routes view (stops reordered, moved or taken out, the vehicle chosen) are laid over the
-- routes published, so the feed carries them; they are kept nowhere else, GIMS has them once the feed is loaded there.
publishGtfs :: Id.ShortId DMerchant.Merchant -> Context.City -> Maybe Bool -> Maybe Day -> ShuttleAPI.ShuttleRoutesPublishReq -> Environment.Flow ShuttleAPI.ShuttleRoutesPublishResp
publishGtfs merchantShortId opCity mbSubscribedOnly mbServiceDate req = do
  merchantOperatingCity <- findCity merchantShortId opCity
  planKey <- planKeyNow merchantOperatingCity
  -- for a date: its morning and evening plans (each fixed once its window closed), as one feed
  routes <-
    filter (not . null . snd) <$> case mbServiceDate of
      Just date -> concat <$> mapM (sessionPlan merchantOperatingCity date) [DShuttleTrip.MORNING, DShuttleTrip.EVENING]
      Nothing -> planCity merchantOperatingCity (fromMaybe False mbSubscribedOnly)
  when (null routes) $ throwError $ InvalidRequest "There are no routes to publish yet: no interest forms, or no company office set"
  published <- withRouteEdits merchantOperatingCity req.edits routes
  -- the base feed: who was planned on which trip is kept, for when ops have edited it and it is read back from GIMS
  when (isNothing mbServiceDate && mbSubscribedOnly /= Just True) $ do
    Redis.setExp (baseDraftKey merchantOperatingCity.id) published savedBaseTtl
    Redis.setExp (baseDraftPlanKey merchantOperatingCity.id) planKey savedBaseTtl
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
-- they were moved to, the riders of a stop taken out at the nearest stop kept), driven again, its trips leaving so as to
-- keep their slots, and running with the vehicle chosen. A stop moved is moved on every route that stops there: a stop
-- code is one place. An edit names a route published and only its pickup stops; a vehicle is one of the city's and seats
-- the route's fullest trip.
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
    forM_ e.vehicle $ \v -> do
      let load = maximum (0 : map length (Map.elems route.tripRiders))
      seats <- SShuttleConfig.seatsOf vehicles v & fromMaybeM (InvalidRequest ("Route " <> code <> ": the city's shuttles do not include " <> show v))
      when (seats < load) $ bad (show v <> " seats " <> show seats <> ", its fullest trip has " <> show load <> " riders")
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
  forM plan $ \(route, rows) -> do
    let edit = Map.lookup route.routeCode byCode
        sts = moveAll (maybe route.stops (\(stops, _) -> fromMaybe route.stops (editedStops route stops)) edit)
        changed = map spot sts /= map spot route.stops
    driven <-
      if not changed
        then pure route
        else do
          (timed, shape, meters) <- retime planner merchantOperatingCity sts
          pure (routeThrough route timed shape meters route.tripRiders)
    let vehicle = edit >>= snd
        route' = driven {vehicleServiceTier = vehicle <|> driven.vehicleServiceTier}
    when (changed || isJust vehicle) $
      logInfo ("Corporate shuttle: " <> route.routeCode <> " published with ops' edit" <> (if changed then ": stops " <> T.intercalate ", " (map (.stopCode) sts) else "") <> maybe "" ((", vehicle " <>) . show) vehicle)
    pure (route', if changed then [mkTripRow merchantOperatingCity now route.routeCode row.tripId row.day (tripDeparture route' row.tripId) row.riders | row <- rows] else rows)

-- | The route's stops as the edit has them: its pickup stops in ops' order, at their new places, the office where the
-- planner had it (first or last), and the riders of a stop left out at the nearest stop kept. Nothing when the edit has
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
  let keptCodes = map (.stopCode) kept
      apart a b = distanceBetweenInMeters (Maps.LatLong a.lat a.lon) (Maps.LatLong b.lat b.lon)
      nearest st = (.stopCode) <$> listToMaybe (sortOn (apart st) kept)
      moving = Map.fromListWith (<>) [(code, st.stopRiders) | st <- pickups, st.stopCode `notElem` keptCodes, Just code <- [nearest st]]
      withMoved = [st {stopRiders = nubOrd (st.stopRiders <> Map.findWithDefault [] st.stopCode moving)} | st <- kept]
  pure (if officeFirst then offices <> withMoved else withMoved <> offices)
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

-- | The company's stops as GIMS serves them: every stop on its routes (CORP-<ORG>-...) in the city's corporate feed. The
-- one nearest the company's office is the office stop; the rest are home-side stops. Empty until ops load a feed.
companyGimsStops :: DMOC.MerchantOperatingCity -> DPassOrganization.PassOrganization -> Environment.Flow (Maybe NandiTypes.RouteStopMappingInMemoryServer, [NandiTypes.RouteStopMappingInMemoryServer])
companyGimsStops merchantOperatingCity company = splitOfficeStop company <$> companyGimsMappings merchantOperatingCity company

-- | Every stop of every company route in GIMS, one per route it is on (a stop on two routes comes twice).
companyGimsMappings :: DMOC.MerchantOperatingCity -> DPassOrganization.PassOrganization -> Environment.Flow [NandiTypes.RouteStopMappingInMemoryServer]
companyGimsMappings merchantOperatingCity company = do
  baseUrl <- MM.getOTPRestServiceReq merchantOperatingCity.merchantId merchantOperatingCity.id
  let feedKey = SShuttleConfig.corpFeedKey merchantOperatingCity
      prefix = "CORP-" <> orgCode company.name <> "-"
      codeOf (r :: NandiTypes.RouteInfoNandi) = T.takeWhileEnd (/= ':') r.id
  routes <- filter (prefix `T.isPrefixOf`) . map codeOf <$> NandiFlow.getRoutesByGtfsId baseUrl feedKey
  concat <$> mapM (\code -> NandiFlow.getRouteStopMappingInMemoryServer baseUrl feedKey (Just code) Nothing Nothing) routes

-- | The company's stops, once each: the office stop (the one nearest its office) and the home-side stops.
splitOfficeStop :: DPassOrganization.PassOrganization -> [NandiTypes.RouteStopMappingInMemoryServer] -> (Maybe NandiTypes.RouteStopMappingInMemoryServer, [NandiTypes.RouteStopMappingInMemoryServer])
splitOfficeStop company mappings =
  let stops = Map.elems (Map.fromList [(m.stopCode, m) | (m :: NandiTypes.RouteStopMappingInMemoryServer) <- mappings])
      office = case (company.officeLat, company.officeLon) of
        (Just lat, Just lon) -> listToMaybe (sortOn (RP.metersBetween (Maps.LatLong lat lon) . (.stopPoint)) stops)
        _ -> Nothing
   in (office, filter (\m -> Just m.stopCode /= ((.stopCode) <$> office)) stops)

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
    Nothing -> sessionBaseOf day dir <$> maybe (planCity merchantOperatingCity False) (pure . (.savedPlan)) savedBase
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
        ShuttleAPI.baselineRoutes = [mkPublishedRoute vehicles (\_ _ -> Nothing) (\_ _ -> Nothing) r ts | (r, ts) <- base],
        ShuttleAPI.recomputedRoutes = [mkPublishedRoute vehicles (\_ _ -> Nothing) (\_ _ -> Nothing) r ts | (r, ts) <- maybe [] (planOf current) plans],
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

-- | One plan for the control centre: its routes (map), one row per trip with what changed against the base routes
-- (route table), and its metrics. legs: the riders' legs on this plan (with their buffers and shifts).
planView :: SShuttleConfig.Vehicles -> SessionReplanConfig -> Map.Map Text TripRun -> Text -> Plan -> Plan -> Map.Map Text [Text] -> [ShuttleAPI.ShuttleAnalysisLeg] -> ShuttleAPI.ShuttlePlanView
planView vehicles cfg runs planName base plan sources legs =
  ShuttleAPI.ShuttlePlanView
    { ShuttleAPI.plan = planName,
      ShuttleAPI.routes = [mkPublishedRoute vehicles (\_ _ -> Nothing) (\_ _ -> Nothing) r ts | (r, ts) <- plan],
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
  planned <- basePlanned merchantOperatingCity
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
            inTime limits = fillInTime planner osrmDriving merchantOperatingCity limits placeOf kind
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
          ordered = if kind == RP.ToOffice then inOrder <> [office {stopRiders = []}] else office {stopRiders = []} : inOrder
      (sts, shape, meters) <- retime planner merchantOperatingCity ordered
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
    forM_ [sessionKey, sessionPlansKey, Trips.crewKey] $ \k -> void (Redis.del (k cityId serviceDate session))
    logEvent merchantOperatingCity serviceDate session "RESET" Nothing ("Test reset: " <> show (length trips) <> " riders back on their base route, the session's plans forgotten") Nothing
  pure Success

-- History ---------------------------------------------------------------------------------------------------------------

-- | One thing that happened to a date and session (shuttle_session_event).
logEvent :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Text -> Maybe Text -> Text -> Maybe Text -> Environment.Flow ()
logEvent merchantOperatingCity date session event plan summary _details =
  logInfo ("Corporate shuttle " <> merchantOperatingCity.id.getId <> " " <> show date <> " " <> show session <> " " <> event <> maybe "" (" " <>) plan <> ": " <> summary)

-- | Ops say the base is live in GIMS: it is read back and saved (BASE, the only thing loaded into GIMS).
markSessionInGims :: Id.ShortId DMerchant.Merchant -> Context.City -> Day -> DShuttleTrip.ShuttleSession -> Text -> Environment.Flow APISuccess
markSessionInGims merchantShortId opCity serviceDate session what = do
  merchantOperatingCity <- findCity merchantShortId opCity
  unless (what == "BASE") $ throwError (InvalidRequest "Only the base is loaded into GIMS (what must be BASE): a session's riders are updated when its window closes or its plan is chosen")
  readBaseFromGims merchantOperatingCity serviceDate session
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

-- Base -----------------------------------------------------------------------------------------------------------------
-- The base routes are in GIMS (as ops left them in the GTFS editor). Who rides which is on the interest forms' rows (their
-- base route, trip and stop each way), because GIMS does not know the people: written when ops save the base, from the plan
-- the base feed was made from, and by nothing else. Every session is computed from the two, so a new or edited form moves
-- nobody until the base is saved again.

-- | The base put together: as a plan (what FR and DR are made from), its trips with their exact times, when they were read
-- from GIMS, and the planned routes GIMS did not serve when the base was saved.
data SavedBase = SavedBase {savedPlan :: Plan, savedTrips :: [TS.ShuttleTripStops], savedAt :: UTCTime, savedNotInGims :: [Text]}

-- | GIMS's base as it was last read, and who was placed on it: used between sessions, and when GIMS cannot be read. copyLines:
-- each route's road line (a maps call to make) with the stops it goes through. copyPlanKey: the plan its feed was made from
-- (planKeyNow); none when that is not known. copyTiers: the vehicle each route was planned with, for the routes ops gave none in GIMS.
data BaseCopy = BaseCopy {copyPlanKey :: Maybe Text, copyTrips :: [TS.ShuttleTripStops], copyRiders :: [(Bool, TS.RiderPlace)], copyLines :: Map.Map Text RoadLine, copyAt :: UTCTime, copyNotInGims :: [Text], copyTiers :: Maybe (Map.Map Text DVST.ServiceTierType)}
  deriving (Generic, ToJSON, FromJSON)

data RoadLine = RoadLine {lineStops :: [(Text, Int, Int)], lineShape :: [[Double]], lineMeters :: Int}
  deriving (Generic, ToJSON, FromJSON)

-- | The draft is the plan the last base feed was made from (baseDraftPlanKey: that plan's key).
baseCopyKey, baseDraftKey, baseDraftPlanKey :: Id.Id DMOC.MerchantOperatingCity -> Text
baseCopyKey cityId = "CorporateShuttle:BaseCopy:" <> plannerVersion <> ":" <> cityId.getId
baseDraftKey cityId = "CorporateShuttle:BaseDraft:" <> plannerVersion <> ":" <> cityId.getId
baseDraftPlanKey cityId = "CorporateShuttle:BaseDraftPlan:" <> plannerVersion <> ":" <> cityId.getId

savedBaseTtl :: Redis.ExpirationTime
savedBaseTtl = 30 * 24 * 3600

-- | One change of the base at a time: a copy read again for a session never replaces one ops saved meanwhile. Taken inside a
-- session's lock, never the other way round.
withBaseLock :: DMOC.MerchantOperatingCity -> Environment.Flow a -> Environment.Flow a
withBaseLock merchantOperatingCity = Redis.withWaitAndLockRedis ("CorporateShuttle:SaveBase:Lock:" <> merchantOperatingCity.id.getId) 300 100000

-- | The routes every session is computed from: the base, or (until it is first saved from GIMS) the interest forms' plan.
basePlanned :: DMOC.MerchantOperatingCity -> Environment.Flow Plan
basePlanned merchantOperatingCity = loadBase merchantOperatingCity >>= maybe (planCity merchantOperatingCity False) (pure . (.savedPlan))

-- | The base, when it was made from this plan (its key): the routes as GIMS has them, read again once the copy is a day old,
-- with their riders from the forms. Nothing when the base was made from another plan, or is not saved yet.
baseMadeFrom :: DMOC.MerchantOperatingCity -> Text -> Environment.Flow (Maybe Plan)
baseMadeFrom merchantOperatingCity planKey = do
  let copyKey = baseCopyKey merchantOperatingCity.id
  copy :: Maybe BaseCopy <- Redis.safeGet copyKey
  now <- getCurrentTime
  case copy of
    Just known | known.copyPlanKey == Just planKey -> do
      when (diffUTCTime now known.copyAt > 24 * 3600) . void $ refreshBase merchantOperatingCity
      Redis.expire copyKey savedBaseTtl
      fmap (.savedPlan) <$> loadBase merchantOperatingCity
    _ -> pure Nothing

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

-- | Before a session is computed: the base is read from GIMS again, so what ops changed there counts. When GIMS cannot be
-- read, or no longer has a stop someone rides from, the last copy stays (everyone has a place on it) and the answer says why.
refreshBase :: DMOC.MerchantOperatingCity -> Environment.Flow (Maybe Text)
refreshBase merchantOperatingCity = withBaseLock merchantOperatingCity $ do
  shuttleRiders <- Riders.corporateRiders merchantOperatingCity
  old :: Maybe BaseCopy <- Redis.safeGet (baseCopyKey merchantOperatingCity.id)
  let riders = maybe (baseRidersOf shuttleRiders) (.copyRiders) old
  if null riders
    then pure Nothing
    else do
      fresh <- copyFromGims merchantOperatingCity shuttleRiders riders old
      case (fresh, old) of
        (Right (copy, []), _) -> Nothing <$ Redis.setExp (baseCopyKey merchantOperatingCity.id) copy savedBaseTtl
        (Right (_, unplaced), Just _) -> keepOld . ("no trip with a free seat stops there any more for " <>) =<< describeUnplaced [] unplaced
        (Left err, Just _) -> keepOld err
        (Right (_, unplaced), Nothing) -> do
          who <- describeUnplaced [] unplaced
          throwError (InvalidRequest ("The base in GIMS has no trip with a free seat for " <> who))
        (Left err, Nothing) -> throwError (InvalidRequest err)
  where
    keepOld why = do
      logError ("Corporate shuttle: the base was not read again, the last copy is used: " <> why)
      pure (Just why)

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
      pure (Right (copy {copyRiders = copy.copyRiders <> others, copyPlanKey = old >>= (.copyPlanKey), copyTiers = old >>= (.copyTiers)}, unplaced))

-- | The riders placed on the base trips (each way on its own), with the routes' road lines: a route's old line while its
-- stops are the same, else driven again.
placeOnBase :: DMOC.MerchantOperatingCity -> [(Text, (Text, Bool, Int))] -> [TS.ShuttleTripStops] -> [(Bool, TS.RiderPlace)] -> Map.Map Text RoadLine -> [Text] -> Environment.Flow (BaseCopy, [TS.RiderPlace])
placeOnBase merchantOperatingCity kinds trips riders oldLines notInGims = do
  now <- getCurrentTime
  planner <- getPlannerConfig merchantOperatingCity
  let place way = TS.placeRiders planner.seats kinds trips [p | (w, p) <- riders, w == way]
      (morning, morningLeft) = place True
      (evening, eveningLeft) = place False
      placed = [(way, TS.RiderPlace {rider, plannedTrip = leg.trip.tripId, stop = leg.atStop.code}) | (way, legs) <- [(True, morning), (False, evening)], (rider, leg) <- Map.toList legs]
      routes = Map.toList (Map.fromList [(t.routeCode, t) | t <- trips])
      lineOf (code, t) = case Map.lookup code oldLines of
        Just line | line.lineStops == lineSpots (callStops t) -> pure (code, line)
        _ -> (\(_, shape, meters) -> (code, RoadLine {lineStops = lineSpots (callStops t), lineShape = shape, lineMeters = meters})) <$> retime planner merchantOperatingCity (callStops t)
  roadLines <- inParallel lineOf routes
  when (length roadLines /= length routes) $ throwError (InternalError "Corporate shuttle: some base routes' road lines could not be made")
  pure (BaseCopy {copyPlanKey = Nothing, copyTrips = trips, copyRiders = placed, copyLines = Map.fromList roadLines, copyAt = now, copyNotInGims = notInGims, copyTiers = Nothing}, morningLeft <> eveningLeft)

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
      ridersOn t = [(p, nubOrd (map (T.toLower . show) r.trip.trip.daysOfWeek)) | (way, p) <- copy.copyRiders, p.plannedTrip == t.tripId, isJust (TS.legAt p.stop t), Just r <- [Map.lookup p.rider riderOf], r.companyId.getId == t.company, rides way r]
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
      plan = [built | (code, ts@(t : _)) <- routes, let built = build code ts t, not (Map.null (fst built).tripRiders)]
      -- a trip whose route has no tag in GIMS gets the route's planned vehicle
      tierByCode = Map.fromList [(r.routeCode, routeTier vehicles r) | (r, _) <- plan]
  pure
    SavedBase
      { savedPlan = plan,
        savedTrips = [t {TS.vehicleServiceTier = t.vehicleServiceTier <|> Map.lookup t.routeCode tierByCode} | t <- copy.copyTrips],
        savedAt = copy.copyAt,
        savedNotInGims = copy.copyNotInGims
      }

-- | "Base is in GIMS": the base routes as GIMS serves them now become the base, and the riders of the plan the feed was made
-- from get their base route, trip and stop on their form's row: each on their planned trip while it still stops at their
-- stop, else on the trip ops moved their stop to. Riders whose stop is on no trip are left off and named in the history.
readBaseFromGims :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow ()
readBaseFromGims merchantOperatingCity serviceDate session = do
  let cityId = merchantOperatingCity.id
  kept <- Redis.safeGet (baseDraftKey cityId)
  -- which plan the base is made from: the draft's, else the one made now
  planKey <- if isJust kept then Redis.safeGet (baseDraftPlanKey cityId) else Just <$> planKeyNow merchantOperatingCity
  handPlaced <- handPlacedOf merchantOperatingCity
  draft <- maybe (planCity merchantOperatingCity False) (withHandPlacedFor merchantOperatingCity handPlaced) kept
  let kinds = tripKinds draft
      ridersWay way = map (way == "TO_OFFICE",) (planPlaces (filter (\(r, _) -> way `elem` map snd (Map.elems r.tripSlots)) draft))
      draftLines = Map.fromList [(r.routeCode, RoadLine {lineStops = lineSpots r.stops, lineShape = r.shape, lineMeters = r.distanceMeters}) | (r, _) <- draft]
  (trips, missing) <- tripsFromGims merchantOperatingCity [(tid, (company, toOffice)) | (tid, (company, toOffice, _)) <- kinds] >>= either (throwError . InvalidRequest) pure
  when (null trips) $ throwError (InvalidRequest ("GIMS serves none of the base trips of " <> SShuttleConfig.corpFeedKey merchantOperatingCity <> ": load the base feed into GIMS and commit it first"))
  (placed, unplaced) <- placeOnBase merchantOperatingCity kinds trips (ridersWay "TO_OFFICE" <> ridersWay "FROM_OFFICE") draftLines (nubOrd [r.routeCode | (r, _) <- draft, all (`elem` missing) (Map.keys r.tripSlots)])
  let copy = placed {copyPlanKey = planKey, copyTiers = Just (Map.fromList [(r.routeCode, tier) | (r, _) <- draft, Just tier <- [r.vehicleServiceTier]])}
  riders <- Riders.corporateRiders merchantOperatingCity
  withBaseLock merchantOperatingCity $ do
    saveBasePlaces riders copy
    Redis.setExp (baseCopyKey cityId) copy savedBaseTtl
  -- a finalised session keeps its routes: the new base counts from the next session to be finalised
  leftOff <- if null unplaced then pure "" else describeUnplaced draft unplaced
  let count way = length (filter ((== way) . fst) copy.copyRiders)
  logEvent
    merchantOperatingCity
    serviceDate
    session
    "BASE_IN_GIMS"
    Nothing
    ( "Base saved from GIMS: " <> show (length trips) <> " trips, " <> show (count True) <> " morning and " <> show (count False) <> " evening riders"
        <> (if null missing then "" else "; trips not in GIMS: " <> T.intercalate ", " missing)
        <> (if null unplaced then "" else "; left off, their stop is on no trip with a free seat: " <> leftOff)
    )
    (Just (TE.decodeUtf8 (BL.toStrict (A.encode (A.object ["routes" A..= Map.fromList [(t.tripId, map (.name) t.calls) | t <- trips], "tripsNotInGims" A..= missing, "ridersLeftOff" A..= map (.rider) unplaced])))))

-- | Every rider's legs get their base route, trip and stop (none when they are not on the base that way). Only legs whose
-- place changes are written.
saveBasePlaces :: [Riders.ShuttleRider] -> BaseCopy -> Environment.Flow ()
saveBasePlaces riders copy = allInParallel save riders
  where
    routeOf = Map.fromList [(t.tripId, t.routeCode) | t <- copy.copyTrips]
    placeOf = Map.fromList [((way, p.rider), p) | (way, p) <- copy.copyRiders]
    place way r = do
      p <- Map.lookup (way, Riders.riderKey r) placeOf
      route <- Map.lookup p.plannedTrip routeOf
      pure (route, p.plannedTrip, p.stop)
    save listed = do
      -- the rider's legs as they are now: a list can miss a change written a moment ago
      r <- fromMaybe listed <$> Riders.riderOf listed.personId
      forM_ [(True, DShuttleTrip.MORNING), (False, DShuttleTrip.EVENING)] $ \(way, session) ->
        forM_ (Riders.legOn session r) $ \l -> do
          let new = place way r
          unless (Riders.basePlaceOn session r == new) $ Store.setBasePlacement l new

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

-- | Run GIMS on riders' stop requests before ops review them: the city is planned as if the requests were approved (a
-- trial plan: the routes, the GTFS feed and the base are left as they are), and each rider gets the routes and stop it
-- puts them on, or why it does not serve them. While it is planning it says so (the control centre asks again).
gimsCheckRequests :: Id.ShortId DMerchant.Merchant -> Context.City -> ShuttleAPI.ShuttleStopGimsCheckReq -> Environment.Flow ShuttleAPI.ShuttleStopGimsCheckResp
gimsCheckRequests merchantShortId opCity req = do
  when (null req.personIds) $ throwError (InvalidRequest "Pick the requests to run GIMS on")
  merchantOperatingCity <- findCity merchantShortId opCity
  let riders = nubOrd (map (.getId) req.personIds)
  (planned, unservedList) <- planTrial merchantOperatingCity (Set.fromList riders)
  let unserved = Map.fromList (map (\u -> (u.unservedRider, u)) unservedList)
  pure
    ShuttleAPI.ShuttleStopGimsCheckResp
      { ShuttleAPI.results =
          [ ShuttleAPI.ShuttleStopGimsCheckItem
              { ShuttleAPI.personId = Id.Id rider,
                ShuttleAPI.served = not (null routes),
                ShuttleAPI.routes = routes,
                -- a rider served only some of the way (one slot, one direction) keeps the planner's reason for the rest
                ShuttleAPI.reason = (.unservedReason) <$> u <|> (if null routes then Just "NOT_PLANNED" else Nothing),
                ShuttleAPI.detail = (.unservedDetail) <$> u
              }
            | rider <- riders,
              let routes = gimsRoutesOf planned rider
                  u = Map.lookup rider unserved
          ]
      }

-- | The trial plan's routes that carry the rider, with the stop they board or leave at and their trips' slots.
gimsRoutesOf :: [(PlannedRoute, [DPlanTrip.PlanTrip])] -> Text -> [ShuttleAPI.ShuttleStopGimsRoute]
gimsRoutesOf planned rider =
  [ ShuttleAPI.ShuttleStopGimsRoute
      { ShuttleAPI.routeCode = r.routeCode,
        ShuttleAPI.routeName = r.name,
        ShuttleAPI.stopCode = st.stopCode,
        ShuttleAPI.stopName = st.name,
        ShuttleAPI.slots = sort (nubOrd [slot | ((tid, _), ids) <- Map.toList r.tripRiders, rider `elem` ids, Just (slot, _) <- [Map.lookup tid r.tripSlots]])
      }
    | (r, _) <- planned,
      st <- r.stops,
      not st.isOffice,
      rider `elem` st.stopRiders
  ]

-- | Each company's stop mode in the dashboard's city: any location or GIMS stops, and whether it follows the city's.
companyStopModes :: Id.ShortId DMerchant.Merchant -> Context.City -> Environment.Flow ShuttleAPI.ShuttleCompanyStopModeListResp
companyStopModes merchantShortId opCity = do
  merchantOperatingCity <- findCity merchantShortId opCity
  mbCfg <- SShuttleConfig.findShuttleConfig merchantOperatingCity.id
  companies <- filter (\c -> not (null c.emailDomains)) <$> QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id DPassType.RegularPass
  pure
    ShuttleAPI.ShuttleCompanyStopModeListResp
      { ShuttleAPI.companies =
          [ ShuttleAPI.ShuttleCompanyStopModeItem
              { ShuttleAPI.passOrganizationId = c.id,
                ShuttleAPI.companyName = c.name,
                ShuttleAPI.allowAnyLocation = SShuttleConfig.allowsAnyLocation mbCfg c,
                ShuttleAPI.cityDefault = isNothing c.shuttleAllowAnyLocation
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
-- Ops type one date and session's routes in (control centre): each route's stops, the riders each stop serves (by mobile
-- number) and the driver who drives it. The riders' trips are written CONFIRMED on those routes (chosenPlan
-- MANUAL) and the trips go to the driver platform as runs handed to those drivers; from then on a run is tracked as any
-- other. The session is manual from then on: the job no longer schedules, finalises, confirms or sends it, and everyone
-- else in it rides no shuttle (CANCELLED).

manualPlan :: Text
manualPlan = Trips.manualPlan

-- | Whether ops typed the session's routes in (FinaliseShuttleSessions leaves such a session alone).
isManualSession :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow Bool
isManualSession cityId date session =
  any ((== Just manualPlan) . (.chosenPlan)) <$> Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session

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
                      riders = [ShuttleAPI.ShuttleManualRider {name = T.strip rd.name, mobileNumber = T.strip rd.mobileNumber} | rd <- st.riders]
                    }
                  | st <- r.stops
                ]
            }
          | r <- req.routes
        ]
      codes = map (.routeCode) routes
      manualTripId code = "MANUAL-" <> code <> (case session of DShuttleTrip.MORNING -> "-AM"; DShuttleTrip.EVENING -> "-PM")
      riderNumbers = [rd.mobileNumber | r <- routes, st <- r.stops, rd <- st.riders]
      nameOf = Map.fromList [(rd.mobileNumber, rd.name) | r <- routes, st <- r.stops, rd <- st.riders]
      repeated = Map.keys (Map.filter (> (1 :: Int)) (Map.fromListWith (+) [(n, 1) | n <- riderNumbers]))
  when (null routes) $ throwError (InvalidRequest "Add at least one route")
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
        when (T.null rd.name || T.null rd.mobileNumber) $ throwError (InvalidRequest $ "Route " <> r.routeCode <> ", stop " <> st.name <> ": every rider needs a name and a mobile number")
  unless (null repeated) $ throwError (InvalidRequest $ "Riders on more than one stop: " <> T.intercalate ", " repeated)
  merchant <- QMerchant.findById merchantOperatingCity.merchantId >>= fromMaybeM (MerchantNotFound merchantOperatingCity.merchantId.getId)
  -- every rider must already have an app account: a number with none rejects the request before any trip is written
  found <- forM (nubOrd riderNumbers) $ \n -> do
    numberHash <- getDbHash n
    (,) n <$> QPerson.findByMobileNumberAndMerchantId "+91" numberHash merchant.id
  let missing = [Map.findWithDefault n n nameOf <> " (" <> n <> ")" | (n, Nothing) <- found]
  unless (null missing) $ throwError (InvalidRequest $ "No rider account for: " <> T.intercalate ", " missing)
  let personOf = Map.fromList [(n, p.id) | (n, Just p) <- found]
  let legs =
        [ (pid, r, stopCode, st)
          | r <- routes,
            (i, st) <- zip [1 :: Int ..] r.stops,
            let stopCode = r.routeCode <> "-S" <> show i,
            rd <- st.riders,
            Just pid <- [Map.lookup rd.mobileNumber personOf]
        ]
      riding = Set.fromList [pid | (pid, _, _, _) <- legs]
  res <- Redis.withWaitAndLockRedis (sessionLockKey merchantOperatingCity.id date session) 300 100000 $ do
    rows <- Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession merchantOperatingCity.id date session
    -- a manual route sent before and gone now: its runs go on the driver platform
    let goneTrips = nubOrd [tid | t <- rows, t.chosenPlan == Just manualPlan, Just tid <- [t.tripId], tid `notElem` map (manualTripId . (.routeCode)) routes]
    Trips.dropSessionRuns merchantOperatingCity date goneTrips
    allInParallel
      (\t -> changeTrip merchantOperatingCity date session t.personId (\x -> Just (withLeg Nothing x) {DShuttleTrip.status = DShuttleTrip.CANCELLED, DShuttleTrip.chosenPlan = Just manualPlan, DShuttleTrip.bppRideId = Nothing}))
      [t | t <- rows, not (Set.member t.personId riding)]
    -- the rows written, by id: the runs are made from them, read back by their key (seen at once, before they reach
    -- the database)
    seatIds <-
      catMaybes
        <$> writeAllInParallel
          ( \(pid, r, stopCode, st) -> writeTrip merchantOperatingCity date session pid $ \x ->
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
    Trips.sendManualTrips merchantOperatingCity date session seatIds [(manualTripId r.routeCode, r.driverMobileNumber) | r <- routes]
  pure
    ShuttleAPI.ShuttleManualRunsResp
      { trips = [ShuttleAPI.ShuttleManualTrip {routeCode = r.routeCode, tripId = manualTripId r.routeCode, driverName = r.driverName, riders = length [() | (_, lr, _, _) <- legs, lr.routeCode == r.routeCode]} | r <- routes],
        created = res.created,
        existing = res.existing,
        newRiders = [],
        failures = res.failures
      }

-- Routes as GIMS has them ------------------------------------------------------------------------------------------------
-- Ops edit a route's stops in the GIMS editor, and set the vehicle it runs with as its route tag (a service tier); the base
-- read from GIMS carries both.

-- | A session plan's route code without the session's tag (CORP-NY-1-AM -> CORP-NY-1).
baseRouteCode :: Text -> Text
baseRouteCode code = fromMaybe code (T.stripSuffix "-AM" code <|> T.stripSuffix "-PM" code)

-- | A session plan's trip id without the session's tag (CORP-NY-1-AM-0830 -> CORP-NY-1-0830).
baseTripId :: Text -> Text
baseTripId = T.replace "-PM-" "-" . T.replace "-AM-" "-"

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
    (timed, shape, meters) <- retime planner merchantOperatingCity (insertCheapest new route.stops)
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
-- when they cannot be seated there.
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
-- other trips that way. Nothing when the rider does not ride that way, the route has no such stop (a stop ops made is put
-- on it first, withHandStop) or trip, or no vehicle is free to seat one more. The route keeps its vehicle (ops may have set it in GIMS) while it seats them, else it gets the
-- smallest larger one still free in each of its slots.
placeByHand :: SShuttleConfig.Vehicles -> (Text -> Text -> Text -> Int -> Int -> DPlanTrip.PlanTrip) -> Map.Map Text Rider -> Plan -> (Text, Bool, HandLeg) -> Maybe Plan
placeByHand vehicles mkRow riders plan (rider, toOffice, leg) = do
  r <- Map.lookup rider riders
  wanted <- if toOffice then r.toOffice else r.fromOffice
  (route, _) <- find ((== leg.handRoute) . (.routeCode) . fst) plan
  guard (any (\st -> not st.isOffice && st.stopCode == leg.handStop) route.stops)
  tid <- nearestTrip dir wanted route
  -- only the days they ride count
  let aboard = maximum (0 : [length (filter (/= rider) ids) | ((t, d), ids) <- Map.toList route.tripRiders, t == tid, d `elem` r.riderDays])
  tier <- vehicleWith route (aboard + 1)
  pure (map (move tier tid r.riderDays) plan)
  where
    dir = if toOffice then "TO_OFFICE" else "FROM_OFFICE"
    vehicleWith route load
      | load <= SShuttleConfig.vehicleSeats vehicles route.vehicleServiceTier = Just route.vehicleServiceTier
      | otherwise = Just . (.serviceTier) <$> find (\v -> v.seats >= load && maybe True (freeFor route v.serviceTier) v.count) vehicles
    freeFor :: PlannedRoute -> DVST.ServiceTierType -> Int -> Bool
    freeFor route tier count =
      let slots = Map.elems route.tripSlots
          inUse = [s | (x, _) <- plan, x.routeCode /= route.routeCode, x.vehicleServiceTier == Just tier, s <- Map.elems x.tripSlots]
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

-- | The route's trip that way whose slot is nearest the minutes.
nearestTrip :: Text -> Int -> PlannedRoute -> Maybe Text
nearestTrip dir minutes route = fst <$> listToMaybe (sortOn snd [(t, abs (s - minutes)) | (t, (slot, d)) <- Map.toList route.tripSlots, d == dir, Just s <- [parseHHMM slot]])

-- | The route's timetable rows for its trips' riders as they are now: one per trip and day with riders.
recount :: (Text -> Text -> Text -> Int -> Int -> DPlanTrip.PlanTrip) -> PlannedRoute -> [DPlanTrip.PlanTrip] -> [DPlanTrip.PlanTrip]
recount mkRow route rows =
  [ maybe (mkRow route.routeCode tid day (tripDeparture route tid) (length ids)) (\row -> row {DPlanTrip.riders = length ids}) (find (\row -> row.tripId == tid && row.day == day) rows)
    | ((tid, day), ids) <- Map.toList route.tripRiders
  ]

-- | Ops' decisions on riders' requests, saved together: routes picked by hand (each the rider's place one way), requests
-- rejected (the rider sees the note), rejections taken back, trips edited by ops (times, days, vehicle), and leaves.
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
      -- the rider's request waiting for ops, or rejected
      openRequest pid = do
        t <- Store.riderRequest <$> Store.riderTrips pid >>= fromMaybeM (InvalidRequest ("No open request of " <> pid.getId))
        unless (t.trip.merchantOperatingCityId == cityId) $ throwError (InvalidRequest (pid.getId <> " rides in another city"))
        pure t
      -- what a rejection ends: the rider's open request, else (an approved rider in the list) their trip in force, which
      -- takes them off the programme
      rejectionTarget pid = do
        versions <- Store.riderTrips pid
        t <-
          (Left <$> Store.riderRequest versions) <|> (Right <$> find ((== DRT.APPROVED) . (.trip.status)) versions)
            & fromMaybeM (InvalidRequest ("No request or approved trip of " <> pid.getId))
        unless ((either (.trip) (.trip) t).merchantOperatingCityId == cityId) $ throwError (InvalidRequest (pid.getId <> " rides in another city"))
        pure t
  -- every decision's target is resolved before anything is written, so one bad id saves nothing
  changes <- forM req.preferences $ \p -> (p.personId,) <$> preferenceChange p
  changeTargets <- forM changes $ \(pid, change) -> (pid,change,) <$> inForce pid
  assigned <- forM (nubOrd (map (.personId) req.assignments)) inForce
  legs <- handLegsOf merchantOperatingCity (Map.fromList [(r.personId, r) | r <- assigned]) req.assignments
  rejections <- forM req.rejections $ \r -> (r,) <$> rejectionTarget r.personId
  reconsiders <- forM req.reconsiders openRequest
  leaves <- forM req.leaves $ \l -> (l,) <$> inForce l.personId
  forM_ changeTargets $ \(pid, change, r) -> do
    change r
    resetOpenTrips pid
  forM_ rejections $ \(r, target) -> do
    let note = T.strip r.note
    t <- case target of
      Left request -> Store.reject request note $> request
      Right approved -> do
        Store.endByOps approved note
        resetOpenTrips r.personId
        pure approved
    let asked = Store.legIn DRTL.TO_HUB t <|> listToMaybe t.legs
    withTryCatch "shuttleRequest:notify" (QPerson.findById r.personId >>= mapM_ (\person -> Notify.notifyShuttleStopReviewed person False (asked >>= (.leg.stopCode)) (asked >>= (.leg.stopName)))) >>= \case
      Right () -> pure ()
      Left err -> logError ("Corporate shuttle: could not tell " <> r.personId.getId <> " their request was rejected: " <> show err)
  forM_ reconsiders $ \t ->
    when (t.trip.status == DRT.REJECTED) $ Store.reconsider t
  forM_ leaves $ \(l, r) -> do
    Store.pause r.trip l.fromDate (Just l.toDate)
    person <- QPerson.findById l.personId >>= fromMaybeM (PersonNotFound l.personId.getId)
    (cancelled, kept) <- cancelTripsInPause person (max today l.fromDate) (Just l.toDate)
    logInfo ("Corporate shuttle: " <> l.personId.getId <> " on leave " <> show l.fromDate <> " to " <> show l.toDate <> " (" <> l.reason <> "): " <> show cancelled <> " trips cancelled, " <> show kept <> " kept")
  unless (null legs) $ placeOnRoutes merchantOperatingCity legs
  logInfo $
    "Corporate shuttle: decisions saved: " <> show (length legs) <> " routes picked, " <> show (length req.rejections) <> " rejected, " <> show (length req.reconsiders) <> " reconsidered, "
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

-- | Each route picked by hand as the rider's place one way: checked against the base saved from GIMS when there is one (the
-- route's trip that way stopping there, nearest the rider's time), else against the planned routes. A stop ops make
-- themselves gets its code from where it is (spotCode) and its name from its road when ops give none; it is checked
-- against the route only (no base has it yet: the route gets it when planned next, the base when published and saved
-- from GIMS again), so it has no base trip.
handLegsOf :: DMOC.MerchantOperatingCity -> Map.Map (Id.Id DPerson.Person) Riders.ShuttleRider -> [ShuttleAPI.ShuttleRouteAssignment] -> Environment.Flow [(Text, Bool, HandLeg, Maybe Text)]
handLegsOf _ _ [] = pure []
handLegsOf merchantOperatingCity riders assignments = do
  vehicles <- SShuttleConfig.getVehicles merchantOperatingCity.id
  companies <- Riders.corporateCompanies merchantOperatingCity.id
  copy :: Maybe BaseCopy <- Redis.safeGet (baseCopyKey merchantOperatingCity.id)
  plan <- if isJust copy then pure [] else planCity merchantOperatingCity False
  legs <- forM assignments $ \a -> do
    r <- Map.lookup a.personId riders & fromMaybeM (InvalidRequest ("No approved recurring trip for " <> a.personId.getId))
    let toOffice = a.session == DShuttleTrip.MORNING
        dir = sessionDirection a.session
        code = T.strip a.routeCode
        wanted = Riders.minutesOn a.session r
        bad :: Text -> Environment.Flow b
        bad why = throwError (InvalidRequest ("Cannot put " <> a.personId.getId <> " on " <> code <> ": " <> why))
        nearest = fmap fst . listToMaybe . sortOn snd . map (\(t, s) -> (t, maybe 0 (abs . subtract s) wanted))
    unless (isJust wanted) $ bad "their trip has no leg that way"
    leg <- case (mfilter (not . T.null) (T.strip <$> a.stopCode), a.newStop) of
      (Just stop, Nothing) -> pure (HandLeg code stop Nothing)
      (Nothing, Just s) -> do
        unless (abs s.lat <= 90 && abs s.lon <= 180) $ bad "the new stop is not on the map"
        company <- find ((== r.companyId) . (.id)) companies & fromMaybeM (InvalidRequest (a.personId.getId <> " rides for a company this city does not have"))
        name <- maybe (placeLabel Nothing merchantOperatingCity (Maps.LatLong s.lat s.lon)) pure (mfilter (not . T.null) (T.strip <$> s.name))
        pure (HandLeg code (spotCode (orgCode company.name) s.lat s.lon) (Just (name, s.lat, s.lon)))
      _ -> bad "name one of its stops, or place a new one"
    let stop = leg.handStop
    case (copy, leg.handPlace) of
      (Just c, Just _) -> do
        unless (any (\t -> t.routeCode == code && t.toOffice == toOffice) c.copyTrips) $ bad "the base has no trip of that route that way"
        pure (a.personId.getId, toOffice, leg, Nothing)
      (Just c, Nothing) -> case nearest [(t.tripId, t.slot) | t <- c.copyTrips, t.routeCode == code, t.toOffice == toOffice, isJust (TS.legAt stop t)] of
        Just tid -> pure (a.personId.getId, toOffice, leg, Just tid)
        Nothing -> bad ("the base has no trip of that route that way stopping at " <> stop)
      (Nothing, _) -> case find ((== code) . (.routeCode) . fst) plan of
        Nothing -> bad "no such route"
        Just (r', _) -> do
          unless (isJust leg.handPlace || any (\st -> not st.isOffice && st.stopCode == stop) r'.stops) $ bad ("the route does not stop at " <> stop)
          unless (dir `elem` map snd (Map.elems r'.tripSlots)) $ bad "the route does not run that way"
          pure (a.personId.getId, toOffice, leg, Nothing)
  -- the seats are checked with everyone in the request on their new route
  case copy of
    Just c -> do
      let moving = Set.fromList [(way, rider) | (rider, way, _, _) <- legs]
      forM_ (nubOrd [(tid, way, leg.handRoute) | (_, way, leg, Just tid) <- legs]) $ \(tid, way, code) -> do
        let tier = join (listToMaybe [t.vehicleServiceTier | t <- c.copyTrips, t.tripId == tid]) <|> (Map.lookup code =<< c.copyTiers)
            staying = [p.rider | (w, p) <- c.copyRiders, w == way, p.plannedTrip == tid, Set.notMember (w, p.rider) moving]
            joining = nubOrd [rider | (rider, w, _, Just t) <- legs, w == way, t == tid]
        when (length staying + length joining > SShuttleConfig.vehicleSeats vehicles tier) $
          throwError (InvalidRequest ("Cannot put " <> T.intercalate ", " joining <> " on " <> code <> ": its vehicle does not have the seats"))
    Nothing -> do
      now <- getCurrentTime
      planner <- getPlannerConfig merchantOperatingCity
      let byId = Map.fromList [(r.riderId, r) | r <- Riders.plannerRiders (Map.elems riders)]
          place p (rider, way, leg, _)
            | Map.notMember rider byId = pure p
            | otherwise =
              placeByHandOn planner vehicles merchantOperatingCity now byId p (rider, way, leg)
                >>= fromMaybeM (InvalidRequest ("Cannot put " <> rider <> " on " <> leg.handRoute <> ": no vehicle is free to seat one more"))
      void $ foldM place plan legs
  pure legs

-- | The riders on the routes ops picked (kept beside the plans), and on the saved base at once when there is one: their
-- place in the base copy and their leg's base route, trip and stop that way, as saving the base writes them. A base that
-- then seats everyone who rides is the plan for the trips as they are now (its plan key): the routes shown are its, and not
-- a plan made again from scratch, which would differ from the rides made from the base.
placeOnRoutes :: DMOC.MerchantOperatingCity -> [(Text, Bool, HandLeg, Maybe Text)] -> Environment.Flow ()
placeOnRoutes merchantOperatingCity legs = do
  let cityId = merchantOperatingCity.id
  forM_ legs $ \(rider, way, leg, _) -> setHandPlace (Id.Id rider) way (Just leg)
  let onBase = [(way, TS.RiderPlace {rider, plannedTrip = tid, stop = leg.handStop}) | (rider, way, leg, Just tid) <- legs]
  unless (null onBase) $
    withBaseLock merchantOperatingCity $ do
      copy :: BaseCopy <- Redis.safeGet (baseCopyKey cityId) >>= fromMaybeM (InvalidRequest "The base changed meanwhile: save the decisions again")
      shuttleRiders <- Riders.corporateRiders merchantOperatingCity
      planKey <- planKeyNow merchantOperatingCity
      let replaced = Set.fromList [(way, p.rider) | (way, p) <- onBase]
          placed = [x | x@(way, p) <- copy.copyRiders, Set.notMember (way, p.rider) replaced] <> onBase
          seated way r = any (\(w, p) -> w == way && p.rider == Riders.riderKey r && any (\t -> t.tripId == p.plannedTrip && isJust (TS.legAt p.stop t)) copy.copyTrips) placed
          everyoneSeated = and [seated (session == DShuttleTrip.MORNING) r | r <- shuttleRiders, session <- [DShuttleTrip.MORNING, DShuttleTrip.EVENING], Riders.ridesWay session r]
          copy' = copy {copyRiders = placed, copyPlanKey = if everyoneSeated then Just planKey else copy.copyPlanKey}
          riders = Set.fromList [p.rider | (_, p) <- onBase]
      -- the plan made from scratch meanwhile, and who it did not serve, no longer stand
      when (everyoneSeated && copy.copyPlanKey /= Just planKey) $ do
        void (Redis.del planKey)
        logInfo ("Corporate shuttle: the base seats every rider now, it is the plan " <> planKey)
      saveBasePlaces (filter (\r -> Set.member (Riders.riderKey r) riders) shuttleRiders) copy'
      Redis.setExp (baseCopyKey cityId) copy' savedBaseTtl

-- Ops' changes to a session's rides (control centre, Rides view) --------------------------------------------------------
-- Before the session's plan is confirmed its riders are on their base routes (SCHEDULED): ops can take riders off (absent,
-- a company's day off), cancel a trip for them, and move a rider to another base trip or stop for the day (kept beside the
-- session, as a rider's reschedule is, so FR and DR keep it). Once confirmed, the plan is changed in place: riders off and
-- on its trips (guests too), a trip's time or driver changed, a trip not run, no-shows marked; a trip whose time or driver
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
      onlyNoShows = null req.absent && null req.reschedules && null req.placements && null req.crew && null req.cancellations && null req.offDays
  timeDiff <- SShuttleConfig.cityTimeDiff cityId
  now <- getCurrentTime
  when (date < TripRules.localDay timeDiff now && not onlyNoShows) $ throwError (InvalidRequest "A past session's rides cannot be changed, only its no-shows marked")
  reschedules <- forM req.reschedules $ \r -> (tripRefOf r.routeCode r.tripId r.slot,) <$> (parseHHMM (T.strip r.firstPickup) & fromMaybeM (InvalidRequest ("A trip's new start " <> r.firstPickup <> " is not HH:MM")))
  forM_ req.crew $ \c -> unless (validMobile c.driverMobileNumber && not (T.null (T.strip c.driverName))) $ throwError (InvalidRequest ("A trip's driver needs their name and a 10-digit mobile number: " <> describeRef (tripRefOf c.routeCode c.tripId c.slot)))
  forM_ req.placements $ \p -> when (isNothing p.personId && not (maybe False (not . T.null . T.strip) p.guestName && maybe False validMobile p.guestMobileNumber)) $ throwError (InvalidRequest "A guest needs a name and a 10-digit mobile number")
  off <- offDayRidersOf merchantOperatingCity req.offDays
  Redis.withWaitAndLockRedis (sessionLockKey cityId date session) 300 100000 $
    finalisedPlan cityId date session >>= \case
      Just plan -> replanFixed merchantOperatingCity timeDiff now req reschedules off plan
      Nothing -> replanOpen merchantOperatingCity req off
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

-- | The rider's row with no trip that session (cancelled); a cancelled one is left as it is.
cancelRow :: DShuttleTrip.ShuttleTrip -> Maybe DShuttleTrip.ShuttleTrip
cancelRow t = if t.status == DShuttleTrip.CANCELLED then Nothing else Just (withLeg Nothing t) {DShuttleTrip.status = DShuttleTrip.CANCELLED}

-- | Before the plan is confirmed: riders off, trips cancelled for their riders, riders moved to a base trip and stop for the day.
replanOpen :: DMOC.MerchantOperatingCity -> ShuttleAPI.ShuttleRideChangesReq -> Maybe [Text] -> Environment.Flow ShuttleAPI.ShuttleRideChangesResp
replanOpen merchantOperatingCity req off = do
  let cityId = merchantOperatingCity.id
      date = req.serviceDate
      session = req.session
      refused = [what | (what, True) <- [("no-shows", not (null req.noShow)), ("trip times", not (null req.reschedules)), ("drivers", not (null req.crew)), ("guests", any (isNothing . (.personId)) req.placements)]]
  unless (null refused) $ throwError (InvalidRequest ("Confirm the session's plan first: its " <> T.intercalate ", " refused <> " are set on its runs"))
  copy :: BaseCopy <- Redis.safeGet (baseCopyKey cityId) >>= fromMaybeM (InvalidRequest "The base is not saved from GIMS yet: a session's rides start from it")
  rows <- Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session
  let rowOf = Map.fromList [(t.personId.getId, t) | t <- rows]
      baseTrip ref = find (\t -> t.routeCode == baseRouteCode ref.refRoute && maybe (Just (minutesToHHMM t.slot) == ref.refSlot) (\x -> x == t.tripId || baseTripId x == t.tripId) ref.refTrip) copy.copyTrips
      need ref = baseTrip ref & fromMaybeM (InvalidRequest ("The base has no trip " <> describeRef ref))
  cancelled <- forM req.cancellations $ \c -> (.tripId) <$> need (tripRefOf c.routeCode c.tripId c.slot)
  placements <- forM [(pid, p) | p <- req.placements, Just pid <- [p.personId]] $ \(pid, p) -> do
    let ref = tripRefOf p.routeCode p.tripId p.slot
        stop = T.strip p.stopCode
    t <- need ref
    leg <- TS.legAt stop t & fromMaybeM (InvalidRequest ("Trip " <> describeRef ref <> " does not stop at " <> stop))
    unless (Map.member pid.getId rowOf) $ throwError (InvalidRequest (pid.getId <> " does not ride this session"))
    pure (pid.getId, t.tripId, stop, leg)
  let placedRiders = Set.fromList [rider | (rider, _, _, _) <- placements]
      offRiders = Set.fromList (map (.getId) req.absent <> fromMaybe (Map.keys rowOf) off)
      onCancelled = [t.personId.getId | t <- rows, maybe False (`elem` cancelled) t.tripId]
      leaving = filter (`Set.notMember` placedRiders) (Set.toList offRiders <> onCancelled)
  allInParallel (\rider -> changeTrip merchantOperatingCity date session (Id.Id rider) cancelRow) (nubOrd leaving)
  unless (null placements) $
    allInParallel (\(rider, _, _, leg) -> changeTrip merchantOperatingCity date session (Id.Id rider) (\t -> Just (withLeg (Just leg) t) {DShuttleTrip.status = DShuttleTrip.SCHEDULED})) placements
  when req.notify $ tellRiders merchantOperatingCity date session (Map.fromList [(rider, leg) | (rider, _, _, leg) <- placements])
  logEvent merchantOperatingCity date session "RIDES_CHANGED" Nothing (show (length (nubOrd leaving)) <> " riders off, " <> show (length placements) <> " moved, " <> show (length cancelled) <> " trips cancelled") Nothing
  pure ShuttleAPI.ShuttleRideChangesResp {ShuttleAPI.failures = [], ShuttleAPI.newRiders = []}

-- | Once the plan is confirmed: the plan changed in place and every rider's row on it, the runs re-sent as needed.
replanFixed :: DMOC.MerchantOperatingCity -> Seconds -> UTCTime -> ShuttleAPI.ShuttleRideChangesReq -> [(TripRef, Int)] -> Maybe [Text] -> Plan -> Environment.Flow ShuttleAPI.ShuttleRideChangesResp
replanFixed merchantOperatingCity timeDiff now req reschedules off plan = do
  let cityId = merchantOperatingCity.id
      date = req.serviceDate
      session = req.session
      day = dayName date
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
        (r, _) <- find ((== code) . (.routeCode) . fst) plan
        pure (TripRules.departureAt timeDiff date (tripDeparture r tid * 60))
      notLeft what trip = when (maybe False (<= now) (leavesAt trip)) $ throwError (InvalidRequest ("Trip " <> snd trip <> " has left: its " <> what <> " can no longer change"))
  rows <- Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session
  cancelledTrips <- forM req.cancellations $ \c -> need (tripRefOf c.routeCode c.tripId c.slot)
  retimed <- forM reschedules $ \(ref, m) -> (,m) <$> need ref
  crew <- forM req.crew $ \c -> (,T.strip c.driverMobileNumber) <$> need (tripRefOf c.routeCode c.tripId c.slot)
  mapM_ (notLeft "riders") cancelledTrips
  mapM_ (notLeft "time" . fst) retimed
  mapM_ (notLeft "driver" . fst) crew
  targets <- forM req.placements $ \p -> do
    let ref = tripRefOf p.routeCode p.tripId p.slot
        stop = T.strip p.stopCode
    trip@(code, _) <- need ref
    unless (any (\(r, _) -> r.routeCode == code && any (\st -> not st.isOffice && st.stopCode == stop) r.stops) plan) $ throwError (InvalidRequest ("Trip " <> describeRef ref <> " does not stop at " <> stop))
    notLeft "riders" trip
    pure (p, trip, stop)
  guests <- forM [(p, name, number) | (p, _, _) <- targets, isNothing p.personId, Just name <- [T.strip <$> p.guestName], Just number <- [T.strip <$> p.guestMobileNumber]] $ \(_, name, number) -> (number,) <$> guestRider merchantOperatingCity name number
  let guestOf number = fst <$> lookup number guests
      placed = [(rider.getId, trip, stop) | (p, trip, stop) <- targets, Just rider <- [p.personId <|> (p.guestMobileNumber >>= guestOf . T.strip)]]
      placedRiders = Set.fromList [rider | (rider, _, _) <- placed]
      rowOf = Map.fromList [(t.personId.getId, t) | t <- rows]
      riding = Map.mapMaybe (\t -> if t.status `elem` [DShuttleTrip.CANCELLED, DShuttleTrip.NO_SHOW] then Nothing else tripPlace t) rowOf
      offRiders = filter (`Set.notMember` placedRiders) (nubOrd (map (.getId) req.absent <> fromMaybe (Map.keys rowOf) off))
      onCancelled = [rider | (rider, (rid, tid, _)) <- Map.toList riding, (rid, tid) `elem` cancelledTrips, Set.notMember rider placedRiders]
      leaving = nubOrd (offRiders <> onCancelled)
      takeOff p rider = maybe p (\(rid, tid, stop) -> reseat rider day stop (Just (rid, tid)) Nothing p) (Map.lookup rider riding)
      plan1 = foldl takeOff plan leaving
      plan2 = [(r, [row | row <- rows', not ((r.routeCode, row.tripId) `elem` cancelledTrips && row.day == day)]) | (r, rows') <- plan1]
      plan3 = foldl (\p (rider, (code, tid), stop) -> reseat rider day stop Nothing (Just (code, tid)) (takeOff p rider)) plan2 placed
      plan4 = foldl (\p ((code, tid), m) -> retimeTrip day code tid m p) plan3 retimed
  sentTrips <- Trips.tripsWithRuns cityId date session
  let runsSent = not (null sentTrips)
      changedTrips = nubOrd (map fst retimed <> map fst crew)
      -- a trip whose run was sent gets a new run for a new time or driver: the driver platform fixes both when it makes a run
      renamed = [(trip, nextRunId tid) | trip@(_, tid) <- changedTrips, tid `elem` sentTrips]
      newIdOf trip@(_, tid) = fromMaybe tid (lookup trip renamed)
      plan5 = foldl renameTrip plan4 renamed
      legs = planLegs plan5
      onTrips ts = [rider | (rider, (rid, tid, _)) <- Map.toList riding, (rid, tid) `elem` ts, rider `notElem` leaving, Set.notMember rider placedRiders]
      -- a rider marked a no-show in this request keeps their cancelled seat: not written as confirmed again
      moved = filter (`notElem` map (.getId) req.noShow) (nubOrd ([rider | (rider, _, _) <- placed] <> onTrips (map fst retimed) <> onTrips (map fst renamed)))
      lost = filter (`Map.notMember` legs) moved
  unless (null lost) $ throwError (InternalError ("Corporate shuttle: no stop and office on the new trip for " <> T.intercalate ", " lost))
  -- the runs that go first, so nothing is written when the driver platform cannot drop them
  when runsSent $ Trips.dropSessionRuns merchantOperatingCity date (nubOrd (map snd cancelledTrips <> map (snd . fst) renamed))
  allInParallel (\rider -> changeTrip merchantOperatingCity date session (Id.Id rider) cancelRow) leaving
  Trips.markNoShows cityId date session req.noShow
  written <- writeAllInParallel (\rider -> writeTrip merchantOperatingCity date session (Id.Id rider) (\t -> Just (withLeg (Map.lookup rider legs) t) {DShuttleTrip.status = DShuttleTrip.CONFIRMED})) moved
  savePlan cityId date session plan5
  Trips.saveCrew cityId date session (Map.fromList [(newIdOf trip, number) | (trip, number) <- crew])
  sent <-
    if runsSent
      then Just <$> Trips.sendTripsByIds merchantOperatingCity date session (catMaybes written <> [t.id | t <- rows, Map.member t.personId.getId legs, t.personId.getId `notElem` leaving])
      else pure Nothing
  when req.notify $ tellRiders merchantOperatingCity date session (Map.restrictKeys legs (Set.fromList moved))
  logEvent
    merchantOperatingCity
    date
    session
    "RIDES_CHANGED"
    Nothing
    ( show (length leaving) <> " riders off, " <> show (length req.noShow) <> " no-shows, " <> show (length placed) <> " placed (" <> show (length [() | (_, (_, True)) <- guests]) <> " new guests), "
        <> show (length cancelledTrips)
        <> " trips cancelled, "
        <> show (length retimed)
        <> " retimed, "
        <> show (length crew)
        <> " given a driver ("
        <> T.intercalate "; " [c.routeCode <> ": " <> c.driverName <> ", " <> c.vehicleNo <> ", " <> c.reason | c <- req.crew]
        <> "), new runs "
        <> show (map snd renamed)
    )
    Nothing
  pure
    ShuttleAPI.ShuttleRideChangesResp
      { ShuttleAPI.failures = maybe [] (.failures) sent,
        ShuttleAPI.newRiders = [number | (number, (_, True)) <- guests]
      }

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
