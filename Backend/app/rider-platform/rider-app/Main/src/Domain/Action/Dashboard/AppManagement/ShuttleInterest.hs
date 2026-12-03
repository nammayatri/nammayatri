module Domain.Action.Dashboard.AppManagement.ShuttleInterest
  ( getShuttleInterestList,
    getShuttleInterestPublishedRoutes,
    getShuttleInterestSubscriptions,
    getShuttleInterestMapPoints,
    postShuttleInterestShuttleRoutesPublish,
    finaliseSession,
    assignSession,
    cancelTrip,
    cancelTripsInPause,
    companyGimsStops,
    approveServedStops,
    isFinalised,
    PlannedRoute (..),
    PlannedStop (..),
    RiderLeg (..),
    RiderTripView (..),
    TripOption (..),
    riderTripView,
    upcomingRides,
    rescheduleOptions,
    rescheduleTrip,
    sessionFirstDepartures,
    findCorpConfig,
    orgCode,
    saveCutoff,
    getShuttleInterestSessionStatus,
    postShuttleInterestSessionAssign,
    getShuttleInterestAnalysis,
    postShuttleInterestAnalysisCancel,
  )
where

import qualified API.Types.Dashboard.AppManagement.ShuttleInterest as ShuttleInterestAPI
import qualified API.Types.UI.FRFSTicketService as FRFSTicketService
import qualified BecknV2.FRFS.Enums as FRFSEnums
import qualified BecknV2.OnDemand.Enums as BecknSpec
import qualified Codec.Archive.Zip as Zip
import Control.Applicative ((<|>))
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlphaNum)
import Data.Containers.ListUtils (nubOrd)
import Data.Hashable (hash)
import qualified Data.IntMap.Strict as IntMap
import Data.List (elemIndex, partition, sort, sortOn)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (Day, addDays, dayOfWeek, defaultTimeLocale, formatTime, todHour, todMin, utctDay)
import qualified Domain.Action.UI.FRFSTicketService as DFRFSTicketService
import qualified Domain.Types.FRFSFarePolicy as DFRFSFarePolicy
import Domain.Types.FRFSQuoteCategoryType (FRFSQuoteCategoryType (ADULT))
import qualified Domain.Types.FRFSRouteFareProduct as DFRFSRouteFareProduct
import qualified Domain.Types.FRFSTicketBooking as DFRFSTicketBooking
import qualified Domain.Types.FRFSVehicleServiceTier as DFRFSVehicleServiceTier
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Merchant as DMerchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified "this" Domain.Types.PassOrganization as DPassOrganization
import qualified Domain.Types.PassOverrideConfig as DPassOverride
import qualified Domain.Types.PassType as DPassType
import qualified "this" Domain.Types.Person as DPerson
import qualified Domain.Types.PurchasedPass as DPurchasedPass
import qualified Domain.Types.PurchasedPassPayment as DPurchasedPassPayment
import qualified Domain.Types.RiderConfig as DRC
import qualified "this" Domain.Types.ShuttleInterest as DShuttleInterest
import qualified Domain.Types.ShuttlePublishedTrip as DShuttlePublishedTrip
import qualified Domain.Types.ShuttleTrip as DShuttleTrip
import qualified Domain.Types.StopFare as DStopFare
import qualified Domain.Utils as DU
import qualified Environment
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess (APISuccess (Success))
import qualified Kernel.Types.Beckn.Context as Context
import qualified Kernel.Types.Id as Id
import Kernel.Types.TimeBound (TimeBound (Unbounded))
import Kernel.Utils.Common (Currency (INR), DistanceUnit (Meter), HighPrecMoney, Meters (..), Seconds (..), fork, fromMaybeM, generateGUID, getCurrentTime, logError, logInfo, throwError, withTryCatch)
import qualified SharedLogic.CorporateShuttle.Config as SShuttleConfig
import qualified SharedLogic.CorporateShuttle.MainRoads as MainRoads
import qualified SharedLogic.CorporateShuttle.RoutePlanner as RP
import qualified SharedLogic.CorporateShuttle.TransitHubs as TransitHubs
import qualified SharedLogic.CorporateShuttle.TripRules as TripRules
import qualified SharedLogic.External.Nandi.Flow as NandiFlow
import qualified SharedLogic.External.Nandi.Types as NandiTypes
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import qualified SharedLogic.SharedCabPass as SharedCabPass
import qualified SharedLogic.SharedCabPassRules as Rules
import qualified Storage.Queries.FRFSFarePolicy as QFRFSFarePolicy
import qualified Storage.Queries.FRFSRouteFareProduct as QFRFSRouteFareProduct
import qualified Storage.Queries.FRFSTicketBooking as QFRFSTicketBooking
import qualified Storage.Queries.FRFSVehicleServiceTier as QFRFSVehicleServiceTier
import qualified Storage.Queries.MerchantOperatingCity as QMerchantOperatingCity
import qualified Storage.Queries.PassOrganization as QPassOrganization
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.PurchasedPassPayment as QPurchasedPassPayment
import qualified Storage.Queries.ShuttleInterest as QShuttleInterest
import qualified Storage.Queries.ShuttlePublishedTrip as QShuttlePublishedTrip
import qualified Storage.Queries.ShuttleTrip as QShuttleTrip
import qualified Storage.Queries.StopFare as QStopFare
import Tools.Error
import qualified Tools.Maps as Maps
import qualified Tools.MultiModal as MM
import qualified Tools.Notifications as Notify

-- | The map shows every matching interest at once; this caps one response.
maxMapPoints :: Int
maxMapPoints = 5000

-- | Interest forms of the dashboard's city, newest first, with the employee's and the company's name, for the
-- control-centre table. passOrganizationId, or companyDomain (one of the company's email domains, e.g. acme.example),
-- narrows it to one company.
getShuttleInterestList ::
  ( Id.ShortId DMerchant.Merchant ->
    Context.City ->
    Maybe (Id.Id DPassOrganization.PassOrganization) ->
    Maybe Text ->
    Maybe Int ->
    Maybe Int ->
    Environment.Flow ShuttleInterestAPI.ShuttleInterestListResp
  )
getShuttleInterestList merchantShortId opCity mbPassOrganizationId mbCompanyDomain mbLimit mbOffset = do
  merchantOperatingCity <- findCity merchantShortId opCity
  let limit = min 100 (max 1 (fromMaybe 20 mbLimit))
      offset = max 0 (fromMaybe 0 mbOffset)
  companies <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id DPassType.RegularPass
  interests <- findInterests merchantOperatingCity.id companies mbPassOrganizationId mbCompanyDomain limit offset
  employeeNames <- getEmployeeNames interests
  let companyNames = Map.fromList [(company.id, company.name) | company <- companies]
  pure $
    ShuttleInterestAPI.ShuttleInterestListResp
      { ShuttleInterestAPI.interests = map (mkItem employeeNames companyNames) interests,
        ShuttleInterestAPI.limit = limit,
        ShuttleInterestAPI.offset = offset
      }

-- | Pickup and drop coordinates of the city's interests (optionally one company's), for the control-centre map.
getShuttleInterestMapPoints ::
  ( Id.ShortId DMerchant.Merchant ->
    Context.City ->
    Maybe (Id.Id DPassOrganization.PassOrganization) ->
    Maybe Text ->
    Environment.Flow ShuttleInterestAPI.ShuttleInterestMapResp
  )
getShuttleInterestMapPoints merchantShortId opCity mbPassOrganizationId mbCompanyDomain = do
  merchantOperatingCity <- findCity merchantShortId opCity
  companies <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id DPassType.RegularPass
  interests <- findInterests merchantOperatingCity.id companies mbPassOrganizationId mbCompanyDomain maxMapPoints 0
  employeeNames <- getEmployeeNames interests
  let companyNames = Map.fromList [(company.id, company.name) | company <- companies]
  pure $ ShuttleInterestAPI.ShuttleInterestMapResp {ShuttleInterestAPI.points = map (mkMapPoint employeeNames companyNames) interests}

findCity :: Id.ShortId DMerchant.Merchant -> Context.City -> Environment.Flow DMOC.MerchantOperatingCity
findCity merchantShortId opCity =
  QMerchantOperatingCity.findByMerchantShortIdAndCity merchantShortId opCity >>= fromMaybeM (InvalidRequest "Merchant Operating City not found")

-- | The city's interests, or one company's: by passOrganizationId, else by companyDomain resolved to the company that owns
-- it (a domain no company owns has no interests).
findInterests ::
  Id.Id DMOC.MerchantOperatingCity ->
  [DPassOrganization.PassOrganization] ->
  Maybe (Id.Id DPassOrganization.PassOrganization) ->
  Maybe Text ->
  Int ->
  Int ->
  Environment.Flow [DShuttleInterest.ShuttleInterest]
findInterests merchantOperatingCityId companies mbPassOrganizationId mbCompanyDomain limit offset =
  case (mbPassOrganizationId, mbDomain) of
    (Just passOrganizationId, _) -> byCompany passOrganizationId
    (Nothing, Just domain) -> maybe (pure []) (byCompany . (.id)) $ find (\company -> domain `elem` company.emailDomains) companies
    (Nothing, Nothing) -> QShuttleInterest.findAllByMerchantOperatingCityId (Just limit) (Just offset) merchantOperatingCityId
  where
    mbDomain = mfilter (not . T.null) (T.toLower . T.strip <$> mbCompanyDomain)
    byCompany = QShuttleInterest.findAllByMerchantOperatingCityIdAndPassOrganizationId (Just limit) (Just offset) merchantOperatingCityId

getEmployeeNames :: [DShuttleInterest.ShuttleInterest] -> Environment.Flow (Map.Map (Id.Id DPerson.Person) Text)
getEmployeeNames [] = pure Map.empty
getEmployeeNames interests = do
  persons <- QPerson.findAllByIds (map (.personId) interests)
  pure $ Map.fromList [(person.id, name) | person <- persons, Just name <- [fullName person]]
  where
    fullName person =
      let name = T.unwords (catMaybes [person.firstName, person.lastName])
       in if T.null name then Nothing else Just name

mkItem ::
  Map.Map (Id.Id DPerson.Person) Text ->
  Map.Map (Id.Id DPassOrganization.PassOrganization) Text ->
  DShuttleInterest.ShuttleInterest ->
  ShuttleInterestAPI.ShuttleInterestItem
mkItem employeeNames companyNames interest =
  ShuttleInterestAPI.ShuttleInterestItem
    { ShuttleInterestAPI.personId = interest.personId,
      ShuttleInterestAPI.employeeName = Map.lookup interest.personId employeeNames,
      ShuttleInterestAPI.passOrganizationId = interest.passOrganizationId,
      ShuttleInterestAPI.companyName = Map.lookup interest.passOrganizationId companyNames,
      ShuttleInterestAPI.companyDomain = interest.companyDomain,
      ShuttleInterestAPI.pickupLat = interest.pickupLat,
      ShuttleInterestAPI.pickupLon = interest.pickupLon,
      ShuttleInterestAPI.pickupAddress = interest.pickupAddress,
      ShuttleInterestAPI.dropLat = interest.dropLat,
      ShuttleInterestAPI.dropLon = interest.dropLon,
      ShuttleInterestAPI.dropAddress = interest.dropAddress,
      ShuttleInterestAPI.tripType = interest.tripType,
      ShuttleInterestAPI.pickupTime = interest.pickupTime,
      ShuttleInterestAPI.dropTime = interest.dropTime,
      ShuttleInterestAPI.daysOfWeek = interest.daysOfWeek,
      ShuttleInterestAPI.createdAt = interest.createdAt,
      ShuttleInterestAPI.updatedAt = interest.updatedAt
    }

-- | The employee's saved pickup and drop, exactly as stored (never moved or generated), with their name and company.
mkMapPoint ::
  Map.Map (Id.Id DPerson.Person) Text ->
  Map.Map (Id.Id DPassOrganization.PassOrganization) Text ->
  DShuttleInterest.ShuttleInterest ->
  ShuttleInterestAPI.ShuttleInterestMapPoint
mkMapPoint employeeNames companyNames interest =
  ShuttleInterestAPI.ShuttleInterestMapPoint
    { ShuttleInterestAPI.personId = interest.personId,
      ShuttleInterestAPI.employeeName = Map.lookup interest.personId employeeNames,
      ShuttleInterestAPI.passOrganizationId = interest.passOrganizationId,
      ShuttleInterestAPI.companyName = Map.lookup interest.passOrganizationId companyNames,
      ShuttleInterestAPI.companyDomain = interest.companyDomain,
      ShuttleInterestAPI.tripType = interest.tripType,
      ShuttleInterestAPI.pickupLat = interest.pickupLat,
      ShuttleInterestAPI.pickupLon = interest.pickupLon,
      ShuttleInterestAPI.pickupAddress = interest.pickupAddress,
      ShuttleInterestAPI.dropLat = interest.dropLat,
      ShuttleInterestAPI.dropLon = interest.dropLon,
      ShuttleInterestAPI.dropAddress = interest.dropAddress
    }

-- | The city's corporate shuttle routes, planned from the interest forms (the same plan the GTFS download gives): each
-- with its stops in order and its trips with the days they run. With a day (e.g. monday), only the routes that run that
-- day, with that day's trips and riders.
getShuttleInterestPublishedRoutes :: Id.ShortId DMerchant.Merchant -> Context.City -> Maybe Text -> Maybe Bool -> Maybe Day -> Maybe DShuttleTrip.ShuttleSession -> Environment.Flow ShuttleInterestAPI.ShuttlePublishedRoutesResp
getShuttleInterestPublishedRoutes merchantShortId opCity mbDay mbSubscribedOnly mbServiceDate mbSession = do
  merchantOperatingCity <- findCity merchantShortId opCity
  findCorpConfig merchantOperatingCity >>= \case
    Nothing -> pure ShuttleInterestAPI.ShuttlePublishedRoutesResp {ShuttleInterestAPI.feedKey = Nothing, ShuttleInterestAPI.routes = []}
    Just config -> do
      planned <- case (mbServiceDate, mbSession) of
        (Just date, Just session) -> sessionPlan config merchantOperatingCity date session
        _ -> planCity config merchantOperatingCity (fromMaybe False mbSubscribedOnly)
      let day = mfilter (not . T.null) (T.toLower . T.strip <$> (mbDay <|> (show . dayOfWeek <$> mbServiceDate)))
          shown = [(r, ts) | (r, all') <- planned, let ts = filter (\t -> maybe True (== t.day) day) all', not (null ts)]
      pure
        ShuttleInterestAPI.ShuttlePublishedRoutesResp
          { ShuttleInterestAPI.feedKey = Just config.feedKey,
            ShuttleInterestAPI.routes = [mkPublishedRoute r ts | (r, ts) <- shown]
          }

mkPublishedRoute :: PlannedRoute -> [DShuttlePublishedTrip.ShuttlePublishedTrip] -> ShuttleInterestAPI.ShuttlePublishedRoute
mkPublishedRoute route timetable =
  ShuttleInterestAPI.ShuttlePublishedRoute
    { ShuttleInterestAPI.routeCode = route.routeCode,
      ShuttleInterestAPI.routeType = route.routeKind,
      ShuttleInterestAPI.distanceMeters = Just route.distanceMeters,
      ShuttleInterestAPI.durationMinutes = (.minutesFromStart) <$> lastMay route.stops,
      ShuttleInterestAPI.shortName = T.replace "-" " " (T.drop 5 route.routeCode),
      ShuttleInterestAPI.name = route.name,
      ShuttleInterestAPI.tripCount = Just (length trips),
      ShuttleInterestAPI.firstDeparture = (.departure) <$> listToMaybe trips,
      ShuttleInterestAPI.stops = zipWith mkStop [1 ..] route.stops,
      ShuttleInterestAPI.trips = trips,
      ShuttleInterestAPI.passOrganizationId = route.passOrganizationId,
      ShuttleInterestAPI.fareAmount = route.fareAmount,
      ShuttleInterestAPI.shape = route.shape
    }
  where
    trips = mkTrips route.tripSlots timetable
    mkStop seqNum stop =
      ShuttleInterestAPI.ShuttlePublishedStop
        { ShuttleInterestAPI.stopCode = stop.stopCode,
          ShuttleInterestAPI.name = stop.name,
          ShuttleInterestAPI.lat = stop.lat,
          ShuttleInterestAPI.lon = stop.lon,
          ShuttleInterestAPI.sequence = seqNum,
          ShuttleInterestAPI.minutesFromStart = Just stop.minutesFromStart
        }

-- | The route's trips from its timetable rows (one row per trip and day), in departure order, days in week order.
mkTrips :: Map.Map Text (Text, Text) -> [DShuttlePublishedTrip.ShuttlePublishedTrip] -> [ShuttleInterestAPI.ShuttlePublishedTripInfo]
mkTrips slots rows =
  [ ShuttleInterestAPI.ShuttlePublishedTripInfo
      { ShuttleInterestAPI.tripId = tripId,
        ShuttleInterestAPI.departure = maybe "" (.departure) (listToMaybe tripRows),
        ShuttleInterestAPI.days = sortOn dayIndex (map (.day) tripRows),
        ShuttleInterestAPI.riders = maximum (0 : map (.riders) tripRows),
        ShuttleInterestAPI.slot = fst <$> Map.lookup tripId slots,
        ShuttleInterestAPI.direction = snd <$> Map.lookup tripId slots
      }
    | (tripId, tripRows) <- sortOn (fmap (.departure) . listToMaybe . snd) (Map.toList (Map.fromListWith (<>) [(r.tripId, [r]) | r <- rows]))
  ]

-- | The city's corporate shuttle feed (corp_<city>): its integrated BPP config is set up once per city, as the shared cab's.
findCorpConfig :: DMOC.MerchantOperatingCity -> Environment.Flow (Maybe DIBC.IntegratedBPPConfig)
findCorpConfig merchantOperatingCity =
  find (\config -> "corp_" `T.isPrefixOf` config.feedKey) <$> SIBC.findAllIntegratedBPPConfig merchantOperatingCity.id BecknSpec.BUS DIBC.MULTIMODAL

requireCorpConfig :: DMOC.MerchantOperatingCity -> Environment.Flow DIBC.IntegratedBPPConfig
requireCorpConfig merchantOperatingCity =
  findCorpConfig merchantOperatingCity >>= fromMaybeM (InvalidRequest "The corporate shuttle feed (corp_<city>) is not configured for this city")

-- Planning ------------------------------------------------------------------------------------------------------------
-- From one company's interest forms (SharedLogic.CorporateShuttle.RoutePlanner has the algorithms):
--   pickup points  shared by both directions and every day: a metro station, a bus stand or a main road (told by the road
--                  network's own speed on it, 28 km/h and more, not by names), never a side street or a doorstep.
--                  Neighbours share the point they can all walk to, up to a kilometre along the streets (stations and
--                  stands first); someone with none within a kilometre, or alone 3 km from everyone else, is left off
--   routes         one set for every slot and day, so a route keeps its id whenever it runs: Clarke-Wright savings, moves
--                  between routes and VND stop order on the road travel times both ways, joining points while it saves
--                  driving and no slot has more riders than a shuttle's 6 seats; a group runs as a loop (office, stops,
--                  office) or straight (to the office, and from it), whichever its geography suits
--   shuttles       two slots each way for the whole city, the half-hour pair that best fits everyone's times on the forms;
--                  everyone rides the slot nearer their time; a route runs one shuttle in each slot it has riders in (more
--                  at the same time only when one stop alone has more riders than seats), reaching the office at the
--                  morning slot and leaving it at the evening slot
--   coming         the riders subscribed and coming keep the interest forms' routes, the same route, stop and trip ids
--                  (a morning route and an evening route have their own ids): only the stops, trips and routes nobody
--                  coming uses are taken off, and a trip left with fewer than 4 riders gives them to other trips at the
--                  same slot (their stop, same code, added there) when they fit (comingPlan)
--   roads          the shuttle never drives into a road and back out the same way: such a stop moves to where that road
--                  leaves the route, and stops that end up together are one; a stop is named after its station or road

snapMaxMeters, nameMaxMeters :: Double
snapMaxMeters = 200
nameMaxMeters = 500

matrixChunk, pairChunk :: Int
matrixChunk = 10
-- origin-destination pairs per OSRM one-to-one request
pairChunk = 40

gridMeters, classProbeMeters, mainRoadKmh, roadKmh :: Double
-- road points are sampled at grid points this far apart over everyone's walking area
gridMeters = 200
-- a road's speed is read over this stretch of it, along it either way
classProbeMeters = 100
-- the road network's speed on a main road (tertiary and up), and on an ordinary road (residential); slower is a lane
mainRoadKmh = 28
roadKmh = 17

weekDays :: [Text]
weekDays = ["monday", "tuesday", "wednesday", "thursday", "friday", "saturday", "sunday"]

dayIndex :: Text -> Int
dayIndex d = fromMaybe 7 (elemIndex d weekDays)

-- | An employee: where they live (their saved pickup, exactly), when they want to reach the office and leave it (minutes
-- after midnight), and on which days.
data Rider = Rider {riderId :: Text, home :: Maps.LatLong, toOffice :: Maybe Int, fromOffice :: Maybe Int, riderDays :: [Text]}

-- | A shared pickup point (also where the evening shuttle drops them): a metro station, a bus stand or a main road, with
-- its name and who uses it.
data Pickup = Pickup {pickupAt :: Maps.LatLong, pickupRoad :: Maybe Text, pickupRiders :: [Text]}

-- | A planned route: one company's, in the city's corp feed: one direction (a morning route and an evening route are two
-- routes, two route ids).
-- tripSlots: per trip id, the slot time its employees asked for (HH:MM) and its direction (TO_OFFICE / FROM_OFFICE).
-- tripRiders: per trip id and day, the riders on it (the plan for the riders coming keeps every route and trip id).
data PlannedRoute = PlannedRoute {routeCode :: Text, routeKind :: Text, passOrganizationId :: Id.Id DPassOrganization.PassOrganization, name :: Text, fareAmount :: HighPrecMoney, stops :: [PlannedStop], shape :: [[Double]], distanceMeters :: Int, tripSlots :: Map.Map Text (Text, Text), tripRiders :: Map.Map (Text, Text) [Text]}
  deriving (Generic, ToJSON, FromJSON)

-- | stopRiders: the route's riders who board or leave at the stop (none at the office).
data PlannedStop = PlannedStop {stopCode :: Text, name :: Text, lat :: Double, lon :: Double, minutesFromStart :: Int, isOffice :: Bool, stopRiders :: [Text]}
  deriving (Generic, ToJSON, FromJSON)

-- | Every company's routes in the city, each with its trips (one row per trip and day), planned from the interest forms.
-- A company without an office location has no routes yet.
-- subscribedOnly: only the riders subscribed and coming (their latest pass term Active). The routes stay the interest
-- forms' routes, with the same route and trip ids (a subscription is saved with its route id, and its trips are booked
-- by trip id all month): someone who cancels only takes their stop off the route when nobody else coming uses it, and a
-- route nobody coming uses is not run (comingPlan).
planCity :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> Bool -> Environment.Flow [(PlannedRoute, [DShuttlePublishedTrip.ShuttlePublishedTrip])]
planCity config merchantOperatingCity True = do
  shuttleCfg <- SShuttleConfig.getShuttleConfig merchantOperatingCity.id
  let seats = shuttleCfg.seatsPerShuttle
  full <- planCity config merchantOperatingCity False
  companies <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id DPassType.RegularPass
  interests <- concat <$> forM (filter (\c -> not (null c.emailDomains)) companies) (allInterests merchantOperatingCity)
  coming <- Set.fromList . map (.personId.getId) <$> comingInterests shuttleCfg interests
  let isComing _ _ r = Set.member r coming
      fingerprint = hash (show (Set.toList coming, [(r.routeCode, map (.stopCode) r.stops, Map.keys r.tripSlots) | (r, _) <- full]) :: Text)
      cacheKey = "CorporateShuttle:Plan:" <> plannerVersion <> ":coming:" <> merchantOperatingCity.id.getId <> ":" <> show seats <> ":" <> show fingerprint
  Redis.safeGet cacheKey >>= \case
    Just cached -> pure cached
    Nothing -> do
      planned <- comingPlan config merchantOperatingCity isComing full
      Redis.setExp cacheKey planned (24 * 3600)
      pure planned
planCity config merchantOperatingCity False = do
  seats <- (.seatsPerShuttle) <$> SShuttleConfig.getShuttleConfig merchantOperatingCity.id
  companies <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id DPassType.RegularPass
  let corporate = filter (\c -> not (null c.emailDomains)) companies
  forM_ corporate $ \c ->
    when (any (\o -> o.id /= c.id && orgCode o.name == orgCode c.name) corporate) $
      throwError $
        InvalidRequest ("Two companies in this city get the same route code " <> orgCode c.name <> "; rename one of them")
  interestsByCompany <- forM corporate $ \c -> (c,) <$> allInterests merchantOperatingCity c
  -- the plan only changes when a form (or a company's office) does: it is kept until then, so showing the routes again
  -- is instant
  let fingerprint = hash (show [(c.id.getId, c.name, c.officeLat, c.officeLon, [(i.personId.getId, show i.updatedAt :: Text) | i <- is]) | (c, is) <- interestsByCompany] :: Text)
      cacheKey = "CorporateShuttle:Plan:" <> plannerVersion <> ":" <> merchantOperatingCity.id.getId <> ":" <> show seats <> ":" <> show fingerprint
  -- planning takes longer than one request may (a minute or two the first time, while the road network is asked about
  -- every stop): it runs on its own, once, and the request waits a few seconds for it, else says it is still planning
  -- (the control centre asks again until the plan is there)
  Redis.safeGet cacheKey >>= \case
    Just cached -> pure cached
    Nothing -> do
      let lockKey = "CorporateShuttle:Planning:" <> cacheKey
      started <- Redis.tryLockRedis lockKey 900
      when started . fork "corporateShuttle:plan" $ do
        result <- withTryCatch "shuttleRoutes:plan" (plan seats cacheKey)
        either (\err -> logError ("Corporate shuttle: planning failed: " <> show err)) pure result
        Redis.unlockRedis lockKey
      waitForPlan cacheKey (20 :: Int)
  where
    waitForPlan cacheKey n =
      Redis.safeGet cacheKey >>= \case
        Just cached -> pure cached
        Nothing
          | n <= 0 -> throwError (InvalidRequest planningMessage)
          | otherwise -> liftIO (threadDelay 500000) >> waitForPlan cacheKey (n - 1)
    plan seats cacheKey = do
      companies <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id DPassType.RegularPass
      interestsByCompany <- forM (filter (\c -> not (null c.emailDomains)) companies) $ \c -> (c,) <$> allInterests merchantOperatingCity c
      let ridersByCompany = [(c, filter (\r -> isJust r.toOffice || isJust r.fromOffice) (ridersOf is)) | (c, is) <- interestsByCompany]
          -- the city's two slots each way, from everyone's times: the same two filters for every company and day
          everyone = concatMap snd ridersByCompany
          slots = DaySlots {morningSlots = twoSlots (mapMaybe (.toOffice) everyone), eveningSlots = twoSlots (mapMaybe (.fromOffice) everyone)}
      planned <- fmap concat . forM ridersByCompany $ \(c, rs) ->
        withTryCatch "shuttleRoutes:planCompany" (planCompany config merchantOperatingCity seats slots c rs) >>= \case
          Right routes -> pure routes
          Left err -> do
            logError ("Corporate shuttle: could not plan " <> c.name <> "'s routes: " <> show err)
            pure []
      Redis.setExp cacheKey planned (24 * 3600)
      logInfo ("Corporate shuttle: planned " <> show (length planned) <> " routes")

-- | What a request says while the routes are still being planned (the control centre matches on it and asks again).
planningMessage :: Text
planningMessage = "The shuttle routes are still being planned; they will show in a minute"

-- | Bumped whenever the planner changes, so a plan cached by an older planner is not used.
plannerVersion :: Text
plannerVersion = "v11"

-- | f over xs, up to parallelism at a time (independent maps-service calls). f must not fail: its result is dropped.
inParallel :: (a -> Environment.Flow b) -> [a] -> Environment.Flow [b]
inParallel f xs = concat <$> mapM (DU.mapConcurrently f) (chunksOf parallelism xs)

parallelism :: Int
parallelism = 16

-- | The slot times each way (minutes after midnight).
data DaySlots = DaySlots {morningSlots :: [Int], eveningSlots :: [Int]}

-- | The two slot times that best fit the times employees asked for: on the half hour, the pair that leaves everyone
-- the least total time from the slot nearer to them, the two at least an hour apart (one slot when everyone's times
-- are within an hour).
twoSlots :: [Int] -> [Int]
twoSlots [] = []
twoSlots wishes =
  let halfHour w = 30 * round (fromIntegral w / 30 :: Double)
      candidates = nubOrd (map halfHour wishes)
      misfit a b = sum [min (abs (w - a)) (abs (w - b)) | w <- wishes]
   in case sortOn fst [((misfit a b, a, b), [a, b]) | a <- candidates, b <- candidates, b - a >= 60] of
        (_, best) : _ -> best
        [] -> take 1 (map snd (sortOn fst [((misfit a a, a), a) | a <- candidates]))

planCompany :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> Int -> DaySlots -> DPassOrganization.PassOrganization -> [Rider] -> Environment.Flow [(PlannedRoute, [DShuttlePublishedTrip.ShuttlePublishedTrip])]
planCompany config merchantOperatingCity seats slots company riders = case (company.officeLat, company.officeLon) of
  (Just lat, Just lon) | not (null riders) -> planRiders (Maps.LatLong lat lon)
  _ -> pure []
  where
    org = orgCode company.name
    defaultFare = 40
    planRiders office = do
      officeAt <- maybe office (.location) <$> nearestRoad merchantOperatingCity office
      -- only someone with nobody else living within isolatedMeters is left off (a shuttle across town for one person)
      let isolated r = all (\o -> o.riderId == r.riderId || RP.metersBetween o.home r.home > isolatedMeters) riders
          (alone, reachable) = partition isolated riders
      unless (null alone) $ logInfo ("Corporate shuttle: " <> company.name <> ": " <> show (length alone) <> " living " <> show (round (isolatedMeters / 1000) :: Int) <> " km and more from everyone else, left off")
      pickups <- pickupPoints merchantOperatingCity reachable
      let homeOf = Map.fromList [(r.riderId, r.home) | r <- riders]
          homesAt = IntMap.fromList [(k, mapMaybe (`Map.lookup` homeOf) p.pickupRiders) | (k, p) <- zip [1 :: Int ..] pickups]
      let nodes = IntMap.fromList (zip [0 ..] (officeAt : map (.pickupAt) pickups))
          nodeOf = Map.fromList [(rid, k) | (k, p) <- zip [1 :: Int ..] pickups, rid <- p.pickupRiders]
          served = filter (\r -> Map.member r.riderId nodeOf) reachable
      matrix <- roadMatrix merchantOperatingCity (IntMap.elems nodes)
      names <- IntMap.fromList <$> inParallel (\(k, p) -> (k,) <$> maybe (placeLabel merchantOperatingCity p.pickupAt) pure p.pickupRoad) (zip [1 ..] pickups)
      let -- the slots each way; slot k to the office pairs with slot k home
          slotsOf morning = if morning then slots.morningSlots else slots.eveningSlots
          slotIndex morning w = maybe 0 snd (listToMaybe (sortOn fst [((abs (w - t), t), i) | (i, t) <- zip [0 :: Int ..] (slotsOf morning)]))
          dirOf morning = if morning then (.toOffice) else (.fromOffice)
          waves = [0 .. max 1 (max (length slots.morningSlots) (length slots.eveningSlots)) - 1]
          -- each slot each way on its own, every shuttle filled to its seats; a route is its path: the same path in
          -- another slot (or twice in one slot) is the same route, with one more trip
          filled =
            [ ((morning, wave), kind, RP.fillShuttles seats matrix kind [(nodeOf Map.! r.riderId, r.riderId) | r <- served, (slotIndex morning <$> dirOf morning r) == Just wave])
              | morning <- [True, False],
                wave <- waves,
                let kind = if morning then RP.ToOffice else RP.FromOffice
            ]
          shuttlesOf = [((kind, ns), (slot, ids)) | (slot, kind, (shs, _)) <- filled, (ns, ids) <- shs]
          tooFewNear = nubOrd (concat [dropped | (_, _, (_, dropped)) <- filled])
          routes = Map.toList (Map.fromListWith (flip (<>)) [(k, [v]) | (k, v) <- shuttlesOf])
          riderById = Map.fromList [(r.riderId, r) | r <- served]
      unless (null tooFewNear) $ logInfo ("Corporate shuttle: " <> company.name <> ": " <> show (length tooFewNear) <> " riders in a slot with too few others within a 40-minute ride to fill a shuttle, left off in that slot")
      driven <- forM routes $ \((kind, ps), runs) -> do
        let ns = RP.nodesOf kind ps
        (points, stopIx, offsets, shape, meters) <- drive merchantOperatingCity [(nodes IntMap.! n, if n == 0 then Nothing else Just (IntMap.findWithDefault [] n homesAt)) | n <- ns]
        let firstNode = IntMap.fromListWith (\_ a -> a) (zip stopIx ns)
            -- the route's riders at each stop (those of every pickup that became it): a stop nobody coming uses can go
            routeRiders = nubOrd (concatMap snd runs)
            ridersAtStop = IntMap.fromListWith (flip (<>)) [(i, [rid | rid <- routeRiders, Map.lookup rid nodeOf == Just n]) | (i, n) <- zip stopIx ns, n /= 0]
        stopNames <- forM (zip [0 :: Int ..] points) $ \(i, (point, moved)) -> case IntMap.lookup i firstNode of
          Just 0 -> pure (company.name <> " office")
          Just node | not moved -> pure (IntMap.findWithDefault "Pickup point" node names)
          _ -> placeLabel merchantOperatingCity point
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
        pure (kind, [(point, label, IntMap.lookup i firstNode == Just 0, nubOrd (IntMap.findWithDefault [] i ridersAtStop)) | (i, ((point, _), label)) <- zip [0 :: Int ..] (zip points stopNames)], offsets, shape, meters, trips)
      let planned = sortOn (\(kind, _, _, _, _, trips) -> (kind, minimum (1440 : [d | (_, _, d, _, _) <- trips]))) (filter (\(_, _, _, _, _, trips) -> not (null trips)) driven)
          -- a stop is its place: two routes at one place share the stop, and its code is made from where it is, so the
          -- same place keeps the same code in every plan (a recompute, a new feed and GIMS all agree on what a code means)
          spotKey (point, _, _, _) = (round (point.lat * 1e5) :: Integer, round (point.lon * 1e5) :: Integer)
          stopCodeOf st = let (la, lo) = spotKey st in "CORP_" <> org <> "_" <> show la <> "_" <> show lo
      now <- getCurrentTime
      pure
        [ ( PlannedRoute {routeCode, routeKind = RP.routeKindText kind, passOrganizationId = company.id, name = routeName named, fareAmount = defaultFare, stops = named, shape, distanceMeters = meters, tripSlots = Map.fromList [(routeCode <> tid, (minutesToHHMM t, d)) | (_, tid, _, (t, d), _) <- trips], tripRiders = Map.fromList [((routeCode <> tid, day), ids) | (day, tid, _, _, ids) <- trips]},
            [mkTripRow config merchantOperatingCity now routeCode (routeCode <> tid) day dep (length ids) | (day, tid, dep, _, ids) <- trips]
          )
          | (n, (kind, sts, offsets, shape, meters, trips)) <- zip [1 :: Int ..] planned,
            let routeCode = "CORP-" <> org <> "-" <> show n
                named =
                  [ PlannedStop {stopCode = stopCodeOf st, name = stopLabel, lat = point.lat, lon = point.lon, minutesFromStart = offset, isOffice = officeStop, stopRiders = rs}
                    | (st@(point, stopLabel, officeStop, rs), offset) <- zip sts offsets
                  ]
        ]

-- | Each run with its number among the runs of the same slot (1, 2, ...).
numbered :: Eq a => [(a, b)] -> [((a, b), Int)]
numbered runs = [(run, 1 + length (filter ((== fst run) . fst) (take i runs))) | (i, run) <- zip [0 ..] runs]

-- | Someone with nobody else living this close (straight line) is too far to serve.
isolatedMeters :: Double
isolatedMeters = 6000

-- | The interests of the riders coming: with requireSubscription, those whose latest pass term is Active; else every
-- form (the form is the rider's confirmation).
comingInterests :: DRC.CorporateShuttleConfig -> [DShuttleInterest.ShuttleInterest] -> Environment.Flow [DShuttleInterest.ShuttleInterest]
comingInterests shuttleCfg interests | not shuttleCfg.requireSubscription = pure interests
comingInterests _ interests = do
  terms <- inParallel (\i -> (i,) <$> latestTerm i.personId) interests
  pure [i | (i, Just term) <- terms, term.status == DPurchasedPass.Active]

-- | The interest forms' plan for the riders coming only (isComing: whether a rider of a route's trip, by trip id and day, rides it): every route keeps its route id, its stops (where they are, with
-- their stop codes) and its trip ids. What nobody coming needs goes: a stop none of them boards or leaves at, a trip
-- none of them is on, a route none of them rides. A trip left with fewer than minSeats riders is not run when its riders
-- all fit elsewhere (refill): each moves to another trip of the company at the same slot the same way, their stop (the
-- same place, the same stop code) added to that route, so their pass (its source and destination stop codes) still
-- matches. A route whose stops changed is driven again through its stops (its stop times, road line and distance); its
-- morning trips leave so as to reach the office at the same slot time.
comingPlan :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> (PlannedRoute -> (Text, Text) -> Text -> Bool) -> [(PlannedRoute, [DShuttlePublishedTrip.ShuttlePublishedTrip])] -> Environment.Flow [(PlannedRoute, [DShuttlePublishedTrip.ShuttlePublishedTrip])]
comingPlan config merchantOperatingCity isComing full = do
  seats <- (.seatsPerShuttle) <$> SShuttleConfig.getShuttleConfig merchantOperatingCity.id
  now <- getCurrentTime
  let drafts0 =
        [ Draft {draftRoute = route, draftStops = route.stops, draftTrips = trips, draftExtraSecs = 0, draftGrown = False}
          | (route, _) <- full,
            let trips = Map.filter (not . null) (Map.mapWithKey (filter . isComing route) route.tripRiders),
            not (Map.null trips)
        ]
      -- the emptiest trips first: the riders of one go to fuller trips, and a trip they fill up is no longer small
      small = map snd (sortOn fst [(tripLoad d tid, (i, tid)) | (i, d) <- zip [0 :: Int ..] drafts0, tid <- nubOrd (map fst (Map.keys d.draftTrips)), tripLoad d tid < min RP.minSeats seats])
      drafts = IntMap.elems (foldl (refill seats) (IntMap.fromList (zip [0 ..] drafts0)) small)
  fmap catMaybes . forM drafts $ \d -> do
    let route = d.draftRoute
        live = Set.fromList (concat (Map.elems d.draftTrips))
        kept = [st {stopRiders = filter (`Set.member` live) st.stopRiders} | st <- d.draftStops, st.isOffice || any (`Set.member` live) st.stopRiders]
    if Map.null d.draftTrips
      then pure Nothing
      else do
        (sts, shape, meters) <-
          if not d.draftGrown && length kept == length route.stops
            then pure (kept, route.shape, route.distanceMeters)
            else retime merchantOperatingCity kept
        let route' =
              PlannedRoute
                { routeCode = route.routeCode,
                  routeKind = route.routeKind,
                  passOrganizationId = route.passOrganizationId,
                  name = routeName sts,
                  fareAmount = route.fareAmount,
                  stops = sts,
                  shape,
                  distanceMeters = meters,
                  tripSlots = Map.filterWithKey (\tid _ -> any ((== tid) . fst) (Map.keys d.draftTrips)) route.tripSlots,
                  tripRiders = d.draftTrips
                }
            atOffice = maybe 0 (.minutesFromStart) (lastMay sts)
            -- to the office: leave so as to arrive at the slot time on the route as it is now; from it: at the slot time
            departs tid = case Map.lookup tid route.tripSlots of
              Just (slot, "TO_OFFICE") | Just t <- parseHHMM slot -> max 0 (t - atOffice)
              Just (slot, _) | Just t <- parseHHMM slot -> t
              _ -> 0
        pure (Just (route', [mkTripRow config merchantOperatingCity now route.routeCode tid day (departs tid) (length ids) | ((tid, day), ids) <- Map.toList d.draftTrips]))

-- | A route of the plan for the riders coming while it is worked out: its stops, its trips' riders (per trip id and
-- day), the driving its added stops are estimated to add (seconds), and whether a stop was added.
data Draft = Draft {draftRoute :: PlannedRoute, draftStops :: [PlannedStop], draftTrips :: Map.Map (Text, Text) [Text], draftExtraSecs :: Double, draftGrown :: Bool}

-- | The most riders a trip has on any day.
tripLoad :: Draft -> Text -> Int
tripLoad d tid = maximum (0 : [length ids | ((t, _), ids) <- Map.toList d.draftTrips, t == tid])

-- | A trip with fewer than minSeats riders (still, as the trips are now) is not run when all its riders fit on other
-- trips of the company at the same slot the same way: the riders of each of its stops go to the trip their stop adds
-- the least driving to, with seats for them on every day they ride (seats: the city's seatsPerShuttle) and the route
-- still within maxRideSecs.
-- When one stop's riders fit nowhere, the trip runs as it is.
refill :: Int -> IntMap.IntMap Draft -> (Int, Text) -> IntMap.IntMap Draft
refill seats drafts (i, tid) = fromMaybe drafts $ do
  d <- IntMap.lookup i drafts
  slotDir <- Map.lookup tid d.draftRoute.tripSlots
  let onTrip = [(day, ids) | ((t, day), ids) <- Map.toList d.draftTrips, t == tid]
      everyone = nubOrd (concatMap snd onTrip)
      groups = [(st, rs) | st <- d.draftStops, not st.isOffice, let rs = filter (`elem` everyone) st.stopRiders, not (null rs)]
  guard (not (null everyone) && tripLoad d tid < min RP.minSeats seats)
  guard (Set.fromList (concatMap snd groups) == Set.fromList everyone)
  let without = d {draftTrips = Map.filterWithKey (\(t, _) _ -> t /= tid) d.draftTrips}
  foldM (place d.draftRoute.passOrganizationId slotDir onTrip) (IntMap.insert i without drafts) groups
  where
    place company slotDir onTrip ds (st, rs) =
      let moving day = [r | Just ids <- [lookup day onTrip], r <- ids, r `elem` rs]
          days = [day | (day, _) <- onTrip, not (null (moving day))]
          candidates =
            [ (cost, (j, tid', grow))
              | (j, d') <- IntMap.toList ds,
                d'.draftRoute.passOrganizationId == company,
                (tid', sd) <- Map.toList d'.draftRoute.tripSlots,
                sd == slotDir,
                (j, tid') /= (i, tid),
                any ((== tid') . fst) (Map.keys d'.draftTrips),
                all (\day -> length (Map.findWithDefault [] (tid', day) d'.draftTrips) + length (moving day) <= seats) days,
                Just (cost, grow) <- [insertStop d' st rs]
            ]
       in case sortOn fst candidates of
            (_, (j, tid', grow)) : _ ->
              Just (IntMap.adjust (\d' -> let g = grow d' in g {draftTrips = foldr (\day -> Map.insertWith (flip (<>)) (tid', day) (moving day)) g.draftTrips days}) j ds)
            [] -> Nothing

-- | A stop's riders added to a route: at the stop when the route has it already (no more driving), else where the stop
-- adds the least driving (never past the office), when the route stays within maxRideSecs (the extra driving estimated
-- from the straight line, at the route's own pace, and a minute at the stop). The extra metres, and the change.
insertStop :: Draft -> PlannedStop -> [Text] -> Maybe (Double, Draft -> Draft)
insertStop d st rs
  | any ((== st.stopCode) . (.stopCode)) d.draftStops =
    Just (0, \x -> x {draftStops = [if s.stopCode == st.stopCode then s {stopRiders = nubOrd (s.stopRiders <> rs)} else s | s <- x.draftStops]})
  | lo > hi || fromIntegral lastMin * 60 + d.draftExtraSecs + extra > RP.maxRideSecs = Nothing
  | otherwise =
    Just (best, \x -> x {draftStops = take pos x.draftStops <> [st {stopRiders = rs}] <> drop pos x.draftStops, draftExtraSecs = x.draftExtraSecs + extra, draftGrown = True})
  where
    sts = d.draftStops
    n = length sts
    between a b = RP.metersBetween (Maps.LatLong a.lat a.lon) (Maps.LatLong b.lat b.lon)
    lo = if maybe False (.isOffice) (listToMaybe sts) then 1 else 0
    hi = if maybe False (.isOffice) (lastMay sts) then n - 1 else n
    detour p =
      case (if p > 0 then listToMaybe (drop (p - 1) sts) else Nothing, listToMaybe (drop p sts)) of
        (Just a, Just b) -> between a st + between st b - between a b
        (Just a, Nothing) -> between a st
        (Nothing, Just b) -> between st b
        _ -> 0
    (best, pos) = minimum ((1e12, lo) : [(detour p, p) | p <- [lo .. hi]])
    lastMin = maybe 0 (.minutesFromStart) (lastMay d.draftRoute.stops)
    secsPerMeter = if d.draftRoute.distanceMeters > 0 && lastMin > 0 then fromIntegral lastMin * 60 / fromIntegral d.draftRoute.distanceMeters else 0.18
    extra = best * 1.3 * secsPerMeter + 60

-- | A route through these stops (where they are), driven again: the stops with their minutes from the first, the road
-- line and metres.
retime :: DMOC.MerchantOperatingCity -> [PlannedStop] -> Environment.Flow ([PlannedStop], [[Double]], Int)
retime merchantOperatingCity sts = do
  let pts = [Maps.LatLong s.lat s.lon | s <- sts]
  (secs, meters, line) <- routeThrough merchantOperatingCity pts
  let alongLine = scanl (+) 0 (zipWith RP.metersBetween line (drop 1 line))
      alongAt ix = fromMaybe 0 (listToMaybe (drop ix alongLine))
      total = max 1 (fromMaybe 1 (lastMay alongLine))
      ixs = anchorIndices line pts
      -- as drive gives them: along the line, a minute at every stop, always later than the stop before
      offsets = drop 1 (scanl (\prev (k, ix) -> if k == (0 :: Int) then 0 else max (prev + 1) (round (alongAt ix / total * fromIntegral secs / 60) + k)) 0 (zip [0 ..] ixs))
  pure (zipWith (\s o -> s {minutesFromStart = o}) sts offsets, [[p.lat, p.lon] | p <- line], meters)

-- | A rider's latest pass term (purchased_pass_payment), any status.
latestTerm :: Id.Id DPerson.Person -> Environment.Flow (Maybe DPurchasedPassPayment.PurchasedPassPayment)
latestTerm personId = listToMaybe <$> QPurchasedPassPayment.findAllByPersonIdAndStatuses (Just 1) Nothing personId allStatuses
  where
    allStatuses = [DPurchasedPass.Pending, DPurchasedPass.Active, DPurchasedPass.PreBooked, DPurchasedPass.Failed, DPurchasedPass.Expired, DPurchasedPass.RefundPending, DPurchasedPass.RefundInitiated, DPurchasedPass.Refunded, DPurchasedPass.RefundFailed, DPurchasedPass.PhotoPending]

-- | Every interest-form rider of the city with their shuttle subscription (latest pass term). For a service date and
-- session, per trip: COMING (subscribed for that date and riding that session that day), CANCELLED (cancelled that
-- trip), PAUSED (paused the shuttle that date), NOT_SCHEDULED (subscribed but not riding it), NOT_SUBSCRIBED; with the
-- trip's route once the session is planned. A city that does not require a subscription counts every form as subscribed.
-- Else, on the term: COMING when it is Active, CANCELLED when it is being or has been refunded, else NOT_SUBSCRIBED.
getShuttleInterestSubscriptions :: Id.ShortId DMerchant.Merchant -> Context.City -> Maybe Day -> Maybe DShuttleTrip.ShuttleSession -> Environment.Flow ShuttleInterestAPI.ShuttleSubscriptionListResp
getShuttleInterestSubscriptions merchantShortId opCity mbServiceDate mbSession = do
  merchantOperatingCity <- findCity merchantShortId opCity
  companies <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id DPassType.RegularPass
  interests <- concat <$> forM companies (allInterests merchantOperatingCity)
  employeeNames <- getEmployeeNames interests
  terms <- inParallel (\i -> (i,) <$> latestTerm i.personId) interests
  shuttleCfg <- SShuttleConfig.getShuttleConfig merchantOperatingCity.id
  let tripOf = (,) <$> mbServiceDate <*> mbSession
      -- confirmed for the date: a term covering it, or just the form when the city does not require a subscription
      confirmedOn date term = maybe False (covers date) term || not shuttleCfg.requireSubscription
  trips <- maybe (pure []) (\(date, session) -> QShuttleTrip.findAllByMerchantOperatingCityIdAndServiceDateAndSession merchantOperatingCity.id date session) tripOf
  finalised <- maybe (pure False) (\(date, session) -> isFinalised merchantOperatingCity.id date session) tripOf
  let companyNames = Map.fromList [(company.id, company.name) | company <- companies]
      tripByPerson = Map.fromList [(t.personId, t) | t <- trips]
      attendanceOf i term = case tripOf of
        Just (date, session)
          | Just t <- Map.lookup i.personId tripByPerson, t.status == DShuttleTrip.CANCELLED -> "CANCELLED"
          | TripRules.pausedOn date i -> "PAUSED"
          | confirmedOn date term, ridesOn date session i -> "COMING"
          | confirmedOn date term -> "NOT_SCHEDULED"
          | otherwise -> "NOT_SUBSCRIBED"
        Nothing -> case term of
          Just t | t.status == DPurchasedPass.Active -> "COMING"
          Just t | t.status `elem` [DPurchasedPass.RefundPending, DPurchasedPass.RefundInitiated, DPurchasedPass.Refunded, DPurchasedPass.RefundFailed] -> "CANCELLED"
          _ | not shuttleCfg.requireSubscription -> "COMING"
          _ -> "NOT_SUBSCRIBED"
  pure
    ShuttleInterestAPI.ShuttleSubscriptionListResp
      { ShuttleInterestAPI.finalised = finalised,
        ShuttleInterestAPI.subscriptions =
          [ ShuttleInterestAPI.ShuttleSubscriptionItem
              { ShuttleInterestAPI.personId = i.personId,
                ShuttleInterestAPI.employeeName = Map.lookup i.personId employeeNames,
                ShuttleInterestAPI.companyName = Map.lookup i.passOrganizationId companyNames,
                ShuttleInterestAPI.passCode = (.passCode) <$> term,
                ShuttleInterestAPI.passStatus = show . (.status) <$> term,
                ShuttleInterestAPI.attendance = attendanceOf i term,
                ShuttleInterestAPI.startDate = show . (.startDate) <$> term,
                ShuttleInterestAPI.endDate = show . (.endDate) <$> term,
                ShuttleInterestAPI.amount = realToFrac . (.amount) <$> term,
                ShuttleInterestAPI.routeId = Map.lookup i.personId tripByPerson >>= (.routeId),
                ShuttleInterestAPI.tripId = Map.lookup i.personId tripByPerson >>= (.tripId),
                ShuttleInterestAPI.sourceStopCode = term >>= (.sourceStopCode),
                ShuttleInterestAPI.destinationStopCode = term >>= (.destinationStopCode),
                ShuttleInterestAPI.pickupAddress = i.pickupAddress,
                ShuttleInterestAPI.tripType = i.tripType,
                ShuttleInterestAPI.pickupTime = i.pickupTime,
                ShuttleInterestAPI.dropTime = i.dropTime,
                ShuttleInterestAPI.daysOfWeek = i.daysOfWeek
              }
            | (i, term) <- sortOn (\(i, _) -> Map.lookup i.personId employeeNames) terms
          ]
      }

-- | Every current interest form of the company, read page by page (none is left out of the plan).
allInterests :: DMOC.MerchantOperatingCity -> DPassOrganization.PassOrganization -> Environment.Flow [DShuttleInterest.ShuttleInterest]
allInterests merchantOperatingCity company = go 0
  where
    pageSize = 1000
    go offset = do
      page <- QShuttleInterest.findAllByMerchantOperatingCityIdAndPassOrganizationId (Just pageSize) (Just offset) merchantOperatingCity.id company.id
      if length page < pageSize then pure page else (page <>) <$> go (offset + pageSize)

-- | The employees, from their forms: their saved pickup exactly as they chose it, their times on the legs they asked for.
ridersOf :: [DShuttleInterest.ShuttleInterest] -> [Rider]
ridersOf interests =
  sortOn
    (.riderId)
    [ Rider
        { riderId = interest.personId.getId,
          -- a rider with a stop (picked from GIMS, or planned for them) is planned there, so their stop stays put
          home = fromMaybe (Maps.LatLong interest.pickupLat interest.pickupLon) (Maps.LatLong <$> interest.stopLat <*> interest.stopLon),
          toOffice = if interest.tripType /= DShuttleInterest.TO_HOME then minutesOf <$> interest.pickupTime else Nothing,
          fromOffice = if interest.tripType /= DShuttleInterest.TO_OFFICE then minutesOf <$> interest.dropTime else Nothing,
          riderDays = days
        }
      | interest <- interests,
        let days = nubOrd (map (T.toLower . show) interest.daysOfWeek),
        not (null days)
    ]
  where
    minutesOf t = todHour t * 60 + todMin t

-- | The shared pickup points: per DBSCAN neighbourhood, chosen from the metro stations, bus stands and main-road points
-- (OpenStreetMap's road classes) within a kilometre's walk; whoever no shared point suits walks to the nearest main road,
-- however far. Never a side street or someone's home, and nobody is left without one.
pickupPoints :: DMOC.MerchantOperatingCity -> [Rider] -> Environment.Flow [Pickup]
pickupPoints merchantOperatingCity riders = do
  let -- riders at one spot (to about ten metres: one building) are one home
      spots = Map.elems (Map.fromListWith (flip (<>)) [(spot r.home, [r]) | r <- riders])
      homes = IntMap.fromList (zip [0 ..] [(RP.Home r0.home (length rs), map (.riderId) rs) | rs@(r0 : _) <- spots])
  allSites <- stopSites merchantOperatingCity (map (.homeAt) (map fst (IntMap.elems homes)))
  results <- forM (RP.dbscan (map fst (IntMap.elems homes))) $ \members -> do
    let byLocal = IntMap.fromList (zip [0 ..] (map (homes IntMap.!) members))
        hs = map fst (IntMap.elems byLocal)
        ridersAt i = maybe [] snd (IntMap.lookup i byLocal)
        homeAt i = maybe (Maps.LatLong 0 0) ((.homeAt) . fst) (IntMap.lookup i byLocal)
        sites = [st | st <- allSites, any (\h -> RP.walkEstimate h.homeAt st.siteAt <= RP.walkMeters) hs]
        (groups, unreachable) = RP.chooseSites hs sites
    own <- forM unreachable $ \i -> do
      road <- ownStop merchantOperatingCity (homeAt i)
      pure Pickup {pickupAt = road.siteAt, pickupRoad = road.siteRoad, pickupRiders = ridersAt i}
    pure ([Pickup {pickupAt = site.siteAt, pickupRoad = site.siteRoad, pickupRiders = concatMap ridersAt is} | (site, is) <- groups] <> own)
  -- two neighbourhoods' riders at one stop are one pickup
  pure (Map.elems (Map.fromListWith (\b a -> a {pickupRiders = a.pickupRiders <> b.pickupRiders}) [(spot p.pickupAt, p) | p <- concat results]))
  where
    spot p = (round (p.lat * 1e4) :: Integer, round (p.lon * 1e4) :: Integer)

-- | Where a shuttle may stop near the homes: the metro stations and bus stands within walking distance of anyone (on the
-- main road beside them), then points on the main roads (OpenStreetMap's trunk, primary, secondary and tertiary roads at
-- ground level). Where the built-in road data does not reach (another city), the main roads the road network's speeds
-- tell.
stopSites :: DMOC.MerchantOperatingCity -> [Maps.LatLong] -> Environment.Flow [RP.Site]
stopSites merchantOperatingCity homesAt = do
  let near h = any (\p -> RP.walkEstimate p (hubAt h) <= RP.walkMeters) homesAt
  hubs <- inParallel `flip` filter near TransitHubs.transitHubs $ \h -> case MainRoads.nearestMainRoad 150 (hubAt h) of
    Just r -> pure (RP.Site r.roadPointAt (Just h.hubName) RP.hubClass)
    Nothing -> do
      road <- nearestRoad merchantOperatingCity (hubAt h)
      pure (RP.Site (maybe (hubAt h) (.location) road) (Just h.hubName) RP.hubClass)
  -- one candidate about every 100 m of main road (the bigger road where two meet) is plenty to choose from
  let fromData =
        Map.elems
          ( Map.fromListWith
              (\a b -> if b.siteClass > a.siteClass then b else a)
              [((round (r.roadPointAt.lat * 1000) :: Integer, round (r.roadPointAt.lon * 1000) :: Integer), RP.Site r.roadPointAt r.roadPointName r.roadPointClass) | r <- MainRoads.mainRoadPointsNear (RP.walkMeters / 1.3) homesAt]
          )
  roads <- if null fromData then filter (\st -> st.siteClass >= RP.mainRoadClass) <$> roadSites merchantOperatingCity homesAt else pure fromData
  pure (hubs <> roads)

hubAt :: TransitHubs.TransitHub -> Maps.LatLong
hubAt h = Maps.LatLong h.hubLat h.hubLon

-- | A stop's name: the metro station or bus stand it is at, else its main road, else the road the maps service names,
-- else near the closest station or stand.
placeLabel :: DMOC.MerchantOperatingCity -> Maps.LatLong -> Environment.Flow Text
placeLabel merchantOperatingCity p =
  case sortOn fst [(d, h.hubName) | h <- TransitHubs.transitHubs, let d = RP.metersBetween p (hubAt h), d <= 250] of
    (_, name) : _ -> pure name
    [] -> case MainRoads.mainRoadAt p >>= (.roadPointName) of
      Just name -> pure name
      Nothing -> do
        name <- stopName merchantOperatingCity p
        pure $ case (name, sortOn fst [(RP.metersBetween p (hubAt h), h.hubName) | h <- TransitHubs.transitHubs]) of
          ("Pickup point", (d, hub) : _) | d <= 3000 -> "Near " <> hub
          _ -> name

-- | Every road point anyone could walk to: OSRM's nearest road segments around grid points gridMeters apart over each
-- home's walking radius (nearest alone only sees the segments right by a point, so a main road a few hundred metres
-- away would never be considered), one per ~40 m, each classed by the road network (classifyRoads).
roadSites :: DMOC.MerchantOperatingCity -> [Maps.LatLong] -> Environment.Flow [RP.Site]
roadSites merchantOperatingCity homesAt = do
  let lat0 = maybe 13 (.lat) (listToMaybe homesAt)
      dLat = gridMeters / 111000
      dLon = dLat / max 0.2 (cos (lat0 * pi / 180))
      reach = RP.walkMeters / 1.3 + gridMeters
      cellOf p = (floor (p.lat / dLat) :: Int, floor (p.lon / dLon) :: Int)
      span' = ceiling (reach / gridMeters) :: Int
      cells = nubOrd [(y + dy, x + dx) | h <- homesAt, let (y, x) = cellOf h, dy <- [- span' .. span'], dx <- [- span' .. span']]
      centreOf (y, x) = Maps.LatLong ((fromIntegral y + 0.5) * dLat) ((fromIntegral x + 0.5) * dLon)
      grid = [c | c <- map centreOf cells, any (\h -> RP.metersBetween h c <= reach) homesAt]
  found <- concat <$> inParallel (roadsNear merchantOperatingCity) (homesAt <> grid)
  let key (p, _) = (round (p.lat * 2.5e3) :: Integer, round (p.lon * 2.5e3) :: Integer)
      points = Map.elems (Map.fromListWith (\a b -> if isJust (snd b) && isNothing (snd a) then b else a) [(key r, r) | r <- found])
  classifyRoads merchantOperatingCity points

-- | Road segments near a point (the city's OSRM): where on each road, and its name (for naming the stop only).
roadsNear :: DMOC.MerchantOperatingCity -> Maps.LatLong -> Environment.Flow [(Maps.LatLong, Maybe Text)]
roadsNear merchantOperatingCity p = either (const []) identity <$> withTryCatch "shuttleRoutes:roadsNear" (roadsWithin RP.walkMeters merchantOperatingCity p)

-- | Road segments within metres of a point, cached (a found road only).
roadsWithin :: Double -> DMOC.MerchantOperatingCity -> Maps.LatLong -> Environment.Flow [(Maps.LatLong, Maybe Text)]
roadsWithin metres merchantOperatingCity p = do
  let cacheKey = "CorporateShuttle:Nearest:v2:" <> show (round metres :: Int) <> ":" <> show (round (p.lat * 1e5) :: Integer) <> ":" <> show (round (p.lon * 1e5) :: Integer)
  Redis.safeGet cacheKey >>= \case
    Just cached -> pure [(Maps.LatLong lat lon, name) | (lat, lon, name) <- cached]
    Nothing -> do
      res <- withTryCatch "shuttleRoutes:roadsNear" (Maps.getNearestPoints merchantOperatingCity.merchantId merchantOperatingCity.id Nothing (Maps.GetNearestPointsReq p (Just 5)))
      case res of
        Right resp -> do
          let found = [(w.location, mfilter (not . T.null) w.roadName) | w <- resp.waypoints, w.distance <= metres]
          -- "no road here" is not kept: it may only mean the road map does not reach here yet
          unless (null found) $ Redis.setExp cacheKey [(q.lat, q.lon, name) | (q, name) <- found] roadCacheSeconds
          pure found
        Left _ -> pure []

-- | Each road point's class from the road network itself, not its name: OSRM's travel time along the road for
-- classProbeMeters either way gives the speed the network holds for it (its road class: main roads are fast, lanes and
-- service roads slow). 3 a main road (mainRoadKmh and up), 2 an ordinary road (roadKmh and up), 1 a lane or side street.
classifyRoads :: DMOC.MerchantOperatingCity -> [(Maps.LatLong, Maybe Text)] -> Environment.Flow [RP.Site]
classifyRoads merchantOperatingCity points = do
  classed <- inParallel (\(p, name) -> (p,name,) . either (const Nothing) identity <$> withTryCatch "shuttleRoutes:roadClassCache" (Redis.safeGet (classKey p))) points
  let cached = [c | (_, _, c) <- classed]
      points' = [(p, name) | (p, name, _) <- classed]
      todo = [p | ((p, _), Nothing) <- zip points' cached]
      probes p = [offsetBy p classProbeMeters bearing | bearing <- [0, 90, 180, 270]]
      -- a few road points at a time, each to its own probes (a plain many-to-many table: stock OSRM has no one-to-one)
      batches = [(ps, concatMap probes ps) | ps <- chunksOf (pairChunk `div` 4) todo]
  answered <- concat <$> inParallel (uncurry table) batches
  let speeds =
        Map.fromListWith
          max
          [ (key6 p, meters / secs * 3.6)
            | ((p, q), (secs, meters)) <- answered,
              secs > 0,
              meters >= 0.4 * classProbeMeters,
              meters <= 1.4 * RP.metersBetween p q
          ]
      classOf kmh
        | kmh >= mainRoadKmh = RP.mainRoadClass
        | kmh >= roadKmh = 2
        | otherwise = 1
  void . withTryCatch "shuttleRoutes:roadClassSave" $ forM_ todo $ \p -> whenJust (Map.lookup (key6 p) speeds) $ \kmh -> Redis.setExp (classKey p) (classOf kmh) roadCacheSeconds
  pure [RP.Site p name (fromMaybe (maybe 1 classOf (Map.lookup (key6 p) speeds)) c) | ((p, name), c) <- zip points' cached]
  where
    key6 p = (round (p.lat * 1e6) :: Integer, round (p.lon * 1e6) :: Integer)
    classKey p = "CorporateShuttle:RoadClass:v2:" <> show (round (p.lat * 1e5) :: Integer) <> ":" <> show (round (p.lon * 1e5) :: Integer)
    -- only each road point's own probes count: a probe is within classProbeMeters (and a bit) of its road point
    table origins destinations = case (origins, destinations) of
      (o : os, d : ds) -> do
        res <- withTryCatch "shuttleRoutes:roadClass" (Maps.getOsrmDistances merchantOperatingCity.merchantId merchantOperatingCity.id Nothing (Maps.GetDistancesReq (o :| os) (d :| ds) Meter Nothing (Just Maps.CAR)))
        pure $ either (const []) (\rs -> [((r.origin, r.destination), (fromIntegral r.duration.getSeconds :: Double, fromIntegral r.distance.getMeters)) | r <- NE.toList rs, RP.metersBetween r.origin r.destination <= classProbeMeters * 1.05]) res
      _ -> pure []

-- | Road data barely changes: a week.
roadCacheSeconds :: Redis.ExpirationTime
roadCacheSeconds = 7 * 24 * 3600

-- | The point metres away on a compass bearing (degrees).
offsetBy :: Maps.LatLong -> Double -> Double -> Maps.LatLong
offsetBy p meters bearing =
  let b = bearing * pi / 180
   in Maps.LatLong (p.lat + meters * cos b / 111000) (p.lon + meters * sin b / (111000 * max 0.2 (cos (p.lat * pi / 180))))

-- | Someone no shared point suits walks to the nearest main road, however far (everyone is within a couple of
-- kilometres of one); where the road data does not reach, the best road the maps service finds near them.
ownStop :: DMOC.MerchantOperatingCity -> Maps.LatLong -> Environment.Flow RP.Site
ownStop merchantOperatingCity p = case MainRoads.nearestMainRoad 3000 p of
  Just r -> pure (RP.Site r.roadPointAt r.roadPointName r.roadPointClass)
  Nothing -> do
    classified <- classifyRoads merchantOperatingCity =<< roadsNear merchantOperatingCity p
    case sortOn (\s -> (negate s.siteClass, RP.metersBetween p s.siteAt)) classified of
      s : _ -> pure s
      [] -> do
        anyRoad <- either (const []) identity <$> withTryCatch "shuttleRoutes:anyRoad" (roadsWithin 1.0e7 merchantOperatingCity p)
        pure $ maybe (RP.Site p Nothing 1) (\(road, name) -> RP.Site road name 1) (listToMaybe (sortOn (RP.metersBetween p . fst) anyRoad))

-- | Road distances between points, both as given: ((origin, destination), (seconds, metres)); none when the maps service
-- cannot answer.
roadDistances :: DMOC.MerchantOperatingCity -> Maps.TravelMode -> [Maps.LatLong] -> [Maps.LatLong] -> Environment.Flow [((Maps.LatLong, Maps.LatLong), (Double, Double))]
roadDistances merchantOperatingCity mode origins destinations = case (origins, destinations) of
  (o : os, d : ds) -> do
    res <- withTryCatch "shuttleRoutes:distances" (Maps.getDistances merchantOperatingCity.merchantId merchantOperatingCity.id Nothing (Maps.GetDistancesReq (o :| os) (d :| ds) Meter Nothing (Just mode)))
    pure $ either (const []) (\rs -> [((r.origin, r.destination), (fromIntegral r.duration.getSeconds, fromIntegral r.distance.getMeters)) | r <- NE.toList rs]) res
  _ -> pure []

-- | Road travel between every two nodes, each way, from the maps service's matrix (one-way streets, bridges and signals
-- included); a pair it cannot answer is estimated from the straight line (1.4 times it, at 20 km/h).
roadMatrix :: DMOC.MerchantOperatingCity -> [Maps.LatLong] -> Environment.Flow RP.Matrix
roadMatrix merchantOperatingCity nodes = do
  let indexed = zip [0 :: Int ..] nodes
      key :: Maps.LatLong -> (Integer, Integer)
      key p = (round (p.lat * 1e6) :: Integer, round (p.lon * 1e6) :: Integer)
      indexOf = Map.fromList [(key p, i) | (i, p) <- reverse indexed]
      chunks = chunksOf matrixChunk nodes
  answered <- concat <$> inParallel (\(os, ds) -> roadDistances merchantOperatingCity Maps.CAR os ds) [(os, ds) | os <- chunks, ds <- chunks]
  let known = Map.fromList [((i, j), v) | ((o, d), v) <- answered, Just i <- [Map.lookup (key o) indexOf], Just j <- [Map.lookup (key d) indexOf], i /= j]
      estimate a b = let m = RP.metersBetween a b * 1.4 in (m / 1000 / 20 * 3600, m)
      full = Map.fromList [((i, j), Map.findWithDefault (estimate a b) (i, j) known) | (i, a) <- indexed, (j, b) <- indexed, i /= j]
  pure RP.Matrix {RP.travelSecs = Map.map fst full, RP.travelMeters = Map.map snd full}

chunksOf :: Int -> [a] -> [[a]]
chunksOf n xs = case splitAt n xs of
  ([], _) -> []
  (c, rest) -> c : chunksOf n rest

-- | Drive the stops in order along the roads, never in and back out the same way and never round a U-turn: (the stops
-- driven, each with whether it was moved; for each given point the stop it became; minutes from the first stop at each
-- stop; road line; metres). Each given point is (where, the homes of its riders: Nothing for the office, which never
-- moves).
--
--   1. through the way  a pickup whose riders can all walk (a kilometre at most) to a main road the shuttle drives anyway,
--                       from the stop before it to the stop after, is not driven to: it moves onto that road (its riders
--                       cross the road if they must), so the shuttle never turns off its way, into a side road or round a
--                       U-turn, for it
--   2. no spurs         the trip is driven through the stops left as one route (the road network never U-turns at a stop
--                       on it); a stop it would drive into and leave by the same road moves to where that road leaves the
--                       route, however far that is, so the shuttle never drives that stretch
--   3. one stop         stops that end up together (or whose riders can all walk to one of them) are one stop
drive :: DMOC.MerchantOperatingCity -> [(Maps.LatLong, Maybe [Maps.LatLong])] -> Environment.Flow ([(Maps.LatLong, Bool)], [Int], [Int], [[Double]], Int)
drive merchantOperatingCity inputs = do
  let stops0 = [Stop p hs [i] True | (i, (p, hs)) <- zip [0 ..] inputs]
  stops1 <- throughTheWay 1 stops0
  (stops2, (secs, meters, line)) <- noSpurs (4 :: Int) stops1
  let alongLine = scanl (+) 0 (zipWith RP.metersBetween line (drop 1 line))
      anchorsAt = anchorIndices line (map (.stopAt) (filter (.stopAnchor) stops2))
      -- every stop at its place on the line: a stop driven to where the line reaches it, any other on the stretch
      -- between the stops driven before and after it
      placed = snd (mapAccumL placeStop (0, anchorsAt) stops2)
      placeStop (fromIx, ixs) st
        | st.stopAnchor = case ixs of
          ix : rest -> ((ix, rest), (st, ix))
          [] -> ((fromIx, []), (st, fromIx))
        | otherwise =
          let toIx = fromMaybe (length line - 1) (listToMaybe ixs)
              stretch = take (toIx - fromIx + 1) (drop fromIx line)
           in case placeOn stretch st of
                Just (q, k) -> ((fromIx, ixs), (st {stopAt = q}, fromIx + k))
                Nothing -> ((fromIx, ixs), (st, fromIx))
      ordered = joinClose (sortOn snd placed)
      alongAt ix = fromMaybe 0 (listToMaybe (drop ix alongLine))
      total = max 1 (fromMaybe 1 (lastMay alongLine))
      offsets = drop 1 (scanl (\prev (k, (_, ix)) -> if k == (0 :: Int) then 0 else max (prev + 1) (round (alongAt ix / total * fromIntegral secs / 60) + k)) 0 (zip [0 ..] ordered))
      stopOf = IntMap.fromList [(i, k) | (k, (st, _)) <- zip [0 ..] ordered, i <- st.stopInputs]
      original i = maybe st0 fst (listToMaybe (drop i inputs)) where st0 = Maps.LatLong 0 0
      movedFrom st = any (\i -> RP.metersBetween st.stopAt (original i) > 30) st.stopInputs
  pure
    ( [(st.stopAt, movedFrom st) | (st, _) <- ordered],
      [IntMap.findWithDefault 0 i stopOf | i <- [0 .. length inputs - 1]],
      offsets,
      [[p.lat, p.lon] | p <- line],
      meters
    )
  where
    lastIx0 = length inputs - 1
    -- 1. a pickup the shuttle passes close enough to, between the stops driven before and after it, is not driven to
    throughTheWay k stops
      | k >= lastIx0 = pure stops
      | otherwise = case splitAt k stops of
        (before, st : after)
          | st.stopAnchor,
            isJust st.stopHomes,
            prevA : _ <- filter (.stopAnchor) (reverse before),
            nextA : _ <- filter (.stopAnchor) after -> do
            line <- routeLine prevA.stopAt nextA.stopAt
            let passing = takeWhile (not . (.stopAnchor)) (reverse before) <> [st] <> takeWhile (not . (.stopAnchor)) after
                fine = not (null line) && all (isJust . placeOn line) passing
            throughTheWay (k + 1) (if fine then before <> [st {stopAnchor = False}] <> after else stops)
        _ -> throughTheWay (k + 1) stops
    -- 2. drive through the stops driven to; one the shuttle would reach and leave along the same road moves to where
    -- that road leaves the route; again, until there is none
    noSpurs n stops = do
      let anchors = filter (.stopAnchor) stops
      route@(_, _, line) <- routeThrough merchantOperatingCity (map (.stopAt) anchors)
      let ixs = anchorIndices line (map (.stopAt) anchors)
          lastA = length anchors - 1
          moves =
            IntMap.fromList
              [ (k, q)
                | (k, (a, ix)) <- zip [0 ..] (zip anchors ixs),
                  k > 0,
                  k < lastA,
                  isJust a.stopHomes,
                  Just q <- [spurEntry (take (ix + 1) line) (drop ix line)],
                  RP.metersBetween q a.stopAt > 5
              ]
          anchorNo = snd (mapAccumL (\c st -> if st.stopAnchor then (c + 1, Just c) else (c, Nothing)) (0 :: Int) stops)
          moved = [maybe st (\q -> st {stopAt = q}) (a >>= (`IntMap.lookup` moves)) | (st, a) <- zip stops anchorNo]
      if n <= 0 || IntMap.null moves then pure (stops, route) else noSpurs (n - 1 :: Int) moved
    routeLine a b = do
      res <- withTryCatch "shuttleRoutes:throughPath" (Maps.getRoutes Nothing (Id.Id "corporate-shuttle-planner") merchantOperatingCity.merchantId (Just merchantOperatingCity.id) Nothing (Maps.GetRoutesReq (a :| [b]) (Just Maps.CAR) True))
      pure $ case res of
        Right (r : _) | not (null r.points) -> r.points
        _ -> []

-- | The whole trip as one route through its stops (so the road network's no-U-turn-at-a-stop rule holds at every stop):
-- (seconds, metres, road line); estimated from the straight lines when the maps service cannot answer.
routeThrough :: DMOC.MerchantOperatingCity -> [Maps.LatLong] -> Environment.Flow (Int, Int, [Maps.LatLong])
routeThrough merchantOperatingCity pts = case pts of
  a : rest@(_ : _) -> do
    res <- withTryCatch "shuttleRoutes:route" (Maps.getRoutes Nothing (Id.Id "corporate-shuttle-planner") merchantOperatingCity.merchantId (Just merchantOperatingCity.id) Nothing (Maps.GetRoutesReq (a :| rest) (Just Maps.CAR) True))
    pure $ case res of
      Right (r : _) | Just d <- r.duration, not (null r.points) -> (d.getSeconds, maybe estimateMeters (.getMeters) r.distance, r.points)
      _ -> (round (fromIntegral estimateMeters / 1000 / 20 * 3600 :: Double), estimateMeters, pts)
  _ -> pure (0, 0, pts)
  where
    estimateMeters = round (sum (zipWith RP.metersBetween pts (drop 1 pts)) * 1.4) :: Int

-- | A stop while a route is driven: where it is, its riders' homes (Nothing: the office), the given points it serves (more
-- than one when pickups were joined), and whether the shuttle drives to it (else it is on the way, wherever the route
-- between the stops driven passes it).
data Stop = Stop {stopAt :: Maps.LatLong, stopHomes :: Maybe [Maps.LatLong], stopInputs :: [Int], stopAnchor :: Bool}

-- | Where on a road line a pickup goes (and the line point's index): on a main road its riders can all walk to (a
-- kilometre at most), where it already is when the line passes within 150 m of it, else where its riders walk least.
-- Nothing when the line passes nowhere its riders can all walk to.
placeOn :: [Maps.LatLong] -> Stop -> Maybe (Maps.LatLong, Int)
placeOn line st = case st.stopHomes of
  Nothing -> Nothing
  Just hs ->
    let pts = MainRoads.densify line
        -- each densified point's index on the given line
        ixOf =
          snd
            ( mapAccumL
                ( \(i, rest) q -> case rest of
                    next : more | RP.metersBetween q next < 0.5 -> ((i + 1, more), i + 1)
                    _ -> ((i, rest), i)
                )
                (0 :: Int, drop 1 line)
                pts
            )
        roadData = isJust (MainRoads.nearestMainRoad 1000 st.stopAt)
        onMain q = not roadData || isJust (MainRoads.mainRoadAt q)
        walks q = [RP.walkEstimate h q | h <- hs]
        fits = [(q, i) | (q, i) <- zip pts ixOf, onMain q, all (<= RP.walkMeters) (walks q)]
        nearHere = sortOn (RP.metersBetween st.stopAt . fst) [c | c <- fits, RP.metersBetween st.stopAt (fst c) <= 150]
        leastWalk = sortOn (sum . walks . fst) fits
     in listToMaybe (nearHere <> leastWalk)

-- | Each stop's index on the trip's line, in order (the first line point that comes within 30 m of it after the previous
-- stop's, else the nearest one after it).
anchorIndices :: [Maps.LatLong] -> [Maps.LatLong] -> [Int]
anchorIndices line = snd . mapAccumL next 0
  where
    indexed = zip [0 :: Int ..] line
    next from p =
      let rest = drop from indexed
          ix = case [i | (i, q) <- rest, RP.metersBetween p q <= 30] of
            i : _ -> i
            [] -> maybe from fst (listToMaybe (sortOn (RP.metersBetween p . snd) rest))
       in (ix, ix)

-- | Stops next to each other on a route are one when they are mergeMeters apart or less, or when all their riders can
-- walk to one of them (the office never joins a pickup).
joinClose :: [(Stop, Int)] -> [(Stop, Int)]
joinClose = reverse . foldl join' []
  where
    join' acc cur@(st, _) = case acc of
      (prev, pix) : rest
        | Just ph <- prev.stopHomes,
          Just sh <- st.stopHomes,
          Just at' <- find (\q -> RP.metersBetween prev.stopAt st.stopAt <= mergeMeters || all (\h -> RP.walkEstimate h q <= RP.walkMeters) (ph <> sh)) [prev.stopAt, st.stopAt] ->
          (prev {stopAt = at', stopHomes = Just (ph <> sh), stopInputs = prev.stopInputs <> st.stopInputs}, pix) : rest
      _ -> cur : acc

-- | Pickups this close together on a route are one stop.
mergeMeters :: Double
mergeMeters = 150

-- | Where the shuttle would drive into a road for a stop and come back out the same way: the drive up to the stop (inPath,
-- ending at it) and after it (outPath, starting at it) share their stretch by the stop. The point where they part (the
-- start of that road), when that shared stretch is at least spurMinMeters: the stop moves there, however far, and the
-- shuttle never drives the stretch.
spurEntry :: [Maps.LatLong] -> [Maps.LatLong] -> Maybe Maps.LatLong
spurEntry inPath outPath =
  let back = take 600 (reverse inPath)
      backSegs = zip back (drop 1 back)
      -- the shuttle is going back the way it came: within spurToleranceMeters of the road it came by (the other
      -- carriageway of a divided road too) and heading the opposite way to how it came
      goingBack (q, q') =
        RP.metersBetween q q' < 1
          || case sortOn fst [(distanceToLine q [a, b], (a, b)) | (a, b) <- backSegs, RP.metersBetween a b >= 1] of
            (d, (a, b)) : _ -> d <= spurToleranceMeters && sameHeading (q, q') (a, b)
            [] -> False
      shared = map snd (takeWhile goingBack (zip outPath (drop 1 outPath)))
      stretch = sum (zipWith RP.metersBetween (take 1 outPath <> shared) shared)
   in if stretch >= spurMinMeters then lastMay shared else Nothing
  where
    sameHeading (p, q) (a, b) =
      let v x y = ((y.lon - x.lon) * cos (x.lat * pi / 180), y.lat - x.lat)
          (ux, uy) = v p q
          (wx, wy) = v a b
       in (ux * wx + uy * wy) / max 1e-12 (sqrt (ux * ux + uy * uy) * sqrt (wx * wx + wy * wy)) > 0.5

-- | A stretch the shuttle would drive in and back out shorter than this is left alone (a U-turn at the stop's own corner).
spurMinMeters, spurToleranceMeters :: Double
spurMinMeters = 40
spurToleranceMeters = 60

-- | Metres from a point to a road line (its nearest segment).
distanceToLine :: Maps.LatLong -> [Maps.LatLong] -> Double
distanceToLine q line = minimum (1e9 : map (RP.metersBetween q) (take 1 line) <> [toSegment a b | (a, b) <- zip line (drop 1 line)])
  where
    -- on a local flat projection around q, in metres
    xy p = ((p.lon - q.lon) * 111320 * cos (q.lat * pi / 180), (p.lat - q.lat) * 110540)
    toSegment a b =
      let (ax, ay) = xy a
          (bx, by) = xy b
          (dx, dy) = (bx - ax, by - ay)
          len2 = dx * dx + dy * dy
          t = if len2 == 0 then 0 else max 0 (min 1 (negate (ax * dx + ay * dy) / len2))
          (px, py) = (ax + t * dx, ay + t * dy)
       in sqrt (px * px + py * py)

-- | The road (or the area) a stop is on, never a house number or an employee's address.
stopName :: DMOC.MerchantOperatingCity -> Maps.LatLong -> Environment.Flow Text
stopName merchantOperatingCity p =
  namedRoad >>= \case
    Just name -> pure name
    Nothing -> placeName
  where
    placeName = do
      res <- withTryCatch "shuttleRoutes:name" (Maps.getPlaceName merchantOperatingCity.merchantId merchantOperatingCity.id Nothing (Maps.GetPlaceNameReq (Maps.ByLatLong p) Nothing Nothing))
      let components = either (const []) (concatMap (.addressComponents)) res
          named kinds = listToMaybe [c.longName | c <- components, any (`elem` c.types) kinds]
      pure $ fromMaybe "Pickup point" (named ["route"])
    -- the nearest road with a name within nameMaxMeters (the stop itself snaps to a road within snapMaxMeters)
    namedRoad = do
      res <- withTryCatch "shuttleRoutes:roadName" (Maps.getNearestPoints merchantOperatingCity.merchantId merchantOperatingCity.id Nothing (Maps.GetNearestPointsReq p (Just 10)))
      pure $ either (const Nothing) (\resp -> listToMaybe [name | w <- resp.waypoints, w.distance <= nameMaxMeters, Just name <- [mfilter (not . T.null) w.roadName]]) res

-- | The nearest road to a point (the city's OSRM), when it is within snapMaxMeters: where a stop snaps to, and its name.
nearestRoad :: DMOC.MerchantOperatingCity -> Maps.LatLong -> Environment.Flow (Maybe Maps.NearestPoint)
nearestRoad merchantOperatingCity p = do
  res <- withTryCatch "shuttleRoutes:nearest" (Maps.getNearestPoints merchantOperatingCity.merchantId merchantOperatingCity.id Nothing (Maps.GetNearestPointsReq p (Just 5)))
  pure $ case res of
    -- the nearest road with a name (an unnamed lane says nothing to a rider), else the nearest road
    Right resp ->
      let near = filter (\w -> w.distance <= snapMaxMeters) resp.waypoints
       in find (isJust . mfilter (not . T.null) . (.roadName)) near <|> listToMaybe near
    Left _ -> Nothing

-- | The company's code in every id: its name's initials ("Namma Yatri" -> NY), or the whole name when it is one word
-- ("Juspay" -> JUSPAY); words such as Corp or Pvt Ltd are left out ("ACME Corp" -> ACME).
orgCode :: Text -> Text
orgCode companyName =
  let ws = filter ((`notElem` companyWords) . T.toLower) (T.words (T.map (\c -> if isAlphaNum c then c else ' ') companyName))
      companyWords = ["corp", "corporation", "inc", "ltd", "limited", "pvt", "private", "llc", "llp", "co", "company"]
   in T.toUpper (T.take 8 (if length ws > 1 then T.concat (map (T.take 1) ws) else T.concat ws))

routeName :: [PlannedStop] -> Text
routeName stops = T.intercalate " → " (map NE.head (NE.group (map (.name) stops)))

mkTripRow :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> UTCTime -> Text -> Text -> Text -> Int -> Int -> DShuttlePublishedTrip.ShuttlePublishedTrip
mkTripRow config merchantOperatingCity now routeCode tripId day dep riders =
  DShuttlePublishedTrip.ShuttlePublishedTrip
    { tripId,
      day,
      feedKey = config.feedKey,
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

-- | These routes' trips become the given rows: a row with the same trip and day is updated, rows no longer given are
-- removed, the rest created.
replaceTrips :: DIBC.IntegratedBPPConfig -> [Text] -> [DShuttlePublishedTrip.ShuttlePublishedTrip] -> [DShuttlePublishedTrip.ShuttlePublishedTrip] -> Environment.Flow ()
replaceTrips config routeCodes timetable rows = do
  let tripKey t = (t.tripId, t.day)
      current = filter (\t -> t.routeCode `elem` routeCodes) timetable
  forM_ (filter (\t -> tripKey t `notElem` map tripKey rows) current) $ \t -> QShuttlePublishedTrip.deleteByFeedKeyAndTripIdAndDay config.feedKey t.tripId t.day
  forM_ rows $ \t -> if tripKey t `elem` map tripKey current then QShuttlePublishedTrip.updateByPrimaryKey t else QShuttlePublishedTrip.create t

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
-- Each service date has two sessions, planned apart: MORNING (the trips to the office) and EVENING (the trips home).
-- Until a session's plan is fixed (showRideBeforeSec before its first departure, the city's corporateShuttleConfig) it
-- follows the riders coming so far; the finalise job then fixes it (its routes recomputed through the stops someone still
-- boards or leaves at) and records every rider's trip. From then each trip shows as an upcoming ride and can be
-- cancelled or moved to another time with a free seat until changeWindowSec before the rider boards. Once that window
-- has closed and ops load that day's downloaded feed into GIMS, each rider's ticket is booked on the trip GIMS serves.

sessionDirection :: DShuttleTrip.ShuttleSession -> Text
sessionDirection DShuttleTrip.MORNING = "TO_OFFICE"
sessionDirection DShuttleTrip.EVENING = "FROM_OFFICE"

-- | The riders of these forms confirmed for the date, each with their pass term covering it when they have one. With
-- the city's requireSubscription only those with such a term; else every form, the form being the confirmation (a
-- term then only gives the pickup stop the rider chose).
enrolledOn :: DRC.CorporateShuttleConfig -> Day -> [DShuttleInterest.ShuttleInterest] -> Environment.Flow [(DShuttleInterest.ShuttleInterest, Maybe DPurchasedPassPayment.PurchasedPassPayment)]
enrolledOn shuttleCfg date interests = do
  terms <- inParallel (\i -> (i,) . find (covers date) <$> QPurchasedPassPayment.findAllByPersonIdAndStatuses (Just 5) Nothing i.personId [DPurchasedPass.Active, DPurchasedPass.PreBooked]) interests
  pure [x | x@(_, term) <- terms, isJust term || not shuttleCfg.requireSubscription]

-- | A term that is live on the date.
covers :: Day -> DPurchasedPassPayment.PurchasedPassPayment -> Bool
covers date t = t.status `elem` [DPurchasedPass.Active, DPurchasedPass.PreBooked] && t.startDate <= date && date <= t.endDate

-- | Whether the employee's form has them riding that session on that date: one of their weekdays and directions, and
-- not paused.
ridesOn :: Day -> DShuttleTrip.ShuttleSession -> DShuttleInterest.ShuttleInterest -> Bool
ridesOn date session i = dayOfWeek date `elem` i.daysOfWeek && i.tripType `elem` legs && not (TripRules.pausedOn date i)
  where
    legs = case session of
      DShuttleTrip.MORNING -> [DShuttleInterest.TO_OFFICE, DShuttleInterest.ROUND_TRIP]
      DShuttleTrip.EVENING -> [DShuttleInterest.TO_HOME, DShuttleInterest.ROUND_TRIP]

sessionKey, sessionLockKey :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Text
sessionKey cityId date session = "CorporateShuttle:Session:" <> plannerVersion <> ":" <> cityId.getId <> ":" <> show date <> ":" <> show session
sessionLockKey cityId date session = "CorporateShuttle:SessionLock:" <> cityId.getId <> ":" <> show date <> ":" <> show session

-- | The stops the job left out when it fixed the session (nobody coming uses them), and when the session's plan is fixed
-- (the job saves it from the city's config, for the control centre).
droppedStopsKey, cutoffKey :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Text
droppedStopsKey cityId date session = "CorporateShuttle:Dropped:" <> cityId.getId <> ":" <> show date <> ":" <> show session
cutoffKey cityId date session = "CorporateShuttle:Cutoff:" <> cityId.getId <> ":" <> show date <> ":" <> show session

-- | When the job fixes the session's plan.
saveCutoff :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> UTCTime -> Environment.Flow ()
saveCutoff cityId date session closesAt = Redis.setExp (cutoffKey cityId date session) closesAt (3 * 24 * 3600)

-- | A date and session's window and what the job did after it, for the control centre's demo panel.
getShuttleInterestSessionStatus :: Id.ShortId DMerchant.Merchant -> Context.City -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow ShuttleInterestAPI.ShuttleSessionStatusResp
getShuttleInterestSessionStatus merchantShortId opCity serviceDate session = do
  merchantOperatingCity <- findCity merchantShortId opCity
  let cityId = merchantOperatingCity.id
  cutoff <- Redis.safeGet (cutoffKey cityId serviceDate session)
  plan <- finalisedPlan cityId serviceDate session
  dropped <- fromMaybe [] <$> Redis.safeGet (droppedStopsKey cityId serviceDate session)
  trips <- QShuttleTrip.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId serviceDate session
  let count st = length (filter ((== st) . (.status)) trips)
  pure
    ShuttleInterestAPI.ShuttleSessionStatusResp
      { serviceDate,
        session,
        cutoff,
        finalised = isJust plan,
        routes = maybe [] (map ((.routeCode) . fst)) plan,
        droppedStops = dropped,
        coming = count DShuttleTrip.CONFIRMED + count DShuttleTrip.TICKETED,
        cancelled = count DShuttleTrip.CANCELLED,
        confirmed = count DShuttleTrip.CONFIRMED,
        ticketed = count DShuttleTrip.TICKETED
      }

type Plan = [(PlannedRoute, [DShuttlePublishedTrip.ShuttlePublishedTrip])]

finalisedPlan :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow (Maybe Plan)
finalisedPlan cityId date session = Redis.safeGet (sessionKey cityId date session)

-- | The session's plan is fixed.
isFinalised :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow Bool
isFinalised cityId date session = isJust <$> finalisedPlan cityId date session

-- | The session's plan: the fixed one once fixed, else for the riders coming so far.
sessionPlan :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow Plan
sessionPlan config merchantOperatingCity date session =
  finalisedPlan merchantOperatingCity.id date session >>= maybe (livePlan config merchantOperatingCity date session) pure

-- | The interest forms' plan (its stops fixed) for the riders of that date and session: subscribed on the date, riding
-- that session that weekday and not cancelled it. Stops nobody boards or leaves at drop out and the routes are driven
-- again (comingPlan). Route and trip ids get the session's tag (CORP-NY-1-AM, CORP-NY-1-AM-0830), so a date's morning
-- and evening plans go in one feed.
livePlan :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow Plan
livePlan config merchantOperatingCity date session = do
  (riders, chosen) <- sessionRiders merchantOperatingCity date session
  planForRiders config merchantOperatingCity date session riders chosen

-- | livePlan for the given riders (by person id) and their chosen pickup stops: the control centre's analysis also plans
-- for every subscribed rider, cancelled or not, to compare with.
planForRiders :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Set.Set Text -> Map.Map Text Text -> Environment.Flow Plan
planForRiders config merchantOperatingCity date session riders chosen = do
  planned <- planCity config merchantOperatingCity False
  let day = T.toLower (show (dayOfWeek date))
      full = withChosenStops (sessionDirection session) chosen planned
      isComing route (tid, d) r = d == day && Set.member r riders && (snd <$> Map.lookup tid route.tripSlots) == Just (sessionDirection session)
  map tag <$> comingPlan config merchantOperatingCity isComing full
  where
    suffix = case session of DShuttleTrip.MORNING -> "-AM"; DShuttleTrip.EVENING -> "-PM"
    tag :: (PlannedRoute, [DShuttlePublishedTrip.ShuttlePublishedTrip]) -> (PlannedRoute, [DShuttlePublishedTrip.ShuttlePublishedTrip])
    tag (r, rows) =
      let code = r.routeCode <> suffix
          retag tid = code <> T.drop (T.length r.routeCode) tid
       in ( r {routeCode = code, tripSlots = Map.mapKeys retag r.tripSlots, tripRiders = Map.mapKeys (\(tid, d) -> (retag tid, d)) r.tripRiders},
            [t {DShuttlePublishedTrip.tripId = retag t.tripId, DShuttlePublishedTrip.routeCode = code} | t <- rows]
          )

-- | The riders of a date and session (confirmed for that day (enrolledOn), riding that session that weekday, not paused
-- and not cancelled it), and each one's stop: the one on their form, else the one their pass term was bought for.
sessionRiders :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow (Set.Set Text, Map.Map Text Text)
sessionRiders merchantOperatingCity date session = do
  shuttleCfg <- SShuttleConfig.getShuttleConfig merchantOperatingCity.id
  companies <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id DPassType.RegularPass
  interests <- filter (ridesOn date session) . concat <$> forM (filter (\c -> not (null c.emailDomains)) companies) (allInterests merchantOperatingCity)
  cancelled <- Set.fromList . map (.personId) . filter ((== DShuttleTrip.CANCELLED) . (.status)) <$> QShuttleTrip.findAllByMerchantOperatingCityIdAndServiceDateAndSession merchantOperatingCity.id date session
  riders <- enrolledOn shuttleCfg date (filter (\i -> i.personId `Set.notMember` cancelled) interests)
  pure
    ( Set.fromList [i.personId.getId | (i, _) <- riders],
      Map.fromList [(i.personId.getId, stop) | (i, term) <- riders, Just stop <- [i.stopCode <|> (term >>= (.sourceStopCode))]]
    )

-- | Riders ride from the stop they subscribed with: in the direction's routes, each rider with a chosen stop that one of
-- them serves is moved there (off the stop and trips the planner gave them, onto that route's first trip in the
-- direction, on the same days). A rider whose stop no route serves keeps the planner's stop.
withChosenStops :: Text -> Map.Map Text Text -> Plan -> Plan
withChosenStops dir chosen plan = foldl move plan (Map.toList chosen)
  where
    inDir :: PlannedRoute -> [Text]
    inDir r = [tid | (tid, (_, d)) <- Map.toList r.tripSlots, d == dir]
    serves :: Text -> PlannedRoute -> Bool
    serves stop r = not (null (inDir r)) && any (\st -> not st.isOffice && st.stopCode == stop) r.stops
    move p (rider, stop) = case find (serves stop . fst) p of
      Nothing -> p
      Just (target, _) ->
        let days = nubOrd [d | (r, _) <- p, ((tid, d), ids) <- Map.toList r.tripRiders, tid `elem` inDir r, rider `elem` ids]
            offAll :: PlannedRoute -> PlannedRoute
            offAll r =
              r
                { stops = [st {stopRiders = filter (/= rider) st.stopRiders} | st <- r.stops],
                  tripRiders = Map.mapWithKey (\(tid, _) ids -> if tid `elem` inDir r then filter (/= rider) ids else ids) r.tripRiders
                }
            onto :: PlannedRoute -> PlannedRoute
            onto r = case inDir r of
              (tid : _) ->
                r
                  { stops = [if not st.isOffice && st.stopCode == stop then st {stopRiders = nubOrd (rider : st.stopRiders)} else st | st <- r.stops],
                    tripRiders = foldl (\m d -> Map.insertWith (\new old -> nubOrd (old <> new)) (tid, d) [rider] m) r.tripRiders days
                  }
              [] -> r
         in if null days then p else [(if r.routeCode == target.routeCode then onto (offAll r) else offAll r, rows) | (r, rows) <- p]

-- | The employee cancels one trip (or takes the cancellation back).
--
-- Before the session's plan is fixed (showRideBeforeSec before its first departure) the cancellation only changes who
-- the plan is made for. Once it is fixed, the trip can be changed until its change window closes (changeWindowSec before
-- the rider boards): cancelling frees the seat, and taking it back needs a seat still free on the same trip.
cancelTrip :: DPerson.Person -> Day -> DShuttleTrip.ShuttleSession -> Bool -> Environment.Flow ()
cancelTrip person date session cancel = do
  let cityId = person.merchantOperatingCityId
  timeDiff <- SharedCabPass.cityTimeDiff cityId
  now <- getCurrentTime
  when (date < Rules.localDay timeDiff now) $ throwError (InvalidRequest "Past trips cannot be changed")
  Redis.withWaitAndLockRedis (sessionLockKey cityId date session) 300 100000 $ do
    mbTrip <- QShuttleTrip.findByPersonIdAndServiceDateAndSession person.id date session
    finalisedPlan cityId date session >>= \case
      Nothing -> case mbTrip of
        Nothing | cancel -> do
          rowId <- Id.Id <$> generateGUID
          QShuttleTrip.create
            DShuttleTrip.ShuttleTrip
              { id = rowId,
                personId = person.id,
                serviceDate = date,
                session,
                status = DShuttleTrip.CANCELLED,
                stopCode = Nothing,
                routeId = Nothing,
                tripId = Nothing,
                ticketId = Nothing,
                merchantId = person.merchantId,
                merchantOperatingCityId = cityId,
                createdAt = now,
                updatedAt = now
              }
        Just trip | not cancel -> QShuttleTrip.deleteById trip.id
        _ -> pure ()
      Just plan -> do
        trip <- mbTrip & fromMaybeM (InvalidRequest "You have no shuttle trip in this session")
        let asked = if cancel then DShuttleTrip.CANCELLED else DShuttleTrip.CONFIRMED
            alreadyThere = trip.status == asked || (not cancel && trip.status == DShuttleTrip.TICKETED)
        unless alreadyThere $ do
          when (trip.status == DShuttleTrip.TICKETED) $ throwError (InvalidRequest "Your ticket for this trip is already issued")
          (routeId, tid, stop) <- tripPlace trip & fromMaybeM (InvalidRequest "This trip was cancelled before the shuttle times were set; it cannot be taken back now")
          cfg <- SShuttleConfig.getShuttleConfig cityId
          leg <- legOn timeDiff date session plan routeId tid stop & fromMaybeM (InvalidRequest "This trip is no longer in the shuttle plan")
          unless (TripRules.changeOpen cfg now leg.boardingAt) $ throwError (InvalidRequest "The cancellation window for this trip has closed")
          if cancel
            then savePlan cityId date session (reseat person.id.getId (dayName date) stop (Just (routeId, tid)) Nothing plan)
            else do
              taken <- seatsTaken <$> QShuttleTrip.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session
              when (TripRules.freeSeats cfg (Map.findWithDefault 0 tid taken) <= 0) $
                throwError (InvalidRequest "Your shuttle is full now; reschedule to another time")
              savePlan cityId date session (reseat person.id.getId (dayName date) stop Nothing (Just (routeId, tid)) plan)
          QShuttleTrip.updateByPrimaryKey trip {DShuttleTrip.status = asked, DShuttleTrip.updatedAt = now}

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
      timeAt st = Rules.departureAt timeDiff date ((departure + st.minutesFromStart) * 60)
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
            else (r {tripRiders = trips, stops = map atStop r.stops}, [row {DShuttlePublishedTrip.riders = length (Map.findWithDefault [] (row.tripId, row.day) trips)} | row <- rows])

savePlan :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Plan -> Environment.Flow ()
savePlan cityId date session plan = Redis.setExp (sessionKey cityId date session) plan (3 * 24 * 3600)

-- | Another time of the same date and session the rider can move to.
data TripOption = TripOption {optionRouteId :: Text, optionTripId :: Text, optionBoardingAt :: UTCTime, optionArrivalAt :: UTCTime, optionFreeSeats :: Int}

-- | The other trips of the fixed plan that day the same way that stop at the rider's stop, have a free seat and are still
-- before their own change window closes, soonest first. Empty once the rider's own trip's window has closed.
tripOptions :: DRC.CorporateShuttleConfig -> Seconds -> UTCTime -> Day -> DShuttleTrip.ShuttleSession -> Plan -> Map.Map Text Int -> RiderLeg -> (Text, Text, Text) -> [TripOption]
tripOptions cfg timeDiff now date session plan taken current (_, tid, stop)
  | not (TripRules.changeOpen cfg now current.boardingAt) = []
  | otherwise =
    sortOn
      (.optionBoardingAt)
      [ TripOption {optionRouteId = r.routeCode, optionTripId = row.tripId, optionBoardingAt = leg.boardingAt, optionArrivalAt = leg.arrivalAt, optionFreeSeats = free}
        | (r, rows) <- plan,
          row <- rows,
          row.day == dayName date,
          row.tripId /= tid,
          (snd <$> Map.lookup row.tripId r.tripSlots) == Just (sessionDirection session),
          Just leg <- [legOn timeDiff date session plan r.routeCode row.tripId stop],
          TripRules.changeOpen cfg now leg.boardingAt,
          let free = TripRules.freeSeats cfg (Map.findWithDefault 0 row.tripId taken),
          free > 0
      ]

-- | The rider's trip of a date and session as the app shows it.
data RiderTripView = RiderTripView
  { viewTrip :: Maybe DShuttleTrip.ShuttleTrip,
    viewFinalised :: Bool,
    viewLeg :: Maybe RiderLeg,
    viewShowRide :: Bool,
    viewChangeClosesAt :: Maybe UTCTime,
    viewCanCancel :: Bool,
    viewCanUndoCancel :: Bool,
    viewCanReschedule :: Bool,
    viewDriverDetailsFrom :: Maybe UTCTime,
    viewBooking :: Maybe DFRFSTicketBooking.FRFSTicketBooking -- the ticket booking, once the driver and vehicle are due
  }

riderTripView :: DPerson.Person -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow RiderTripView
riderTripView person date session = do
  let cityId = person.merchantOperatingCityId
  timeDiff <- SharedCabPass.cityTimeDiff cityId
  now <- getCurrentTime
  mbTrip <- QShuttleTrip.findByPersonIdAndServiceDateAndSession person.id date session
  let notPast = date >= Rules.localDay timeDiff now
      status = (.status) <$> mbTrip
  finalisedPlan cityId date session >>= \case
    -- not fixed yet: the trip can be cancelled (or the cancellation taken back), and there is no ride to show
    Nothing ->
      pure
        RiderTripView
          { viewTrip = mbTrip,
            viewFinalised = False,
            viewLeg = Nothing,
            viewShowRide = False,
            viewChangeClosesAt = Nothing,
            viewCanCancel = notPast && status /= Just DShuttleTrip.CANCELLED,
            viewCanUndoCancel = notPast && status == Just DShuttleTrip.CANCELLED,
            viewCanReschedule = False,
            viewDriverDetailsFrom = Nothing,
            viewBooking = Nothing
          }
    Just plan -> do
      cfg <- SShuttleConfig.getShuttleConfig cityId
      let place = mbTrip >>= tripPlace
          mbLeg = place >>= \(rid, tid, stop) -> legOn timeDiff date session plan rid tid stop
          open = maybe False (TripRules.changeOpen cfg now . (.boardingAt)) mbLeg
      taken <-
        if open
          then seatsTaken <$> QShuttleTrip.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session
          else pure Map.empty
      let options = case (mbLeg, place) of
            (Just leg, Just p) | status == Just DShuttleTrip.CONFIRMED -> tripOptions cfg timeDiff now date session plan taken leg p
            _ -> []
          seatBack = maybe False (\(_, tid, _) -> TripRules.freeSeats cfg (Map.findWithDefault 0 tid taken) > 0) place
          driverDue = maybe False (TripRules.driverDetailsDue cfg now . (.boardingAt)) mbLeg
      booking <- case mbTrip >>= (.ticketId) of
        Just ticketId | driverDue -> QFRFSTicketBooking.findById (Id.Id ticketId)
        _ -> pure Nothing
      pure
        RiderTripView
          { viewTrip = mbTrip,
            viewFinalised = True,
            viewLeg = mbLeg,
            viewShowRide = maybe False (\leg -> status /= Just DShuttleTrip.CANCELLED && TripRules.rideVisible cfg now leg.boardingAt leg.arrivalAt) mbLeg,
            viewChangeClosesAt = TripRules.changeWindowClosesAt cfg . (.boardingAt) <$> mbLeg,
            viewCanCancel = open && status == Just DShuttleTrip.CONFIRMED,
            viewCanUndoCancel = open && status == Just DShuttleTrip.CANCELLED && seatBack,
            viewCanReschedule = not (null options),
            viewDriverDetailsFrom = TripRules.driverDetailsFrom cfg . (.boardingAt) <$> mbLeg,
            viewBooking = booking
          }

-- | The rider's fixed trips to show now as upcoming rides (from showRideBeforeSec before boarding until it arrives),
-- soonest first: every date the window can reach, both sessions.
upcomingRides :: DPerson.Person -> Environment.Flow [(Day, DShuttleTrip.ShuttleSession, RiderTripView)]
upcomingRides person = do
  cfg <- SShuttleConfig.getShuttleConfig person.merchantOperatingCityId
  timeDiff <- SharedCabPass.cityTimeDiff person.merchantOperatingCityId
  now <- getCurrentTime
  let today = Rules.localDay timeDiff now
  views <- forM [(date, session) | date <- datesWithin cfg today, session <- [DShuttleTrip.MORNING, DShuttleTrip.EVENING]] $ \(date, session) ->
    (date,session,) <$> riderTripView person date session
  pure (sortOn (\(_, _, v) -> (.boardingAt) <$> v.viewLeg) [x | x@(_, _, v) <- views, v.viewShowRide])

-- | Today and every later date a session can be within showRideBeforeSec of.
datesWithin :: DRC.CorporateShuttleConfig -> Day -> [Day]
datesWithin cfg today = [addDays n today | n <- [0 .. ceiling (fromIntegral cfg.showRideBeforeSec / (24 * 3600 :: Double))]]

-- | The rider paused the shuttle from fromDate (through mbUntil, or on): their trips already fixed on those dates are
-- cancelled while their change window is open; the rest (window closed, or ticketed) are kept. Gives (cancelled, kept).
cancelTripsInPause :: DPerson.Person -> Day -> Maybe Day -> Environment.Flow (Int, Int)
cancelTripsInPause person fromDate mbUntil = do
  cfg <- SShuttleConfig.getShuttleConfig person.merchantOperatingCityId
  timeDiff <- SharedCabPass.cityTimeDiff person.merchantOperatingCityId
  now <- getCurrentTime
  let dates = [d | d <- datesWithin cfg (Rules.localDay timeDiff now), fromDate <= d, maybe True (d <=) mbUntil]
  results <- forM [(d, s') | d <- dates, s' <- [DShuttleTrip.MORNING, DShuttleTrip.EVENING]] $ \(date, session) ->
    QShuttleTrip.findByPersonIdAndServiceDateAndSession person.id date session >>= \case
      Just trip | trip.status == DShuttleTrip.CONFIRMED -> Just . either (const False) (const True) <$> withTryCatch "shuttlePause:cancel" (cancelTrip person date session True)
      Just trip | trip.status == DShuttleTrip.TICKETED -> pure (Just False)
      _ -> pure Nothing
  pure (length [() | Just True <- results], length [() | Just False <- results])

-- | The rider's other times for their trip of a date and session (see tripOptions).
rescheduleOptions :: DPerson.Person -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow [TripOption]
rescheduleOptions person date session = do
  let cityId = person.merchantOperatingCityId
  finalisedPlan cityId date session >>= \case
    Nothing -> pure []
    Just plan -> do
      cfg <- SShuttleConfig.getShuttleConfig cityId
      timeDiff <- SharedCabPass.cityTimeDiff cityId
      now <- getCurrentTime
      QShuttleTrip.findByPersonIdAndServiceDateAndSession person.id date session >>= \case
        Just trip | trip.status == DShuttleTrip.CONFIRMED,
                    Just p@(rid, tid, stop) <- tripPlace trip,
                    Just leg <- legOn timeDiff date session plan rid tid stop -> do
          taken <- seatsTaken <$> QShuttleTrip.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session
          pure (tripOptions cfg timeDiff now date session plan taken leg p)
        _ -> pure []

-- | Moves the rider's trip of a date and session onto another of its times (one of tripOptions), under the session's lock
-- so two riders cannot both take a trip's last seat.
rescheduleTrip :: DPerson.Person -> Day -> DShuttleTrip.ShuttleSession -> Text -> Environment.Flow ()
rescheduleTrip person date session newTripId = do
  let cityId = person.merchantOperatingCityId
  Redis.withWaitAndLockRedis (sessionLockKey cityId date session) 300 100000 $ do
    plan <- finalisedPlan cityId date session >>= fromMaybeM (InvalidRequest "The shuttle times for this trip are not set yet")
    cfg <- SShuttleConfig.getShuttleConfig cityId
    timeDiff <- SharedCabPass.cityTimeDiff cityId
    now <- getCurrentTime
    trip <- QShuttleTrip.findByPersonIdAndServiceDateAndSession person.id date session >>= fromMaybeM (InvalidRequest "You have no shuttle trip in this session")
    unless (trip.status == DShuttleTrip.CONFIRMED) $ throwError (InvalidRequest "Only a confirmed trip can be rescheduled")
    p@(routeId, tid, stop) <- tripPlace trip & fromMaybeM (InvalidRequest "This trip has no shuttle time yet")
    leg <- legOn timeDiff date session plan routeId tid stop & fromMaybeM (InvalidRequest "This trip is no longer in the shuttle plan")
    unless (TripRules.changeOpen cfg now leg.boardingAt) $ throwError (InvalidRequest "The rescheduling window for this trip has closed")
    taken <- seatsTaken <$> QShuttleTrip.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session
    option <-
      find ((== newTripId) . (.optionTripId)) (tripOptions cfg timeDiff now date session plan taken leg p)
        & fromMaybeM (InvalidRequest "That time has no free seat at your stop, or can no longer be changed to")
    savePlan cityId date session (reseat person.id.getId (dayName date) stop (Just (routeId, tid)) (Just (option.optionRouteId, option.optionTripId)) plan)
    QShuttleTrip.updateByPrimaryKey trip {DShuttleTrip.routeId = Just option.optionRouteId, DShuttleTrip.tripId = Just option.optionTripId, DShuttleTrip.updatedAt = now}

-- | When the first shuttle of each session of these dates leaves, from the city's plan of every interest form: the
-- session's plan is fixed showRideBeforeSec before that. The plan for the riders still coming has the same slots, its
-- morning trips leaving a few minutes later when stops drop out (or earlier when a small trip's riders join another).
sessionFirstDepartures :: Id.Id DMOC.MerchantOperatingCity -> [Day] -> Environment.Flow [(Day, DShuttleTrip.ShuttleSession, UTCTime)]
sessionFirstDepartures cityId dates = do
  merchantOperatingCity <- QMerchantOperatingCity.findById cityId >>= fromMaybeM (InvalidRequest ("City not found: " <> cityId.getId))
  config <- requireCorpConfig merchantOperatingCity
  timeDiff <- SharedCabPass.cityTimeDiff cityId
  full <- planCity config merchantOperatingCity False
  pure
    [ (date, session, Rules.departureAt timeDiff date (earliest * 60))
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

-- | Fix the session's plan (the job does it showRideBeforeSec before the session's first departure) and record every
-- rider's trip on it (CONFIRMED, with the stop, route and trip), then tell each rider their trip (the daily trip details
-- push). Logs the stops left with nobody. Once only: a session already fixed is left as it is, and nobody is told again.
finaliseSession :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow ()
finaliseSession cityId date session = do
  merchantOperatingCity <- QMerchantOperatingCity.findById cityId >>= fromMaybeM (InvalidRequest ("City not found: " <> cityId.getId))
  config <- requireCorpConfig merchantOperatingCity
  fixed <- Redis.withWaitAndLockRedis (sessionLockKey cityId date session) 300 100000 $ do
    done <- isFinalised cityId date session
    if done
      then pure Nothing
      else do
        full <- planCity config merchantOperatingCity False
        plan <- livePlan config merchantOperatingCity date session
        let dir = sessionDirection session
            stopsOf routes = nubOrd [st.stopCode | (r, _) <- routes, dir `elem` map snd (Map.elems r.tripSlots), st <- r.stops, not st.isOffice]
            served = stopsOf plan
            emptyStops = filter (`notElem` served) (stopsOf full)
            assigned =
              Map.fromList
                [ (Id.Id rider, (st.stopCode, r.routeCode, tid))
                  | (r, _) <- plan,
                    ((tid, _), ids) <- Map.toList r.tripRiders,
                    rider <- ids,
                    Just st <- [find (\s -> not s.isOffice && rider `elem` s.stopRiders) r.stops]
                ]
        existing <- Map.fromList . map (\t -> (t.personId, t)) <$> QShuttleTrip.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session
        now <- getCurrentTime
        forM_ (Map.toList assigned) $ \(personId, (stop, route, trip)) -> case Map.lookup personId existing of
          Just t -> QShuttleTrip.updateByPrimaryKey t {DShuttleTrip.status = DShuttleTrip.CONFIRMED, DShuttleTrip.stopCode = Just stop, DShuttleTrip.routeId = Just route, DShuttleTrip.tripId = Just trip, DShuttleTrip.updatedAt = now}
          Nothing -> do
            rowId <- Id.Id <$> generateGUID
            QShuttleTrip.create DShuttleTrip.ShuttleTrip {id = rowId, personId, serviceDate = date, session, status = DShuttleTrip.CONFIRMED, stopCode = Just stop, routeId = Just route, tripId = Just trip, ticketId = Nothing, merchantId = merchantOperatingCity.merchantId, merchantOperatingCityId = cityId, createdAt = now, updatedAt = now}
        Redis.setExp (sessionKey cityId date session) plan (3 * 24 * 3600)
        Redis.setExp (droppedStopsKey cityId date session) emptyStops (3 * 24 * 3600)
        logInfo $
          "Corporate shuttle: finalised " <> show date <> " " <> show session <> ": " <> show (Map.size assigned) <> " riders on "
            <> show (length plan)
            <> " routes "
            <> show (map ((.routeCode) . fst) plan)
            <> "; stops with no riders, left out: "
            <> show emptyStops
        pure (Just (plan, Map.toList assigned))
  -- outside the session's lock: a push per rider must not hold up cancellations
  timeDiff <- SharedCabPass.cityTimeDiff cityId
  forM_ fixed $ \(plan, assigned) -> forM_ assigned $ \(personId, (stop, route, trip)) ->
    withTryCatch "shuttleSession:notify" (notifyTrip timeDiff plan personId stop route trip) >>= \case
      Right () -> pure ()
      Left err -> logError ("Corporate shuttle: could not tell " <> personId.getId <> " their trip: " <> show err)
  where
    notifyTrip timeDiff plan personId stop route trip = do
      person <- QPerson.findById personId >>= fromMaybeM (InvalidRequest ("Person not found: " <> personId.getId))
      leg <- legOn timeDiff date session plan route trip stop & fromMaybeM (InvalidRequest ("No such trip in the plan: " <> trip))
      Notify.notifyShuttleTripPlanned person date (show session) trip leg.legStop.name leg.boardingAt

-- | Once GIMS serves the fixed session's routes (ops loaded the day's feed), every CONFIRMED rider gets their ticket on
-- the trip of the route GIMS has at their stop, and the trip becomes TICKETED. Until then nothing happens: the job asks
-- again on its next run.
assignSession :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow ()
assignSession cityId date session = void (assignSessionReport cityId date session)

-- | The control centre's Fetch from GIMS: the ticket step for one date and session now, with what it did.
postShuttleInterestSessionAssign :: Id.ShortId DMerchant.Merchant -> Context.City -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow ShuttleInterestAPI.ShuttleSessionAssignResp
postShuttleInterestSessionAssign merchantShortId opCity serviceDate session = do
  merchantOperatingCity <- findCity merchantShortId opCity
  (ticketedNow, waiting, missingRoutes, gimsError) <- assignSessionReport merchantOperatingCity.id serviceDate session
  pure ShuttleInterestAPI.ShuttleSessionAssignResp {ticketed = ticketedNow, waiting, missingRoutes, gimsError}

-- | Tickets for the riders on a route GIMS serves (asked fresh: the feed may have just been loaded). Riders on a route
-- GIMS does not serve yet wait for a later run. Gives the tickets issued, the riders still waiting, the routes GIMS
-- lacks and the first error GIMS answered with.
assignSessionReport :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow (Int, Int, [Text], Maybe Text)
assignSessionReport cityId date session =
  finalisedPlan cityId date session >>= \case
    Nothing -> pure (0, 0, [], Nothing)
    Just plan -> do
      confirmed <- filter ((== DShuttleTrip.CONFIRMED) . (.status)) <$> QShuttleTrip.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session
      cfg <- SShuttleConfig.getShuttleConfig cityId
      timeDiff <- SharedCabPass.cityTimeDiff cityId
      now <- getCurrentTime
      -- a trip is ticketed only once its change window has closed: until then the rider may still cancel or move it
      let stillOpen t = maybe False (TripRules.changeOpen cfg now . (.boardingAt)) (tripPlace t >>= \(rid, tid, stop) -> legOn timeDiff date session plan rid tid stop)
          (open, pending) = partition stillOpen confirmed
      unless (null open) $
        logInfo ("Corporate shuttle: " <> show date <> " " <> show session <> ": " <> show (length open) <> " trips still open for changes, ticketed after their window closes")
      if null pending
        then pure (0, length open, [], Nothing)
        else do
          merchantOperatingCity <- QMerchantOperatingCity.findById cityId >>= fromMaybeM (InvalidRequest ("City not found: " <> cityId.getId))
          config <- requireCorpConfig merchantOperatingCity
          baseUrl <- MM.getOTPRestServiceReq config.merchantId config.merchantOperatingCityId
          let routeIds = nubOrd (mapMaybe (.routeId) pending)
              askGims rid = (rid,) <$> withTryCatch "shuttleSession:gims" (NandiFlow.getRouteStopMappingInMemoryServer baseUrl config.feedKey (Just rid) Nothing Nothing)
          -- one route first: when GIMS cannot be reached at all, say so at once instead of retrying every route
          firstAnswer <- mapM askGims (take 1 routeIds)
          answers <- case firstAnswer of
            [(_, Left _)] -> pure (firstAnswer <> [(rid, Right []) | rid <- drop 1 routeIds])
            _ -> (firstAnswer <>) <$> mapM askGims (drop 1 routeIds)
          let gims = Map.fromList [(rid, map (\(m :: NandiTypes.RouteStopMappingInMemoryServer) -> m.stopCode) ms) | (rid, Right ms) <- answers]
              gimsError = listToMaybe [show err | (_, Left err) <- answers]
              missing = [rid | (rid, answer) <- answers, either (const True) null answer]
              served = filter (\t -> maybe False (\rid -> not (null (Map.findWithDefault [] rid gims))) t.routeId) pending
          unless (null missing) $
            logInfo ("Corporate shuttle: " <> show date <> " " <> show session <> " not in GIMS yet: " <> show missing <> maybe "" (" (GIMS error: " <>) (fmap (<> ")") gimsError))
          results <- forM served $ \t -> withTryCatch "shuttleSession:ticket" (ticket plan t (Map.findWithDefault [] (fromMaybe "" t.routeId) gims))
          forM_ (zip served results) $ \(t, r) -> either (\err -> logError ("Corporate shuttle: no ticket for " <> t.personId.getId <> ": " <> show err)) pure r
          let issued = length [() | Right () <- results]
          pure (issued, length confirmed - issued, missing, gimsError)
  where
    ticket :: Plan -> DShuttleTrip.ShuttleTrip -> [Text] -> Environment.Flow ()
    ticket plan t gimsStops = do
      stop <- t.stopCode & fromMaybeM (InvalidRequest "Trip has no stop")
      routeId <- t.routeId & fromMaybeM (InvalidRequest "Trip has no route")
      unless (stop `elem` gimsStops) $ throwError (InvalidRequest ("GIMS does not serve " <> stop <> " on " <> routeId))
      office <- (find (\(r, _) -> r.routeCode == routeId) plan >>= find (.isOffice) . (.stops) . fst) & fromMaybeM (InvalidRequest ("No office stop on " <> routeId))
      term <- find (covers date) <$> QPurchasedPassPayment.findAllByPersonIdAndStatuses (Just 5) Nothing t.personId [DPurchasedPass.Active, DPurchasedPass.PreBooked]
      mbBookingId <- case term of
        Nothing -> pure Nothing
        Just term' -> do
          let (src, dst) = if session == DShuttleTrip.MORNING then (stop, office.stopCode) else (office.stopCode, stop)
              req =
                FRFSTicketService.FRFSPassInstantBookReq
                  { purchasedPassPaymentId = term'.id,
                    sourceStopCode = src,
                    destinationStopCode = dst,
                    quantity = Just 1,
                    serviceTier = term'.overrideBenefitConfigJson >>= DPassOverride.firstEntry >>= DPassOverride.entryPricing <&> (.primaryServiceTier),
                    routeCode = Just routeId,
                    vehicleNumber = Nothing,
                    tripId = t.tripId,
                    seatIds = Nothing,
                    platformType = Nothing
                  }
          booked <- withTryCatch "shuttleSession:instantBook" (DFRFSTicketService.postFrfsPassInstantBook (Just t.personId, term'.merchantId) (Just True) req)
          pure (either (const Nothing) (fmap (\b -> b.bookingId.getId) . (.booking)) booked)
      now <- getCurrentTime
      -- without a real FRFS booking (no pass fare set up, e.g. locally) the rider still gets a ticket on the real route and
      -- trip: a mock ticket id, until vehicle and driver assignment comes in
      let ticketId = fromMaybe ("SHTL-" <> fromMaybe routeId t.tripId <> "-" <> T.take 6 t.id.getId) mbBookingId
      QShuttleTrip.updateByPrimaryKey t {DShuttleTrip.status = DShuttleTrip.TICKETED, DShuttleTrip.ticketId = Just ticketId, DShuttleTrip.updatedAt = now}
      logInfo ("Corporate shuttle: ticket " <> ticketId <> " for " <> t.personId.getId <> " on " <> show t.tripId <> maybe " (mock)" (const "") mbBookingId)

-- Publishing ----------------------------------------------------------------------------------------------------------

-- | Plan the city's routes from the interest forms and give them as the city's GTFS feed (corp_<city>), to load into the
-- GIMS editor: a new feed from the zip the first time, a reload of the feed after that. Saves what GIMS does not keep:
-- each trip's days and riders (shuttle_published_trip, which the run engine reads) and the routes' seat fares.
postShuttleInterestShuttleRoutesPublish :: Id.ShortId DMerchant.Merchant -> Context.City -> Maybe Bool -> Maybe Day -> Environment.Flow ShuttleInterestAPI.ShuttleRoutesPublishResp
postShuttleInterestShuttleRoutesPublish merchantShortId opCity mbSubscribedOnly mbServiceDate = do
  merchantOperatingCity <- findCity merchantShortId opCity
  config <- requireCorpConfig merchantOperatingCity
  -- for a date: its morning and evening plans (each fixed once its window closed), as one feed
  published <-
    filter (not . null . snd) <$> case mbServiceDate of
      Just date -> concat <$> mapM (sessionPlan config merchantOperatingCity date) [DShuttleTrip.MORNING, DShuttleTrip.EVENING]
      Nothing -> planCity config merchantOperatingCity (fromMaybe False mbSubscribedOnly)
  when (null published) $ throwError $ InvalidRequest "There are no routes to publish yet: no interest forms, or no company office set"
  forM_ published $ \(r, _) -> do
    let times = map (.minutesFromStart) r.stops
    unless (length r.stops >= 2) $ throwError $ InvalidRequest (r.routeCode <> " needs at least 2 stops")
    unless (take 1 times == [0] && and (zipWith (<) times (drop 1 times))) $ throwError $ InvalidRequest (r.routeCode <> ": the stop times must increase")
    unless (r.fareAmount > 0) $ throwError $ InvalidRequest (r.routeCode <> " needs a fare")
  tier <- QFRFSVehicleServiceTier.findAllByMerchantOperatingCityIdAndIntegratedBPPConfigId merchantOperatingCity.id config.id >>= fromMaybeM (InvalidRequest "The corporate shuttle feed has no vehicle service tier") . listToMaybe
  now <- getCurrentTime
  forM_ published $ \(r, _) -> writeFares config merchantOperatingCity tier now r
  -- the published timetable becomes this plan's (rows still planned are updated in place, the rest removed: never deleted
  -- and re-created under one key, which the KV drainer could apply out of order)
  -- one publish of a feed at a time: a second waits, so the stored timetable is always one plan's
  Redis.withWaitAndLockRedis ("CorporateShuttle:Publish:Lock:" <> config.feedKey) 60 100000 $ do
    timetable <- QShuttlePublishedTrip.findAllByFeedKeyAndMerchantOperatingCityId config.feedKey merchantOperatingCity.id
    replaceTrips config (nubOrd (map (.routeCode) timetable <> map ((.routeCode) . fst) published)) timetable (concatMap snd published)
  -- the city's plan (not one date's): riders at a new location get the stop it planned for them, pending until GIMS serves it
  when (isNothing mbServiceDate) $ assignNewStops merchantOperatingCity published
  let city = T.drop 5 config.feedKey
      folder = city <> ".corp_shuttle.gtfs"
      files = gtfsFiles config (utctDay now) published
      archive = foldr (\(name, body) -> Zip.addEntryToArchive (Zip.toEntry (T.unpack (folder <> "/" <> name)) 315532800 (BL.fromStrict (TE.encodeUtf8 body)))) Zip.emptyArchive files
  pure ShuttleInterestAPI.ShuttleRoutesPublishResp {ShuttleInterestAPI.fileName = folder <> ".zip", ShuttleInterestAPI.gtfsZipBase64 = TE.decodeUtf8 (B64.encode (BL.toStrict (Zip.fromArchive archive)))}

-- | Riders whose stop is not approved get the home-side stop the published plan gave them, pending approval: it is
-- approved once ops load the feed and GIMS serves it (approveServedStops).
assignNewStops :: DMOC.MerchantOperatingCity -> Plan -> Environment.Flow ()
assignNewStops merchantOperatingCity published = do
  interests <- QShuttleInterest.findAllByMerchantOperatingCityId Nothing Nothing merchantOperatingCity.id
  now <- getCurrentTime
  let stopOf rider = listToMaybe [st | (r, _) <- published, st <- r.stops, not st.isOffice, rider `elem` st.stopRiders]
  forM_ (filter ((/= Just DShuttleInterest.APPROVED) . (.stopStatus)) interests) $ \i ->
    forM_ (stopOf i.personId.getId) $ \st ->
      when (Just st.stopCode /= i.stopCode || isNothing i.stopStatus) $
        QShuttleInterest.updateByPrimaryKey
          i
            { DShuttleInterest.stopCode = Just st.stopCode,
              DShuttleInterest.stopName = Just st.name,
              DShuttleInterest.stopLat = Just st.lat,
              DShuttleInterest.stopLon = Just st.lon,
              DShuttleInterest.stopStatus = Just DShuttleInterest.PENDING_APPROVAL,
              DShuttleInterest.updatedAt = now
            }

-- | The company's stops as GIMS serves them: every stop on its routes (CORP-<ORG>-...) in the city's corporate feed. The
-- one nearest the company's office is the office stop; the rest are home-side stops. Empty until ops load a feed.
companyGimsStops :: DMOC.MerchantOperatingCity -> DPassOrganization.PassOrganization -> Environment.Flow (Maybe NandiTypes.RouteStopMappingInMemoryServer, [NandiTypes.RouteStopMappingInMemoryServer])
companyGimsStops merchantOperatingCity company =
  findCorpConfig merchantOperatingCity >>= \case
    Nothing -> pure (Nothing, [])
    Just config -> do
      baseUrl <- MM.getOTPRestServiceReq config.merchantId config.merchantOperatingCityId
      let prefix = "CORP-" <> orgCode company.name <> "-"
          codeOf (r :: NandiTypes.RouteInfoNandi) = T.takeWhileEnd (/= ':') r.id
      routes <- filter (prefix `T.isPrefixOf`) . map codeOf <$> NandiFlow.getRoutesByGtfsId baseUrl config.feedKey
      mappings <- concat <$> mapM (\code -> NandiFlow.getRouteStopMappingInMemoryServer baseUrl config.feedKey (Just code) Nothing Nothing) routes
      let stops = Map.elems (Map.fromList [(m.stopCode, m) | (m :: NandiTypes.RouteStopMappingInMemoryServer) <- mappings])
          office = case (company.officeLat, company.officeLon) of
            (Just lat, Just lon) -> listToMaybe (sortOn (RP.metersBetween (Maps.LatLong lat lon) . (.stopPoint)) stops)
            _ -> Nothing
      pure (office, filter (\m -> Just m.stopCode /= ((.stopCode) <$> office)) stops)

-- | Pending stops that GIMS now serves are approved, and each rider is told (the finalise job runs it every run).
approveServedStops :: Id.Id DMOC.MerchantOperatingCity -> Environment.Flow ()
approveServedStops cityId = do
  pending <- filter (\i -> i.stopStatus == Just DShuttleInterest.PENDING_APPROVAL && isJust i.stopCode) <$> QShuttleInterest.findAllByMerchantOperatingCityId Nothing Nothing cityId
  unless (null pending) $ do
    merchantOperatingCity <- QMerchantOperatingCity.findById cityId >>= fromMaybeM (InvalidRequest ("City not found: " <> cityId.getId))
    companies <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum cityId DPassType.RegularPass
    forM_ companies $ \company -> do
      let mine = filter ((== company.id) . (.passOrganizationId)) pending
      unless (null mine) $ do
        (_, pickups) <- companyGimsStops merchantOperatingCity company
        let served = Map.fromList [(m.stopCode, m) | m <- pickups]
        forM_ mine $ \i -> forM_ (i.stopCode >>= (`Map.lookup` served)) $ \m -> do
          now <- getCurrentTime
          QShuttleInterest.updateByPrimaryKey i {DShuttleInterest.stopName = Just m.stopName, DShuttleInterest.stopStatus = Just DShuttleInterest.APPROVED, DShuttleInterest.updatedAt = now}
          logInfo ("Corporate shuttle: stop " <> m.stopCode <> " approved for " <> i.personId.getId)
          withTryCatch "shuttleStop:notify" (QPerson.findById i.personId >>= mapM_ (\person -> Notify.notifyShuttleStopApproved person m.stopCode m.stopName)) >>= \case
            Right () -> pure ()
            Left err -> logError ("Corporate shuttle: could not tell " <> i.personId.getId <> " their stop is approved: " <> show err)

-- | Seat fares for every forward stop pair of the route, as the FRFS fare tables read them (one fare policy per route).
writeFares :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> DFRFSVehicleServiceTier.FRFSVehicleServiceTier -> UTCTime -> PlannedRoute -> Environment.Flow ()
writeFares config merchantOperatingCity tier now route = do
  farePolicyId <-
    QFRFSRouteFareProduct.findByRouteCode route.routeCode config.id >>= \case
      (fareProduct : _) -> pure fareProduct.farePolicyId
      [] -> do
        farePolicyId <- Id.Id <$> generateGUID
        QFRFSFarePolicy.create DFRFSFarePolicy.FRFSFarePolicy {_type = DFRFSFarePolicy.MatrixBased, applicableDiscountIds = [], cessCharge = Nothing, description = "corporate shuttle seat fare " <> route.routeCode, id = farePolicyId, merchantId = merchantOperatingCity.merchantId, merchantOperatingCityId = merchantOperatingCity.id, createdAt = now, updatedAt = now}
        productId <- Id.Id <$> generateGUID
        QFRFSRouteFareProduct.create DFRFSRouteFareProduct.FRFSRouteFareProduct {farePolicyId, id = productId, integratedBppConfigId = config.id, merchantId = merchantOperatingCity.merchantId, merchantOperatingCityId = merchantOperatingCity.id, routeCode = route.routeCode, timeBounds = Unbounded, vehicleServiceTierId = tier.id, vehicleType = FRFSEnums.BUS, createdAt = now, updatedAt = now}
        pure farePolicyId
  let codes = map (.stopCode) route.stops
  forM_ (nubOrd [(a, b) | (i, a) <- zip [0 :: Int ..] codes, b <- drop (i + 1) codes, a /= b]) $ \(start, end) ->
    QStopFare.findByPrimaryKey ADULT end farePolicyId start >>= \case
      Just fare -> QStopFare.updateByPrimaryKey fare {DStopFare.amount = route.fareAmount, DStopFare.updatedAt = now}
      Nothing -> QStopFare.create DStopFare.StopFare {amount = route.fareAmount, bppItemId = Nothing, category = ADULT, currency = INR, endStopCode = end, farePolicyId, integratedBppConfigId = config.id, merchantId = merchantOperatingCity.merchantId, merchantOperatingCityId = merchantOperatingCity.id, offeredAmount = Nothing, startStopCode = start, createdAt = now, updatedAt = now}

-- | The feed's files: feed_info, agency, stops, routes, trips, stop_times, calendar and shapes. A trip runs on the days its
-- timetable rows give, a year from today; one GTFS service per distinct set of days.
gtfsFiles :: DIBC.IntegratedBPPConfig -> Day -> [(PlannedRoute, [DShuttlePublishedTrip.ShuttlePublishedTrip])] -> [(Text, Text)]
gtfsFiles config today published =
  [ ("feed_info.txt", csv ["feed_publisher_name", "feed_publisher_url", "feed_lang", "feed_start_date", "feed_end_date", "feed_version", "feed_id"] [["Namma Yatri", "https://nammayatri.in", "en", start, end, start, config.feedKey]]),
    ("agency.txt", csv ["agency_id", "agency_name", "agency_url", "agency_timezone", "agency_lang"] [[config.feedKey, "Namma Yatri Corporate Shuttle", "https://nammayatri.in", "Asia/Kolkata", "en"]]),
    ("stops.txt", csv ["stop_id", "stop_code", "stop_name", "stop_lat", "stop_lon", "location_type"] [[s.stopCode, s.stopCode, s.name, show s.lat, show s.lon, "0"] | s <- stops]),
    ("routes.txt", csv ["route_id", "agency_id", "route_short_name", "route_long_name", "route_type"] [[r.routeCode, config.feedKey, T.replace "-" " " (T.drop 5 r.routeCode), r.name, "3"] | (r, _) <- published]),
    ("trips.txt", csv ["route_id", "service_id", "trip_id", "direction_id", "trip_headsign", "shape_id"] [[r.routeCode, serviceOf days, tid, "0", maybe "" (.name) (lastMay r.stops), r.routeCode] | (r, tid, _, days) <- trips]),
    ("stop_times.txt", csv ["trip_id", "arrival_time", "departure_time", "stop_id", "stop_sequence", "timepoint"] [[tid, gtfsTime (dep + s.minutesFromStart), gtfsTime (dep + s.minutesFromStart), s.stopCode, show (i :: Int), "1"] | (r, tid, dep, _) <- trips, (i, s) <- zip [1 ..] r.stops]),
    ("calendar.txt", csv (["service_id"] <> weekDays <> ["start_date", "end_date"]) [[serviceOf days] <> [if d `elem` days then "1" else "0" | d <- weekDays] <> [start, end] | days <- nubOrd [days | (_, _, _, days) <- trips]]),
    ("shapes.txt", csv ["shape_id", "shape_pt_lat", "shape_pt_lon", "shape_pt_sequence"] [[r.routeCode, show lat, show lon, show (i :: Int)] | (r, _) <- published, (i, [lat, lon]) <- zip [1 ..] r.shape])
  ]
  where
    start = T.pack (formatTime defaultTimeLocale "%Y%m%d" today)
    end = T.pack (formatTime defaultTimeLocale "%Y%m%d" (addDays 365 today))
    stops = Map.elems (Map.fromList [(s.stopCode, s) | (r, _) <- published, s <- r.stops])
    trips =
      [ (r, tid, fromMaybe 0 (parseHHMM (maybe "" (.departure) (listToMaybe rows))), sortOn dayIndex (map (.day) rows))
        | (r, ts) <- published,
          (tid, rows) <- Map.toList (Map.fromListWith (<>) [(t.tripId, [t]) | t <- ts])
      ]
    serviceOf days = T.intercalate "_" (map (T.toUpper . T.take 3) days) <> "_" <> start <> "_" <> end
    gtfsTime m = T.justifyRight 2 '0' (show (m `div` 60)) <> ":" <> T.justifyRight 2 '0' (show (m `mod` 60)) <> ":00"
    csv header rows = T.unlines (map (T.intercalate "," . map field) (header : rows))
    field f = if T.any (`elem` [',', '"', '\n']) f then "\"" <> T.replace "\"" "\"\"" f <> "\"" else f

--- << AUTOGENERATED Check this code, update export list and remove comment >> ---

-- Recompute analysis --------------------------------------------------------------------------------------------------

-- | The control centre's recompute analysis for one date and session: the subscribed riders (coming or cancelled), the
-- plan for all of them as if nobody cancelled, and (when asked) the plan recomputed for the riders still coming,
-- by the finalise job's own recompute (livePlan). Per rider: their stop, walk and ride on both plans, and the drive by
-- car without the shuttle. Nothing is saved.
getShuttleInterestAnalysis :: Id.ShortId DMerchant.Merchant -> Context.City -> Maybe Bool -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow ShuttleInterestAPI.ShuttleAnalysisResp
getShuttleInterestAnalysis merchantShortId opCity mbRecompute serviceDate session = do
  merchantOperatingCity <- findCity merchantShortId opCity
  config <- requireCorpConfig merchantOperatingCity
  let cityId = merchantOperatingCity.id
      dir = sessionDirection session
      day = T.toLower (show (dayOfWeek serviceDate))
      recompute = fromMaybe False mbRecompute
  companies <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum cityId DPassType.RegularPass
  interests <- filter (ridesOn serviceDate session) . concat <$> forM (filter (\c -> not (null c.emailDomains)) companies) (allInterests merchantOperatingCity)
  cancelled <- Set.fromList . map (.personId) . filter ((== DShuttleTrip.CANCELLED) . (.status)) <$> QShuttleTrip.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId serviceDate session
  shuttleCfg <- SShuttleConfig.getShuttleConfig cityId
  subscribed <- enrolledOn shuttleCfg serviceDate interests
  names <- getEmployeeNames (map fst subscribed)
  finalised <- isFinalised cityId serviceDate session
  let chosen = Map.fromList [(i.personId.getId, stop) | (i, Just term) <- subscribed, Just stop <- [term.sourceStopCode]]
      inDir :: PlannedRoute -> Text -> Bool
      inDir r tid = (snd <$> Map.lookup tid r.tripSlots) == Just dir
      onDay :: Plan -> Plan
      onDay p = [(r, ts) | (r, all') <- p, let ts = filter (\t -> t.day == day && inDir r t.tripId) all', not (null ts)]
  -- the first plan: the same recompute for every subscribed rider, as if nobody cancelled
  baseline <- onDay <$> planForRiders config merchantOperatingCity serviceDate session (Set.fromList [i.personId.getId | (i, _) <- subscribed]) chosen
  recomputedPlan <- if recompute then onDay <$> livePlan config merchantOperatingCity serviceDate session else pure []
  let legOf :: Plan -> Maps.LatLong -> Text -> Maybe ShuttleInterestAPI.ShuttleAnalysisLeg
      legOf p homeAt rider =
        listToMaybe
          [ analysisLeg session r tid st homeAt
            | (r, _) <- p,
              ((tid, d), ids) <- Map.toList r.tripRiders,
              d == day,
              inDir r tid,
              rider `elem` ids,
              st <- take 1 [s | s <- r.stops, not s.isOffice, rider `elem` s.stopRiders]
          ]
      homeOf :: DShuttleInterest.ShuttleInterest -> Maps.LatLong
      homeOf i = Maps.LatLong i.pickupLat i.pickupLon
      officeOf :: DShuttleInterest.ShuttleInterest -> Maps.LatLong
      officeOf i =
        fromMaybe (Maps.LatLong i.dropLat i.dropLon) $
          listToMaybe [Maps.LatLong s.lat s.lon | (r, _) <- baseline <> recomputedPlan, any (\s -> i.personId.getId `elem` s.stopRiders) r.stops, s <- r.stops, s.isOffice]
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
  let driveOf = Map.fromList [((key a, key b), v) | ((a, b), v) <- answered]
      direct h o = Map.lookup (case session of DShuttleTrip.MORNING -> (key h, key o); DShuttleTrip.EVENING -> (key o, key h)) driveOf
      companyNames = Map.fromList [(c.id, c.name) | c <- companies]
  pure
    ShuttleInterestAPI.ShuttleAnalysisResp
      { ShuttleInterestAPI.serviceDate = serviceDate,
        ShuttleInterestAPI.session = session,
        ShuttleInterestAPI.finalised = finalised,
        ShuttleInterestAPI.recomputed = recompute,
        ShuttleInterestAPI.baselineRoutes = [mkPublishedRoute r ts | (r, ts) <- baseline],
        ShuttleInterestAPI.recomputedRoutes = [mkPublishedRoute r ts | (r, ts) <- recomputedPlan],
        ShuttleInterestAPI.riders =
          [ ShuttleInterestAPI.ShuttleAnalysisRider
              { ShuttleInterestAPI.personId = i.personId,
                ShuttleInterestAPI.employeeName = Map.lookup i.personId names,
                ShuttleInterestAPI.companyName = Map.lookup i.passOrganizationId companyNames,
                ShuttleInterestAPI.attendance = if Set.member i.personId cancelled then "CANCELLED" else "COMING",
                ShuttleInterestAPI.homeAddress = i.pickupAddress,
                ShuttleInterestAPI.homeLat = i.pickupLat,
                ShuttleInterestAPI.homeLon = i.pickupLon,
                ShuttleInterestAPI.directMinutes = (\(secs, _) -> round (secs / 60)) <$> drv,
                ShuttleInterestAPI.directMeters = (\(_, meters) -> round meters) <$> drv,
                ShuttleInterestAPI.baseline = legOf baseline h rid,
                ShuttleInterestAPI.recomputed = if recompute then legOf recomputedPlan h rid else Nothing
              }
            | (i, _) <- sortOn (\(i, _) -> Map.lookup i.personId names) subscribed,
              let h = homeOf i
                  rid = i.personId.getId
                  drv = direct h (officeOf i)
          ]
      }

-- | A rider's leg on a plan: the walk from home to their stop (the straight line times 1.3, at 4.5 km/h) and the ride from
-- the stop to the office (morning) or from the office to the stop (evening), from the route's stop times.
analysisLeg :: DShuttleTrip.ShuttleSession -> PlannedRoute -> Text -> PlannedStop -> Maps.LatLong -> ShuttleInterestAPI.ShuttleAnalysisLeg
analysisLeg session r tid st homeAt =
  let walkM = RP.metersBetween homeAt (Maps.LatLong st.lat st.lon) * 1.3
      walkMin = round (walkM / 75) :: Int
      (before, after) = break (\s -> not s.isOffice && s.stopCode == st.stopCode) r.stops
      ride = case session of
        DShuttleTrip.MORNING -> (\o -> o.minutesFromStart - st.minutesFromStart) <$> find (.isOffice) (drop 1 after)
        DShuttleTrip.EVENING -> (\o -> st.minutesFromStart - o.minutesFromStart) <$> lastMay (filter (.isOffice) before)
   in ShuttleInterestAPI.ShuttleAnalysisLeg
        { ShuttleInterestAPI.routeCode = r.routeCode,
          ShuttleInterestAPI.tripId = Just tid,
          ShuttleInterestAPI.stopCode = st.stopCode,
          ShuttleInterestAPI.stopName = st.name,
          ShuttleInterestAPI.walkMeters = round walkM,
          ShuttleInterestAPI.walkMinutes = walkMin,
          ShuttleInterestAPI.rideMinutes = ride,
          ShuttleInterestAPI.totalMinutes = (+ walkMin) <$> ride
        }

-- | The control centre's analysis: cancel a rider's trip (or take it back) as they would in the app, while the window is open.
postShuttleInterestAnalysisCancel :: Id.ShortId DMerchant.Merchant -> Context.City -> Id.Id DPerson.Person -> Day -> DShuttleTrip.ShuttleSession -> Bool -> Environment.Flow APISuccess
postShuttleInterestAnalysisCancel merchantShortId opCity personId serviceDate session cancel = do
  merchantOperatingCity <- findCity merchantShortId opCity
  person <- QPerson.findById personId >>= fromMaybeM (InvalidRequest ("Person not found: " <> personId.getId))
  unless (person.merchantOperatingCityId == merchantOperatingCity.id) $ throwError (InvalidRequest "The person is not in this city")
  cancelTrip person serviceDate session cancel
  pure Success
