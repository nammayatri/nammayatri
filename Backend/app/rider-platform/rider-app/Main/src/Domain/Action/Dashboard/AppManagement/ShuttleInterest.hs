module Domain.Action.Dashboard.AppManagement.ShuttleInterest
  ( getShuttleInterestList,
    getShuttleInterestPublishedRoutes,
    getShuttleInterestSubscriptions,
    getShuttleInterestMapPoints,
    postShuttleInterestShuttleRoutesPublish,
    finaliseSession,
    scheduleSession,
    cancelTrip,
    cancelSeat,
    cancelTripsInPause,
    companyGimsStops,
    companyGimsMappings,
    splitOfficeStop,
    isFinalised,
    confirmDefaultPlan,
    saveConfirmBy,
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
    getShuttleInterestAnalysis,
    postShuttleInterestAnalysisCancel,
    postShuttleInterestSessionSelect,
    postShuttleInterestSessionReset,
    postShuttleInterestSessionInGims,
    getShuttleInterestHistory,
    postShuttleInterestSessionWindow,
    getShuttleInterestStopRequests,
    postShuttleInterestStopRequestsReview,
    getShuttleInterestCompaniesStopMode,
    postShuttleInterestCompaniesStopMode,
    currentTestWindow,
    sendRunsIfUnsent,
    postShuttleInterestManualRuns,
    isManualSession,
  )
where

import qualified API.Types.Dashboard.AppManagement.ShuttleInterest as ShuttleInterestAPI
import qualified BecknV2.FRFS.Enums as FRFSEnums
import qualified BecknV2.OnDemand.Enums as BecknSpec
import qualified Codec.Archive.Zip as Zip
import Control.Applicative ((<|>))
import qualified Data.Aeson as A
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlphaNum, isDigit)
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Hashable (hash)
import qualified Data.IntMap.Strict as IntMap
import Data.List (elemIndex, partition, sort, sortOn)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (Day, addDays, addUTCTime, dayOfWeek, defaultTimeLocale, diffDays, formatTime, todHour, todMin, utctDay)
import qualified Domain.Action.UI.Registration as Registration
import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.FRFSFarePolicy as DFRFSFarePolicy
import Domain.Types.FRFSQuoteCategoryType (FRFSQuoteCategoryType (ADULT))
import qualified Domain.Types.FRFSRouteFareProduct as DFRFSRouteFareProduct
import qualified Domain.Types.FRFSVehicleServiceTier as DFRFSVehicleServiceTier
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Merchant as DMerchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified "this" Domain.Types.PassOrganization as DPassOrganization
import qualified Domain.Types.PassType as DPassType
import qualified "this" Domain.Types.Person as DPerson
import qualified Domain.Types.PurchasedPass as DPurchasedPass
import qualified Domain.Types.PurchasedPassPayment as DPurchasedPassPayment
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Types.SearchRequest as DSR
import qualified "this" Domain.Types.ShuttleInterest as DShuttleInterest
import qualified Domain.Types.ShuttleTrip as DShuttleTrip
import qualified Domain.Types.StopFare as DStopFare
import qualified Domain.Utils as DU
import qualified Environment
import Kernel.External.Encryption (getDbHash)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess (APISuccess (Success))
import qualified Kernel.Types.Beckn.Context as Context
import qualified Kernel.Types.Id as Id
import Kernel.Types.TimeBound (TimeBound (Unbounded))
import Kernel.Utils.Common (Currency (INR), DistanceUnit (Meter), HighPrecMoney, Meters (..), Seconds (..), fork, fromMaybeM, generateGUID, getCurrentTime, logError, logInfo, throwError, withTryCatch)
import qualified SharedLogic.CorporateShuttle.Config as SShuttleConfig
import qualified SharedLogic.CorporateShuttle.MainRoads as MainRoads
import qualified SharedLogic.CorporateShuttle.PlanTrip as DPlanTrip
import qualified SharedLogic.CorporateShuttle.PlannerConfig as PC
import SharedLogic.CorporateShuttle.ReplanConfig (ReplanPlan (..), SessionReplanConfig, bufferMaxOf, bufferWarnOf, capSeats, dynamicLimits, dynamicSeatsOf, maxPickupShiftOf, minRidersToRunOf, parsePlan, planText, selectedPlanOf, sessionReplanConfigOf, testModeOf)
import qualified SharedLogic.CorporateShuttle.RoutePlanner as RP
import qualified SharedLogic.CorporateShuttle.TransitHubs as TransitHubs
import qualified SharedLogic.CorporateShuttle.TripRules as TripRules
import qualified SharedLogic.CorporateShuttle.TripStops as TS
import qualified SharedLogic.CorporateShuttle.Trips as Trips
import qualified SharedLogic.External.Nandi.FeedTrip as FeedTrip
import qualified SharedLogic.External.Nandi.Flow as NandiFlow
import qualified SharedLogic.External.Nandi.Types as NandiTypes
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import qualified Storage.CachedQueries.Merchant as QMerchant
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.FRFSFarePolicy as QFRFSFarePolicy
import qualified Storage.Queries.FRFSRouteFareProduct as QFRFSRouteFareProduct
import qualified Storage.Queries.FRFSVehicleServiceTier as QFRFSVehicleServiceTier
import qualified Storage.Queries.MerchantOperatingCity as QMerchantOperatingCity
import qualified Storage.Queries.PassOrganization as QPassOrganization
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.PurchasedPassPayment as QPurchasedPassPayment
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.SearchRequest as QSR
import qualified Storage.Queries.ShuttleInterest as QShuttleInterest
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
    Nothing -> pure ShuttleInterestAPI.ShuttlePublishedRoutesResp {ShuttleInterestAPI.feedKey = Nothing, ShuttleInterestAPI.routes = [], ShuttleInterestAPI.unserved = []}
    Just config -> do
      planned <- case (mbServiceDate, mbSession) of
        (Just date, Just session) -> sessionPlan config merchantOperatingCity date session
        _ -> planCity config merchantOperatingCity (fromMaybe False mbSubscribedOnly)
      let day = mfilter (not . T.null) (T.toLower . T.strip <$> (mbDay <|> (show . dayOfWeek <$> mbServiceDate)))
          shown = [(r, ts) | (r, all') <- planned, let ts = filter (\t -> maybe True (== t.day) day) all', not (null ts)]
      unserved <- unservedRiders merchantOperatingCity
      pure
        ShuttleInterestAPI.ShuttlePublishedRoutesResp
          { ShuttleInterestAPI.feedKey = Just config.feedKey,
            ShuttleInterestAPI.routes = [mkPublishedRoute r ts | (r, ts) <- shown],
            ShuttleInterestAPI.unserved = unserved
          }

-- | The latest base plan's unserved riders, with their names, companies and homes.
unservedRiders :: DMOC.MerchantOperatingCity -> Environment.Flow [ShuttleInterestAPI.ShuttleUnservedRider]
unservedRiders merchantOperatingCity = do
  unserved <- fromMaybe ([] :: [Unserved]) <$> Redis.safeGet (unservedKey merchantOperatingCity)
  if null unserved
    then pure []
    else do
      companies <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id DPassType.RegularPass
      interests <- concat <$> forM (filter (\c -> not (null c.emailDomains)) companies) (allInterests merchantOperatingCity)
      names <- getEmployeeNames interests
      let byPerson = Map.fromList [(i.personId.getId, i) | i <- interests]
          companyNames = Map.fromList [(c.id, c.name) | c <- companies]
      pure
        [ ShuttleInterestAPI.ShuttleUnservedRider
            { ShuttleInterestAPI.personId = Id.Id u.unservedRider,
              ShuttleInterestAPI.employeeName = Map.lookup (Id.Id u.unservedRider) names,
              ShuttleInterestAPI.companyName = i >>= \x -> Map.lookup x.passOrganizationId companyNames,
              ShuttleInterestAPI.homeAddress = (.pickupAddress) <$> i,
              ShuttleInterestAPI.homeLat = (.pickupLat) <$> i,
              ShuttleInterestAPI.homeLon = (.pickupLon) <$> i,
              ShuttleInterestAPI.reason = u.unservedReason,
              ShuttleInterestAPI.detail = u.unservedDetail
            }
          | u <- unserved,
            let i = Map.lookup u.unservedRider byPerson
        ]

mkPublishedRoute :: PlannedRoute -> [DPlanTrip.PlanTrip] -> ShuttleInterestAPI.ShuttlePublishedRoute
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
mkTrips :: Map.Map Text (Text, Text) -> [DPlanTrip.PlanTrip] -> [ShuttleInterestAPI.ShuttlePublishedTripInfo]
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

-- | Someone the plan does not serve (in one slot, or at all): who, why (a code) and the detail ops read.
data Unserved = Unserved {unservedRider :: Text, unservedReason :: Text, unservedDetail :: Text}
  deriving (Generic, Show, ToJSON, FromJSON)

-- | 300 m, 2.4 km
showMeters :: Double -> Text
showMeters m
  | m < 1000 = show (round m :: Int) <> " m"
  | otherwise = show (fromIntegral (round (m / 100) :: Int) / 10 :: Double) <> " km"

-- | Where the latest base plan's unserved riders are kept (written with the plan).
unservedKey :: DMOC.MerchantOperatingCity -> Text
unservedKey moc = "CorporateShuttle:Unserved:" <> planVersion <> ":" <> moc.id.getId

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
planCity :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> Bool -> Environment.Flow [(PlannedRoute, [DPlanTrip.PlanTrip])]
planCity config merchantOperatingCity True = do
  shuttleCfg <- SShuttleConfig.getShuttleConfig merchantOperatingCity.id
  let planner = PC.plannerConfigOf shuttleCfg
  full <- planCity config merchantOperatingCity False
  companies <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id DPassType.RegularPass
  interests <- concat <$> forM (filter (\c -> not (null c.emailDomains)) companies) (allInterests merchantOperatingCity)
  coming <- Set.fromList . map (.personId.getId) <$> comingInterests shuttleCfg interests
  let isComing _ _ r = Set.member r coming
      fingerprint = hash (show (Set.toList coming, [(r.routeCode, map (.stopCode) r.stops, Map.keys r.tripSlots) | (r, _) <- full]) :: Text)
      cacheKey = "CorporateShuttle:Plan:" <> planVersion <> ":coming:" <> merchantOperatingCity.id.getId <> ":" <> plannerKey planner <> ":" <> show fingerprint
  Redis.safeGet cacheKey >>= \case
    Just cached -> pure cached
    Nothing -> do
      planned <- comingPlan config merchantOperatingCity isComing full
      Redis.setExp cacheKey planned (24 * 3600)
      pure planned
planCity config merchantOperatingCity False = do
  planner <- getPlannerConfig merchantOperatingCity
  companies <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id DPassType.RegularPass
  let corporate = filter (\c -> not (null c.emailDomains)) companies
  forM_ corporate $ \c ->
    when (any (\o -> o.id /= c.id && orgCode o.name == orgCode c.name) corporate) $
      throwError $
        InvalidRequest ("Two companies in this city get the same route code " <> orgCode c.name <> "; rename one of them")
  interestsByCompany <- forM corporate $ \c -> (c,) <$> allInterests merchantOperatingCity c
  -- the plan only changes when a form (or a company's office) does: it is kept until then, so showing the routes again
  -- is instant
  let fingerprint = hash (show [(c.id.getId, c.name, c.officeLat, c.officeLon, [formOf i | i <- is]) | (c, is) <- interestsByCompany] :: Text)
      cacheKey = "CorporateShuttle:Plan:" <> planVersion <> ":" <> merchantOperatingCity.id.getId <> ":" <> plannerKey planner <> ":" <> show fingerprint
  -- planning takes longer than one request may (a minute or two the first time, while the road network is asked about
  -- every stop): it runs on its own, once, and the request waits a few seconds for it, else says it is still planning
  -- (the control centre asks again until the plan is there)
  Redis.safeGet cacheKey >>= \case
    Just cached -> pure cached
    Nothing -> do
      let lockKey = "CorporateShuttle:Planning:" <> cacheKey
      started <- Redis.tryLockRedis lockKey 900
      when started . fork "corporateShuttle:plan" $ do
        result <- withTryCatch "shuttleRoutes:plan" (plan planner cacheKey)
        either (\err -> logError ("Corporate shuttle: planning failed: " <> show err)) pure result
        Redis.unlockRedis lockKey
      waitForPlan cacheKey (20 :: Int)
  where
    -- what the employee filled in: the row also holds their base place, and saving that is not a changed form
    formOf i = (i.personId.getId, (i.pickupLat, i.pickupLon), (i.stopLat, i.stopLon), (i.dropLat, i.dropLon), show i.tripType :: Text, (show i.pickupTime :: Text, show i.dropTime :: Text), map show i.daysOfWeek :: [Text])
    waitForPlan cacheKey n =
      Redis.safeGet cacheKey >>= \case
        Just cached -> pure cached
        Nothing
          | n <= 0 -> throwError (InvalidRequest planningMessage)
          | otherwise -> liftIO (threadDelay 500000) >> waitForPlan cacheKey (n - 1)
    plan planner cacheKey = do
      companies <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id DPassType.RegularPass
      interestsByCompany <- forM (filter (\c -> not (null c.emailDomains)) companies) $ \c -> (c,) <$> allInterests merchantOperatingCity c
      let ridersByCompany = [(c, filter (\r -> isJust r.toOffice || isJust r.fromOffice) (ridersOf is)) | (c, is) <- interestsByCompany]
          -- the city's two slots each way, from everyone's times: the same two filters for every company and day
          everyone = concatMap snd ridersByCompany
          slots = DaySlots {morningSlots = twoSlots (mapMaybe (.toOffice) everyone), eveningSlots = twoSlots (mapMaybe (.fromOffice) everyone)}
      results <- forM ridersByCompany $ \(c, rs) ->
        withTryCatch "shuttleRoutes:planCompany" (planCompany config merchantOperatingCity planner slots c rs) >>= \case
          Right res -> pure res
          Left err -> do
            logError ("Corporate shuttle: could not plan " <> c.name <> "'s routes: " <> show err)
            pure ([], [Unserved r.riderId "PLANNING_FAILED" ("Planning " <> c.name <> "'s routes failed") | r <- rs])
      let planned = concatMap fst results
          withTimes = Set.fromList [r.riderId | (_, rs) <- ridersByCompany, r <- rs]
          noTimes = [Unserved i.personId.getId "FORM_INCOMPLETE" "The interest form has no days, or no time to reach or leave the office" | (_, is) <- interestsByCompany, i <- is, not (Set.member i.personId.getId withTimes)]
      Redis.setExp (unservedKey merchantOperatingCity) (noTimes <> concatMap snd results) (24 * 3600)
      Redis.setExp cacheKey planned (24 * 3600)
      logInfo ("Corporate shuttle: planned " <> show (length planned) <> " routes")

-- | The city's planner settings.
getPlannerConfig :: DMOC.MerchantOperatingCity -> Environment.Flow PC.PlannerConfig
getPlannerConfig merchantOperatingCity = PC.plannerConfigOf <$> SShuttleConfig.getShuttleConfig merchantOperatingCity.id

-- | The settings as a kept plan's key has them: a plan made by others is not used.
plannerKey :: PC.PlannerConfig -> Text
plannerKey planner = show (hash (show planner :: Text))

-- | What a request says while the routes are still being planned (the control centre matches on it and asks again).
planningMessage :: Text
planningMessage = "The shuttle routes are still being planned; they will show in a minute"

-- | Bumped whenever the planner changes, so a plan cached by an older planner is not used.
planVersion :: Text
planVersion = "v16"

-- | The version of what is kept beside the plans (the sessions and the saved base): a new planner leaves them as they are.
plannerVersion :: Text
plannerVersion = "v15"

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

planCompany :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> PC.PlannerConfig -> DaySlots -> DPassOrganization.PassOrganization -> [Rider] -> Environment.Flow ([(PlannedRoute, [DPlanTrip.PlanTrip])], [Unserved])
planCompany config merchantOperatingCity planner slots company riders = case (company.officeLat, company.officeLon) of
  (Just lat, Just lon) | not (null riders) -> planRiders (Maps.LatLong lat lon)
  _ -> pure ([], [Unserved r.riderId "NO_OFFICE_LOCATION" (company.name <> " has no office location set") | r <- riders])
  where
    org = orgCode company.name
    planRiders office = do
      officeAt <- maybe office (.location) <$> nearestRoad merchantOperatingCity office
      -- only someone with nobody else living within planner.isolatedMeters is left off (a shuttle across town for one person)
      let isolated r = all (\o -> o.riderId == r.riderId || RP.metersBetween o.home r.home > planner.isolatedMeters) riders
          (alone, reachable) = partition isolated riders
      unless (null alone) $ logInfo ("Corporate shuttle: " <> company.name <> ": " <> show (length alone) <> " living " <> show (round (planner.isolatedMeters / 1000) :: Int) <> " km and more from everyone else, left off")
      (pickups, noPickup) <- pickupPoints planner.walkMeters merchantOperatingCity reachable
      let nearestOther r = minimum (1.0e9 : [RP.metersBetween o.home r.home | o <- riders, o.riderId /= r.riderId])
          isolatedOut = [Unserved r.riderId "NOBODY_NEARBY" ("Nobody else lives within " <> showMeters planner.isolatedMeters <> " (the nearest rider is " <> showMeters (nearestOther r) <> " away), so there is no one to share a pickup with") | r <- alone]
      let nodes = IntMap.fromList (zip [0 ..] (officeAt : map (.pickupAt) pickups))
          nodeOf = Map.fromList [(rid, k) | (k, p) <- zip [1 :: Int ..] pickups, rid <- p.pickupRiders]
          served = filter (\r -> Map.member r.riderId nodeOf) reachable
      matrix <- roadMatrix merchantOperatingCity (IntMap.elems nodes)
      names <- IntMap.fromList <$> inParallel (\(k, p) -> (k,) . (\n -> if n == "Pickup point" then fromMaybe n p.pickupRoad else n) <$> placeLabel merchantOperatingCity p.pickupAt) (zip [1 ..] pickups)
      let -- the slots each way; slot k to the office pairs with slot k home
          slotsOf morning = if morning then slots.morningSlots else slots.eveningSlots
          slotIndex morning w = maybe 0 snd (listToMaybe (sortOn fst [((abs (w - t), t), i) | (i, t) <- zip [0 :: Int ..] (slotsOf morning)]))
          dirOf morning = if morning then (.toOffice) else (.fromOffice)
          waves = [0 .. max 1 (max (length slots.morningSlots) (length slots.eveningSlots)) - 1]
      -- each slot each way on its own, every shuttle filled to its seats; a route is its path: the same path in another
      -- slot (or twice in one slot) is the same route, with one more trip
      filled <- forM [(morning, wave) | morning <- [True, False], wave <- waves] $ \(morning, wave) -> do
        let kind = if morning then RP.ToOffice else RP.FromOffice
            slotRiders = [(nodeOf Map.! r.riderId, r.riderId) | r <- served, (slotIndex morning <$> dirOf morning r) == Just wave]
        ((morning, wave),kind,) <$> fillInTime planner merchantOperatingCity (PC.baseLimits planner) (nodes IntMap.!) kind (\lim -> RP.fillWithAutos lim matrix kind slotRiders)
      let shuttlesOf = [((kind, ns), (slot, ids)) | (slot, kind, (shs, _)) <- filled, (ns, ids) <- shs]
          tooFewNear = nubOrd (concat [dropped | (_, _, (_, dropped)) <- filled])
          slotLabel (morning, wave) = maybe "" minutesToHHMM (listToMaybe (drop wave (slotsOf morning))) <> (if morning then " to office" else " from office")
          tooFewOut =
            [ Unserved rid "TOO_FEW_TO_SHARE" (slotLabel slot <> ": nobody free to share even an auto with (at least " <> show planner.autoMinSeats <> " riders) within a " <> show (round (planner.maxRideSecs / 60) :: Int) <> "-minute ride (" <> show others <> " others in that slot live within 5 km)")
              | (slot@(morning, wave), _, (_, dropped)) <- filled,
                rid <- dropped,
                Just r <- [Map.lookup rid riderById],
                let others = length [o | o <- served, o.riderId /= rid, (slotIndex morning <$> dirOf morning o) == Just wave, RP.metersBetween o.home r.home <= 5000]
            ]
          routes = Map.toList (Map.fromListWith (flip (<>)) [(k, [v]) | (k, v) <- shuttlesOf])
          riderById = Map.fromList [(r.riderId, r) | r <- served]
      unless (null tooFewNear) $ logInfo ("Corporate shuttle: " <> company.name <> ": " <> show (length tooFewNear) <> " riders in a slot with nobody within a 40-minute ride to share a shuttle or an auto with, left off in that slot")
      driven <- forM routes $ \((kind, ps), runs) -> do
        let ns = RP.nodesOf kind ps
            -- the route's riders at each stop: a stop nobody coming uses can go
            routeRiders = nubOrd (concatMap snd runs)
            labelOf n = if n == 0 then company.name <> " office" else IntMap.findWithDefault "Pickup point" n names
        (offsets, shape, meters) <- driveThrough planner merchantOperatingCity (map (nodes IntMap.!) ns)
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
        -- the stops are the pickup points as they are: someone's stop is the same on every route, both ways
        pure (kind, [(nodes IntMap.! n, labelOf n, n == 0, [rid | n /= 0, rid <- routeRiders, Map.lookup rid nodeOf == Just n]) | n <- ns], offsets, shape, meters, trips)
      let planned = sortOn (\(kind, _, _, _, _, trips) -> (kind, minimum (1440 : [d | (_, _, d, _, _) <- trips]))) (filter (\(_, _, _, _, _, trips) -> not (null trips)) driven)
          -- a stop is its place: two routes at one place share the stop, and its code is made from where it is, so the
          -- same place keeps the same code in every plan (a recompute, a new feed and GIMS all agree on what a code means)
          spotKey (point, _, _, _) = (round (point.lat * 1e5) :: Integer, round (point.lon * 1e5) :: Integer)
          stopCodeOf st = let (la, lo) = spotKey st in "CORP_" <> org <> "_" <> show la <> "_" <> show lo
      now <- getCurrentTime
      pure . (,isolatedOut <> noPickup <> tooFewOut) $
        [ ( PlannedRoute {routeCode, routeKind = RP.routeKindText kind, passOrganizationId = company.id, name = routeName named, fareAmount = planner.fare, stops = named, shape, distanceMeters = meters, tripSlots = Map.fromList [(routeCode <> tid, (minutesToHHMM t, d)) | (_, tid, _, (t, d), _) <- trips], tripRiders = Map.fromList [((routeCode <> tid, day), ids) | (day, tid, _, _, ids) <- trips]},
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
comingPlan :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> (PlannedRoute -> (Text, Text) -> Text -> Bool) -> [(PlannedRoute, [DPlanTrip.PlanTrip])] -> Environment.Flow [(PlannedRoute, [DPlanTrip.PlanTrip])]
comingPlan = comingPlanWith True

-- | comingPlan, with refill on or off: off, no rider moves to another route (the session's fixed routes, FR).
comingPlanWith :: Bool -> DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> (PlannedRoute -> (Text, Text) -> Text -> Bool) -> [(PlannedRoute, [DPlanTrip.PlanTrip])] -> Environment.Flow [(PlannedRoute, [DPlanTrip.PlanTrip])]
comingPlanWith refillOn config merchantOperatingCity isComing full = do
  planner <- getPlannerConfig merchantOperatingCity
  now <- getCurrentTime
  let drafts0 =
        [ Draft {draftRoute = route, draftStops = route.stops, draftTrips = trips, draftExtraSecs = 0, draftGrown = False}
          | (route, _) <- full,
            let trips = Map.filter (not . null) (Map.mapWithKey (filter . isComing route) route.tripRiders),
            not (Map.null trips)
        ]
      -- the emptiest trips first: the riders of one go to fuller trips, and a trip they fill up is no longer small
      small = map snd (sortOn fst [(tripLoad d tid, (i, tid)) | (i, d) <- zip [0 :: Int ..] drafts0, tid <- nubOrd (map fst (Map.keys d.draftTrips)), tripLoad d tid < min planner.minSeats planner.seats])
      drafts = if refillOn then IntMap.elems (foldl (refill planner) (IntMap.fromList (zip [0 ..] drafts0)) small) else drafts0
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
            else retime planner merchantOperatingCity kept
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
-- the least driving to, with seats for them on every day they ride (the city's seatsPerShuttle) and the route
-- still within maxRideSecs.
-- When one stop's riders fit nowhere, the trip runs as it is.
refill :: PC.PlannerConfig -> IntMap.IntMap Draft -> (Int, Text) -> IntMap.IntMap Draft
refill planner drafts (i, tid) = fromMaybe drafts $ do
  d <- IntMap.lookup i drafts
  slotDir <- Map.lookup tid d.draftRoute.tripSlots
  let onTrip = [(day, ids) | ((t, day), ids) <- Map.toList d.draftTrips, t == tid]
      everyone = nubOrd (concatMap snd onTrip)
      groups = [(st, rs) | st <- d.draftStops, not st.isOffice, let rs = filter (`elem` everyone) st.stopRiders, not (null rs)]
  guard (not (null everyone) && tripLoad d tid < min planner.minSeats planner.seats)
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
                all (\day -> length (Map.findWithDefault [] (tid', day) d'.draftTrips) + length (moving day) <= planner.seats) days,
                Just (cost, grow) <- [insertStop planner d' st rs]
            ]
       in case sortOn fst candidates of
            (_, (j, tid', grow)) : _ ->
              Just (IntMap.adjust (\d' -> let g = grow d' in g {draftTrips = foldr (\day -> Map.insertWith (flip (<>)) (tid', day) (moving day)) g.draftTrips days}) j ds)
            [] -> Nothing

-- | A stop's riders added to a route: at the stop when the route has it already (no more driving), else where the stop
-- adds the least driving (never past the office), when the route stays within the longest ride (the extra driving estimated
-- from the straight line, at the route's own pace, and the wait at the stop). The extra metres, and the change.
insertStop :: PC.PlannerConfig -> Draft -> PlannedStop -> [Text] -> Maybe (Double, Draft -> Draft)
insertStop planner d st rs
  | any ((== st.stopCode) . (.stopCode)) d.draftStops =
    Just (0, \x -> x {draftStops = [if s.stopCode == st.stopCode then s {stopRiders = nubOrd (s.stopRiders <> rs)} else s | s <- x.draftStops]})
  | lo > hi || fromIntegral lastMin * 60 + d.draftExtraSecs + extra > planner.maxRideSecs = Nothing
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
    extra = best * 1.3 * secsPerMeter + planner.stopSecs

-- | The minutes waited at this many stops.
waitedMinutes :: PC.PlannerConfig -> Int -> Int
waitedMinutes planner stops = round (fromIntegral stops * planner.stopSecs / 60)

-- | A route through these stops (where they are), driven again: the stops with their minutes from the first, the road
-- line and metres.
retime :: PC.PlannerConfig -> DMOC.MerchantOperatingCity -> [PlannedStop] -> Environment.Flow ([PlannedStop], [[Double]], Int)
retime planner merchantOperatingCity sts = do
  (offsets, shape, meters) <- driveThrough planner merchantOperatingCity [Maps.LatLong st.lat st.lon | st <- sts]
  pure (zipWith (\st o -> st {minutesFromStart = o}) sts offsets, shape, meters)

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
  trips <- maybe (pure []) (\(date, session) -> Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession merchantOperatingCity.id date session) tripOf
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
                ShuttleInterestAPI.tripStatus = show . (.status) <$> row,
                ShuttleInterestAPI.routeId = row >>= (.routeId),
                ShuttleInterestAPI.tripId = row >>= (.tripId),
                ShuttleInterestAPI.timeSlot = row >>= (.timeSlot),
                ShuttleInterestAPI.stopName = row >>= (.stopName),
                ShuttleInterestAPI.stopTime = row >>= (.stopTime),
                ShuttleInterestAPI.officeName = row >>= (.officeName),
                ShuttleInterestAPI.officeTime = row >>= (.officeTime),
                ShuttleInterestAPI.plan = row >>= (.chosenPlan),
                ShuttleInterestAPI.driverAssigned = maybe False (isJust . (.bppRideId)) row,
                ShuttleInterestAPI.sourceStopCode = term >>= (.sourceStopCode),
                ShuttleInterestAPI.destinationStopCode = term >>= (.destinationStopCode),
                ShuttleInterestAPI.pickupAddress = i.pickupAddress,
                ShuttleInterestAPI.tripType = i.tripType,
                ShuttleInterestAPI.pickupTime = i.pickupTime,
                ShuttleInterestAPI.dropTime = i.dropTime,
                ShuttleInterestAPI.daysOfWeek = i.daysOfWeek
              }
            | (i, term) <- sortOn (\(i, _) -> Map.lookup i.personId employeeNames) terms,
              let row = Map.lookup i.personId tripByPerson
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
        -- only riders whose stop request ops approved are planned
        SShuttleConfig.isPlannable interest,
        let days = nubOrd (map (T.toLower . show) interest.daysOfWeek),
        not (null days)
    ]
  where
    minutesOf t = todHour t * 60 + todMin t

-- | The shared pickup points: per DBSCAN neighbourhood, chosen from the metro stations, bus stands and main-road points
-- (OpenStreetMap's road classes) within a kilometre's walk; whoever no shared point suits walks to the nearest main road,
-- however far. Never a side street or someone's home, and nobody is left without one.
pickupPoints :: Double -> DMOC.MerchantOperatingCity -> [Rider] -> Environment.Flow ([Pickup], [Unserved])
pickupPoints walkMeters merchantOperatingCity riders = do
  let -- riders at one spot (to about ten metres: one building) are one home
      spots = Map.elems (Map.fromListWith (flip (<>)) [(spot r.home, [r]) | r <- riders])
      homes = IntMap.fromList (zip [0 ..] [(RP.Home r0.home (length rs), map (.riderId) rs) | rs@(r0 : _) <- spots])
  allSites <- stopSites walkMeters merchantOperatingCity (map (.homeAt) (map fst (IntMap.elems homes)))
  results <- forM (RP.dbscan walkMeters (map fst (IntMap.elems homes))) $ \members -> do
    let byLocal = IntMap.fromList (zip [0 ..] (map (homes IntMap.!) members))
        hs = map fst (IntMap.elems byLocal)
        ridersAt i = maybe [] snd (IntMap.lookup i byLocal)
        homeAt i = maybe (Maps.LatLong 0 0) ((.homeAt) . fst) (IntMap.lookup i byLocal)
        sites = [st | st <- allSites, any (\h -> RP.walkEstimate h.homeAt st.siteAt <= walkMeters) hs]
        (groups, unreachable) = RP.chooseSites walkMeters hs sites
    own <- forM unreachable $ \i -> do
      road <- ownStop walkMeters merchantOperatingCity (homeAt i)
      let walked = RP.walkEstimate (homeAt i) road.siteAt
      -- the nearest road point is further than anyone walks: no pickup for them
      pure $
        if walked > walkMeters
          then Left [Unserved rid "NO_PICKUP_NEARBY" ("The nearest pickup point found is " <> showMeters walked <> " away (the walking limit is " <> showMeters walkMeters <> ")") | rid <- ridersAt i]
          else Right Pickup {pickupAt = road.siteAt, pickupRoad = road.siteRoad, pickupRiders = ridersAt i}
    pure ([Pickup {pickupAt = site.siteAt, pickupRoad = site.siteRoad, pickupRiders = concatMap ridersAt is} | (site, is) <- groups] <> [pk | Right pk <- own], concat [u | Left u <- own])
  -- two neighbourhoods' riders at one stop are one pickup
  pure (Map.elems (Map.fromListWith (\b a -> a {pickupRiders = a.pickupRiders <> b.pickupRiders}) [(spot p.pickupAt, p) | p <- concatMap fst results]), concatMap snd results)
  where
    spot p = (round (p.lat * 1e4) :: Integer, round (p.lon * 1e4) :: Integer)

-- | Where a shuttle may stop near the homes: the metro stations and bus stands within walking distance of anyone (on the
-- main road beside them), then points on the main roads (OpenStreetMap's trunk, primary, secondary and tertiary roads at
-- ground level). Where the built-in road data does not reach (another city), the main roads the road network's speeds
-- tell.
stopSites :: Double -> DMOC.MerchantOperatingCity -> [Maps.LatLong] -> Environment.Flow [RP.Site]
stopSites walkMeters merchantOperatingCity homesAt = do
  let near h = any (\p -> RP.walkEstimate p (hubAt h) <= walkMeters) homesAt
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
              [((round (r.roadPointAt.lat * 1000) :: Integer, round (r.roadPointAt.lon * 1000) :: Integer), RP.Site r.roadPointAt r.roadPointName r.roadPointClass) | r <- MainRoads.mainRoadPointsNear (walkMeters / 1.3) homesAt]
          )
  roads <- if null fromData then filter (\st -> st.siteClass >= RP.mainRoadClass) <$> roadSites walkMeters merchantOperatingCity homesAt else pure fromData
  pure (hubs <> roads)

hubAt :: TransitHubs.TransitHub -> Maps.LatLong
hubAt h = Maps.LatLong h.hubLat h.hubLon

-- | A stop's name, as an address riders recognise: the metro station or bus stand it is at (when it is at one), then
-- its address from its coordinates (stopAddress: a landmark right there, the road, the area). Where the maps service
-- has no address: the station or stand, else its main road, else the road the maps service names, else near the
-- closest station or stand.
placeLabel :: DMOC.MerchantOperatingCity -> Maps.LatLong -> Environment.Flow Text
placeLabel merchantOperatingCity p = do
  let hub = snd <$> listToMaybe (sortOn fst [(d, h.hubName) | h <- TransitHubs.transitHubs, let d = RP.metersBetween p (hubAt h), d <= 250])
      mainRoad = MainRoads.mainRoadAt p >>= (.roadPointName)
  address <- stopAddress merchantOperatingCity p mainRoad
  case (hub, address) of
    (Just name, Just addr) -> pure (name <> ", " <> addr)
    (Nothing, Just addr) -> pure addr
    (Just name, Nothing) -> pure name
    (Nothing, Nothing) -> case mainRoad of
      Just name -> pure name
      Nothing -> do
        name <- stopName merchantOperatingCity p
        pure $ case (name, sortOn fst [(RP.metersBetween p (hubAt h), h.hubName) | h <- TransitHubs.transitHubs]) of
          ("Pickup point", (d, h) : _) | d <= 3000 -> "Near " <> h
          _ -> name

-- | A stop's address from reverse geocoding its coordinates: a landmark right beside it when there is one, the road
-- (road: the main road it is on, when known) and the area ("Near Forum Mall, Hosur Road, Koramangala 7th Block,
-- Koramangala"). Never a house number, the city, the state or the pin code.
stopAddress :: DMOC.MerchantOperatingCity -> Maps.LatLong -> Maybe Text -> Environment.Flow (Maybe Text)
stopAddress merchantOperatingCity p road = do
  res <- withTryCatch "shuttleRoutes:address" (Maps.getPlaceName merchantOperatingCity.merchantId merchantOperatingCity.id Nothing (Maps.GetPlaceNameReq (Maps.ByLatLong p) Nothing Nothing))
  let places = either (const []) identity res
      components = concatMap (.addressComponents) places
      named kinds = listToMaybe [c.longName | kind <- kinds, c <- components, kind `elem` c.types, usable c.longName]
      -- a named place (not a number) within landmarkMeters of the stop
      landmark =
        listToMaybe
          [ c.longName
            | place <- places,
              RP.metersBetween place.location p <= landmarkMeters,
              c <- take 1 place.addressComponents,
              any (`elem` c.types) ["point_of_interest", "establishment", "transit_station", "premise", "park", "shopping_mall", "hospital", "school"],
              usable c.longName
          ]
      parts = nubOrd (catMaybes [("Near " <>) <$> landmark, road <|> named ["route"], named ["sublocality_level_2", "neighborhood", "sublocality_level_3"], named ["sublocality_level_1", "sublocality"]])
  pure (if null parts then Nothing else Just (T.intercalate ", " parts))
  where
    landmarkMeters = 150
    usable name = not (T.null name) && not (T.any isDigit (T.take 1 name)) && name /= "Unnamed Road"

-- | Every road point anyone could walk to: OSRM's nearest road segments around grid points gridMeters apart over each
-- home's walking radius (nearest alone only sees the segments right by a point, so a main road a few hundred metres
-- away would never be considered), one per ~40 m, each classed by the road network (classifyRoads).
roadSites :: Double -> DMOC.MerchantOperatingCity -> [Maps.LatLong] -> Environment.Flow [RP.Site]
roadSites walkMeters merchantOperatingCity homesAt = do
  let lat0 = maybe 13 (.lat) (listToMaybe homesAt)
      dLat = gridMeters / 111000
      dLon = dLat / max 0.2 (cos (lat0 * pi / 180))
      reach = walkMeters / 1.3 + gridMeters
      cellOf p = (floor (p.lat / dLat) :: Int, floor (p.lon / dLon) :: Int)
      span' = ceiling (reach / gridMeters) :: Int
      cells = nubOrd [(y + dy, x + dx) | h <- homesAt, let (y, x) = cellOf h, dy <- [- span' .. span'], dx <- [- span' .. span']]
      centreOf (y, x) = Maps.LatLong ((fromIntegral y + 0.5) * dLat) ((fromIntegral x + 0.5) * dLon)
      grid = [c | c <- map centreOf cells, any (\h -> RP.metersBetween h c <= reach) homesAt]
  found <- concat <$> inParallel (roadsNear walkMeters merchantOperatingCity) (homesAt <> grid)
  let key (p, _) = (round (p.lat * 2.5e3) :: Integer, round (p.lon * 2.5e3) :: Integer)
      points = Map.elems (Map.fromListWith (\a b -> if isJust (snd b) && isNothing (snd a) then b else a) [(key r, r) | r <- found])
  classifyRoads merchantOperatingCity points

-- | Road segments near a point (the city's OSRM): where on each road, and its name (for naming the stop only).
roadsNear :: Double -> DMOC.MerchantOperatingCity -> Maps.LatLong -> Environment.Flow [(Maps.LatLong, Maybe Text)]
roadsNear walkMeters merchantOperatingCity p = either (const []) identity <$> withTryCatch "shuttleRoutes:roadsNear" (roadsWithin walkMeters merchantOperatingCity p)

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

-- | Each road point's class from the road network itself, not its name: the travel time along the road for
-- classProbeMeters either way (the city's distances provider, Tools.Maps.getDistances) gives the speed the network holds
-- for it (its road class: main roads are fast, lanes and service roads slow). 3 a main road (mainRoadKmh and up), 2 an
-- ordinary road (roadKmh and up), 1 a lane or side street.
classifyRoads :: DMOC.MerchantOperatingCity -> [(Maps.LatLong, Maybe Text)] -> Environment.Flow [RP.Site]
classifyRoads merchantOperatingCity points = do
  classed <- inParallel (\(p, name) -> (p,name,) . either (const Nothing) identity <$> withTryCatch "shuttleRoutes:roadClassCache" (Redis.safeGet (classKey p))) points
  let cached = [c | (_, _, c) <- classed]
      points' = [(p, name) | (p, name, _) <- classed]
      todo = [p | ((p, _), Nothing) <- zip points' cached]
      probes p = [offsetBy p classProbeMeters bearing | bearing <- [0, 90, 180, 270]]
      -- a few road points at a time, each to its own probes (a plain many-to-many table: not every provider has one-to-one)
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
        res <- withTryCatch "shuttleRoutes:roadClass" (Maps.getDistances merchantOperatingCity.merchantId merchantOperatingCity.id Nothing (Maps.GetDistancesReq (o :| os) (d :| ds) Meter Nothing (Just Maps.CAR)))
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
ownStop :: Double -> DMOC.MerchantOperatingCity -> Maps.LatLong -> Environment.Flow RP.Site
ownStop walkMeters merchantOperatingCity p = case MainRoads.nearestMainRoad (walkMeters / 1.3) p of
  Just r -> pure (RP.Site r.roadPointAt r.roadPointName r.roadPointClass)
  Nothing -> do
    classified <- classifyRoads merchantOperatingCity =<< roadsNear walkMeters merchantOperatingCity p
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

-- | The stops driven in order along the roads, every one where it is: minutes from the first at each (the driving, and the
-- wait at every stop, always later than the stop before), the road line, and the metres.
driveThrough :: PC.PlannerConfig -> DMOC.MerchantOperatingCity -> [Maps.LatLong] -> Environment.Flow ([Int], [[Double]], Int)
driveThrough planner merchantOperatingCity pts = do
  (secs, meters, line) <- routeThrough merchantOperatingCity pts
  let alongLine = scanl (+) 0 (zipWith RP.metersBetween line (drop 1 line))
      alongAt ix = fromMaybe 0 (listToMaybe (drop ix alongLine))
      total = max 1 (fromMaybe 1 (lastMay alongLine))
      ixs = anchorIndices line pts
      offsets = drop 1 (scanl (\prev (k, ix) -> if k == (0 :: Int) then 0 else max (prev + 1) (round (alongAt ix / total * fromIntegral secs / 60) + waitedMinutes planner k)) 0 (zip [0 ..] ixs))
  pure (offsets, [[p.lat, p.lon] | p <- line], meters)

-- | Shuttles filled within the ride time as they are really driven. The filling goes by the drive between every two stops;
-- through all its stops a shuttle can take longer (it does not U-turn at one). Those that then take longer than
-- limitMaxRideSecs are filled again knowing what they take, until none does; one still too long after fillRounds is not
-- run, its riders are left off.
fillInTime :: PC.PlannerConfig -> DMOC.MerchantOperatingCity -> RP.PlannerLimits -> (Int -> Maps.LatLong) -> RP.RouteKind -> (RP.PlannerLimits -> ([([Int], [Text])], [Text])) -> Environment.Flow ([([Int], [Text])], [Text])
fillInTime planner merchantOperatingCity limits pointAt kind fill = go fillRounds limits Set.empty
  where
    go n lim inTime = do
      let (shuttles, leftOff) = fill lim
          unknown = nubOrd [ps | (ps, _) <- shuttles, Set.notMember ps inTime, Map.notMember ps lim.limitDriven]
      times <- inParallel (\ps -> (\(offsets, _, _) -> (ps, 60 * fromIntegral (fromMaybe 0 (lastMay offsets)))) <$> driveThrough planner merchantOperatingCity (map pointAt (RP.nodesOf kind ps))) unknown
      let (late, fine) = partition ((> lim.limitMaxRideSecs) . snd) times
          driven = Map.union (Map.fromList late) lim.limitDriven
          (tooLong, kept) = partition ((`Map.member` driven) . fst) shuttles
      if null tooLong || n <= (0 :: Int)
        then pure (kept, leftOff <> concatMap snd tooLong)
        else go (n - 1) lim {RP.limitDriven = driven} (Set.union inTime (Set.fromList (map fst fine)))

-- | How often a slot's shuttles are filled again for taking too long.
fillRounds :: Int
fillRounds = 40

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

mkTripRow :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> UTCTime -> Text -> Text -> Text -> Int -> Int -> DPlanTrip.PlanTrip
mkTripRow config merchantOperatingCity now routeCode tripId day dep riders =
  DPlanTrip.PlanTrip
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
-- Everyone riding a session starts on their base route (their trip SCHEDULED, scheduleSession). When its cancellation
-- window closes (showRideBeforeSec before its first departure, the city's corporateShuttleConfig) the finalise job makes FR and DR for the riders still coming, from the base routes in GIMS; every
-- rider gets their final route, trip and times (CONFIRMED) once ops confirm one of them, or on the config's default plan when nobody has
-- by confirmBeforeSec before the first departure. Once confirmed it does not change. Neither is loaded into GIMS, which only
-- has the base: the trips (Storage.Queries.ShuttleTrip) are the session's routes.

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

-- | The base trips riders rescheduled onto for one date and session (rider -> base trip id), before its plan was fixed:
-- the planner keeps them there (withChosenTrips). Kept as long as the session's other state.
rescheduledKey :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Text
rescheduledKey cityId date session = "CorporateShuttle:Rescheduled:" <> cityId.getId <> ":" <> show date <> ":" <> show session

rescheduledTrips :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow (Map.Map Text Text)
rescheduledTrips cityId date session = fromMaybe Map.empty <$> Redis.safeGet (rescheduledKey cityId date session)

-- | When a session nobody confirmed is confirmed on the default plan (the job saves it, for the control centre).
confirmByKey :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Text
confirmByKey cityId date session = "CorporateShuttle:ConfirmBy:" <> cityId.getId <> ":" <> show date <> ":" <> show session

saveConfirmBy :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> UTCTime -> Environment.Flow ()
saveConfirmBy cityId date session confirmAt = Redis.setExp (confirmByKey cityId date session) confirmAt sessionTtl

-- | When the session's cancellation window closes.
saveCutoff :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> UTCTime -> Environment.Flow ()
saveCutoff cityId date session closesAt = Redis.setExp (cutoffKey cityId date session) closesAt (3 * 24 * 3600)

-- | A date and session's window and what the job did after it, for the control centre's demo panel.
getShuttleInterestSessionStatus :: Id.ShortId DMerchant.Merchant -> Context.City -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow ShuttleInterestAPI.ShuttleSessionStatusResp
getShuttleInterestSessionStatus merchantShortId opCity serviceDate session = do
  merchantOperatingCity <- findCity merchantShortId opCity
  let cityId = merchantOperatingCity.id
  cutoff <- Redis.safeGet (cutoffKey cityId serviceDate session)
  -- the window closes when its cutoff passes, not on the job's next run: the control centre polls this
  now <- getCurrentTime
  done <- isFinalised cityId serviceDate session
  when (not done && maybe False (<= now) cutoff) $
    fork "corporateShuttle:closeWindow" $ finaliseSession cityId serviceDate session
  plan <- finalisedPlan cityId serviceDate session
  chosen <- Redis.safeGet (chosenPlanKey cityId serviceDate session)
  confirmBy <- Redis.safeGet (confirmByKey cityId serviceDate session)
  dropped <- fromMaybe [] <$> Redis.safeGet (droppedStopsKey cityId serviceDate session)
  trips <- Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId serviceDate session
  let count st = length (filter ((== st) . (.status)) trips)
  pure
    ShuttleInterestAPI.ShuttleSessionStatusResp
      { serviceDate,
        session,
        cutoff,
        finalised = done,
        confirmedPlan = if isJust plan then chosen else Nothing,
        confirmBy,
        routes = maybe [] (map ((.routeCode) . fst)) plan,
        droppedStops = dropped,
        coming = length (filter (\t -> t.status /= DShuttleTrip.CANCELLED && isJust t.tripId) trips),
        cancelled = count DShuttleTrip.CANCELLED,
        scheduled = length (filter (\t -> t.status == DShuttleTrip.SCHEDULED && isJust t.tripId) trips),
        confirmed = count DShuttleTrip.CONFIRMED
      }

type Plan = [(PlannedRoute, [DPlanTrip.PlanTrip])]

-- | The plan the session is confirmed on.
finalisedPlan :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow (Maybe Plan)
finalisedPlan cityId date session = Redis.safeGet (sessionKey cityId date session)

-- | The session's cancellation window has closed: its FR and DR are made, whether or not one is confirmed yet.
isFinalised :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow Bool
isFinalised cityId date session =
  finalisedPlan cityId date session >>= \case
    Just _ -> pure True
    Nothing -> isJust <$> (Redis.safeGet (sessionPlansKey cityId date session) :: Environment.Flow (Maybe SessionPlans))

-- | The session's plan: the fixed one once fixed, else for the riders coming so far.
sessionPlan :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow Plan
sessionPlan config merchantOperatingCity date session =
  finalisedPlan merchantOperatingCity.id date session >>= maybe (livePlan config merchantOperatingCity date session) pure

-- | The base routes (their stops fixed) for the riders of that date and session: subscribed on the date, riding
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
  planned <- basePlanned config merchantOperatingCity
  moved <- rescheduledTrips merchantOperatingCity.id date session
  let day = T.toLower (show (dayOfWeek date))
      full = withChosenTrips day (sessionDirection session) moved (withChosenStops (sessionDirection session) chosen planned)
      isComing route (tid, d) r = d == day && Set.member r riders && (snd <$> Map.lookup tid route.tripSlots) == Just (sessionDirection session)
  map tag <$> comingPlan config merchantOperatingCity isComing full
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
-- and not cancelled it), and each one's stop: the one on their form, else the one their pass term was bought for.
sessionRiders :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow (Set.Set Text, Map.Map Text Text)
sessionRiders merchantOperatingCity date session = do
  (riders, chosen) <- sessionSubscribers merchantOperatingCity date session
  cancelled <- Set.fromList . map (.personId.getId) . filter ((== DShuttleTrip.CANCELLED) . (.status)) <$> Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession merchantOperatingCity.id date session
  pure (Set.difference riders cancelled, Map.withoutKeys chosen cancelled)

-- | sessionRiders with the riders who cancelled.
sessionSubscribers :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow (Set.Set Text, Map.Map Text Text)
sessionSubscribers merchantOperatingCity date session = do
  shuttleCfg <- SShuttleConfig.getShuttleConfig merchantOperatingCity.id
  interests <- filter (ridesOn date session) <$> corporateInterests merchantOperatingCity
  riders <- enrolledOn shuttleCfg date interests
  pure
    ( Set.fromList [i.personId.getId | (i, _) <- riders],
      Map.fromList [(i.personId.getId, stop) | (i, term) <- riders, Just stop <- [i.stopCode <|> (term >>= (.sourceStopCode))]]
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

-- | The employee cancels one trip (or takes the cancellation back) while its session's window is open. Cancelled, their row
-- has no route; taken back, it has their base route again.
cancelTrip :: DPerson.Person -> Day -> DShuttleTrip.ShuttleSession -> Bool -> Environment.Flow ()
cancelTrip person date session cancel = do
  let cityId = person.merchantOperatingCityId
  timeDiff <- SShuttleConfig.cityTimeDiff cityId
  now <- getCurrentTime
  when (date < TripRules.localDay timeDiff now) $ throwError (InvalidRequest "Past trips cannot be changed")
  merchantOperatingCity <- QMerchantOperatingCity.findById cityId >>= fromMaybeM (InvalidRequest ("City not found: " <> cityId.getId))
  Redis.withWaitAndLockRedis (sessionLockKey cityId date session) 300 100000 $ do
    closed <- windowClosed cityId date session now
    when closed $ throwError (InvalidRequest "The cancellation window for this trip has closed")
    if cancel
      then changeTrip merchantOperatingCity date session person.id $ \t -> Just (withLeg Nothing t) {DShuttleTrip.status = DShuttleTrip.CANCELLED}
      else do
        leg <- ownBaseLeg merchantOperatingCity date session person.id
        changeTrip merchantOperatingCity date session person.id $ \t ->
          if t.status == DShuttleTrip.CANCELLED then Just (withLeg leg t) {DShuttleTrip.status = DShuttleTrip.SCHEDULED} else Nothing

-- | The rider cancels a seat through the ordinary booking cancel (API.UI.Cancel): the trip of the seat's date and session
-- is cancelled under the session's rules, and the seat with it.
cancelSeat :: DPerson.Person -> DBooking.Booking -> Environment.Flow ()
cancelSeat person booking = do
  timeDiff <- SShuttleConfig.cityTimeDiff person.merchantOperatingCityId
  sr <- QSR.findById (Id.Id booking.transactionId) >>= fromMaybeM (SearchRequestNotFound booking.transactionId)
  let (date, session) = Trips.dayAndSession timeDiff sr.startTime
  cancelTrip person date session True

-- | The session's cancellation window has closed: its routes are fixed, or its time has passed and they are about to be.
windowClosed :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> UTCTime -> Environment.Flow Bool
windowClosed cityId date session now = do
  fixed <- isFinalised cityId date session
  cutoff :: Maybe UTCTime <- Redis.safeGet (cutoffKey cityId date session)
  pure (fixed || maybe False (<= now) cutoff)

-- | Whether a rider can still cancel or move their trip once the session's routes are fixed. Never: FR and DR are computed
-- when the window closes and the routes are final from then on (ops may switch between the two, and drivers get their runs
-- from them). TripRules.changeOpen has the later window (changeWindowSec before boarding) for when that is wanted.
changeableOnceFixed :: DRC.CorporateShuttleConfig -> UTCTime -> UTCTime -> Bool
changeableOnceFixed cfg now boarding = not routesFinalOnceFixed && TripRules.changeOpen cfg now boarding

routesFinalOnceFixed :: Bool
routesFinalOnceFixed = True

-- Trips (search request, quote and booking per employee, SharedLogic.CorporateShuttle.Trips) ----------------------------------------------------------------

-- | Change the employee's row for the date and session, or make it: change is given their row, or a new one with no route,
-- and gives the row to write (Nothing: leave it). One row per employee, date and session: it is looked up by employee just
-- before it is written (a list of the session's rows can miss one written a moment ago, and a second row would be made).
-- The callers hold the session's lock.
changeTrip :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Id.Id DPerson.Person -> (DShuttleTrip.ShuttleTrip -> Maybe DShuttleTrip.ShuttleTrip) -> Environment.Flow ()
changeTrip merchantOperatingCity date session personId change =
  Trips.findByPersonIdAndServiceDateAndSession personId date session >>= \case
    Just t -> whenJust (change t) Trips.updateByPrimaryKey
    Nothing -> do
      rowId <- Id.Id <$> generateGUID
      now <- getCurrentTime
      whenJust (change (newTrip rowId now)) Trips.create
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
      DShuttleTrip.tripId = (.trip.tripId) <$> leg
    }
  where
    clock m = minutesToHHMM (m `mod` 1440)

-- | Whether the row already says this leg.
saysLeg :: TS.RiderLeg -> DShuttleTrip.ShuttleTrip -> Bool
saysLeg leg t = said t == said (withLeg (Just leg) t)
  where
    said x = ((x.routeId, x.tripId, x.timeSlot), (x.stopCode, x.stopName, x.stopLat, x.stopLon, x.stopTime), (x.officeStopCode, x.officeName, x.officeLat, x.officeLon, x.officeTime))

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

-- | One employee's base leg on a date and session: none when their pass or form does not have them riding it, or they are
-- not on the base.
ownBaseLeg :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Id.Id DPerson.Person -> Environment.Flow (Maybe TS.RiderLeg)
ownBaseLeg merchantOperatingCity date session personId = do
  config <- requireCorpConfig merchantOperatingCity
  shuttleCfg <- SShuttleConfig.getShuttleConfig merchantOperatingCity.id
  interest <- mfilter (ridesOn date session) <$> QShuttleInterest.findByPrimaryKey personId
  riding <- enrolledOn shuttleCfg date (maybeToList interest)
  mbBase <- loadBase config merchantOperatingCity
  moved <- Map.filterWithKey (\rider _ -> rider == personId.getId) <$> rescheduledTrips merchantOperatingCity.id date session
  pure $ case (mbBase, riding) of
    (Just base, (i, term) : _) -> Map.lookup personId.getId (baseLegs base date session (maybe Map.empty (Map.singleton personId.getId) (i.stopCode <|> (term >>= (.sourceStopCode)))) moved)
    _ -> Nothing

-- | Before a session's window closes: everyone subscribed and riding it has a row with their base route (SCHEDULED), and a
-- row of someone no longer riding it has none. Rows cancelled or already on the session's final routes are left as they are.
-- Nothing until the base is saved from GIMS, or once the session is closed.
scheduleSession :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow ()
scheduleSession cityId date session = do
  merchantOperatingCity <- QMerchantOperatingCity.findById cityId >>= fromMaybeM (InvalidRequest ("City not found: " <> cityId.getId))
  config <- requireCorpConfig merchantOperatingCity
  Redis.withWaitAndLockRedis (sessionLockKey cityId date session) 300 100000 $ do
    closed <- isFinalised cityId date session
    unless closed $ scheduleRows config merchantOperatingCity date session

-- | scheduleSession's rows, for callers that hold the session's lock.
scheduleRows :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow ()
scheduleRows config merchantOperatingCity date session =
  loadBase config merchantOperatingCity >>= \case
    Nothing -> pure ()
    Just base -> do
      (subscribed, chosen) <- sessionSubscribers merchantOperatingCity date session
      moved <- rescheduledTrips merchantOperatingCity.id date session
      existing <- Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession merchantOperatingCity.id date session
      let legs = Map.restrictKeys (baseLegs base date session chosen moved) subscribed
          rowOf = Map.fromList [(t.personId.getId, t) | t <- existing]
          -- the list only says whose row may need writing: changeTrip reads each again, and leaves a cancelled one
          stale = [(rider, leg) | (rider, leg) <- Map.toList legs, maybe True (\t -> t.status `elem` [DShuttleTrip.SCHEDULED, DShuttleTrip.CANCELLED] && not (saysLeg leg t)) (Map.lookup rider rowOf)]
          gone = [t.personId | t <- existing, t.status == DShuttleTrip.SCHEDULED, isJust t.tripId, Map.notMember t.personId.getId legs]
          ifScheduled leg t = if t.status == DShuttleTrip.SCHEDULED then Just (withLeg leg t) else Nothing
      allInParallel (\(rider, leg) -> changeTrip merchantOperatingCity date session (Id.Id rider) (ifScheduled (Just leg))) stale
      allInParallel (\personId -> changeTrip merchantOperatingCity date session personId (ifScheduled Nothing)) gone
      unless (null stale && null gone) $
        logInfo ("Corporate shuttle: " <> show date <> " " <> show session <> ": " <> show (length stale) <> " riders' base routes checked, " <> show (length gone) <> " no longer riding")

-- | inParallel for writes: all of them are tried, then the first failure is thrown (inParallel drops it).
allInParallel :: (a -> Environment.Flow ()) -> [a] -> Environment.Flow ()
allInParallel f xs = do
  results <- inParallel (withTryCatch "corporateShuttle:write" . f) xs
  let failures = [show err :: Text | Left err <- results]
  whenJust (listToMaybe failures) $ \err -> throwError (InternalError ("Corporate shuttle: " <> show (length failures) <> " of " <> show (length xs) <> " rows not written: " <> err))
  unless (length results == length xs) $ throwError (InternalError "Corporate shuttle: some rows were not written")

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
data TripOption = TripOption {optionRouteId :: Text, optionTripId :: Text, optionBoardingAt :: UTCTime, optionArrivalAt :: UTCTime, optionFreeSeats :: Int}

-- | The other trips of the fixed plan that day the same way that stop at the rider's stop, have a free seat and are still
-- before their own change window closes, soonest first. Empty once the rider's own trip's window has closed.
tripOptions :: DRC.CorporateShuttleConfig -> Seconds -> UTCTime -> Day -> DShuttleTrip.ShuttleSession -> Plan -> Map.Map Text Int -> RiderLeg -> (Text, Text, Text) -> [TripOption]
tripOptions cfg timeDiff now date session plan taken current (_, tid, stop)
  | not (changeableOnceFixed cfg now current.boardingAt) = []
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
          changeableOnceFixed cfg now leg.boardingAt,
          let free = TripRules.freeSeats cfg (Map.findWithDefault 0 row.tripId taken),
          free > 0
      ]

-- | When a base leg boards and arrives on a date: the stop, then the office in the morning; the office, then the stop in
-- the evening. An arrival earlier on the clock than the boarding is the next day.
baseLegTimes :: Seconds -> Day -> TS.RiderLeg -> (UTCTime, UTCTime)
baseLegTimes timeDiff date leg =
  let (board, alight) = if leg.trip.toOffice then (leg.atStop.minutes, leg.atOffice.minutes) else (leg.atOffice.minutes, leg.atStop.minutes)
      clockAt m = TripRules.departureAt timeDiff date (m * 60)
   in (clockAt board, clockAt (if alight < board then alight + 1440 else alight))

-- | Before a session's plan is fixed: the other base trips of that date and session the rider's SCHEDULED trip can move to.
-- Same company and way, already carrying riders that day (so a shuttle runs it), stopping at the rider's stop, with a free
-- seat, and boarding later than changeWindowSec from now, as the rider's own trip must too. Soonest first.
baseTripOptions :: DRC.CorporateShuttleConfig -> Seconds -> UTCTime -> Day -> [TS.ShuttleTripStops] -> Map.Map Text Int -> DShuttleTrip.ShuttleTrip -> [TripOption]
baseTripOptions cfg timeDiff now date trips taken row = fromMaybe [] $ do
  guard (row.status == DShuttleTrip.SCHEDULED)
  current <- row.tripId
  stop <- row.stopCode
  mine <- find ((== current) . (.tripId)) trips
  myLeg <- TS.legAt stop mine
  guard (TripRules.changeOpen cfg now (fst (baseLegTimes timeDiff date myLeg)))
  pure $
    sortOn
      (.optionBoardingAt)
      [ TripOption {optionRouteId = t.routeCode, optionTripId = t.tripId, optionBoardingAt = board, optionArrivalAt = arrival, optionFreeSeats = free}
        | t <- trips,
          t.tripId /= current,
          t.company == mine.company,
          t.toOffice == mine.toOffice,
          Map.member t.tripId taken,
          Just leg <- [TS.legAt stop t],
          let (board, arrival) = baseLegTimes timeDiff date leg,
          TripRules.changeOpen cfg now board,
          let free = TripRules.freeSeats cfg (Map.findWithDefault 0 t.tripId taken),
          free > 0
      ]

-- | baseTripOptions for the rider's row, from the session's rows and the saved base's trips.
openTripOptions :: Id.Id DMOC.MerchantOperatingCity -> Seconds -> UTCTime -> Day -> DShuttleTrip.ShuttleSession -> DShuttleTrip.ShuttleTrip -> Environment.Flow [TripOption]
openTripOptions cityId timeDiff now date session row
  | row.status /= DShuttleTrip.SCHEDULED || isNothing row.tripId = pure []
  | otherwise = do
    cfg <- SShuttleConfig.getShuttleConfig cityId
    copy :: Maybe BaseCopy <- Redis.safeGet (baseCopyKey cityId)
    taken <- seatsTaken <$> Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session
    pure (baseTripOptions cfg timeDiff now date (maybe [] (.copyTrips) copy) taken row)

-- | The rider's trip of a date and session as the app shows it.
data RiderTripView = RiderTripView
  { viewTrip :: Maybe DShuttleTrip.ShuttleTrip,
    viewFinalised :: Bool,
    viewLeg :: Maybe RiderLeg,
    -- | when the shuttle is where the rider boards and where they leave it: their leg's once the session is fixed, else
    -- their row's base times
    viewTimes :: Maybe (UTCTime, UTCTime),
    viewShowRide :: Bool,
    viewChangeClosesAt :: Maybe UTCTime,
    viewCanCancel :: Bool,
    viewCanUndoCancel :: Bool,
    viewCanReschedule :: Bool,
    -- | the rider's own ride on the run of their trip, once a driver took it: its driver and vehicle
    viewDriverRide :: Maybe DRide.Ride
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

-- | The rider's ride on the run of their confirmed trip (the trip's bppRideId, set when a driver took the run); none
-- before that, or once they left the run.
runRideOf :: Id.Id DPerson.Person -> DShuttleTrip.ShuttleTrip -> Environment.Flow (Maybe DRide.Ride)
runRideOf personId trip = case trip.bppRideId of
  Just rideId | trip.status == DShuttleTrip.CONFIRMED -> do
    rides <- filter ((/= DRide.CANCELLED) . (.status)) <$> QRide.findAllByBPPRideId (Id.Id rideId)
    mine <- filterM (\r -> maybe False (\(b :: DBooking.Booking) -> b.riderId == personId) <$> QRB.findById r.bookingId) rides
    pure (listToMaybe mine)
  _ -> pure Nothing

riderTripView :: DPerson.Person -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow RiderTripView
riderTripView person date session = do
  let cityId = person.merchantOperatingCityId
  timeDiff <- SShuttleConfig.cityTimeDiff cityId
  now <- getCurrentTime
  mbTrip <- Trips.findByPersonIdAndServiceDateAndSession person.id date session
  let notPast = date >= TripRules.localDay timeDiff now
      status = (.status) <$> mbTrip
  cutoff :: Maybe UTCTime <- Redis.safeGet (cutoffKey cityId date session)
  closed <- windowClosed cityId date session now
  finalisedPlan cityId date session >>= \case
    -- not confirmed yet: the trip can be cancelled (or the cancellation taken back) while the window is open, and moved to
    -- another base trip of the session with a free seat; there is no ride to show
    -- A manual session (control centre) has no fixed plan, but its run already has the driver ops chose: the rider sees
    -- that driver and tracks the run as on any confirmed trip.
    Nothing -> do
      let manual = status == Just DShuttleTrip.CONFIRMED && (mbTrip >>= (.chosenPlan)) == Just manualPlan
          times = mbTrip >>= rowTimes timeDiff
      cfg <- SShuttleConfig.getShuttleConfig cityId
      driverRide <- if manual then maybe (pure Nothing) (runRideOf person.id) mbTrip else pure Nothing
      options <- case mbTrip of
        Just t | notPast && not closed -> openTripOptions cityId timeDiff now date session t
        _ -> pure []
      pure
        RiderTripView
          { viewTrip = mbTrip,
            viewFinalised = closed || manual,
            viewLeg = Nothing,
            viewTimes = times,
            viewShowRide = manual && maybe False (\(board, arrive) -> TripRules.rideVisible cfg now board arrive) times,
            viewChangeClosesAt = cutoff,
            viewCanCancel = notPast && not closed && status /= Just DShuttleTrip.CANCELLED,
            viewCanUndoCancel = notPast && not closed && status == Just DShuttleTrip.CANCELLED,
            viewCanReschedule = not (null options),
            viewDriverRide = driverRide
          }
    Just plan -> do
      cfg <- SShuttleConfig.getShuttleConfig cityId
      let place = mbTrip >>= tripPlace
          mbLeg = place >>= \(rid, tid, stop) -> legOn timeDiff date session plan rid tid stop
          open = maybe False (changeableOnceFixed cfg now . (.boardingAt)) mbLeg
      taken <-
        if open
          then seatsTaken <$> Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session
          else pure Map.empty
      let options = case (mbLeg, place) of
            (Just leg, Just p) | status == Just DShuttleTrip.CONFIRMED -> tripOptions cfg timeDiff now date session plan taken leg p
            _ -> []
          seatBack = maybe False (\(_, tid, _) -> TripRules.freeSeats cfg (Map.findWithDefault 0 tid taken) > 0) place
      driverRide <- maybe (pure Nothing) (runRideOf person.id) mbTrip
      pure
        RiderTripView
          { viewTrip = mbTrip,
            viewFinalised = True,
            viewLeg = mbLeg,
            viewTimes = ((\leg -> (leg.boardingAt, leg.arrivalAt)) <$> mbLeg) <|> (mbTrip >>= rowTimes timeDiff),
            viewShowRide = maybe False (\leg -> status /= Just DShuttleTrip.CANCELLED && TripRules.rideVisible cfg now leg.boardingAt leg.arrivalAt) mbLeg,
            viewChangeClosesAt = if routesFinalOnceFixed then cutoff else TripRules.changeWindowClosesAt cfg . (.boardingAt) <$> mbLeg,
            viewCanCancel = open && status == Just DShuttleTrip.CONFIRMED,
            viewCanUndoCancel = open && status == Just DShuttleTrip.CANCELLED && seatBack,
            viewCanReschedule = not (null options),
            viewDriverRide = driverRide
          }

-- | The rider's trips to show as shuttle rides, soonest first: in the coming week, every trip whose cancellation window is
-- open (to cancel it, or take the cancellation back), every trip waiting for its plan to be confirmed, and every
-- confirmed trip until it arrives.
upcomingRides :: DPerson.Person -> Environment.Flow [(Day, DShuttleTrip.ShuttleSession, RiderTripView)]
upcomingRides person = do
  timeDiff <- SShuttleConfig.cityTimeDiff person.merchantOperatingCityId
  now <- getCurrentTime
  let today = TripRules.localDay timeDiff now
  views <- forM [(date, session) | date <- [today .. addDays 6 today], session <- [DShuttleTrip.MORNING, DShuttleTrip.EVENING]] $ \(date, session) ->
    Trips.findByPersonIdAndServiceDateAndSession person.id date session >>= \case
      Nothing -> pure Nothing
      Just _ -> Just . (date,session,) <$> riderTripView person date session
  pure (sortOn (\(_, _, v) -> fst <$> v.viewTimes) [x | Just x@(_, _, v) <- views, onCard now v])
  where
    onCard now v = case v.viewTrip of
      Nothing -> False
      Just t ->
        maybe True ((now <) . snd) v.viewTimes
          && ( v.viewCanCancel
                 || v.viewCanUndoCancel
                 || t.status == DShuttleTrip.CONFIRMED
                 || (t.status == DShuttleTrip.SCHEDULED && isJust t.tripId)
             )

-- | Today and every later date a session can be within showRideBeforeSec of.
datesWithin :: DRC.CorporateShuttleConfig -> Day -> [Day]
datesWithin cfg today = [addDays n today | n <- [0 .. ceiling (fromIntegral cfg.showRideBeforeSec / (24 * 3600 :: Double))]]

-- | The rider paused the shuttle from fromDate (through mbUntil, or on). Sessions still open just leave them out (scheduleRows
-- takes their base route off); trips already fixed on those dates are kept, their routes being final. Gives (cancelled, kept).
cancelTripsInPause :: DPerson.Person -> Day -> Maybe Day -> Environment.Flow (Int, Int)
cancelTripsInPause person fromDate mbUntil = do
  cfg <- SShuttleConfig.getShuttleConfig person.merchantOperatingCityId
  timeDiff <- SShuttleConfig.cityTimeDiff person.merchantOperatingCityId
  now <- getCurrentTime
  let dates = [d | d <- datesWithin cfg (TripRules.localDay timeDiff now), fromDate <= d, maybe True (d <=) mbUntil]
  results <- forM [(d, s') | d <- dates, s' <- [DShuttleTrip.MORNING, DShuttleTrip.EVENING]] $ \(date, session) ->
    Trips.findByPersonIdAndServiceDateAndSession person.id date session >>= \case
      Just trip | trip.status == DShuttleTrip.CONFIRMED -> Just . either (const False) (const True) <$> withTryCatch "shuttlePause:cancel" (cancelTrip person date session True)
      _ -> pure Nothing
  pure (length [() | Just True <- results], length [() | Just False <- results])

-- | The rider's other times for their trip of a date and session: before the session's plan is fixed, the base trips with
-- a free seat (see baseTripOptions); once it is confirmed, its other trips (see tripOptions).
rescheduleOptions :: DPerson.Person -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow [TripOption]
rescheduleOptions person date session = do
  let cityId = person.merchantOperatingCityId
  timeDiff <- SShuttleConfig.cityTimeDiff cityId
  now <- getCurrentTime
  finalisedPlan cityId date session >>= \case
    Nothing -> do
      closed <- windowClosed cityId date session now
      if closed || date < TripRules.localDay timeDiff now
        then pure []
        else Trips.findByPersonIdAndServiceDateAndSession person.id date session >>= maybe (pure []) (openTripOptions cityId timeDiff now date session)
    Just plan -> do
      cfg <- SShuttleConfig.getShuttleConfig cityId
      Trips.findByPersonIdAndServiceDateAndSession person.id date session >>= \case
        Just trip | trip.status == DShuttleTrip.CONFIRMED,
                    Just p@(rid, tid, stop) <- tripPlace trip,
                    Just leg <- legOn timeDiff date session plan rid tid stop -> do
          taken <- seatsTaken <$> Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session
          pure (tripOptions cfg timeDiff now date session plan taken leg p)
        _ -> pure []

-- | Moves the rider's trip of a date and session onto another of its times (one of rescheduleOptions), under the session's
-- lock so two riders cannot both take a trip's last seat.
rescheduleTrip :: DPerson.Person -> Day -> DShuttleTrip.ShuttleSession -> Text -> Environment.Flow ()
rescheduleTrip person date session newTripId = do
  let cityId = person.merchantOperatingCityId
  Redis.withWaitAndLockRedis (sessionLockKey cityId date session) 300 100000 $ do
    cfg <- SShuttleConfig.getShuttleConfig cityId
    timeDiff <- SShuttleConfig.cityTimeDiff cityId
    now <- getCurrentTime
    trip <- Trips.findByPersonIdAndServiceDateAndSession person.id date session >>= fromMaybeM (InvalidRequest "You have no shuttle trip in this session")
    finalisedPlan cityId date session >>= \case
      Nothing -> rescheduleOpenTrip cfg timeDiff now trip
      Just plan -> rescheduleFixedTrip cfg timeDiff now trip plan
  where
    noSeat = InvalidRequest "That time has no free seat at your stop, or can no longer be changed to"
    -- before the plan is fixed: onto another base trip, kept for the planner (withChosenTrips) and on the rider's row
    rescheduleOpenTrip cfg timeDiff now trip = do
      let cityId = person.merchantOperatingCityId
      closed <- windowClosed cityId date session now
      when (closed || date < TripRules.localDay timeDiff now) $ throwError (InvalidRequest "The rescheduling window for this trip has closed")
      unless (trip.status == DShuttleTrip.SCHEDULED && isJust trip.tripId) $ throwError (InvalidRequest "This trip has no shuttle time yet")
      copy :: BaseCopy <- Redis.safeGet (baseCopyKey cityId) >>= fromMaybeM (InvalidRequest "The shuttle times for this trip are not set yet")
      taken <- seatsTaken <$> Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session
      unless (any ((== newTripId) . (.optionTripId)) (baseTripOptions cfg timeDiff now date copy.copyTrips taken trip)) $ throwError noSeat
      leg <- (trip.stopCode >>= \stop -> find ((== newTripId) . (.tripId)) copy.copyTrips >>= TS.legAt stop) & fromMaybeM noSeat
      moved <- rescheduledTrips cityId date session
      Redis.setExp (rescheduledKey cityId date session) (Map.insert person.id.getId newTripId moved) sessionTtl
      Trips.updateByPrimaryKey (withLeg (Just leg) trip) {DShuttleTrip.updatedAt = now}
      logInfo $ "Corporate shuttle: " <> show date <> " " <> show session <> ": " <> person.id.getId <> " rescheduled from " <> fromMaybe "-" trip.tripId <> " to " <> newTripId
    -- once confirmed: onto another trip of the fixed plan
    rescheduleFixedTrip cfg timeDiff now trip plan = do
      let cityId = person.merchantOperatingCityId
      unless (trip.status == DShuttleTrip.CONFIRMED) $ throwError (InvalidRequest "Only a confirmed trip can be rescheduled")
      p@(routeId, tid, stop) <- tripPlace trip & fromMaybeM (InvalidRequest "This trip has no shuttle time yet")
      leg <- legOn timeDiff date session plan routeId tid stop & fromMaybeM (InvalidRequest "This trip is no longer in the shuttle plan")
      unless (changeableOnceFixed cfg now leg.boardingAt) $ throwError (InvalidRequest "The rescheduling window for this trip has closed")
      taken <- seatsTaken <$> Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId date session
      option <-
        find ((== newTripId) . (.optionTripId)) (tripOptions cfg timeDiff now date session plan taken leg p)
          & fromMaybeM noSeat
      savePlan cityId date session (reseat person.id.getId (dayName date) stop (Just (routeId, tid)) (Just (option.optionRouteId, option.optionTripId)) plan)
      Trips.updateByPrimaryKey trip {DShuttleTrip.routeId = Just option.optionRouteId, DShuttleTrip.tripId = Just option.optionTripId, DShuttleTrip.updatedAt = now}
      -- the seat is on another run now: the driver platform learns of it as of any seat, through its init
      void $ Trips.sendConfirmedTrips cityId date session

-- | When the first shuttle of each session of these dates leaves, from the base routes: the
-- session's plan is fixed showRideBeforeSec before that. The plan for the riders still coming has the same slots, its
-- morning trips leaving a few minutes later when stops drop out (or earlier when a small trip's riders join another).
sessionFirstDepartures :: Id.Id DMOC.MerchantOperatingCity -> [Day] -> Environment.Flow [(Day, DShuttleTrip.ShuttleSession, UTCTime)]
sessionFirstDepartures cityId dates = do
  merchantOperatingCity <- QMerchantOperatingCity.findById cityId >>= fromMaybeM (InvalidRequest ("City not found: " <> cityId.getId))
  config <- requireCorpConfig merchantOperatingCity
  timeDiff <- SShuttleConfig.cityTimeDiff cityId
  full <- basePlanned config merchantOperatingCity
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

-- | The session's cancellation window closed: the base is read from GIMS again, and its base, fixed (FR) and dynamic (DR)
-- plans are made and kept, for ops to confirm one. Riders stay on their base route until then. Once only: a session already
-- closed is left as it is.
finaliseSession :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow ()
finaliseSession cityId date session = do
  merchantOperatingCity <- QMerchantOperatingCity.findById cityId >>= fromMaybeM (InvalidRequest ("City not found: " <> cityId.getId))
  config <- requireCorpConfig merchantOperatingCity
  cfg <- replanConfigOf merchantOperatingCity config
  Redis.withWaitAndLockRedis (sessionLockKey cityId date session) 300 100000 $ do
    done <- isFinalised cityId date session
    unless done $ do
      notRefreshed <- refreshBase config merchantOperatingCity
      scheduleRows config merchantOperatingCity date session
      plans <- sessionPlans cfg config merchantOperatingCity date session
      Redis.setExp (sessionPlansKey cityId date session) plans sessionTtl
      logEvent merchantOperatingCity date session "FINALISED" Nothing (finalisedSummary plans <> maybe "" ("; on the last saved base, not GIMS's now: " <>) notRefreshed) (Just (plansDetails plans))

-- | Confirm a closed session on FR or DR: every rider's trip is updated to it and they are told their stop and time. Once and
-- for all: drivers get their runs from it (Trips.sendConfirmedTrips). Gives whether this call confirmed it (False: it already was).
confirmSession :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> ReplanPlan -> Text -> Environment.Flow Bool
confirmSession merchantOperatingCity date session choice who = do
  config <- requireCorpConfig merchantOperatingCity
  let cityId = merchantOperatingCity.id
  mbLegs <- Redis.withWaitAndLockRedis (sessionLockKey cityId date session) 300 100000 $ do
    already <- isJust <$> finalisedPlan cityId date session
    if already
      then pure Nothing
      else do
        plans <- Redis.safeGet (sessionPlansKey cityId date session) >>= fromMaybeM (InvalidRequest "This session has no plans yet: its cancellation window has not closed")
        hasBase <- isJust <$> loadBase config merchantOperatingCity
        unless hasBase $ throwError (InvalidRequest "Save the base from GIMS first: FR and DR are made from it")
        legs <- fixSession config merchantOperatingCity date session plans choice
        logEvent merchantOperatingCity date session "CONFIRMED" (Just (planText choice)) (planText choice <> " confirmed " <> who <> ": " <> show (Map.size legs) <> " riders on " <> show (length (planOf choice plans)) <> " routes") (Just (plansDetails plans))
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
  sent <- fromMaybe False <$> Redis.safeGet (runsSentKey cityId date session)
  when (confirmed && not sent) $ do
    merchantOperatingCity <- QMerchantOperatingCity.findById cityId >>= fromMaybeM (InvalidRequest ("City not found: " <> cityId.getId))
    allMade <- Trips.sendConfirmedTrips merchantOperatingCity.id date session
    when allMade $ Redis.setExp (runsSentKey cityId date session) True sessionTtl

runsSentKey :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Text
runsSentKey cityId date session = "CorporateShuttle:RunsSent:" <> cityId.getId <> ":" <> show date <> ":" <> show session

-- | A closed session ops have not confirmed in time is confirmed on the feed's default plan. Nothing when its window is still
-- open, or it is confirmed.
confirmDefaultPlan :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow ()
confirmDefaultPlan cityId date session = do
  confirmed <- isJust <$> finalisedPlan cityId date session
  closed <- isFinalised cityId date session
  when (closed && not confirmed) $ do
    merchantOperatingCity <- QMerchantOperatingCity.findById cityId >>= fromMaybeM (InvalidRequest ("City not found: " <> cityId.getId))
    config <- requireCorpConfig merchantOperatingCity
    void $ confirmSession merchantOperatingCity date session (selectedPlanOf (sessionReplanConfigOf config)) "by itself, ops had not in time"

-- | The feed's re-plan config, within the city's seats per shuttle.
replanConfigOf :: DMOC.MerchantOperatingCity -> DIBC.IntegratedBPPConfig -> Environment.Flow SessionReplanConfig
replanConfigOf merchantOperatingCity config = do
  shuttleCfg <- SShuttleConfig.getShuttleConfig merchantOperatingCity.id
  pure (capSeats shuttleCfg.seatsPerShuttle (sessionReplanConfigOf config))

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
      Notify.notifyShuttleTripPlanned person date (show session) leg.trip.tripId leg.atStop.name (TripRules.departureAt timeDiff date (boardingMinutes leg * 60))

-- | When the shuttle is where the rider boards: their stop (morning), the office (evening).
boardingMinutes :: TS.RiderLeg -> Int
boardingMinutes leg = if leg.trip.toOffice then leg.atStop.minutes else leg.atOffice.minutes

-- | How long a session's plans are kept in Redis.
sessionTtl :: Redis.ExpirationTime
sessionTtl = 3 * 24 * 3600

-- | A session's three plans once its window closed, and the plan (FR or DR) it is confirmed on.
sessionPlansKey, chosenPlanKey :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Text
sessionPlansKey cityId date session = "CorporateShuttle:SessionPlans:" <> cityId.getId <> ":" <> show date <> ":" <> show session
-- the trips read the plan they were confirmed on from it (SharedLogic.CorporateShuttle.Trips)
chosenPlanKey = Trips.chosenPlanKey

planOf :: ReplanPlan -> SessionPlans -> Plan
planOf FR plans = plans.fixedPlan
planOf DR plans = plans.dynamicPlan

-- | Fix the session on one of its plans: every rider coming gets their route, trip, stop, office and times on it (CONFIRMED),
-- the plan becomes the session's, and the base stops it leaves out are noted. Cancelled rows are never touched. The session
-- counts as confirmed only once every row is written: when one fails it can be confirmed again. Without a base
-- saved from GIMS no row is written. Gives the riders' legs as written.
fixSession :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> SessionPlans -> ReplanPlan -> Environment.Flow (Map.Map Text TS.RiderLeg)
fixSession config merchantOperatingCity date session plans choice = do
  let cityId = merchantOperatingCity.id
      plan = planOf choice plans
      dir = sessionDirection session
      stopsOf routes = nubOrd [st.stopCode | (r, _) <- routes, dir `elem` map snd (Map.elems r.tripSlots), st <- r.stops, not st.isOffice]
      emptyStops = filter (`notElem` stopsOf plan) (stopsOf plans.basePlan)
      legs = planLegs plan
  hasBase <- isJust <$> loadBase config merchantOperatingCity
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
  Redis.setExp (droppedStopsKey cityId date session) emptyStops sessionTtl
  Redis.setExp (chosenPlanKey cityId date session) (planText choice) sessionTtl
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
                calls = [TS.TripStop {code = st.stopCode, name = st.name, lat = st.lat, lon = st.lon, minutes = tripDeparture r tid + st.minutesFromStart, office = st.isOffice} | st <- r.stops]
              }
          )
          | (r, _) <- plan,
            (tid, (slot, dir)) <- Map.toList r.tripSlots
        ]

-- Publishing ----------------------------------------------------------------------------------------------------------

-- | Plan the city's routes from the interest forms and give them as the city's GTFS feed (corp_<city>), to load into the
-- GIMS editor: a new feed from the zip the first time, a reload of the feed after that. Also saves the routes' seat fares.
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
  -- the base feed: who was planned on which trip is kept, for when ops have edited it and it is read back from GIMS
  when (isNothing mbServiceDate && mbSubscribedOnly /= Just True) $ Redis.setExp (baseDraftKey merchantOperatingCity.id) published savedBaseTtl
  forM_ published $ \(r, _) -> do
    let times = map (.minutesFromStart) r.stops
    unless (length r.stops >= 2) $ throwError $ InvalidRequest (r.routeCode <> " needs at least 2 stops")
    unless (take 1 times == [0] && and (zipWith (<) times (drop 1 times))) $ throwError $ InvalidRequest (r.routeCode <> ": the stop times must increase")
    unless (r.fareAmount > 0) $ throwError $ InvalidRequest (r.routeCode <> " needs a fare")
  tier <- QFRFSVehicleServiceTier.findAllByMerchantOperatingCityIdAndIntegratedBPPConfigId merchantOperatingCity.id config.id >>= fromMaybeM (InvalidRequest "The corporate shuttle feed has no vehicle service tier") . listToMaybe
  now <- getCurrentTime
  forM_ published $ \(r, _) -> writeFares config merchantOperatingCity tier now r
  -- the city's plan (not one date's): riders ops approved at their own location get the stop it planned for them
  when (isNothing mbServiceDate) $ assignNewStops merchantOperatingCity published
  let city = T.drop 5 config.feedKey
      folder = city <> ".corp_shuttle.gtfs"
      files = gtfsFiles config (utctDay now) published
      archive = foldr (\(name, body) -> Zip.addEntryToArchive (Zip.toEntry (T.unpack (folder <> "/" <> name)) 315532800 (BL.fromStrict (TE.encodeUtf8 body)))) Zip.emptyArchive files
  pure ShuttleInterestAPI.ShuttleRoutesPublishResp {ShuttleInterestAPI.fileName = folder <> ".zip", ShuttleInterestAPI.gtfsZipBase64 = TE.decodeUtf8 (B64.encode (BL.toStrict (Zip.fromArchive archive)))}

-- | Riders ops approved at their own location get the home-side stop the published plan gave them (it stays approved:
-- ops approved the location; the planner only names its stop).
assignNewStops :: DMOC.MerchantOperatingCity -> Plan -> Environment.Flow ()
assignNewStops merchantOperatingCity published = do
  interests <- QShuttleInterest.findAllByMerchantOperatingCityId Nothing Nothing merchantOperatingCity.id
  now <- getCurrentTime
  let stopOf rider = listToMaybe [st | (r, _) <- published, st <- r.stops, not st.isOffice, rider `elem` st.stopRiders]
      ownLocation i = i.stopRequestType == Just DShuttleInterest.CUSTOM_LOCATION && i.stopStatus == Just DShuttleInterest.APPROVED
  forM_ (filter ownLocation interests) $ \i ->
    forM_ (stopOf i.personId.getId) $ \st ->
      when (Just st.stopCode /= i.stopCode) $
        QShuttleInterest.updateByPrimaryKey
          i
            { DShuttleInterest.stopCode = Just st.stopCode,
              DShuttleInterest.stopName = Just st.name,
              DShuttleInterest.stopLat = Just st.lat,
              DShuttleInterest.stopLon = Just st.lon,
              DShuttleInterest.updatedAt = now
            }

-- | The company's stops as GIMS serves them: every stop on its routes (CORP-<ORG>-...) in the city's corporate feed. The
-- one nearest the company's office is the office stop; the rest are home-side stops. Empty until ops load a feed.
companyGimsStops :: DMOC.MerchantOperatingCity -> DPassOrganization.PassOrganization -> Environment.Flow (Maybe NandiTypes.RouteStopMappingInMemoryServer, [NandiTypes.RouteStopMappingInMemoryServer])
companyGimsStops merchantOperatingCity company = splitOfficeStop company <$> companyGimsMappings merchantOperatingCity company

-- | Every stop of every company route in GIMS, one per route it is on (a stop on two routes comes twice).
companyGimsMappings :: DMOC.MerchantOperatingCity -> DPassOrganization.PassOrganization -> Environment.Flow [NandiTypes.RouteStopMappingInMemoryServer]
companyGimsMappings merchantOperatingCity company =
  findCorpConfig merchantOperatingCity >>= \case
    Nothing -> pure []
    Just config -> do
      baseUrl <- MM.getOTPRestServiceReq config.merchantId config.merchantOperatingCityId
      let prefix = "CORP-" <> orgCode company.name <> "-"
          codeOf (r :: NandiTypes.RouteInfoNandi) = T.takeWhileEnd (/= ':') r.id
      routes <- filter (prefix `T.isPrefixOf`) . map codeOf <$> NandiFlow.getRoutesByGtfsId baseUrl config.feedKey
      concat <$> mapM (\code -> NandiFlow.getRouteStopMappingInMemoryServer baseUrl config.feedKey (Just code) Nothing Nothing) routes

-- | The company's stops, once each: the office stop (the one nearest its office) and the home-side stops.
splitOfficeStop :: DPassOrganization.PassOrganization -> [NandiTypes.RouteStopMappingInMemoryServer] -> (Maybe NandiTypes.RouteStopMappingInMemoryServer, [NandiTypes.RouteStopMappingInMemoryServer])
splitOfficeStop company mappings =
  let stops = Map.elems (Map.fromList [(m.stopCode, m) | (m :: NandiTypes.RouteStopMappingInMemoryServer) <- mappings])
      office = case (company.officeLat, company.officeLon) of
        (Just lat, Just lon) -> listToMaybe (sortOn (RP.metersBetween (Maps.LatLong lat lon) . (.stopPoint)) stops)
        _ -> Nothing
   in (office, filter (\m -> Just m.stopCode /= ((.stopCode) <$> office)) stops)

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

-- | The feed's files: feed_info, agency, stops, routes, trips, stop_times, calendar, calendar_dates and shapes. A trip runs
-- on the days its timetable rows give, a year from today; one GTFS service per distinct set of days and direction (AM: to
-- the office, PM: home).
gtfsFiles :: DIBC.IntegratedBPPConfig -> Day -> [(PlannedRoute, [DPlanTrip.PlanTrip])] -> [(Text, Text)]
gtfsFiles config today published =
  [ ("feed_info.txt", csv ["feed_publisher_name", "feed_publisher_url", "feed_lang", "feed_start_date", "feed_end_date", "feed_version", "feed_id"] [["Namma Yatri", "https://nammayatri.in", "en", start, end, start, config.feedKey]]),
    ("agency.txt", csv ["agency_id", "agency_name", "agency_url", "agency_timezone", "agency_lang"] [[config.feedKey, "Namma Yatri Corporate Shuttle", "https://nammayatri.in", "Asia/Kolkata", "en"]]),
    ("stops.txt", csv ["stop_id", "stop_code", "stop_name", "stop_lat", "stop_lon", "location_type"] [[s.stopCode, s.stopCode, s.name, show s.lat, show s.lon, "0"] | s <- stops]),
    ("routes.txt", csv ["route_id", "agency_id", "route_short_name", "route_long_name", "route_type"] [[r.routeCode, config.feedKey, T.replace "-" " " (T.drop 5 r.routeCode), r.name, "3"] | (r, _) <- published]),
    ("trips.txt", csv ["route_id", "service_id", "trip_id", "direction_id", "trip_headsign", "shape_id"] [[r.routeCode, serviceOf days dir, tid, "0", maybe "" (.name) (lastMay r.stops), r.routeCode] | (r, tid, _, days, dir) <- trips]),
    ("stop_times.txt", csv ["trip_id", "arrival_time", "departure_time", "stop_id", "stop_sequence", "timepoint"] [[tid, gtfsTime (dep + s.minutesFromStart), gtfsTime (dep + s.minutesFromStart), s.stopCode, show (i :: Int), "1"] | (r, tid, dep, _, _) <- trips, (i, s) <- zip [1 ..] r.stops]),
    ("calendar.txt", csv (["service_id"] <> weekDays <> ["start_date", "end_date"]) [[serviceOf days dir] <> [if d `elem` days then "1" else "0" | d <- weekDays] <> [start, end] | (days, dir) <- services]),
    ("calendar_dates.txt", csv ["service_id", "date", "exception_type"] []),
    ("shapes.txt", csv ["shape_id", "shape_pt_lat", "shape_pt_lon", "shape_pt_sequence"] [[r.routeCode, show lat, show lon, show (i :: Int)] | (r, _) <- published, (i, [lat, lon]) <- zip [1 ..] r.shape])
  ]
  where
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
getShuttleInterestAnalysis :: Id.ShortId DMerchant.Merchant -> Context.City -> Maybe Bool -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow ShuttleInterestAPI.ShuttleAnalysisResp
getShuttleInterestAnalysis merchantShortId opCity mbRecompute serviceDate session = do
  merchantOperatingCity <- findCity merchantShortId opCity
  config <- requireCorpConfig merchantOperatingCity
  cfg <- replanConfigOf merchantOperatingCity config
  let cityId = merchantOperatingCity.id
      dir = sessionDirection session
      day = T.toLower (show (dayOfWeek serviceDate))
      recompute = fromMaybe False mbRecompute
  companies <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum cityId DPassType.RegularPass
  interests <- filter (ridesOn serviceDate session) . concat <$> forM (filter (\c -> not (null c.emailDomains)) companies) (allInterests merchantOperatingCity)
  cancelled <- Set.fromList . map (.personId) . filter ((== DShuttleTrip.CANCELLED) . (.status)) <$> Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId serviceDate session
  shuttleCfg <- SShuttleConfig.getShuttleConfig cityId
  let planner = PC.plannerConfigOf shuttleCfg
  subscribed <- enrolledOn shuttleCfg serviceDate interests
  names <- getEmployeeNames (map fst subscribed)
  finalised <- isFinalised cityId serviceDate session
  chosenPlan <- Redis.safeGet (chosenPlanKey cityId serviceDate session)
  stored <- Redis.safeGet (sessionPlansKey cityId serviceDate session)
  savedBase <- loadBase config merchantOperatingCity
  -- FR and DR are shown only once the base is read from GIMS (they are planned from it)
  plans <- case (savedBase, stored) of
    (Nothing, _) -> pure Nothing
    (_, Just kept) -> pure (Just kept)
    (_, Nothing) | recompute -> Just <$> sessionPlans cfg config merchantOperatingCity serviceDate session
    _ -> pure Nothing
  base <- case plans of
    Just ps -> pure ps.basePlan
    Nothing -> sessionBaseOf day dir <$> maybe (planCity config merchantOperatingCity False) (pure . (.savedPlan)) savedBase
  let fixedP = maybe [] (.fixedPlan) plans
      dynamicP = maybe [] (.dynamicPlan) plans
      homeOf :: DShuttleInterest.ShuttleInterest -> Maps.LatLong
      homeOf i = Maps.LatLong i.pickupLat i.pickupLon
      officeOf :: DShuttleInterest.ShuttleInterest -> Maps.LatLong
      officeOf i =
        fromMaybe (Maps.LatLong i.dropLat i.dropLon) $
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
  let driveOf = Map.fromList [((key a, key b), v) | ((a, b), v) <- answered]
      direct h o = Map.lookup (case session of DShuttleTrip.MORNING -> (key h, key o); DShuttleTrip.EVENING -> (key o, key h)) driveOf
      companyNames = Map.fromList [(c.id, c.name) | c <- companies]
      legOf :: Plan -> Maps.LatLong -> Text -> Maybe ShuttleInterestAPI.ShuttleAnalysisLeg
      legOf p homeAt rider =
        listToMaybe
          [ analysisLeg session r tid st homeAt
            | (r, _) <- p,
              ((tid, d), ids) <- Map.toList r.tripRiders,
              d == day,
              (snd <$> Map.lookup tid r.tripSlots) == Just dir,
              rider `elem` ids,
              st <- take 1 [s | s <- r.stops, not s.isOffice, rider `elem` s.stopRiders]
          ]
      -- the leg with its buffer (ride minus the car's drive) and its pickup's shift from the base plan's
      withExtras :: Maybe Int -> Maybe ShuttleInterestAPI.ShuttleAnalysisLeg -> ShuttleInterestAPI.ShuttleAnalysisLeg -> ShuttleInterestAPI.ShuttleAnalysisLeg
      withExtras drvMin baseLeg leg =
        leg{ShuttleInterestAPI.bufferMinutes = (-) <$> leg.rideMinutes <*> drvMin,
            ShuttleInterestAPI.pickupShiftMinutes = (-) <$> (parseHHMM =<< leg.pickupTime) <*> (parseHHMM =<< (baseLeg >>= (.pickupTime)))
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
      legsIn :: Text -> [ShuttleInterestAPI.ShuttleAnalysisLeg]
      legsIn = \case
        "FR" -> [l | (_, _, _, _, Just l, _) <- riderRows]
        "DR" -> [l | (_, _, _, _, _, Just l) <- riderRows]
        _ -> [l | (i, _, _, Just l, _, _) <- riderRows, Set.notMember i.personId cancelled]
      sources = maybe Map.empty (.dynamicSources) plans
      views =
        planView planner cfg "BASE" base base Map.empty (legsIn "BASE") :
        [planView planner cfg "FR" base fixedP Map.empty (legsIn "FR") | isJust plans]
          <> [planView planner cfg "DR" base dynamicP sources (legsIn "DR") | isJust plans]
      selected = selectedPlanOf cfg
      current = fromMaybe selected (chosenPlan >>= parsePlan)
  pure
    ShuttleInterestAPI.ShuttleAnalysisResp
      { ShuttleInterestAPI.serviceDate = serviceDate,
        ShuttleInterestAPI.session = session,
        ShuttleInterestAPI.finalised = finalised,
        ShuttleInterestAPI.recomputed = isJust plans,
        ShuttleInterestAPI.baselineRoutes = [mkPublishedRoute r ts | (r, ts) <- base],
        ShuttleInterestAPI.recomputedRoutes = [mkPublishedRoute r ts | (r, ts) <- maybe [] (planOf current) plans],
        ShuttleInterestAPI.plans = views,
        ShuttleInterestAPI.selectedPlan = planText selected,
        ShuttleInterestAPI.chosenPlan = chosenPlan,
        ShuttleInterestAPI.bufferMaxMinutes = bufferMaxOf cfg,
        ShuttleInterestAPI.bufferWarnMinutes = bufferWarnOf cfg,
        ShuttleInterestAPI.maxPickupShiftMinutes = maxPickupShiftOf cfg,
        ShuttleInterestAPI.dynamicFallback = maybe [] (.dynamicFallback) plans,
        ShuttleInterestAPI.baseSource = if isJust savedBase then "GIMS" else "PLAN",
        ShuttleInterestAPI.baseReadAt = (.savedAt) <$> savedBase,
        ShuttleInterestAPI.baseNotInGims = maybe [] (.savedNotInGims) savedBase,
        ShuttleInterestAPI.riders =
          [ ShuttleInterestAPI.ShuttleAnalysisRider
              { ShuttleInterestAPI.personId = i.personId,
                ShuttleInterestAPI.employeeName = Map.lookup i.personId names,
                ShuttleInterestAPI.companyName = Map.lookup i.passOrganizationId companyNames,
                ShuttleInterestAPI.attendance = if Set.member i.personId cancelled then "CANCELLED" else "COMING",
                ShuttleInterestAPI.homeAddress = i.pickupAddress,
                ShuttleInterestAPI.homeLat = i.pickupLat,
                ShuttleInterestAPI.homeLon = i.pickupLon,
                ShuttleInterestAPI.directMinutes = drvMin,
                ShuttleInterestAPI.directMeters = (\(_, meters) -> round meters) <$> direct (homeOf i) (officeOf i),
                ShuttleInterestAPI.baseline = bLeg,
                ShuttleInterestAPI.recomputed = if current == FR then fLeg else dLeg,
                ShuttleInterestAPI.fixed = fLeg,
                ShuttleInterestAPI.dynamic = dLeg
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

-- | One plan for the control centre: its routes (map), one row per trip with what changed against the base routes
-- (route table), and its metrics. legs: the riders' legs on this plan (with their buffers and shifts).
planView :: PC.PlannerConfig -> SessionReplanConfig -> Text -> Plan -> Plan -> Map.Map Text [Text] -> [ShuttleInterestAPI.ShuttleAnalysisLeg] -> ShuttleInterestAPI.ShuttlePlanView
planView planner cfg planName base plan sources legs =
  ShuttleInterestAPI.ShuttlePlanView
    { ShuttleInterestAPI.plan = planName,
      ShuttleInterestAPI.routes = [mkPublishedRoute r ts | (r, ts) <- plan],
      ShuttleInterestAPI.routeInfo = rows <> notRun,
      ShuttleInterestAPI.metrics = metrics
    }
  where
    -- a trip of two or three riders goes by auto, a fuller one by shuttle
    seatsFor n = if n <= planner.autoSeats then planner.autoSeats else dynamicSeatsOf cfg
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
      [ ShuttleInterestAPI.ShuttlePlanRouteInfo
          { ShuttleInterestAPI.routeCode = r.routeCode,
            ShuttleInterestAPI.change = changeOf r,
            ShuttleInterestAPI.fromBaseRoutes = fromOf r,
            ShuttleInterestAPI.slot = Just slot,
            ShuttleInterestAPI.direction = Just direction,
            ShuttleInterestAPI.tripId = Just tid,
            ShuttleInterestAPI.riders = onTrip,
            ShuttleInterestAPI.seats = seatsFor onTrip,
            ShuttleInterestAPI.distanceMeters = r.distanceMeters,
            ShuttleInterestAPI.driveMinutes = maybe 0 (.minutesFromStart) (lastMay r.stops),
            ShuttleInterestAPI.firstPickup = (\st -> hhmm (dep + st.minutesFromStart)) <$> find (not . (.isOffice)) r.stops,
            ShuttleInterestAPI.officeTime = (\st -> hhmm (dep + st.minutesFromStart)) <$> find (.isOffice) (if direction == "TO_OFFICE" then reverse r.stops else r.stops),
            ShuttleInterestAPI.skippedStops = [st.name | c <- fromOf r, Just b <- [Map.lookup c baseByCode], st <- b.stops, not st.isOffice, st.stopCode `notElem` stopCodes r, length (fromOf r) == 1],
            ShuttleInterestAPI.avgBufferMinutes = average (bufferOf r.routeCode tid),
            ShuttleInterestAPI.maxBufferMinutes = maxOf (bufferOf r.routeCode tid),
            ShuttleInterestAPI.driverName = Nothing,
            ShuttleInterestAPI.vehicleNo = Nothing,
            ShuttleInterestAPI.runStatus = Nothing
          }
        | (r, _) <- plan,
          (tid, (slot, direction)) <- Map.toList r.tripSlots,
          let dep = tripDeparture r tid
              onTrip = length (nubOrd (concat [ids | ((t, _), ids) <- Map.toList r.tripRiders, t == tid]))
      ]
    planCodes = Set.fromList [r.routeCode | (r, _) <- plan]
    taken = Set.fromList (concat [fromOf r | (r, _) <- plan])
    notRun =
      [ ShuttleInterestAPI.ShuttlePlanRouteInfo
          { ShuttleInterestAPI.routeCode = b.routeCode,
            ShuttleInterestAPI.change = "NOT_RUN",
            ShuttleInterestAPI.fromBaseRoutes = [b.routeCode],
            ShuttleInterestAPI.slot = fst <$> listToMaybe (Map.elems b.tripSlots),
            ShuttleInterestAPI.direction = snd <$> listToMaybe (Map.elems b.tripSlots),
            ShuttleInterestAPI.tripId = Nothing,
            ShuttleInterestAPI.riders = 0,
            ShuttleInterestAPI.seats = 0,
            ShuttleInterestAPI.distanceMeters = 0,
            ShuttleInterestAPI.driveMinutes = 0,
            ShuttleInterestAPI.firstPickup = Nothing,
            ShuttleInterestAPI.officeTime = Nothing,
            ShuttleInterestAPI.skippedStops = [st.name | st <- b.stops, not st.isOffice],
            ShuttleInterestAPI.avgBufferMinutes = Nothing,
            ShuttleInterestAPI.maxBufferMinutes = Nothing,
            ShuttleInterestAPI.driverName = Nothing,
            ShuttleInterestAPI.vehicleNo = Nothing,
            ShuttleInterestAPI.runStatus = Nothing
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
      ShuttleInterestAPI.ShuttlePlanMetrics
        { ShuttleInterestAPI.vans = vans,
          ShuttleInterestAPI.totalKm = fromIntegral (round (km * 10) :: Int) / 10,
          ShuttleInterestAPI.totalDriveMinutes = sum (map (.driveMinutes) rows),
          ShuttleInterestAPI.ridersCarried = carried,
          ShuttleInterestAPI.seatUtilisationPct = if vans == 0 then 0 else (carried * 100) `div` max 1 (sum (map (.seats) rows)),
          ShuttleInterestAPI.kmPerRider = if carried == 0 then Nothing else Just (fromIntegral (round (km / fromIntegral carried * 10) :: Int) / 10),
          ShuttleInterestAPI.avgBufferMinutes = average buffers,
          ShuttleInterestAPI.p90BufferMinutes = listToMaybe (drop ((length buffers * 9) `div` 10) buffers) <|> lastMay buffers,
          ShuttleInterestAPI.maxBufferMinutes = lastMay buffers,
          ShuttleInterestAPI.ridersOverBuffer = length (filter (> bufferMaxOf cfg) buffers),
          ShuttleInterestAPI.ridersNearBuffer = length (filter (\b -> b > bufferWarnOf cfg && b <= bufferMaxOf cfg) buffers),
          ShuttleInterestAPI.avgPickupShiftMinutes = average shifts,
          ShuttleInterestAPI.ridersShiftedOverLimit = length (filter (> maxPickupShiftOf cfg) shifts),
          ShuttleInterestAPI.stopsSkipped = Set.size (Set.difference baseStops servedStops),
          ShuttleInterestAPI.routesNotRun = length notRun,
          ShuttleInterestAPI.routesChanged = length (filter (\x -> x.change /= "UNCHANGED") rows)
        }
    average xs = if null xs then Nothing else Just (round (fromIntegral (sum xs) / fromIntegral (length xs) :: Double))
    maxOf xs = if null xs then Nothing else Just (maximum xs)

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
          ShuttleInterestAPI.totalMinutes = (+ walkMin) <$> ride,
          ShuttleInterestAPI.pickupTime = Just (minutesToHHMM ((tripDeparture r tid + st.minutesFromStart) `mod` 1440)),
          ShuttleInterestAPI.pickupShiftMinutes = Nothing,
          ShuttleInterestAPI.bufferMinutes = Nothing
        }

-- | The control centre's analysis: cancel a rider's trip (or take it back) as they would in the app, while the window is open.
postShuttleInterestAnalysisCancel :: Id.ShortId DMerchant.Merchant -> Context.City -> Id.Id DPerson.Person -> Day -> DShuttleTrip.ShuttleSession -> Bool -> Environment.Flow APISuccess
postShuttleInterestAnalysisCancel merchantShortId opCity personId serviceDate session cancel = do
  merchantOperatingCity <- findCity merchantShortId opCity
  person <- QPerson.findById personId >>= fromMaybeM (InvalidRequest ("Person not found: " <> personId.getId))
  unless (person.merchantOperatingCityId == merchantOperatingCity.id) $ throwError (InvalidRequest "The person is not in this city")
  cancelTrip person serviceDate session cancel
  pure Success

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

sessionPlans :: SessionReplanConfig -> DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow SessionPlans
sessionPlans cfg config merchantOperatingCity date session = do
  planned <- basePlanned config merchantOperatingCity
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
  fixed0 <- comingPlanWith False config merchantOperatingCity isComing full
  let fixedRoutes = [p | p@(r, _) <- fixed0, length (ridersOnRoute r) >= minRidersToRunOf cfg]
  (dynamicRoutes, sources, fallback) <- dynamicRoutePlan cfg config merchantOperatingCity day dir full isComing fixedRoutes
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
    grpFare :: HighPrecMoney,
    grpShuttles :: [([Int], [Text])],
    grpLeft :: [Text]
  }

dynamicRoutePlan ::
  SessionReplanConfig ->
  DIBC.IntegratedBPPConfig ->
  DMOC.MerchantOperatingCity ->
  Text ->
  Text ->
  Plan ->
  (PlannedRoute -> (Text, Text) -> Text -> Bool) ->
  Plan ->
  Environment.Flow (Plan, Map.Map Text [Text], [Text])
dynamicRoutePlan cfg config merchantOperatingCity day dir full isComing fixedRoutes = do
  now <- getCurrentTime
  planner <- getPlannerConfig merchantOperatingCity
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
              grpFare = maybe 40 (\(r, _, _) -> r.fareAmount) (listToMaybe xs),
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
        pure grp {grpShuttles = shs <> shs2, grpLeft = left2}
  -- a rider DR could not seat at all keeps their fixed route
  let fallback = nubOrd (concatMap (.grpLeft) solved)
      fallbackSet = Set.fromList fallback
  fallbackRoutes <-
    if null fallback
      then pure []
      else comingPlanWith False config merchantOperatingCity (\route key r -> isComing route key r && Set.member r fallbackSet) full
  let codesOf org = nubOrd [r.routeCode | (r, _) <- fixedRoutes, r.passOrganizationId == org]
      -- the fullest shuttles choose first: the base route most of their riders came from, else another of the company's
      -- base routes this session, else a new code (no vehicle is bound to it yet)
      shuttles = sortOn (\(_, (_, ids)) -> negate (length ids)) [(g, sh) | g <- solved, sh <- g.grpShuttles]
      assign (used, acc) (g, (ps, ids)) =
        let votes = map fst (sortOn (\(c, n) -> (negate n, c)) (Map.toList (Map.fromListWith (+) [(c, 1 :: Int) | i <- ids, Just c <- [Map.lookup i g.grpFrom]])))
            c0 = fromMaybe "CORP-DR" (listToMaybe votes)
            fresh = fromMaybe c0 (find (`Set.notMember` used) [c0 <> "-DR" <> show n | n <- [1 :: Int .. 99]])
            code = fromMaybe fresh (find (`Set.notMember` used) (votes <> codesOf g.grpOrg))
         in (Set.insert code used, acc <> [(code, g, ps, ids, votes)])
      (_, assigned) = foldl assign (Set.fromList (map ((.routeCode) . fst) fallbackRoutes), []) shuttles
  built <- fmap catMaybes . forM assigned $ \(code, g, ps, ids, votes) -> case g.grpOffice of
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
                fareAmount = g.grpFare,
                stops = sts,
                shape,
                distanceMeters = meters,
                tripSlots = Map.singleton tid (g.grpSlot, dir),
                tripRiders = Map.singleton (tid, day) ids
              }
      pure (Just ((route, [mkTripRow config merchantOperatingCity now code tid day dep (length ids)]), (code, votes)))
  pure
    ( map fst built <> fallbackRoutes,
      Map.fromList (map snd built <> [(r.routeCode, [r.routeCode]) | (r, _) <- fallbackRoutes]),
      fallback
    )

-- | Ops confirm a closed session on FR or DR from the control centre (confirmSession). It cannot be changed afterwards.
postShuttleInterestSessionSelect :: Id.ShortId DMerchant.Merchant -> Context.City -> Day -> DShuttleTrip.ShuttleSession -> Text -> Environment.Flow APISuccess
postShuttleInterestSessionSelect merchantShortId opCity serviceDate session planName = do
  merchantOperatingCity <- findCity merchantShortId opCity
  choice <- parsePlan planName & fromMaybeM (InvalidRequest "plan must be FR or DR")
  confirmedNow <- confirmSession merchantOperatingCity serviceDate session choice "by ops"
  unless confirmedNow $ do
    chosen <- Redis.safeGet (chosenPlanKey merchantOperatingCity.id serviceDate session)
    throwError (InvalidRequest ("This session is already confirmed" <> maybe "" (" on " <>) chosen <> ": it cannot be changed"))
  pure Success

-- | Test mode only: the session as if its window never opened (cancellations, plans, choice and cutoff forgotten), so
-- the control centre can run the same date and session again.
postShuttleInterestSessionReset :: Id.ShortId DMerchant.Merchant -> Context.City -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow APISuccess
postShuttleInterestSessionReset merchantShortId opCity serviceDate session = do
  merchantOperatingCity <- findCity merchantShortId opCity
  config <- requireCorpConfig merchantOperatingCity
  unless (testModeOf (sessionReplanConfigOf config)) $ throwError (InvalidRequest "Resetting a session needs sessionReplan.testMode on the corp feed's config")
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
    forM_ [sessionKey, sessionPlansKey, chosenPlanKey, droppedStopsKey, cutoffKey, confirmByKey, runsSentKey] $ \k -> void (Redis.del (k cityId serviceDate session))
    void (Redis.del (testWindowKey cityId))
    scheduleRows config merchantOperatingCity serviceDate session
    logEvent merchantOperatingCity serviceDate session "RESET" Nothing ("Test reset: " <> show (length trips) <> " riders back on their base route, the session's plans forgotten") Nothing
  pure Success

-- History ---------------------------------------------------------------------------------------------------------------

-- | One thing that happened to a date and session (shuttle_session_event).
logEvent :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Text -> Maybe Text -> Text -> Maybe Text -> Environment.Flow ()
logEvent merchantOperatingCity date session event plan summary _details =
  logInfo ("Corporate shuttle " <> merchantOperatingCity.id.getId <> " " <> show date <> " " <> show session <> " " <> event <> maybe "" (" " <>) plan <> ": " <> summary)

finalisedSummary :: SessionPlans -> Text
finalisedSummary plans =
  "Window closed: base " <> show (length plans.basePlan) <> " routes, FR " <> show (length plans.fixedPlan) <> ", DR " <> show (length plans.dynamicPlan)
    <> "; waiting for ops to confirm one"
    <> (if null plans.dynamicFallback then "" else "; " <> show (length plans.dynamicFallback) <> " riders kept on FR by DR")

-- | The plans as the history keeps them (JSON): per plan its routes (stops, riders, km, trips) and, for DR, the base
-- routes each came from.
plansDetails :: SessionPlans -> Text
plansDetails plans =
  TE.decodeUtf8 . BL.toStrict . A.encode $
    A.object
      [ "plans"
          A..= [ A.object ["plan" A..= (name :: Text), "routes" A..= map routeOf plan]
                 | (name, plan) <- [("BASE", plans.basePlan), ("FR", plans.fixedPlan), ("DR", plans.dynamicPlan)]
               ],
        "dynamicSources" A..= plans.dynamicSources,
        "dynamicFallback" A..= plans.dynamicFallback
      ]
  where
    routeOf (r, _) =
      A.object
        [ "routeCode" A..= r.routeCode,
          "stops" A..= [st.name | st <- r.stops],
          "riders" A..= length (ridersOnRoute r),
          "distanceMeters" A..= r.distanceMeters,
          "trips" A..= Map.toList r.tripSlots
        ]

-- | Ops say the base is live in GIMS: it is read back and saved (BASE, the only thing loaded into GIMS).
postShuttleInterestSessionInGims :: Id.ShortId DMerchant.Merchant -> Context.City -> Day -> DShuttleTrip.ShuttleSession -> Text -> Environment.Flow APISuccess
postShuttleInterestSessionInGims merchantShortId opCity serviceDate session what = do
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
tripsFromGims :: DIBC.IntegratedBPPConfig -> [(Text, (Text, Bool))] -> Environment.Flow (Either Text ([TS.ShuttleTripStops], [Text]))
tripsFromGims config wanted = do
  baseUrl <- MM.getOTPRestServiceReq config.merchantId config.merchantOperatingCityId
  let fetch k@(tid, _) = (k,) <$> withTryCatch "corporateShuttle:gimsTrip" (FeedTrip.getFeedTrip baseUrl config.feedKey tid)
      toTrip ((tid, (company, toOffice)), found) =
        let officeCode = (.stopCode) <$> (if toOffice then lastMay found.stops else listToMaybe found.stops)
            calls =
              [ TS.TripStop {code = st.stopCode, name = st.stopName, lat = st.lat, lon = st.lon, minutes = secs `div` 60, office = Just st.stopCode == officeCode}
                | (i, st, call) <- zip3 [0 :: Int ..] found.stops found.schedule,
                  -- the first stop is left, every other one reached
                  Just secs <- [if i == 0 then call.departureTime <|> call.arrivalTime else call.arrivalTime <|> call.departureTime]
              ]
            trip = TS.ShuttleTripStops {tripId = tid, routeCode = fromMaybe found.routeId (lastMay (T.splitOn ":" found.routeId)), company, toOffice, slot = 0, calls}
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
-- each route's road line (a maps call to make) with the stops it goes through.
data BaseCopy = BaseCopy {copyTrips :: [TS.ShuttleTripStops], copyRiders :: [(Bool, TS.RiderPlace)], copyLines :: Map.Map Text RoadLine, copyAt :: UTCTime, copyNotInGims :: [Text]}
  deriving (Generic, ToJSON, FromJSON)

data RoadLine = RoadLine {lineStops :: [(Text, Int, Int)], lineShape :: [[Double]], lineMeters :: Int}
  deriving (Generic, ToJSON, FromJSON)

-- | The draft is the plan the last base feed was made from.
baseCopyKey, baseDraftKey :: Id.Id DMOC.MerchantOperatingCity -> Text
baseCopyKey cityId = "CorporateShuttle:BaseCopy:" <> plannerVersion <> ":" <> cityId.getId
baseDraftKey cityId = "CorporateShuttle:BaseDraft:" <> plannerVersion <> ":" <> cityId.getId

savedBaseTtl :: Redis.ExpirationTime
savedBaseTtl = 30 * 24 * 3600

-- | One change of the base at a time: a copy read again for a session never replaces one ops saved meanwhile. Taken inside a
-- session's lock, never the other way round.
withBaseLock :: DMOC.MerchantOperatingCity -> Environment.Flow a -> Environment.Flow a
withBaseLock merchantOperatingCity = Redis.withWaitAndLockRedis ("CorporateShuttle:SaveBase:Lock:" <> merchantOperatingCity.id.getId) 300 100000

-- | The routes every session is computed from: the base, or (until it is first saved from GIMS) the interest forms' plan.
basePlanned :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> Environment.Flow Plan
basePlanned config merchantOperatingCity = loadBase config merchantOperatingCity >>= maybe (planCity config merchantOperatingCity False) (pure . (.savedPlan))

-- | The base: as last read from GIMS, else read now. Nothing until it is first saved.
loadBase :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> Environment.Flow (Maybe SavedBase)
loadBase config merchantOperatingCity = do
  interests <- corporateInterests merchantOperatingCity
  kept <- savedCopy
  case (kept, baseRidersOf interests) of
    (Just copy, _) -> Just <$> putTogether config merchantOperatingCity interests copy
    (Nothing, []) -> pure Nothing
    (Nothing, riders) -> do
      copy <-
        withBaseLock merchantOperatingCity $
          savedCopy >>= \case
            Just copy -> pure copy
            Nothing -> do
              (read', unplaced) <- copyFromGims config merchantOperatingCity interests riders Nothing >>= either (throwError . InvalidRequest) pure
              -- kept with their place, so reading the base again for a session finds and names them
              let copy = read' {copyRiders = read'.copyRiders <> [r | r@(_, p) <- riders, p `elem` unplaced]}
              unless (null unplaced) $ do
                who <- describeUnplaced [] unplaced
                logError ("Corporate shuttle: the base in GIMS has no trip with a free seat for " <> who)
              Redis.setExp (baseCopyKey merchantOperatingCity.id) copy savedBaseTtl
              pure copy
      Just <$> putTogether config merchantOperatingCity interests copy
  where
    savedCopy :: Environment.Flow (Maybe BaseCopy)
    savedCopy = Redis.safeGet (baseCopyKey merchantOperatingCity.id)

-- | Before a session is computed: the base is read from GIMS again, so what ops changed there counts. When GIMS cannot be
-- read, or no longer has a stop someone rides from, the last copy stays (everyone has a place on it) and the answer says why.
refreshBase :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> Environment.Flow (Maybe Text)
refreshBase config merchantOperatingCity = withBaseLock merchantOperatingCity $ do
  interests <- corporateInterests merchantOperatingCity
  old :: Maybe BaseCopy <- Redis.safeGet (baseCopyKey merchantOperatingCity.id)
  let riders = maybe (baseRidersOf interests) (.copyRiders) old
  if null riders
    then pure Nothing
    else do
      fresh <- copyFromGims config merchantOperatingCity interests riders old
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

-- | Every interest form of the city's companies.
corporateInterests :: DMOC.MerchantOperatingCity -> Environment.Flow [DShuttleInterest.ShuttleInterest]
corporateInterests merchantOperatingCity = do
  companies <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id DPassType.RegularPass
  concat <$> forM (filter (\c -> not (null c.emailDomains)) companies) (allInterests merchantOperatingCity)

-- | Who is on the base, from the forms' rows: to the office or from it, their trip and stop.
baseRidersOf :: [DShuttleInterest.ShuttleInterest] -> [(Bool, TS.RiderPlace)]
baseRidersOf interests =
  [ (toOffice, TS.RiderPlace {rider = i.personId.getId, plannedTrip = tid, stop})
    | i <- interests,
      (toOffice, Just tid, Just stop) <- [(True, i.morningTripId, i.morningStopCode), (False, i.eveningTripId, i.eveningStopCode)]
  ]

-- | The riders' trips read from GIMS now, with every rider on them, and the riders no trip can take. old: the last copy, whose
-- trips keep their company and whose road lines are used again.
copyFromGims :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> [DShuttleInterest.ShuttleInterest] -> [(Bool, TS.RiderPlace)] -> Maybe BaseCopy -> Environment.Flow (Either Text (BaseCopy, [TS.RiderPlace]))
copyFromGims config merchantOperatingCity interests riders old = do
  let companyOf = Map.fromList [(i.personId.getId, i.passOrganizationId.getId) | i <- interests]
      -- a trip is its company's whoever rides it: someone who changed company is still on their old one's trip here
      tripCompany = Map.union (Map.fromList [(t.tripId, t.company) | t <- maybe [] (.copyTrips) old]) (Map.fromList [(p.plannedTrip, c) | (_, p) <- riders, Just c <- [Map.lookup p.rider companyOf]])
      -- who needs a place: the others (no form, or with another company now) are only kept, a list can miss a row written a
      -- moment ago
      (known, others) = partition (\(_, p) -> isJust (Map.lookup p.rider companyOf) && Map.lookup p.rider companyOf == Map.lookup p.plannedTrip tripCompany) riders
      wanted = Map.toList (Map.fromList [(p.plannedTrip, (company, toOffice)) | (toOffice, p) <- known, Just company <- [Map.lookup p.plannedTrip tripCompany]])
  tripsFromGims config wanted >>= \case
    Left err -> pure (Left err)
    Right ([], _) | not (null wanted) -> pure (Left ("GIMS serves none of the base trips of " <> config.feedKey))
    Right (trips, _) -> do
      let kinds = [(t.tripId, (t.company, t.toOffice, t.slot)) | t <- trips]
      (copy, unplaced) <- placeOnBase merchantOperatingCity kinds trips known (maybe Map.empty (.copyLines) old) (maybe [] (.copyNotInGims) old)
      pure (Right (copy {copyRiders = copy.copyRiders <> others}, unplaced))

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
  pure (BaseCopy {copyTrips = trips, copyRiders = placed, copyLines = Map.fromList roadLines, copyAt = now, copyNotInGims = notInGims}, morningLeft <> eveningLeft)

lineSpots :: [PlannedStop] -> [(Text, Int, Int)]
lineSpots sts = [(st.stopCode, round (st.lat * 1e5), round (st.lon * 1e5)) | st <- sts]

-- | A trip's stops as a planned route's, nobody on them.
callStops :: TS.ShuttleTripStops -> [PlannedStop]
callStops t = [PlannedStop {stopCode = c.code, name = c.name, lat = c.lat, lon = c.lon, minutesFromStart = c.minutes - startsAt, isOffice = c.office, stopRiders = []} | c <- t.calls]
  where
    startsAt = maybe 0 (.minutes) (listToMaybe t.calls)

-- | The base as a plan, with the riders' days and ways as their forms have them now. A rider who left the company is not on it.
putTogether :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> [DShuttleInterest.ShuttleInterest] -> BaseCopy -> Environment.Flow SavedBase
putTogether config merchantOperatingCity interests copy = do
  planner <- getPlannerConfig merchantOperatingCity
  now <- getCurrentTime
  let formOf = Map.fromList [(i.personId.getId, i) | i <- interests]
      rides way i = i.tripType == DShuttleInterest.ROUND_TRIP || i.tripType == (if way then DShuttleInterest.TO_OFFICE else DShuttleInterest.TO_HOME)
      ridersOn t = [(p, nubOrd (map (T.toLower . show) i.daysOfWeek)) | (way, p) <- copy.copyRiders, p.plannedTrip == t.tripId, isJust (TS.legAt p.stop t), Just i <- [Map.lookup p.rider formOf], i.passOrganizationId.getId == t.company, rides way i]
      build code ts t =
        let dirText = if t.toOffice then "TO_OFFICE" else "FROM_OFFICE"
            riding = [(x, ridersOn x) | x <- ts]
            sts = [st {stopRiders = if st.isOffice then [] else nubOrd [p.rider | (_, ps) <- riding, (p, _) <- ps, p.stop == st.stopCode]} | st <- callStops t]
            onTrips = Map.fromListWith (flip (<>)) [((x.tripId, d), [p.rider]) | (x, ps) <- riding, (p, days) <- ps, d <- days]
            departs = Map.fromList [(x.tripId, maybe 0 (.minutes) (listToMaybe x.calls)) | x <- ts]
            line = Map.lookup code copy.copyLines
            route =
              PlannedRoute
                { routeCode = code,
                  routeKind = dirText,
                  passOrganizationId = Id.Id t.company,
                  name = routeName sts,
                  fareAmount = planner.fare,
                  stops = sts,
                  shape = maybe [] (.lineShape) line,
                  distanceMeters = maybe 0 (.lineMeters) line,
                  tripSlots = Map.fromList [(x.tripId, (minutesToHHMM x.slot, dirText)) | x <- ts],
                  tripRiders = onTrips
                }
         in (route, [mkTripRow config merchantOperatingCity now code tid d (Map.findWithDefault 0 tid departs) (length ids) | ((tid, d), ids) <- Map.toList onTrips])
      routes = Map.toList (Map.fromListWith (flip (<>)) [(t.routeCode, [t]) | t <- copy.copyTrips])
  pure
    SavedBase
      { savedPlan = [built | (code, ts@(t : _)) <- routes, let built = build code ts t, not (Map.null (fst built).tripRiders)],
        savedTrips = copy.copyTrips,
        savedAt = copy.copyAt,
        savedNotInGims = copy.copyNotInGims
      }

-- | "Base is in GIMS": the base routes as GIMS serves them now become the base, and the riders of the plan the feed was made
-- from get their base route, trip and stop on their form's row: each on their planned trip while it still stops at their
-- stop, else on the trip ops moved their stop to. Riders whose stop is on no trip are left off and named in the history.
readBaseFromGims :: DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow ()
readBaseFromGims merchantOperatingCity serviceDate session = do
  config <- requireCorpConfig merchantOperatingCity
  cfg <- replanConfigOf merchantOperatingCity config
  let cityId = merchantOperatingCity.id
  draft <- Redis.safeGet (baseDraftKey cityId) >>= maybe (planCity config merchantOperatingCity False) pure
  let kinds = tripKinds draft
      ridersWay way = map (way == "TO_OFFICE",) (planPlaces (filter (\(r, _) -> way `elem` map snd (Map.elems r.tripSlots)) draft))
      draftLines = Map.fromList [(r.routeCode, RoadLine {lineStops = lineSpots r.stops, lineShape = r.shape, lineMeters = r.distanceMeters}) | (r, _) <- draft]
  (trips, missing) <- tripsFromGims config [(tid, (company, toOffice)) | (tid, (company, toOffice, _)) <- kinds] >>= either (throwError . InvalidRequest) pure
  when (null trips) $ throwError (InvalidRequest ("GIMS serves none of the base trips of " <> config.feedKey <> ": load the base feed into GIMS and commit it first"))
  (copy, unplaced) <- placeOnBase merchantOperatingCity kinds trips (ridersWay "TO_OFFICE" <> ridersWay "FROM_OFFICE") draftLines (nubOrd [r.routeCode | (r, _) <- draft, all (`elem` missing) (Map.keys r.tripSlots)])
  interests <- corporateInterests merchantOperatingCity
  withBaseLock merchantOperatingCity $ do
    saveBasePlaces interests copy
    Redis.setExp (baseCopyKey cityId) copy savedBaseTtl
  -- an open session has its riders on the new base at once. One closed but not confirmed is planned from it again; a
  -- confirmed one keeps its routes: the new base counts from the next session
  Redis.withWaitAndLockRedis (sessionLockKey cityId serviceDate session) 300 100000 $ do
    closed <- isFinalised cityId serviceDate session
    confirmed <- isJust <$> finalisedPlan cityId serviceDate session
    unless confirmed $ scheduleRows config merchantOperatingCity serviceDate session
    when (closed && not confirmed) $ do
      plans <- sessionPlans cfg config merchantOperatingCity serviceDate session
      Redis.setExp (sessionPlansKey cityId serviceDate session) plans sessionTtl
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

-- | Every form's row gets its employee's base route, trip and stop each way (none when they are not on the base). Only those
-- columns are written, and only when they change.
saveBasePlaces :: [DShuttleInterest.ShuttleInterest] -> BaseCopy -> Environment.Flow ()
saveBasePlaces interests copy = allInParallel save interests
  where
    routeOf = Map.fromList [(t.tripId, t.routeCode) | t <- copy.copyTrips]
    placeOf = Map.fromList [((way, p.rider), p) | (way, p) <- copy.copyRiders]
    place way i = case Map.lookup (way, i.personId.getId) placeOf of
      Just p -> (Map.lookup p.plannedTrip routeOf, Just p.plannedTrip, Just p.stop)
      Nothing -> (Nothing, Nothing, Nothing)
    save listed = do
      -- the row as it is now: a list can miss one written a moment ago
      i <- fromMaybe listed <$> QShuttleInterest.findByPrimaryKey listed.personId
      let morning@(mRoute, mTrip, mStop) = place True i
          evening@(eRoute, eTrip, eStop) = place False i
      unless ((i.morningRouteId, i.morningTripId, i.morningStopCode) == morning && (i.eveningRouteId, i.eveningTripId, i.eveningStopCode) == evening) $
        QShuttleInterest.updateBaseByPersonId mRoute mTrip mStop eRoute eTrip eStop i.personId

-- | The history of every date and session from one date to another (at most 62 days), newest first: what the trips
-- keeps of it, rider by rider (their status, the plan the session was confirmed on, their trip and whether its run has a
-- driver). Dates and sessions without a trip are left out.
getShuttleInterestHistory :: Id.ShortId DMerchant.Merchant -> Context.City -> Day -> Day -> Environment.Flow ShuttleInterestAPI.ShuttleHistoryResp
getShuttleInterestHistory merchantShortId opCity fromDay toDay = do
  merchantOperatingCity <- findCity merchantShortId opCity
  when (toDay < fromDay || diffDays toDay fromDay > 62) $ throwError (InvalidRequest "from must be before to, at most 62 days apart")
  let slots = [(d, s') | d <- reverse [fromDay .. toDay], s' <- [DShuttleTrip.EVENING, DShuttleTrip.MORNING]]
  rowsOf <- inParallel (\(d, s') -> ((d, s'),) <$> Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession merchantOperatingCity.id d s') slots
  let found = [(slot, rows) | (slot, rows) <- rowsOf, not (null rows)]
  persons <- QPerson.findAllByIds (nubOrd [t.personId | (_, rows) <- found, t <- rows])
  let names = Map.fromList [(person.id, name) | person <- persons, let name = T.unwords (catMaybes [person.firstName, person.lastName]), not (T.null name)]
  pure ShuttleInterestAPI.ShuttleHistoryResp {ShuttleInterestAPI.sessions = [historyOf names slot rows | (slot, rows) <- found]}
  where
    historyOf names (date, session) rows =
      let count st = length (filter ((== st) . (.status)) rows)
          confirmedRows = filter ((== DShuttleTrip.CONFIRMED) . (.status)) rows
       in ShuttleInterestAPI.ShuttleHistorySession
            { ShuttleInterestAPI.serviceDate = date,
              ShuttleInterestAPI.session = session,
              ShuttleInterestAPI.plan = listToMaybe (mapMaybe (.chosenPlan) confirmedRows),
              ShuttleInterestAPI.confirmed = length confirmedRows,
              ShuttleInterestAPI.cancelled = count DShuttleTrip.CANCELLED,
              ShuttleInterestAPI.scheduled = count DShuttleTrip.SCHEDULED,
              ShuttleInterestAPI.withDriver = length (filter (isJust . (.bppRideId)) confirmedRows),
              ShuttleInterestAPI.riders =
                [ ShuttleInterestAPI.ShuttleHistoryRider
                    { ShuttleInterestAPI.personId = t.personId.getId,
                      ShuttleInterestAPI.name = Map.lookup t.personId names,
                      ShuttleInterestAPI.status = show t.status,
                      ShuttleInterestAPI.plan = t.chosenPlan,
                      ShuttleInterestAPI.tripId = t.tripId,
                      ShuttleInterestAPI.stopName = t.stopName,
                      ShuttleInterestAPI.stopTime = t.stopTime,
                      ShuttleInterestAPI.officeTime = t.officeTime,
                      ShuttleInterestAPI.driverAssigned = isJust t.bppRideId
                    }
                  | t <- sortOn (\t -> (t.status, t.tripId, t.stopTime)) rows
                ]
            }

-- Test window ---------------------------------------------------------------------------------------------------------

-- | The control centre's test cancellation window: one date and session closing at its own time. One at a time: opening
-- another replaces it. The finalise job and the status poll close it (finaliseSession) once its cutoff passes.
type TestWindow = (Day, DShuttleTrip.ShuttleSession, UTCTime)

testWindowKey :: Id.Id DMOC.MerchantOperatingCity -> Text
testWindowKey cityId = "CorporateShuttle:TestWindow:" <> cityId.getId

currentTestWindow :: Id.Id DMOC.MerchantOperatingCity -> Environment.Flow (Maybe TestWindow)
currentTestWindow cityId = Redis.safeGet (testWindowKey cityId)

-- | Opens the session's cancellation window now, closing minutes from now (its countdown starts at once).
postShuttleInterestSessionWindow :: Id.ShortId DMerchant.Merchant -> Context.City -> Day -> DShuttleTrip.ShuttleSession -> Int -> Environment.Flow APISuccess
postShuttleInterestSessionWindow merchantShortId opCity serviceDate session minutes = do
  merchantOperatingCity <- findCity merchantShortId opCity
  config <- requireCorpConfig merchantOperatingCity
  unless (testModeOf (sessionReplanConfigOf config)) $ throwError (InvalidRequest "A test window needs sessionReplan.testMode on the corp feed's config")
  let cityId = merchantOperatingCity.id
  when (minutes < 1 || minutes > 24 * 60) $ throwError (InvalidRequest "minutes must be between 1 and 1440")
  done <- isFinalised cityId serviceDate session
  when done $ throwError (InvalidRequest "This session's window already closed: reset the session to open it again")
  now <- getCurrentTime
  let closesAt = addUTCTime (fromIntegral (minutes * 60)) now
  Redis.setExp (testWindowKey cityId) ((serviceDate, session, closesAt) :: TestWindow) sessionTtl
  saveCutoff cityId serviceDate session closesAt
  -- everyone riding it is on their base route while they can still cancel
  scheduleSession cityId serviceDate session
  logEvent merchantOperatingCity serviceDate session "WINDOW_OPENED" Nothing ("Cancellation window opened for " <> show minutes <> " min") Nothing
  pure Success

-- | Stop requests of the dashboard's city (optionally one status or company), newest first: what each rider asked for
-- and ops' review of it.
getShuttleInterestStopRequests :: Id.ShortId DMerchant.Merchant -> Context.City -> Maybe DShuttleInterest.ShuttleStopStatus -> Maybe (Id.Id DPassOrganization.PassOrganization) -> Environment.Flow ShuttleInterestAPI.ShuttleStopRequestListResp
getShuttleInterestStopRequests merchantShortId opCity mbStatus mbPassOrganizationId = do
  merchantOperatingCity <- findCity merchantShortId opCity
  companies <- filter (\c -> not (null c.emailDomains)) <$> QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id DPassType.RegularPass
  let mine = maybe companies (\cid -> filter ((== cid) . (.id)) companies) mbPassOrganizationId
  interests <- filter (\i -> isJust i.stopStatus && maybe True ((== i.stopStatus) . Just) mbStatus) . concat <$> forM mine (allInterests merchantOperatingCity)
  employeeNames <- getEmployeeNames interests
  let companyNames = Map.fromList [(company.id, company.name) | company <- companies]
  pure
    ShuttleInterestAPI.ShuttleStopRequestListResp
      { ShuttleInterestAPI.requests =
          [ ShuttleInterestAPI.ShuttleStopRequestItem
              { ShuttleInterestAPI.personId = i.personId,
                ShuttleInterestAPI.employeeName = Map.lookup i.personId employeeNames,
                ShuttleInterestAPI.passOrganizationId = i.passOrganizationId,
                ShuttleInterestAPI.companyName = Map.lookup i.passOrganizationId companyNames,
                ShuttleInterestAPI.requestType = requestTypeOf i,
                ShuttleInterestAPI.pickupLat = i.pickupLat,
                ShuttleInterestAPI.pickupLon = i.pickupLon,
                ShuttleInterestAPI.pickupAddress = i.pickupAddress,
                ShuttleInterestAPI.stopCode = i.stopCode,
                ShuttleInterestAPI.stopName = i.stopName,
                ShuttleInterestAPI.status = i.stopStatus,
                ShuttleInterestAPI.reviewNote = i.stopReviewNote,
                ShuttleInterestAPI.reviewedAt = i.stopReviewedAt,
                ShuttleInterestAPI.submittedAt = i.updatedAt
              }
            | i <- sortOn (Down . (.updatedAt)) interests
          ]
      }

-- | What a request asked for; a form saved before requests were typed: a GIMS stop when it has one.
requestTypeOf :: DShuttleInterest.ShuttleInterest -> Maybe DShuttleInterest.ShuttleStopRequestType
requestTypeOf i = i.stopRequestType <|> Just (if isJust i.stopCode then DShuttleInterest.GIMS_STOP else DShuttleInterest.CUSTOM_LOCATION)

-- | Ops approve or reject a rider's stop request; the rider is told either way. Approved: the planner plans them (at their
-- GIMS stop, or a stop it plans at their own location); rejected: not planned until they send a new request.
postShuttleInterestStopRequestsReview :: Id.ShortId DMerchant.Merchant -> Context.City -> ShuttleInterestAPI.ShuttleStopRequestReviewReq -> Environment.Flow APISuccess
postShuttleInterestStopRequestsReview merchantShortId opCity req = do
  merchantOperatingCity <- findCity merchantShortId opCity
  interest <- QShuttleInterest.findByPrimaryKey req.personId >>= fromMaybeM (InvalidRequest ("No shuttle interest form for " <> req.personId.getId))
  unless (interest.merchantOperatingCityId == merchantOperatingCity.id) $ throwError (InvalidRequest "That rider is in another city")
  when (isNothing interest.stopStatus) $ throwError (InvalidRequest "That rider has no stop request")
  let note = mfilter (not . T.null) (T.strip <$> req.note)
      status = if req.approve then DShuttleInterest.APPROVED else DShuttleInterest.REJECTED
  when (not req.approve && isNothing note) $ throwError (InvalidRequest "Say why the request is rejected: the rider sees it")
  now <- getCurrentTime
  QShuttleInterest.updateByPrimaryKey
    interest
      { DShuttleInterest.stopStatus = Just status,
        DShuttleInterest.stopRequestType = requestTypeOf interest,
        DShuttleInterest.stopReviewNote = note,
        DShuttleInterest.stopReviewedAt = Just now,
        DShuttleInterest.updatedAt = now
      }
  logInfo ("Corporate shuttle: stop request of " <> req.personId.getId <> " " <> show status)
  withTryCatch "shuttleStop:notify" (QPerson.findById req.personId >>= mapM_ (\person -> Notify.notifyShuttleStopReviewed person req.approve interest.stopCode interest.stopName)) >>= \case
    Right () -> pure ()
    Left err -> logError ("Corporate shuttle: could not tell " <> req.personId.getId <> " about their stop review: " <> show err)
  pure Success

-- | Each company's stop mode in the dashboard's city: any location or GIMS stops, and whether it follows the city's.
getShuttleInterestCompaniesStopMode :: Id.ShortId DMerchant.Merchant -> Context.City -> Environment.Flow ShuttleInterestAPI.ShuttleCompanyStopModeListResp
getShuttleInterestCompaniesStopMode merchantShortId opCity = do
  merchantOperatingCity <- findCity merchantShortId opCity
  mbCfg <- SShuttleConfig.findShuttleConfig merchantOperatingCity.id
  companies <- filter (\c -> not (null c.emailDomains)) <$> QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id DPassType.RegularPass
  pure
    ShuttleInterestAPI.ShuttleCompanyStopModeListResp
      { ShuttleInterestAPI.companies =
          [ ShuttleInterestAPI.ShuttleCompanyStopModeItem
              { ShuttleInterestAPI.passOrganizationId = c.id,
                ShuttleInterestAPI.companyName = c.name,
                ShuttleInterestAPI.allowAnyLocation = SShuttleConfig.allowsAnyLocation mbCfg c,
                ShuttleInterestAPI.cityDefault = isNothing c.shuttleAllowAnyLocation
              }
            | c <- sortOn (.name) companies
          ]
      }

-- | Ops set a company's stop mode: its employees pick any location, or one of its GIMS stops (none: the city's default).
-- Requests already sent keep their review: only the next form follows the new mode.
postShuttleInterestCompaniesStopMode :: Id.ShortId DMerchant.Merchant -> Context.City -> ShuttleInterestAPI.ShuttleCompanyStopModeReq -> Environment.Flow APISuccess
postShuttleInterestCompaniesStopMode merchantShortId opCity req = do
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

postShuttleInterestManualRuns :: Id.ShortId DMerchant.Merchant -> Context.City -> ShuttleInterestAPI.ShuttleManualRunsReq -> Environment.Flow ShuttleInterestAPI.ShuttleManualRunsResp
postShuttleInterestManualRuns merchantShortId opCity req = do
  merchantOperatingCity <- findCity merchantShortId opCity
  let date = req.serviceDate
      session = req.session
      routes =
        [ ShuttleInterestAPI.ShuttleManualRoute
            { routeCode = T.toUpper (T.strip r.routeCode),
              driverName = T.strip r.driverName,
              driverMobileNumber = T.strip r.driverMobileNumber,
              officeTime = T.strip r.officeTime,
              stops =
                [ ShuttleInterestAPI.ShuttleManualStop
                    { name = st.name,
                      lat = st.lat,
                      lon = st.lon,
                      time = st.time,
                      riders = [ShuttleInterestAPI.ShuttleManualRider {name = T.strip rd.name, mobileNumber = T.strip rd.mobileNumber} | rd <- st.riders]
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
    when (null r.stops) $ throwError (InvalidRequest $ "Route " <> r.routeCode <> " has no stop")
    forM_ r.stops $ \st -> do
      when (isNothing (parseHHMM st.time)) $ throwError (InvalidRequest $ "Route " <> r.routeCode <> ", stop " <> st.name <> ": time " <> st.time <> " is not HH:MM")
      when (null st.riders) $ throwError (InvalidRequest $ "Route " <> r.routeCode <> ", stop " <> st.name <> " has no rider")
      forM_ st.riders $ \rd ->
        when (T.null rd.name || T.null rd.mobileNumber) $ throwError (InvalidRequest $ "Route " <> r.routeCode <> ", stop " <> st.name <> ": every rider needs a name and a mobile number")
  unless (null repeated) $ throwError (InvalidRequest $ "Riders on more than one stop: " <> T.intercalate ", " repeated)
  merchant <- QMerchant.findById merchantOperatingCity.merchantId >>= fromMaybeM (MerchantNotFound merchantOperatingCity.merchantId.getId)
  -- a rider with no app account gets one under the name typed: they sign in with that number and see their ride
  people <- forM (nubOrd riderNumbers) $ \n -> do
    numberHash <- getDbHash n
    QPerson.findByMobileNumberAndMerchantId "+91" numberHash merchant.id >>= \case
      Just p -> pure (n, p.id, False)
      Nothing -> (\p -> (n, p.id, True)) <$> newRider merchant n (Map.findWithDefault n n nameOf)
  let personOf = Map.fromList [(n, pid) | (n, pid, _) <- people]
      newRiders = [Map.findWithDefault n n nameOf <> " (" <> n <> ")" | (n, _, True) <- people]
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
    allInParallel
      ( \(pid, r, stopCode, st) -> changeTrip merchantOperatingCity date session pid $ \x ->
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
                    DShuttleTrip.chosenPlan = Just manualPlan,
                    -- the run they were on stays theirs while their trip is the same
                    DShuttleTrip.bppRideId = if x.tripId == Just tripId then x.bppRideId else Nothing
                  }
      )
      legs
    Trips.sendManualTrips merchantOperatingCity date session [(manualTripId r.routeCode, r.driverMobileNumber) | r <- routes]
  pure
    ShuttleInterestAPI.ShuttleManualRunsResp
      { trips = [ShuttleInterestAPI.ShuttleManualTrip {routeCode = r.routeCode, tripId = manualTripId r.routeCode, driverName = r.driverName, riders = length [() | (_, lr, _, _) <- legs, lr.routeCode == r.routeCode]} | r <- routes],
        created = res.created,
        existing = res.existing,
        newRiders,
        failures = res.failures
      }

-- | A rider app account for a manual rider's mobile number (+91), under the name ops typed.
newRider :: DMerchant.Merchant -> Text -> Text -> Environment.Flow DPerson.Person
newRider merchant mobileNumber riderName = do
  cloudType <- asks (.cloudType)
  Registration.createPerson authReq DPerson.MOBILENUMBER Nothing Nothing Nothing Nothing Nothing Nothing cloudType merchant Nothing Nothing
  where
    authReq =
      Registration.AuthReq
        { mobileNumber = Just mobileNumber,
          mobileCountryCode = Just "+91",
          identifierType = Just DPerson.MOBILENUMBER,
          merchantId = merchant.shortId,
          deviceToken = Nothing,
          notificationToken = Nothing,
          whatsappNotificationEnroll = Nothing,
          firstName = Just riderName,
          middleName = Nothing,
          lastName = Nothing,
          email = Nothing,
          businessEmail = Nothing,
          language = Nothing,
          gender = Nothing,
          otpChannel = Nothing,
          registrationLat = Nothing,
          registrationLon = Nothing,
          enableOtpLessRide = Nothing,
          allowBlockedUserLogin = Nothing,
          isOperatorReq = Nothing,
          reuseToken = Nothing,
          operatorBadgeToken = Nothing,
          deviceSerialNumber = Nothing,
          vehicleType = Nothing
        }
