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
    basePlacesOf,
    subscribeToBase,
    StopOffer (..),
    proposedStopsOf,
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
    postShuttleInterestStopRequestsGimsCheck,
    getShuttleInterestCompaniesStopMode,
    postShuttleInterestCompaniesStopMode,
    currentTestWindow,
    sendRunsIfUnsent,
    postShuttleInterestManualRuns,
    isManualSession,
    postShuttleInterestRequestsDecisions,
    postShuttleInterestPublishedRoutesWithEdits,
    postShuttleInterestSessionReplan,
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
import Data.Time (Day, DayOfWeek, TimeOfDay (..), addDays, addUTCTime, dayOfWeek, defaultTimeLocale, diffDays, diffUTCTime, formatTime, todHour, todMin, utctDay)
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
import qualified Environment
import Kernel.External.Encryption (getDbHash)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess (APISuccess (Success))
import qualified Kernel.Types.Beckn.Context as Context
import qualified Kernel.Types.Id as Id
import Kernel.Types.TimeBound (TimeBound (Unbounded))
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common (Currency (INR), HighPrecMoney, Price, Seconds (..), fork, fromMaybeM, generateGUID, getCurrentTime, logError, logInfo, throwError, withTryCatch)
import Lib.ShuttleRoutePlanner.RoutePlanner (ReplanPlan (..), SessionReplanConfig, bufferMaxOf, bufferWarnOf, dynamicLimits, dynamicSeatsOf, maxPickupShiftOf, minRidersToRunOf, parsePlan, planText, selectedPlanOf, testModeOf)
import qualified Lib.ShuttleRoutePlanner.RoutePlanner as RP
import qualified SharedLogic.CorporateShuttle.Config as SShuttleConfig
import qualified SharedLogic.CorporateShuttle.Places as Places
import qualified SharedLogic.CorporateShuttle.PlanTrip as DPlanTrip
import SharedLogic.CorporateShuttle.Planning (Driving (..), Pickup (..), Rider (..), Sides (..), Traffic (..), Unserved (..), chunksOf, driveThrough, fillInTime, googleRoutes, inParallel, legRiders, matrixChunk, nearestRoad, nextDeparture, onTheWay, osrmDriving, pickupPoints, placeLabel, plannerConfigOf, riderOfLeg, roadDistances, roadMatrix, sessionReplanConfigOf, sideOf, trafficMatrix, unnamedStop, walkDistances)
import qualified SharedLogic.CorporateShuttle.Planning as Planning
import qualified SharedLogic.CorporateShuttle.TripRules as TripRules
import qualified SharedLogic.CorporateShuttle.TripStops as TS
import qualified SharedLogic.CorporateShuttle.Trips as Trips
import qualified SharedLogic.External.Nandi.FeedTrip as FeedTrip
import qualified SharedLogic.External.Nandi.Flow as NandiFlow
import qualified SharedLogic.External.Nandi.Types as NandiTypes
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import qualified Storage.CachedQueries.Merchant as QMerchant
import qualified Storage.CachedQueries.Person as CQPerson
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
  forms <- Places.loadAll interests
  employeeNames <- getEmployeeNames interests
  stopNames <- getStopNames merchantOperatingCity companies interests
  let companyNames = Map.fromList [(company.id, company.name) | company <- companies]
  pure $
    ShuttleInterestAPI.ShuttleInterestListResp
      { ShuttleInterestAPI.interests = map (mkItem employeeNames companyNames stopNames) forms,
        ShuttleInterestAPI.limit = limit,
        ShuttleInterestAPI.offset = offset
      }

-- | A GIMS stopCode -> stopName map for the base stops the given interests sit on, built once per company that appears in
-- them (a page shows one city's riders, so this is a handful of companies at most). Degrades to no name per company when
-- GIMS is unreachable, so the list still loads.
getStopNames ::
  DMOC.MerchantOperatingCity ->
  [DPassOrganization.PassOrganization] ->
  [DShuttleInterest.ShuttleInterest] ->
  Environment.Flow (Map.Map Text Text)
getStopNames merchantOperatingCity companies interests
  | null wanted = pure Map.empty
  | otherwise = do
    let presentCompanyIds = Set.fromList (map (.passOrganizationId) interests)
        presentCompanies = filter ((`Set.member` presentCompanyIds) . (.id)) companies
    perCompany <- forM presentCompanies $ \company ->
      either (const []) (map (\m -> (m.stopCode, m.stopName))) <$> withTryCatch "shuttleList:gimsStops" (companyGimsMappings merchantOperatingCity company)
    pure $ Map.restrictKeys (Map.fromList (concat perCompany)) wanted
  where
    wanted = Set.fromList (mapMaybe (.morningStopCode) interests <> mapMaybe (.eveningStopCode) interests)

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
  forms <- Places.loadAll interests
  employeeNames <- getEmployeeNames interests
  let companyNames = Map.fromList [(company.id, company.name) | company <- companies]
  pure $ ShuttleInterestAPI.ShuttleInterestMapResp {ShuttleInterestAPI.points = map (mkMapPoint employeeNames companyNames) forms}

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
  Map.Map Text Text ->
  (DShuttleInterest.ShuttleInterest, Places.Places) ->
  ShuttleInterestAPI.ShuttleInterestItem
mkItem employeeNames companyNames stopNames (row, places) =
  ShuttleInterestAPI.ShuttleInterestItem
    { ShuttleInterestAPI.personId = interest.personId,
      ShuttleInterestAPI.employeeName = Map.lookup interest.personId employeeNames,
      ShuttleInterestAPI.passOrganizationId = interest.passOrganizationId,
      ShuttleInterestAPI.companyName = Map.lookup interest.passOrganizationId companyNames,
      ShuttleInterestAPI.companyDomain = interest.companyDomain,
      ShuttleInterestAPI.homePickup = homePickupOf places,
      ShuttleInterestAPI.homeDrop = homeDropOf places,
      ShuttleInterestAPI.office = officePlaceOf interest,
      ShuttleInterestAPI.tripType = interest.tripType,
      ShuttleInterestAPI.pickupTime = interest.pickupTime,
      ShuttleInterestAPI.dropTime = interest.dropTime,
      ShuttleInterestAPI.daysOfWeek = interest.daysOfWeek,
      ShuttleInterestAPI.stopStatus = interest.stopStatus,
      ShuttleInterestAPI.stopRequestType = interest.stopRequestType,
      ShuttleInterestAPI.morningStopCode = interest.morningStopCode,
      ShuttleInterestAPI.eveningStopCode = interest.eveningStopCode,
      ShuttleInterestAPI.morningStopName = interest.morningStopCode >>= (`Map.lookup` stopNames),
      ShuttleInterestAPI.eveningStopName = interest.eveningStopCode >>= (`Map.lookup` stopNames),
      ShuttleInterestAPI.vehiclePreference = interest.vehiclePreference,
      ShuttleInterestAPI.pausedFrom = interest.pausedFrom,
      ShuttleInterestAPI.pausedUntil = interest.pausedUntil,
      ShuttleInterestAPI.createdAt = interest.createdAt,
      ShuttleInterestAPI.updatedAt = interest.updatedAt
    }
  where
    interest = Places.withMorningColumns places row

-- | The employee's saved pickup and drop, exactly as stored (never moved or generated), with their name and company.
mkMapPoint ::
  Map.Map (Id.Id DPerson.Person) Text ->
  Map.Map (Id.Id DPassOrganization.PassOrganization) Text ->
  (DShuttleInterest.ShuttleInterest, Places.Places) ->
  ShuttleInterestAPI.ShuttleInterestMapPoint
mkMapPoint employeeNames companyNames (row, places) =
  ShuttleInterestAPI.ShuttleInterestMapPoint
    { ShuttleInterestAPI.personId = interest.personId,
      ShuttleInterestAPI.employeeName = Map.lookup interest.personId employeeNames,
      ShuttleInterestAPI.passOrganizationId = interest.passOrganizationId,
      ShuttleInterestAPI.companyName = Map.lookup interest.passOrganizationId companyNames,
      ShuttleInterestAPI.companyDomain = interest.companyDomain,
      ShuttleInterestAPI.tripType = interest.tripType,
      ShuttleInterestAPI.homePickup = homePickupOf places,
      ShuttleInterestAPI.homeDrop = homeDropOf places,
      ShuttleInterestAPI.office = officePlaceOf interest
    }
  where
    interest = Places.withMorningColumns places row

-- | A rider's place as the dashboard shows it, with its stop when it has one.
riderPlaceOf :: Places.Home -> Maybe Places.Stop -> ShuttleInterestAPI.ShuttleRiderPlace
riderPlaceOf home stop =
  ShuttleInterestAPI.ShuttleRiderPlace
    { ShuttleInterestAPI.lat = home.lat,
      ShuttleInterestAPI.lon = home.lon,
      ShuttleInterestAPI.address = home.address,
      ShuttleInterestAPI.stopCode = (.code) <$> stop,
      ShuttleInterestAPI.stopName = (.name) <$> stop
    }

homePickupOf :: Places.Places -> ShuttleInterestAPI.ShuttleRiderPlace
homePickupOf places = riderPlaceOf places.morningHome places.morningStop

-- | None when the rider is dropped where they are picked up.
homeDropOf :: Places.Places -> Maybe ShuttleInterestAPI.ShuttleRiderPlace
homeDropOf places = if Places.sameHome places then Nothing else Just (riderPlaceOf places.eveningHome places.eveningStop)

officePlaceOf :: DShuttleInterest.ShuttleInterest -> ShuttleInterestAPI.ShuttleRiderPlace
officePlaceOf i = riderPlaceOf Places.Home {lat = i.dropLat, lon = i.dropLon, address = i.dropAddress} Nothing

-- | The city's corporate shuttle routes, planned from the interest forms (the same plan the GTFS download gives): each
-- with its stops in order and its trips with the days they run. With a day (e.g. monday), only the routes that run that
-- day, with that day's trips and riders.
getShuttleInterestPublishedRoutes :: Id.ShortId DMerchant.Merchant -> Context.City -> Maybe Text -> Maybe Bool -> Maybe Day -> Maybe DShuttleTrip.ShuttleSession -> Maybe Bool -> Environment.Flow ShuttleInterestAPI.ShuttlePublishedRoutesResp
getShuttleInterestPublishedRoutes merchantShortId opCity mbDay mbSubscribedOnly mbServiceDate mbSession mbReplan = do
  merchantOperatingCity <- findCity merchantShortId opCity
  findCorpConfig merchantOperatingCity >>= \case
    Nothing -> pure ShuttleInterestAPI.ShuttlePublishedRoutesResp {ShuttleInterestAPI.feedKey = Nothing, ShuttleInterestAPI.maxWalkMeters = Nothing, ShuttleInterestAPI.routes = [], ShuttleInterestAPI.unserved = [], ShuttleInterestAPI.newRiders = Nothing, ShuttleInterestAPI.planOutdated = Nothing, ShuttleInterestAPI.preferencesNotMet = Nothing}
    Just config -> do
      let basePlan = isNothing mbServiceDate || isNothing mbSession
      -- ops plan again: only then is the plan made from the forms as they are now
      when (mbReplan == Just True && basePlan) $ replanCity merchantOperatingCity
      planned <- case (mbServiceDate, mbSession) of
        (Just date, Just session) -> sessionPlan config merchantOperatingCity date session
        _ -> planCity config merchantOperatingCity (fromMaybe False mbSubscribedOnly)
      let day = mfilter (not . T.null) (T.toLower . T.strip <$> (mbDay <|> (show . dayOfWeek <$> mbServiceDate)))
          shown = [(r, ts) | (r, all') <- planned, let ts = filter (\t -> maybe True (== t.day) day) all', not (null ts)]
      planner <- getPlannerConfig merchantOperatingCity
      forms <- corporateForms merchantOperatingCity
      -- each trip's vehicle within the vehicles there are: whose preference it does not meet, and the trips none is left for
      (prefs, _) <- planInputs merchantOperatingCity forms
      let (notMet, noVehicle) = planVehicles planner prefs planned
      unserved <- (<>) <$> unservedRiders merchantOperatingCity <*> describeUnserved merchantOperatingCity noVehicle
      preferencesNotMet <- describeUnserved merchantOperatingCity notMet
      outdated <- if basePlan then planOutdatedNow merchantOperatingCity else pure False
      let onPlan = Set.fromList [riderOfLeg rid | (r, _) <- planned, ids <- Map.elems r.tripRiders, rid <- ids]
          known = Set.fromList (map (.personId.getId) unserved)
          newRiders = length [() | (i, _) <- forms, isJust i.startDate, SShuttleConfig.isPlannable i, Set.notMember i.personId.getId onPlan, Set.notMember i.personId.getId known]
      let homesOn session = Map.fromList [(i.personId.getId, Maps.LatLong i.pickupLat i.pickupLon) | i <- map (Places.sessionView session) forms]
          (morningHomes, eveningHomes) = (homesOn DShuttleTrip.MORNING, homesOn DShuttleTrip.EVENING)
          -- the riders' homes the way a route goes
          homesFor r = if r.routeKind == RP.routeKindText RP.ToOffice then morningHomes else eveningHomes
      walkOf <- walksTo merchantOperatingCity [(h, st) | (r, _) <- shown, st <- r.stops, not st.isOffice, rider <- st.stopRiders, Just h <- [Map.lookup rider (homesFor r)]]
      directOf <- directDrives merchantOperatingCity homesFor (map fst planned)
      edits <- routeEditsOf merchantOperatingCity.id
      let editedVehicle code = (Map.lookup code edits <|> Map.lookup (baseRouteCode code) edits) >>= (.editVehicle)
      pure
        ShuttleInterestAPI.ShuttlePublishedRoutesResp
          { ShuttleInterestAPI.feedKey = Just config.feedKey,
            ShuttleInterestAPI.maxWalkMeters = Just (round planner.walkMeters),
            ShuttleInterestAPI.routes = [mkPublishedRoute (editedVehicle r.routeCode) (\rider st -> (`walkOf` st) =<< Map.lookup rider (homesFor r)) (directOf r) r ts | (r, ts) <- shown],
            ShuttleInterestAPI.unserved = unserved,
            ShuttleInterestAPI.newRiders = if outdated then Just newRiders else Nothing,
            ShuttleInterestAPI.planOutdated = Just outdated,
            ShuttleInterestAPI.preferencesNotMet = Just preferencesNotMet
          }

-- | The latest base plan's unserved riders, with their names, companies and homes.
unservedRiders :: DMOC.MerchantOperatingCity -> Environment.Flow [ShuttleInterestAPI.ShuttleUnservedRider]
unservedRiders merchantOperatingCity = do
  placedByHand <- Set.fromList . map (\(rider, _, _) -> rider) <$> handPlacedOf merchantOperatingCity.id
  unserved <- filter (\u -> Set.notMember u.unservedRider placedByHand) . fromMaybe ([] :: [Unserved]) <$> Redis.safeGet (unservedKey merchantOperatingCity)
  describeUnserved merchantOperatingCity unserved

-- | Riders with what the plan does not give them, and why, with their names, companies and homes.
describeUnserved :: DMOC.MerchantOperatingCity -> [Unserved] -> Environment.Flow [ShuttleInterestAPI.ShuttleUnservedRider]
describeUnserved merchantOperatingCity unserved =
  if null unserved
    then pure []
    else do
      companies <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id DPassType.RegularPass
      interests <- map (Places.sessionView DShuttleTrip.MORNING) . concat <$> forM (filter (\c -> not (null c.emailDomains)) companies) (allForms merchantOperatingCity)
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

-- | A planned route as the dashboard shows it, with the vehicle ops chose for it (Nothing: none chosen). walkOf: a rider's
-- walk to a stop, when it is known; directOf: their drive straight there, when it is.
mkPublishedRoute :: Maybe Text -> (Text -> PlannedStop -> Maybe Int) -> (Text -> PlannedStop -> Maybe Int) -> PlannedRoute -> [DPlanTrip.PlanTrip] -> ShuttleInterestAPI.ShuttlePublishedRoute
mkPublishedRoute vehicle walkOf directOf route timetable =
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
      ShuttleInterestAPI.shape = route.shape,
      ShuttleInterestAPI.vehicle = vehicle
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
          ShuttleInterestAPI.minutesFromStart = Just stop.minutesFromStart,
          ShuttleInterestAPI.riders = if stop.isOffice then Nothing else Just stop.stopRiders,
          ShuttleInterestAPI.riderDirectMinutes = if stop.isOffice then Nothing else Just (map (`directOf` stop) stop.stopRiders),
          ShuttleInterestAPI.riderWalkMeters = if stop.isOffice then Nothing else mapM (`walkOf` stop) stop.stopRiders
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
-- From one company's interest forms (the shuttle-route-planner library, Lib.ShuttleRoutePlanner.RoutePlanner, has the
-- algorithms; SharedLogic.CorporateShuttle.Planning asks the city's maps service and GTFS feeds for what they need):
--   pickup points  shared by both directions (each rider's own place each way: one point both ways for a rider dropped
--                  where they are picked up) and every day: a transit stop from the city's GTFS or a main road (told by
--                  the road network's own speed on it, not by names), never a side street or a doorstep. Neighbours share
--                  the point they can all walk to, within the walking limit (transit stops first); someone with none
--                  within it, or with nobody else living nearby, is left off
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
--                  leaves the route, and stops that end up together are one; a stop is named after its transit stop or
--                  its address

weekDays :: [Text]
weekDays = ["monday", "tuesday", "wednesday", "thursday", "friday", "saturday", "sunday"]

dayIndex :: Text -> Int
dayIndex d = fromMaybe 7 (elemIndex d weekDays)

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
  let planner = plannerConfigOf shuttleCfg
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
  planned <- plannedCity config merchantOperatingCity
  edits <- routeEditsOf merchantOperatingCity.id
  placed <- handPlacedOf merchantOperatingCity.id
  edited <- withRouteEdits config merchantOperatingCity edits planned >>= joinMovedRoutes config merchantOperatingCity edits
  if null placed then pure edited else withHandPlacedFor config merchantOperatingCity placed edited

-- | The city's routes as the planner made them from the interest forms, before ops' edits and hand placements
-- ('planCity' lays those over them).
plannedCity :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> Environment.Flow [(PlannedRoute, [DPlanTrip.PlanTrip])]
plannedCity config merchantOperatingCity = do
  planner <- getPlannerConfig merchantOperatingCity
  companies <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id DPassType.RegularPass
  let corporate = filter (\c -> not (null c.emailDomains)) companies
  forM_ corporate $ \c ->
    when (any (\o -> o.id /= c.id && orgCode o.name == orgCode c.name) corporate) $
      throwError $
        InvalidRequest ("Two companies in this city get the same route code " <> orgCode c.name <> "; rename one of them")
  -- the plan only changes when a form (or a company's office) does: it is kept until then, so showing the routes again
  -- is instant
  current <- planKeyNow merchantOperatingCity
  -- the plan ops last asked for is the one shown until they plan again (replanCity), even when forms, preferences or
  -- settings changed since: nothing is planned on its own
  shown <- Redis.safeGet (shownPlanKey merchantOperatingCity.id)
  older <- case shown of
    Just k | k /= current -> keptPlan k
    _ -> pure Nothing
  case older of
    Just known -> pure known
    Nothing -> do
      Redis.setExp (shownPlanKey merchantOperatingCity.id) current savedBaseTtl
      planNow planner current
  where
    keptPlan k = Redis.safeGet k >>= maybe (baseMadeFrom config merchantOperatingCity k) (pure . Just)
    -- planning takes longer than one request may (a minute or two the first time, while the road network is asked about
    -- every stop): it runs on its own, once, and the request waits a few seconds for it, else says it is still planning
    -- (the control centre asks again until the plan is there)
    -- once the plan itself is no longer kept, the base saved from it in GIMS is: nothing is planned again for the same forms
    -- and settings
    planNow planner cacheKey = do
      kept <- keptPlan cacheKey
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
    waitForPlan cacheKey n =
      Redis.safeGet cacheKey >>= \case
        Just cached -> pure cached
        Nothing
          | n <= 0 -> throwError (InvalidRequest planningMessage)
          | otherwise -> liftIO (threadDelay 500000) >> waitForPlan cacheKey (n - 1)
    plan planner cacheKey = do
      companies <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id DPassType.RegularPass
      interestsByCompany <- forM (filter (\c -> not (null c.emailDomains)) companies) $ \c -> (c,) <$> allForms merchantOperatingCity c
      -- a subscribed rider is planned from home, not at the stop they ride from now: planning again may give them a nearer one
      -- (their subscription moves to it once the base is saved from GIMS again, and they are told)
      let fromHome (i, places) = if isJust i.startDate then (i, places {Places.morningStop = Nothing, Places.eveningStop = Nothing}) else (i, places)
          ridersByCompany = [(c, filter (\r -> isJust r.toOffice || isJust r.fromOffice) (ridersOf (map fromHome is))) | (c, is) <- interestsByCompany]
      (prefs, notYet) <- planInputs merchantOperatingCity (concatMap snd interestsByCompany)
      -- what the plan bills is counted under its units key
      (planned, unserved) <- planCompanies config merchantOperatingCity planner ("CorporateShuttle:GoogleUnits:" <> cacheKey) prefs notYet ridersByCompany
      let withTimes = Set.fromList [r.riderId | (_, rs) <- ridersByCompany, r <- rs]
          noTimes = [Unserved i.personId.getId "FORM_INCOMPLETE" "The interest form has no days, or no time to reach or leave the office" | (_, is) <- interestsByCompany, (i, _) <- is, not (Set.member i.personId.getId withTimes)]
      -- as long as the base made from the plan is kept
      Redis.setExp (unservedKey merchantOperatingCity) (noTimes <> unserved) savedBaseTtl
      Redis.setExp cacheKey planned (24 * 3600)
      logInfo ("Corporate shuttle: planned " <> show (length planned) <> " routes")

-- | Where the key of the plan ops last asked for is kept: that plan is shown until they plan again.
shownPlanKey :: Id.Id DMOC.MerchantOperatingCity -> Text
shownPlanKey cityId = "CorporateShuttle:ShownPlan:" <> cityId.getId

-- | Ops plan again: the plan of the forms, preferences and settings as they are now is the one shown from now on (planned
-- the next time the routes are asked for).
replanCity :: DMOC.MerchantOperatingCity -> Environment.Flow ()
replanCity merchantOperatingCity = planKeyNow merchantOperatingCity >>= \k -> Redis.setExp (shownPlanKey merchantOperatingCity.id) k savedBaseTtl

-- | Whether the plan shown is older than the forms, preferences and settings now.
planOutdatedNow :: DMOC.MerchantOperatingCity -> Environment.Flow Bool
planOutdatedNow merchantOperatingCity = do
  current <- planKeyNow merchantOperatingCity
  shown <- Redis.safeGet (shownPlanKey merchantOperatingCity.id)
  pure (maybe False (/= current) shown)

-- | What riders prefer: per employee, the vehicle (AUTO, SEDAN or SUV) and whether ops gave it to them however it plans.
type Preferences = Map.Map Text (Text, Bool)

-- | The riders' vehicle preferences, and the riders who wait to subscribe (approved, with no start date, when the city
-- needs a subscription): the base keeps them where it fits them, but they change no route until they subscribe.
planInputs :: DMOC.MerchantOperatingCity -> [(DShuttleInterest.ShuttleInterest, Places.Places)] -> Environment.Flow (Preferences, Set.Set Text)
planInputs merchantOperatingCity forms = do
  shuttleCfg <- SShuttleConfig.getShuttleConfig merchantOperatingCity.id
  given <- vehiclesGivenOf merchantOperatingCity.id
  pure
    ( Map.fromList [(i.personId.getId, (v, Set.member i.personId.getId given)) | (i, _) <- forms, Just v <- [i.vehiclePreference]],
      if shuttleCfg.requireSubscription then Set.fromList [i.personId.getId | (i, _) <- forms, isNothing i.startDate] else Set.empty
    )

-- | The riders ops gave the vehicle they prefer, however it plans (a route of their own, a longer ride).
vehiclesGivenKey :: Id.Id DMOC.MerchantOperatingCity -> Text
vehiclesGivenKey cityId = "CorporateShuttle:VehiclesGiven:" <> cityId.getId

vehiclesGivenOf :: Id.Id DMOC.MerchantOperatingCity -> Environment.Flow (Set.Set Text)
vehiclesGivenOf cityId = Set.fromList . fromMaybe [] <$> Redis.safeGet (vehiclesGivenKey cityId)

-- | The vehicles there are but the largest (whom one prefers is planned with everyone else in the largest).
dropLastVehicle :: [a] -> [a]
dropLastVehicle xs = take (length xs - 1) xs

-- | Each trip's vehicle, one slot one way and day at a time (a vehicle is used again in another slot or the other way),
-- within the vehicles there are (RP.assignVehicles): the riders whose preferred vehicle it is not, with why, and the riders
-- of the trips no vehicle is left for.
planVehicles :: RP.PlannerConfig -> Preferences -> Plan -> ([Unserved], [Unserved])
planVehicles planner prefs plan = (nubOrdOn (.unservedRider) notMet, nubOrdOn (.unservedRider) noVehicle)
  where
    vs = RP.availableVehicles planner
    groups = Map.fromListWith (<>) [((slot, dir, day), [(tid, ids)]) | (r, _) <- plan, ((tid, day), ids) <- Map.toList r.tripRiders, Just (slot, dir) <- [Map.lookup tid r.tripSlots]]
    assigned =
      concat
        [ [(slot, ids, join (Map.lookup tid chosen)) | (tid, ids) <- ts]
          | ((slot, _, _), ts) <- Map.toList groups,
            let chosen = RP.assignVehicles vs [(tid, length ids) | (tid, ids) <- ts]
        ]
    noVehicle = [Unserved rid "NO_VEHICLE_LEFT" ("No vehicle left for the " <> slot <> " trip of " <> show (length ids) <> " riders") | (slot, ids, Nothing) <- assigned, rid <- ids]
    notMet = [Unserved rid "PREFERENCE_NOT_MET" (why want v slot (length ids)) | (slot, ids, Just v) <- assigned, rid <- ids, Just (want, _) <- [Map.lookup rid prefs], want /= v.vehicleKind]
    why want v slot n = case find ((== want) . (.vehicleKind)) vs of
      Nothing -> "No " <> kindName want <> " in the vehicle settings"
      Just w
        | w.vehicleSeats > v.vehicleSeats -> show n <> " riders on the " <> slot <> " trip: the smallest vehicle that seats them, the " <> kindName v.vehicleKind <> ", runs"
        | n <= w.vehicleSeats -> "No " <> kindName want <> " left at " <> slot <> "; rides in the " <> kindName v.vehicleKind
        | otherwise -> "Shares the " <> kindName v.vehicleKind <> " with " <> show (n - 1) <> " others at " <> slot <> "; their own " <> kindName want <> " would need a route of its own"
    kindName = \case
      "AUTO" -> "auto"
      "SEDAN" -> "sedan"
      other -> other

-- | The key of the city's plan as its forms, offices and settings are now: another one when any of them changes.
planKeyNow :: DMOC.MerchantOperatingCity -> Environment.Flow Text
planKeyNow merchantOperatingCity = do
  planner <- getPlannerConfig merchantOperatingCity
  companies <- filter (\c -> not (null c.emailDomains)) <$> QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id DPassType.RegularPass
  interestsByCompany <- forM companies $ \c -> (c,) <$> allForms merchantOperatingCity c
  let ownEvening = [(i.personId.getId, places) | (_, is) <- interestsByCompany, (i, places) <- is, not (Places.sameWay places)]
  given <- vehiclesGivenOf merchantOperatingCity.id
  let fingerprint = hash (show [(c.id.getId, c.name, c.officeLat, c.officeLon, [formOf i | (i, _) <- is]) | (c, is) <- interestsByCompany] <> (if null ownEvening then "" else show ownEvening) <> (if Set.null given then "" else show (Set.toList given)) :: Text)
  pure ("CorporateShuttle:Plan:" <> planVersion <> ":" <> merchantOperatingCity.id.getId <> ":" <> plannerKey planner <> ":" <> show fingerprint)
  where
    -- what the employee filled in: the row also holds their base place, and saving that is not a changed form
    formOf i = (i.personId.getId, (i.pickupLat, i.pickupLon), (i.stopLat, i.stopLon), (i.dropLat, i.dropLon), show i.tripType :: Text, (show i.pickupTime :: Text, show i.dropTime :: Text), map show i.daysOfWeek :: [Text], (i.vehiclePreference, isJust i.startDate))

-- | A trial plan for Run GIMS on stop requests: the city planned from the interest forms as if the trial riders' stop
-- requests were approved, with the riders it does not serve. It is kept under its own key, so the base plan, its
-- unserved riders and the GTFS feed are left as they are. Like the base plan it is planned on its own (a minute or two
-- the first time); meanwhile the request says it is still planning and the control centre asks again.
planTrial :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> Set.Set Text -> Environment.Flow ([(PlannedRoute, [DPlanTrip.PlanTrip])], [Unserved])
planTrial config merchantOperatingCity trial = do
  planner <- getPlannerConfig merchantOperatingCity
  companies <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id DPassType.RegularPass
  let corporate = filter (\c -> not (null c.emailDomains)) companies
  forM_ corporate $ \c ->
    when (any (\o -> o.id /= c.id && orgCode o.name == orgCode c.name) corporate) $
      throwError $
        InvalidRequest ("Two companies in this city get the same route code " <> orgCode c.name <> "; rename one of them")
  -- the trial riders' forms approved before the approved forms are taken (SShuttleConfig.inEffect), so their requests are planned
  interestsByCompany <- forM corporate $ \c -> (c,) . map SShuttleConfig.inEffect <$> (Places.loadAll . map approved =<< allInterestForms merchantOperatingCity c)
  -- kept until a form, an office or the trial riders change
  let fingerprint = hash (show [(c.id.getId, c.name, c.officeLat, c.officeLon, map formOf is) | (c, is) <- interestsByCompany] :: Text)
      cacheKey = "CorporateShuttle:Trial:" <> planVersion <> ":" <> merchantOperatingCity.id.getId <> ":" <> plannerKey planner <> ":" <> show fingerprint
  Redis.safeGet cacheKey >>= \case
    Just cached -> pure cached
    Nothing -> do
      let lockKey = "CorporateShuttle:Planning:" <> cacheKey
      started <- Redis.tryLockRedis lockKey 900
      when started . fork "corporateShuttle:trialPlan" $ do
        result <- withTryCatch "shuttleRoutes:trialPlan" (planIt planner cacheKey interestsByCompany)
        either (\err -> logError ("Corporate shuttle: trial planning failed: " <> show err)) pure result
        Redis.unlockRedis lockKey
      waitForTrial cacheKey (20 :: Int)
  where
    -- the trial riders' stop requests, as if ops had approved them (only approved stops are planned)
    approved i
      | Set.member i.personId.getId trial = i {DShuttleInterest.stopStatus = Just DShuttleInterest.APPROVED}
      | otherwise = i
    formOf (i, places) = (i.personId.getId, show places :: Text, (i.dropLat, i.dropLon), show i.tripType :: Text, (show i.pickupTime :: Text, show i.dropTime :: Text), map show i.daysOfWeek :: [Text], show i.stopStatus :: Text)
    waitForTrial cacheKey n =
      Redis.safeGet cacheKey >>= \case
        Just cached -> pure cached
        Nothing
          | n <= 0 -> throwError (InvalidRequest planningMessage)
          | otherwise -> liftIO (threadDelay 500000) >> waitForTrial cacheKey (n - 1)
    planIt planner cacheKey interestsByCompany = do
      let ridersByCompany = [(c, filter (\r -> isJust r.toOffice || isJust r.fromOffice) (ridersOf is)) | (c, is) <- interestsByCompany]
      -- the trial riders are planned as if they had subscribed
      (prefs, notYet) <- planInputs merchantOperatingCity (concatMap snd interestsByCompany)
      -- the same as the base plan (planCity): the base's routes far from the trial riders kept, billed under the trial's own
      -- units key
      (planned, unserved) <- planCompanies config merchantOperatingCity planner ("CorporateShuttle:GoogleUnits:" <> cacheKey) prefs (Set.difference notYet trial) ridersByCompany
      let withTimes = Set.fromList [r.riderId | (_, rs) <- ridersByCompany, r <- rs]
          noTimes = [Unserved i.personId.getId "FORM_INCOMPLETE" "The interest form has no days, or no time to reach or leave the office" | (_, is) <- interestsByCompany, (i, _) <- is, not (Set.member i.personId.getId withTimes)]
      Redis.setExp cacheKey (planned, noTimes <> unserved) (24 * 3600)

-- | The city's planner settings.
getPlannerConfig :: DMOC.MerchantOperatingCity -> Environment.Flow RP.PlannerConfig
getPlannerConfig merchantOperatingCity = plannerConfigOf <$> SShuttleConfig.getShuttleConfig merchantOperatingCity.id

-- | The settings as a kept plan's key has them: a plan made by others is not used.
plannerKey :: RP.PlannerConfig -> Text
plannerKey planner = show (hash (T.replace (", rules = " <> show planner.rules) ownRules (show planner)))
  where
    -- rules the city left as they are by default are not in the key
    ownRules = if planner.rules == RP.defaultPlannerRules then "" else show planner.rules

-- | What a request says while the routes are still being planned (the control centre matches on it and asks again).
planningMessage :: Text
planningMessage = "The shuttle routes are still being planned; they will show in a minute"

-- | Bumped whenever the planner changes, so a plan cached by an older planner is not used.
planVersion :: Text
planVersion = "v43"

-- | The version of what is kept beside the plans (the sessions and the saved base): a new planner leaves them as they are.
plannerVersion :: Text
plannerVersion = "v15"

-- | The slot times each way (minutes after midnight).
data DaySlots = DaySlots {morningSlots :: [Int], eveningSlots :: [Int]}

-- | One company's routes. Each rider is planned at their own place each way (legRiders): one dropped in the evening where
-- they are picked up in the morning has one pickup point both ways, one dropped elsewhere a point each way. The routes'
-- riders are the employees.
planCompany :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> RP.PlannerConfig -> Preferences -> DaySlots -> (Bool -> Maybe Traffic) -> DPassOrganization.PassOrganization -> [Rider] -> Environment.Flow ([(PlannedRoute, [DPlanTrip.PlanTrip])], [Unserved])
planCompany config merchantOperatingCity planner prefs slots trafficFor company riders = do
  (routes, unserved) <- planEachWay config merchantOperatingCity planner prefs slots trafficFor company (legRiders riders)
  pure
    ( [(asEmployees r, rows) | (r, rows) <- routes],
      nubOrdOn (\u -> (u.unservedRider, u.unservedReason)) [u {unservedRider = riderOfLeg u.unservedRider} | u <- unserved]
    )
  where
    asEmployees r = r {stops = [st {stopRiders = nubOrd (map riderOfLeg st.stopRiders)} | st <- r.stops], tripRiders = Map.map (nubOrd . map riderOfLeg) r.tripRiders}

-- | planCompany for riders with one place each (legRiders).
planEachWay :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> RP.PlannerConfig -> Preferences -> DaySlots -> (Bool -> Maybe Traffic) -> DPassOrganization.PassOrganization -> [Rider] -> Environment.Flow ([(PlannedRoute, [DPlanTrip.PlanTrip])], [Unserved])
planEachWay config merchantOperatingCity planner prefs slots trafficFor company riders = case (company.officeLat, company.officeLon) of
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
                  everyoneInSlot = [(nodeOf Map.! r.riderId, r.riderId) | r <- riders, (slotIndex morning <$> dirOf morning r) == Just wave]
                  inTime limits = fillInTime planner (drivingOf morning) merchantOperatingCity limits (nodeAt morning) kind
                  thoseOf ids = [x | x@(_, rid) <- everyoneInSlot, rid `elem` ids]
                  wants rid = Map.lookup (riderOfLeg rid) prefs
              -- preferences first: those who prefer a vehicle smaller than the largest ride together in it, when enough of them
              -- can (its fewest riders), within preferenceExtraRideShare; those ops gave it to ride in it however few they are
              -- and however much longer. The rest are planned with everyone else
              preferred <- forM (dropLastVehicle (RP.availableVehicles planner)) $ \v -> do
                let xs = [x | x@(_, rid) <- everyoneInSlot, (fst <$> wants rid) == Just v.vehicleKind]
                    vLim = lim {RP.limitSeats = v.vehicleSeats, RP.limitMinSeats = v.vehicleMinSeats, RP.limitExtraRide = planner.preferenceExtraRideShare}
                (grouped, unplaced) <- if null xs then pure ([], []) else inTime vLim (\l -> RP.fillShuttlesWith l (matrixOf morning) kind xs)
                let given = [x | x@(_, rid) <- xs, rid `elem` unplaced, maybe False snd (wants rid)]
                (own, _) <- if null given then pure ([], []) else inTime vLim {RP.limitMinSeats = 1, RP.limitExtraRide = 1e9} (\l -> RP.fillShuttlesWith l (matrixOf morning) kind given)
                pure ([(ps, planner.preferenceExtraRideShare) | (ps, _) <- grouped] <> [(ps, 1e9) | (ps, _) <- own], grouped <> own)
              let preferredRuns = concatMap snd preferred
                  onPreferred = concatMap snd preferredRuns
                  slotRiders = [x | x@(_, rid) <- everyoneInSlot, rid `notElem` onPreferred]
              (shared, alone) <- inTime lim (\l -> RP.fillWithAutos l (matrixOf morning) kind slotRiders)
              -- nobody is left off: whoever has no one to share with goes in an auto of their own, and from further than the
              -- longest ride straight to the office
              (own, tooFar) <- if null alone then pure ([], []) else inTime lim {RP.limitSeats = lim.limitAutoSeats, RP.limitMinSeats = 1} (\l -> RP.fillShuttlesWith l (matrixOf morning) kind (thoseOf alone))
              let straight = [([p], ids) | (p, rids) <- Map.toList (Map.fromListWith (flip (<>)) [(p, [rid]) | (p, rid) <- thoseOf tooFar]), ids <- chunksOf (max 1 lim.limitSeats) rids]
              unless (null alone) $ logInfo ("Corporate shuttle: " <> company.name <> ": " <> show (length alone) <> " riders " <> show kind <> " with nobody to share with, in autos of their own")
              -- a vehicle for one only for whom no other run can take, however much longer the rest ride for it (within
              -- loneRideExtraSecs)
              let apartYet = shared <> own <> straight
                  together = RP.shareLoneRides lim {RP.limitExtraSecs = planner.rules.loneRideExtraSecs} (matrixOf morning) kind slotRiders apartYet
                  -- seats filled: half-empty runs going the same way are joined into one (a preference group too, unless ops gave
                  -- its riders their vehicle), their riders riding up to loneRideExtraSecs longer as for a lone rider (a share of
                  -- a short ride is less than one more stop takes)
                  givenPaths = [ps | (ps, share) <- concatMap fst preferred, share >= 1e9]
                  (givenRuns, softRuns) = partition ((`elem` givenPaths) . fst) preferredRuns
                  slotRuns = RP.mergeRuns lim {RP.limitExtraSecs = planner.rules.loneRideExtraSecs} (matrixOf morning) kind (together <> softRuns) <> givenRuns
                  -- the runs shared with a lone rider or joined: the longer ride counts for them when they are driven
                  stretched = [ps | (ps, _) <- slotRuns, ps `notElem` map fst apartYet, ps `notElem` map fst preferredRuns]
              pure ((morning, wave), kind, slotRuns, stretched, [((kind, ps), share) | (ps, share) <- concatMap fst preferred])
            let shuttlesOf = [((kind, ns), (slot, ids)) | (slot, kind, shs, _, _) <- filled, (ns, ids) <- shs]
                routes = Map.toList (Map.fromListWith (flip (<>)) [(k, [v]) | (k, v) <- shuttlesOf])
                -- the routes someone who would be alone shares, or joined from half-empty runs: their riders may ride
                -- loneRideExtraSecs longer
                forLone = Set.fromList [(kind, ps) | (_, kind, _, stretched, _) <- filled, ps <- stretched]
                -- the routes planned to give riders their vehicle: their riders may ride longer (preferenceExtraRideShare, or as
                -- long as it takes when ops gave it to them)
                shareOf route = fromMaybe planner.rules.extraRideShare (lookup route (concat [shares | (_, _, _, _, shares) <- filled]))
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
                          longest = max (direct * (1 + shareOf (kind, ps))) (if Set.member (kind, ps) forLone then direct + planner.rules.loneRideExtraSecs / 60 else 0)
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
          -- a stop is its place: two routes at one place share the stop, and its code is made from where it is, so the
          -- same place keeps the same code in every plan (a recompute, a new feed and GIMS all agree on what a code means)
          spotKey (point, _, _, _) = (round (point.lat * 1e5) :: Integer, round (point.lon * 1e5) :: Integer)
          stopCodeOf st = let (la, lo) = spotKey st in "CORP_" <> org <> "_" <> show la <> "_" <> show lo
      now <- getCurrentTime
      pure . (,[]) $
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

-- | Every company's routes for its riders (the base plan and a trial plan alike). Once a base is saved from GIMS its routes
-- are locked: a route stays as it is unless a rider the base no longer fits (a new rider, or one whose place or time
-- changed: baseStopOf, walked along the roads) rides it or has their place near one of its stops (farthestPickupMeters). Only those routes' riders
-- and the changed riders are planned again, each only the way that changed, so a change moves nobody far from it and its
-- maps calls are only its own. With no base saved everyone is planned. notYet: riders who have not subscribed: kept where
-- the base fits them, never planned again (they change no route) until they subscribe.
planCompanies :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> RP.PlannerConfig -> Text -> Preferences -> Set.Set Text -> [(DPassOrganization.PassOrganization, [Rider])] -> Environment.Flow (Plan, [Unserved])
planCompanies config merchantOperatingCity planner units prefs notYet ridersByCompany = do
  -- the city's two slots each way, from everyone's times: the same two filters for every company and day
  let everyone = concatMap snd ridersByCompany
      slots = DaySlots {morningSlots = RP.twoSlots planner.rules (mapMaybe (.toOffice) everyone), eveningSlots = RP.twoSlots planner.rules (mapMaybe (.fromOffice) everyone)}
  -- the traffic each way is the next weekday's at the first slot (to the office: morningLeadMinutes before it)
  timeDiff <- SShuttleConfig.cityTimeDiff merchantOperatingCity.id
  now <- getCurrentTime
  let trafficFor morning = case (if morning then slots.morningSlots else slots.eveningSlots) of
        t : _ -> Just Traffic {departAt = nextDeparture timeDiff now (if morning then t - planner.rules.morningLeadMinutes else t), unitsKey = units}
        [] -> Nothing
  savedCopy :: Maybe BaseCopy <- Redis.safeGet (baseCopyKey merchantOperatingCity.id)
  -- the base locks its routes only while the settings are the ones it was planned with: a settings change (walking
  -- distance, vehicles, ride limits) plans every route again
  let copy = mfilter (\c -> maybe False ((":" <> plannerKey planner <> ":") `T.isInfixOf`) c.copyPlanKey) savedCopy
  when (isJust savedCopy && isNothing copy) $ logInfo "Corporate shuttle: the settings changed since the base was saved: every route is planned again"
  (base, fitting) <- case copy of
    Nothing -> pure ([], Set.empty)
    Just c -> do
      interests <- corporateInterests merchantOperatingCity
      saved <- (.savedPlan) <$> putTogether config merchantOperatingCity interests c
      -- each rider's walk to their base stop, along the roads (asked for once: roadWalks keeps it)
      let candidates = [((w, r.riderId), (placeOn w r, stopAt)) | r <- everyone, w <- riderWays r, Just stopAt <- [baseStopOf planner c r w]]
      walks <- roadWalks merchantOperatingCity (map snd candidates)
      pure (saved, Set.fromList [k | ((k, _), metres) <- zip candidates walks, metres <= planner.walkMeters])
  let -- a rider waiting to subscribe rides only the ways the base fits them
      fitsOnly r = r {toOffice = r.toOffice <* guard (Set.member (True, r.riderId) fitting), fromOffice = r.fromOffice <* guard (Set.member (False, r.riderId) fitting)}
      waiting r = isJust copy && Set.member r.riderId notYet && any (\w -> Set.notMember (w, r.riderId) fitting) (riderWays r)
      waitingUnserved = [Unserved r.riderId "WAITING_FOR_SUBSCRIPTION" "Planned once they subscribe" | r <- everyone, waiting r]
  results <- forM ridersByCompany $ \(c, rs0) -> do
    let rs = [r' | r <- rs0, let r' = if waiting r then fitsOnly r else r, not (null (riderWays r'))]
        (kept, toPlan) = if isJust copy then lockedRoutes planner fitting [b | b@(r, _) <- base, r.passOrganizationId == c.id] rs else ([], rs)
    unless (isNothing copy) $ logInfo ("Corporate shuttle: " <> c.name <> ": " <> show (length kept) <> " base routes kept, " <> show (length toPlan) <> " riders planned again")
    if null toPlan
      then pure (kept, [])
      else
        withTryCatch "shuttleRoutes:planCompany" (planCompany config merchantOperatingCity planner prefs slots trafficFor c toPlan) >>= \case
          Right (planned, unserved) -> pure (kept <> freshCodes (orgCode c.name) kept planned, unserved)
          Left err -> do
            logError ("Corporate shuttle: could not plan " <> c.name <> "'s routes: " <> show err)
            pure (kept, [Unserved r.riderId "PLANNING_FAILED" ("Planning " <> c.name <> "'s routes failed") | r <- toPlan])
  pure (concatMap fst results, waitingUnserved <> concatMap snd results)

-- | The base routes kept as they are, and the riders to plan again (each only the ways to plan again; the base keeps the
-- other way). See planCompanies.
-- fitting: the ways and riders the base still fits.
lockedRoutes :: RP.PlannerConfig -> Set.Set (Bool, Text) -> Plan -> [Rider] -> (Plan, [Rider])
lockedRoutes planner fitting base riders = (kept, replanned)
  where
    changed = Set.fromList [(w, r.riderId) | r <- riders, w <- riderWays r, Set.notMember (w, r.riderId) fitting]
    placeOfRider = Map.fromList [(r.riderId, r) | r <- riders]
    near w st = or [RP.metersBetween (placeOn w r) (Maps.LatLong st.lat st.lon) <= planner.rules.farthestPickupMeters | (cw, rid) <- Set.toList changed, cw == w, Just r <- [Map.lookup rid placeOfRider]]
    wayOf route = route.routeKind == "TO_OFFICE"
    touched (route, _) =
      let w = wayOf route
       in any (\rid -> Set.member (w, rid) changed) (ridersOnRoute route) || any (\st -> not st.isOffice && near w st) route.stops
    (moved, kept) = partition touched base
    again = changed <> Set.fromList [(wayOf route, rid) | (route, _) <- moved, rid <- ridersOnRoute route]
    replanned =
      [ r {toOffice = if Set.member (True, r.riderId) again then r.toOffice else Nothing, fromOffice = if Set.member (False, r.riderId) again then r.fromOffice else Nothing}
        | r <- riders,
          any (\w -> Set.member (w, r.riderId) again) (riderWays r)
      ]

-- | The ways the rider rides (True: to the office).
riderWays :: Rider -> [Bool]
riderWays r = [w | (w, Just _) <- [(True, r.toOffice), (False, r.fromOffice)]]

-- | Where the rider's base stop that way is, when it may still fit them: on a trip of the base slot nearest their time and
-- within the slot gap of it, and no further than a walk in a straight line (the walk along the roads, never shorter, is
-- asked for only then: roadWalks). Nothing: the base does not fit them that way.
baseStopOf :: RP.PlannerConfig -> BaseCopy -> Rider -> Bool -> Maybe Maps.LatLong
baseStopOf planner copy r toOffice = do
  wanted <- if toOffice then r.toOffice else r.fromOffice
  (_, p) <- find (\(w, x) -> w == toOffice && x.rider == r.riderId) copy.copyRiders
  t <- find ((== p.plannedTrip) . (.tripId)) copy.copyTrips
  leg <- TS.legAt p.stop t
  let stopAt = Maps.LatLong leg.atStop.lat leg.atStop.lon
  guard (slotFits planner copy t wanted)
  guard (RP.metersBetween (placeOn toOffice r) stopAt <= planner.walkMeters)
  pure stopAt

-- | Walks along the roads between places and stops, in metres: Google's walking route (else OSRM's, walkDistances), each
-- kept as long as the base, so a rider's walk to their base stop is asked for once and not at every plan or check.
roadWalks :: DMOC.MerchantOperatingCity -> [(Maps.LatLong, Maps.LatLong)] -> Environment.Flow [Double]
roadWalks _ [] = pure []
roadWalks merchantOperatingCity pairs = do
  let keyOf (a, b) = "CorporateShuttle:BaseWalk:" <> merchantOperatingCity.id.getId <> ":" <> baseWalkSpot a <> "|" <> baseWalkSpot b
  kept :: [Maybe Double] <- forM pairs (Redis.safeGet . keyOf)
  let missing = nubOrdOn keyOf [pair | (pair, Nothing) <- zip pairs kept]
  asked <- if null missing then pure [] else walkDistances (Just ("CorporateShuttle:GoogleUnits:baseWalks:" <> merchantOperatingCity.id.getId)) merchantOperatingCity missing
  forM_ (zip missing asked) $ \(pair, metres) -> Redis.setExp (keyOf pair) metres savedBaseTtl
  let found = Map.fromList [(keyOf pair, metres) | (pair, metres) <- zip missing asked]
  pure [fromMaybe (Map.findWithDefault (1 / 0) (keyOf pair) found) known | (pair, known) <- zip pairs kept]

-- | A place in a walk's key, to about a metre.
baseWalkSpot :: Maps.LatLong -> Text
baseWalkSpot q = show (round (q.lat * 1e5) :: Integer) <> "," <> show (round (q.lon * 1e5) :: Integer)

-- | The trip's slot is the one of its company's base slots that way nearest the time, and within the slot gap of it.
slotFits :: RP.PlannerConfig -> BaseCopy -> TS.ShuttleTripStops -> Int -> Bool
slotFits planner copy t wanted =
  abs (t.slot - wanted) <= planner.rules.slotGapMinutes
    && all (\s -> abs (t.slot - wanted) <= abs (s - wanted)) [x.slot | x <- copy.copyTrips, x.company == t.company, x.toOffice == t.toOffice]

-- | The rider's place one way (the planner's: their stop when they have one, else their home that way).
placeOn :: Bool -> Rider -> Maps.LatLong
placeOn toOffice r = if toOffice then r.home else r.eveningHome

-- | The newly planned routes under route codes the kept routes do not use (their trip ids follow): the planner numbers a
-- company's routes from 1, as if it planned all of them.
freshCodes :: Text -> Plan -> Plan -> Plan
freshCodes org kept planned = zipWith rename (filter (`Set.notMember` used) ["CORP-" <> org <> "-" <> show n | n <- [1 :: Int ..]]) planned
  where
    used = Set.fromList [r.routeCode | (r, _) <- kept]
    rename code (r, rows) =
      let re t = maybe t (code <>) (T.stripPrefix r.routeCode t)
       in ( r {routeCode = code, tripSlots = Map.mapKeys re r.tripSlots, tripRiders = Map.mapKeys (\(t, d) -> (re t, d)) r.tripRiders},
            [row {DPlanTrip.routeCode = code, DPlanTrip.tripId = re row.tripId} | row <- rows]
          )

-- | A request answered from the base alone (no planning): each way the rider rides, the base trip whose stop is nearest the
-- place they asked for, within a walk of it along the roads (Google's walking route: roadWalks; the straight line only
-- picks the stops worth asking about, the nearest few), of the base slot nearest their time (slotFits), with a seat free.
-- Nothing that way: no base stop is near enough, only planning can serve them there. Nothing at all: no base is saved.
nearbyBaseLegs :: DMOC.MerchantOperatingCity -> DShuttleInterest.ShuttleInterest -> Environment.Flow (Maybe [(Bool, Maybe (TS.ShuttleTripStops, TS.TripStop, Int))])
nearbyBaseLegs merchantOperatingCity row = do
  copy :: Maybe BaseCopy <- Redis.safeGet (baseCopyKey merchantOperatingCity.id)
  forM copy $ \c -> do
    planner <- getPlannerConfig merchantOperatingCity
    places <- Places.load row
    let rides w = row.tripType == DShuttleInterest.ROUND_TRIP || row.tripType == (if w then DShuttleInterest.TO_OFFICE else DShuttleInterest.TO_HOME)
        minutesOf t = todHour t * 60 + todMin t
        wantedOf w = minutesOf <$> (if w then row.pickupTime else row.dropTime)
        placeOf w = Places.pointOf (if w then DShuttleTrip.MORNING else DShuttleTrip.EVENING) places
        seated w t = length [() | (x, p) <- c.copyRiders, x == w, p.plannedTrip == t.tripId, p.rider /= row.personId.getId]
        candidates w wanted =
          take nearbyStopsAsked . sortOn fst $
            [ ((straight, abs (t.slot - wanted)), (t, st))
              | t <- c.copyTrips,
                t.toOffice == w,
                t.company == row.passOrganizationId.getId,
                slotFits planner c t wanted,
                seated w t < planner.seats,
                st <- t.calls,
                not st.office,
                isJust (TS.legAt st.code t),
                let straight = RP.metersBetween (placeOf w) (Maps.LatLong st.lat st.lon),
                straight <= planner.walkMeters
            ]
    forM [(w, wanted) | w <- [True, False], rides w, Just wanted <- [wantedOf w]] $ \(w, wanted) -> do
      let options = map snd (candidates w wanted)
      walks <- roadWalks merchantOperatingCity [(placeOf w, Maps.LatLong st.lat st.lon) | (_, st) <- options]
      let walkable = sortOn fst [(metres, (t, st, round metres :: Int)) | ((t, st), metres) <- zip options walks, metres <= planner.walkMeters]
      pure (w, snd <$> listToMaybe walkable)

-- | How many of the base stops nearest a request (in a straight line) are walked to along the roads, at most, each way.
nearbyStopsAsked :: Int
nearbyStopsAsked = 3

-- | Each run with its number among the runs of the same slot (1, 2, ...).
numbered :: Eq a => [(a, b)] -> [((a, b), Int)]
numbered runs = [(run, 1 + length (filter ((== fst run) . fst) (take i runs))) | (i, run) <- zip [0 ..] runs]

-- | The interests of the riders coming: with requireSubscription, the subscribed ones (they set a start date); else every
-- form (the form is the rider's confirmation).
comingInterests :: DRC.CorporateShuttleConfig -> [DShuttleInterest.ShuttleInterest] -> Environment.Flow [DShuttleInterest.ShuttleInterest]
comingInterests shuttleCfg interests
  | not shuttleCfg.requireSubscription = pure interests
  | otherwise = pure (filter (isJust . (.startDate)) interests)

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
refill :: RP.PlannerConfig -> IntMap.IntMap Draft -> (Int, Text) -> IntMap.IntMap Draft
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
insertStop :: RP.PlannerConfig -> Draft -> PlannedStop -> [Text] -> Maybe (Double, Draft -> Draft)
insertStop planner d st rs
  | any ((== st.stopCode) . (.stopCode)) d.draftStops =
    Just (0, \x -> x {draftStops = [if s.stopCode == st.stopCode then s {stopRiders = nubOrd (s.stopRiders <> rs)} else s | s <- x.draftStops]})
  | lo > hi || fromIntegral lastMin * 60 + d.draftExtraSecs + extra > planner.maxRideSecs = Nothing
  | otherwise =
    Just (best, \x -> x {draftStops = take pos x.draftStops <> [st {stopRiders = rs}] <> drop pos x.draftStops, draftExtraSecs = x.draftExtraSecs + extra, draftGrown = True})
  where
    sts = d.draftStops
    n = length sts
    lo = if maybe False (.isOffice) (listToMaybe sts) then 1 else 0
    hi = if maybe False (.isOffice) (lastMay sts) then n - 1 else n
    (best, pos) = RP.cheapestInsertion [Maps.LatLong s.lat s.lon | s <- sts] lo hi (Maps.LatLong st.lat st.lon)
    lastMin = maybe 0 (.minutesFromStart) (lastMay d.draftRoute.stops)
    secsPerMeter = if d.draftRoute.distanceMeters > 0 && lastMin > 0 then fromIntegral lastMin * 60 / fromIntegral d.draftRoute.distanceMeters else 0.18
    extra = best * 1.3 * secsPerMeter + planner.stopSecs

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

-- | Every interest-form rider of the city with their shuttle subscription: subscribed from their start date (a rider
-- without one has not subscribed). For a service date and session, per trip: COMING (subscribed by that date and riding
-- that session that day), CANCELLED (cancelled that trip), PAUSED (paused the shuttle that date), NOT_SCHEDULED
-- (subscribed but not riding it), NOT_SUBSCRIBED; with the trip's route once the session is planned. Without a date:
-- COMING once subscribed, else NOT_SUBSCRIBED. A city that does not require a subscription counts every form as
-- subscribed. The pass fields are the rider's latest pass term, if any.
getShuttleInterestSubscriptions :: Id.ShortId DMerchant.Merchant -> Context.City -> Maybe Day -> Maybe DShuttleTrip.ShuttleSession -> Environment.Flow ShuttleInterestAPI.ShuttleSubscriptionListResp
getShuttleInterestSubscriptions merchantShortId opCity mbServiceDate mbSession = do
  merchantOperatingCity <- findCity merchantShortId opCity
  companies <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id DPassType.RegularPass
  interests <- map (Places.sessionView DShuttleTrip.MORNING) . concat <$> forM companies (allForms merchantOperatingCity)
  employeeNames <- getEmployeeNames interests
  terms <- inParallel (\i -> (i,) <$> latestTerm i.personId) interests
  shuttleCfg <- SShuttleConfig.getShuttleConfig merchantOperatingCity.id
  let tripOf = (,) <$> mbServiceDate <*> mbSession
      -- confirmed for the date: subscribed by then (their start date), or just the form when the city does not require a
      -- subscription
      confirmedOn date i = TripRules.startedOn date i || not shuttleCfg.requireSubscription
  trips <- maybe (pure []) (\(date, session) -> Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession merchantOperatingCity.id date session) tripOf
  finalised <- maybe (pure False) (\(date, session) -> isFinalised merchantOperatingCity.id date session) tripOf
  let companyNames = Map.fromList [(company.id, company.name) | company <- companies]
      tripByPerson = Map.fromList [(t.personId, t) | t <- trips]
      attendanceOf i = case tripOf of
        Just (date, session)
          | Just t <- Map.lookup i.personId tripByPerson, t.status == DShuttleTrip.CANCELLED -> "CANCELLED"
          | TripRules.pausedOn date i -> "PAUSED"
          | confirmedOn date i, ridesOn date session i -> "COMING"
          | confirmedOn date i -> "NOT_SCHEDULED"
          | otherwise -> "NOT_SUBSCRIBED"
        Nothing
          | isJust i.startDate || not shuttleCfg.requireSubscription -> "COMING"
          | otherwise -> "NOT_SUBSCRIBED"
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
                ShuttleInterestAPI.attendance = attendanceOf i,
                -- the start date the rider subscribed from (a pass term's, for one bought before start dates)
                ShuttleInterestAPI.startDate = show <$> (i.startDate <|> ((.startDate) <$> term)),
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

-- | Every current interest form of the company as the shuttle runs on it (none is left out of the plan): a change still
-- waiting for ops, or rejected, is not ridden yet, so the rider is on the form ops approved before (SShuttleConfig.inEffect).
allInterests :: DMOC.MerchantOperatingCity -> DPassOrganization.PassOrganization -> Environment.Flow [DShuttleInterest.ShuttleInterest]
allInterests merchantOperatingCity company = map inEffectRow <$> allInterestForms merchantOperatingCity company

-- | allInterests with each rider's places, both ways (SharedLogic.CorporateShuttle.Places): the approved ones while a
-- change waits for ops.
allForms :: DMOC.MerchantOperatingCity -> DPassOrganization.PassOrganization -> Environment.Flow [(DShuttleInterest.ShuttleInterest, Places.Places)]
allForms merchantOperatingCity company = map SShuttleConfig.inEffect <$> (Places.loadAll =<< allInterestForms merchantOperatingCity company)

-- | SShuttleConfig.inEffect for code that reads none of the rider's places: their commute, days and status.
inEffectRow :: DShuttleInterest.ShuttleInterest -> DShuttleInterest.ShuttleInterest
inEffectRow i = fst (SShuttleConfig.inEffect (i, Places.fromColumns i))

-- | Every interest form of the company as the riders last sent it, read page by page: what ops review.
allInterestForms :: DMOC.MerchantOperatingCity -> DPassOrganization.PassOrganization -> Environment.Flow [DShuttleInterest.ShuttleInterest]
allInterestForms merchantOperatingCity company = go 0
  where
    pageSize = 1000
    go offset = do
      page <- QShuttleInterest.findAllByMerchantOperatingCityIdAndPassOrganizationId (Just pageSize) (Just offset) merchantOperatingCity.id company.id
      if length page < pageSize then pure page else (page <>) <$> go (offset + pageSize)

-- | The employees, from their forms: their saved pickup exactly as they chose it, their times on the legs they asked for.
ridersOf :: [(DShuttleInterest.ShuttleInterest, Places.Places)] -> [Rider]
ridersOf interests =
  sortOn
    (.riderId)
    [ Rider
        { riderId = interest.personId.getId,
          -- a rider with a stop (picked from GIMS, or planned for them) is planned there, so their stop stays put; each
          -- way at its own place
          home = Places.pointOf DShuttleTrip.MORNING places,
          eveningHome = Places.pointOf DShuttleTrip.EVENING places,
          toOffice = if interest.tripType /= DShuttleInterest.TO_HOME then minutesOf <$> interest.pickupTime else Nothing,
          fromOffice = if interest.tripType /= DShuttleInterest.TO_OFFICE then minutesOf <$> interest.dropTime else Nothing,
          riderDays = days
        }
      | (interest, places) <- interests,
        -- only riders whose stop request ops approved are planned
        SShuttleConfig.isPlannable interest,
        let days = nubOrd (map (T.toLower . show) interest.daysOfWeek),
        not (null days)
    ]
  where
    minutesOf t = todHour t * 60 + todMin t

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
-- the city's requireSubscription only those subscribed by then (their start date); else every form, the form being the
-- confirmation. A term only gives the pickup stop the rider chose.
enrolledOn :: DRC.CorporateShuttleConfig -> Day -> [DShuttleInterest.ShuttleInterest] -> Environment.Flow [(DShuttleInterest.ShuttleInterest, Maybe DPurchasedPassPayment.PurchasedPassPayment)]
enrolledOn shuttleCfg date interests = do
  terms <- inParallel (\i -> (i,) . find (covers date) <$> QPurchasedPassPayment.findAllByPersonIdAndStatuses (Just 5) Nothing i.personId [DPurchasedPass.Active, DPurchasedPass.PreBooked]) interests
  pure [x | x@(i, _) <- terms, TripRules.startedOn date i || not shuttleCfg.requireSubscription]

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
  -- one close at a time: the control centre polls every few seconds and each poll must not queue another run behind
  -- the session lock (they pile up and hold it, so recompute and reset wait on them)
  when (not done && maybe False (<= now) cutoff) $
    fork "corporateShuttle:closeWindow" $
      Redis.whenWithLockRedis ("CorporateShuttle:Closing:" <> cityId.getId <> ":" <> show serviceDate <> ":" <> show session) 300 $
        finaliseSession cityId serviceDate session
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
  interests <- filter (ridesOn date session) . map (Places.sessionView session) <$> corporateForms merchantOperatingCity
  riders <- enrolledOn shuttleCfg date interests
  -- the stop ops moved a rider to for this date and session wins over their own
  opsStops <- dayStopsOf merchantOperatingCity.id date session
  pure
    ( Set.fromList [i.personId.getId | (i, _) <- riders],
      Map.union opsStops (Map.fromList [(i.personId.getId, stop) | (i, term) <- riders, Just stop <- [i.stopCode <|> (term >>= (.sourceStopCode))]])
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
  mbRow <- QShuttleInterest.findByPrimaryKey personId
  interest <- mfilter (ridesOn date session) <$> forM mbRow (\row -> Places.sessionView session . SShuttleConfig.inEffect . (row,) <$> Places.load row)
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
  fare <- maybe (pure Nothing) Trips.seatFareOf mbTrip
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
            viewDriverRide = driverRide,
            viewFare = fare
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
            viewDriverRide = driverRide,
            viewFare = fare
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
  cfg <- replanConfigOf merchantOperatingCity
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

-- | A closed session ops have not confirmed in time is confirmed on the city's default plan (planner.defaultPlan). Nothing when its window is still
-- open, or it is confirmed.
confirmDefaultPlan :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow ()
confirmDefaultPlan cityId date session = do
  confirmed <- isJust <$> finalisedPlan cityId date session
  closed <- isFinalised cityId date session
  when (closed && not confirmed) $ do
    merchantOperatingCity <- QMerchantOperatingCity.findById cityId >>= fromMaybeM (InvalidRequest ("City not found: " <> cityId.getId))
    cfg <- replanConfigOf merchantOperatingCity
    void $ confirmSession merchantOperatingCity date session (selectedPlanOf cfg) "by itself, ops had not in time"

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
  planKey <- planKeyNow merchantOperatingCity
  -- for a date: its morning and evening plans (each fixed once its window closed), as one feed
  published <-
    filter (not . null . snd) <$> case mbServiceDate of
      Just date -> concat <$> mapM (sessionPlan config merchantOperatingCity date) [DShuttleTrip.MORNING, DShuttleTrip.EVENING]
      Nothing -> planCity config merchantOperatingCity (fromMaybe False mbSubscribedOnly)
  when (null published) $ throwError $ InvalidRequest "There are no routes to publish yet: no interest forms, or no company office set"
  -- the base feed: who was planned on which trip is kept, for when ops have edited it and it is read back from GIMS
  when (isNothing mbServiceDate && mbSubscribedOnly /= Just True) $ do
    Redis.setExp (baseDraftKey merchantOperatingCity.id) published savedBaseTtl
    Redis.setExp (baseDraftPlanKey merchantOperatingCity.id) planKey savedBaseTtl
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

-- | Riders ops approved at their own location get the home-side stop the published plan gave them each way (it stays
-- approved: ops approved the location; the planner only names its stop). A rider dropped in the evening where they are
-- picked up has one stop both ways; one dropped elsewhere a stop each way. A way the plan does not serve keeps its stop.
assignNewStops :: DMOC.MerchantOperatingCity -> Plan -> Environment.Flow ()
assignNewStops merchantOperatingCity published = do
  interests <- QShuttleInterest.findAllByMerchantOperatingCityId Nothing Nothing merchantOperatingCity.id
  now <- getCurrentTime
  let stopOf dir rider = listToMaybe [st | (r, _) <- published, dir `elem` map snd (Map.elems r.tripSlots), st <- r.stops, not st.isOffice, rider `elem` st.stopRiders]
      asStop st = Places.Stop {code = st.stopCode, name = st.name, lat = st.lat, lon = st.lon}
      ownLocation i = i.stopRequestType == Just DShuttleInterest.CUSTOM_LOCATION && i.stopStatus == Just DShuttleInterest.APPROVED
  forM_ (filter ownLocation interests) $ \i -> do
    places <- Places.load i
    let morning = asStop <$> stopOf (sessionDirection DShuttleTrip.MORNING) i.personId.getId
        evening = asStop <$> stopOf (sessionDirection DShuttleTrip.EVENING) i.personId.getId
        (morningStop, eveningStop)
          | Places.sameHome places = let both = morning <|> evening in (both <|> places.morningStop, both <|> places.eveningStop)
          | otherwise = (morning <|> places.morningStop, evening <|> places.eveningStop)
        new = places {Places.morningStop = morningStop, Places.eveningStop = eveningStop}
    when (new /= places) $ do
      Places.save i new
      QShuttleInterest.updateByPrimaryKey (Places.withMorningColumns new i) {DShuttleInterest.updatedAt = now}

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
  cfg <- replanConfigOf merchantOperatingCity
  let cityId = merchantOperatingCity.id
      dir = sessionDirection session
      day = T.toLower (show (dayOfWeek serviceDate))
      recompute = fromMaybe False mbRecompute
  companies <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum cityId DPassType.RegularPass
  -- each rider at their place that way
  interests <- filter (ridesOn serviceDate session) . map (Places.sessionView session) . concat <$> forM (filter (\c -> not (null c.emailDomains)) companies) (allForms merchantOperatingCity)
  tripRows <- Trips.findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId serviceDate session
  let cancelled = Set.fromList [t.personId | t <- tripRows, t.status == DShuttleTrip.CANCELLED]
  runs <- runsOfTrips tripRows
  shuttleCfg <- SShuttleConfig.getShuttleConfig cityId
  let planner = plannerConfigOf shuttleCfg
  subscribed <- enrolledOn shuttleCfg serviceDate interests
  names <- getEmployeeNames (map fst subscribed)
  finalised <- isFinalised cityId serviceDate session
  chosenPlan <- Redis.safeGet (chosenPlanKey cityId serviceDate session)
  fixedNow <- finalisedPlan cityId serviceDate session
  stored0 <- Redis.safeGet (sessionPlansKey cityId serviceDate session)
  -- once confirmed, the chosen plan is the session's as it runs now: ops' ride changes (riders moved, trips retimed or
  -- given another driver, under a new run id) change it in place, not the FR and DR kept from the window's close
  let stored = case (stored0, fixedNow, chosenPlan >>= parsePlan) of
        (Just ps, Just now', Just FR) -> Just ps {fixedPlan = now'}
        (Just ps, Just now', Just DR) -> Just ps {dynamicPlan = now'}
        _ -> stored0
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
  -- the walks to the stops, on every plan
  walkOf <- walksTo merchantOperatingCity [(homeOf i, st) | (i, _) <- subscribed, (r, _) <- base <> fixedP <> dynamicP, st <- r.stops, not st.isOffice, i.personId.getId `elem` st.stopRiders]
  let driveOf = Map.fromList [((key a, key b), v) | ((a, b), v) <- answered]
      direct h o = Map.lookup (case session of DShuttleTrip.MORNING -> (key h, key o); DShuttleTrip.EVENING -> (key o, key h)) driveOf
      companyNames = Map.fromList [(c.id, c.name) | c <- companies]
      legOf :: Plan -> Maps.LatLong -> Text -> Maybe ShuttleInterestAPI.ShuttleAnalysisLeg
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
        planView planner cfg runs "BASE" base base Map.empty (legsIn "BASE") :
        [planView planner cfg runs "FR" base fixedP Map.empty (legsIn "FR") | isJust plans]
          <> [planView planner cfg runs "DR" base dynamicP sources (legsIn "DR") | isJust plans]
      selected = selectedPlanOf cfg
      current = fromMaybe selected (chosenPlan >>= parsePlan)
  pure
    ShuttleInterestAPI.ShuttleAnalysisResp
      { ShuttleInterestAPI.serviceDate = serviceDate,
        ShuttleInterestAPI.session = session,
        ShuttleInterestAPI.finalised = finalised,
        ShuttleInterestAPI.recomputed = isJust plans,
        ShuttleInterestAPI.baselineRoutes = [mkPublishedRoute Nothing (\_ _ -> Nothing) (\_ _ -> Nothing) r ts | (r, ts) <- base],
        ShuttleInterestAPI.recomputedRoutes = [mkPublishedRoute Nothing (\_ _ -> Nothing) (\_ _ -> Nothing) r ts | (r, ts) <- maybe [] (planOf current) plans],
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
planView :: RP.PlannerConfig -> SessionReplanConfig -> Map.Map Text TripRun -> Text -> Plan -> Plan -> Map.Map Text [Text] -> [ShuttleInterestAPI.ShuttleAnalysisLeg] -> ShuttleInterestAPI.ShuttlePlanView
planView planner cfg runs planName base plan sources legs =
  ShuttleInterestAPI.ShuttlePlanView
    { ShuttleInterestAPI.plan = planName,
      ShuttleInterestAPI.routes = [mkPublishedRoute Nothing (\_ _ -> Nothing) (\_ _ -> Nothing) r ts | (r, ts) <- plan],
      ShuttleInterestAPI.routeInfo = rows <> notRun,
      ShuttleInterestAPI.metrics = metrics
    }
  where
    -- the smallest vehicle there is that seats the trip's riders (the settings' auto, sedan and SUV)
    seatsFor n = maybe (dynamicSeatsOf cfg) (.vehicleSeats) (RP.vehicleFor (RP.availableVehicles planner) n)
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
            ShuttleInterestAPI.driverName = (.runDriver) <$> Map.lookup tid runs,
            ShuttleInterestAPI.vehicleNo = (.runVehicle) <$> Map.lookup tid runs,
            ShuttleInterestAPI.runStatus = (.runStatus) <$> Map.lookup tid runs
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

-- | A rider's leg on a plan: the walk from home to their stop (along the streets, at 4.5 km/h) and the ride from
-- the stop to the office (morning) or from the office to the stop (evening), from the route's stop times.
analysisLeg :: DShuttleTrip.ShuttleSession -> PlannedRoute -> Text -> PlannedStop -> Maybe Int -> ShuttleInterestAPI.ShuttleAnalysisLeg
analysisLeg session r tid st mbWalk =
  let walkM = fromMaybe 0 mbWalk
      walkMin = round (fromIntegral walkM / 75 :: Double) :: Int
      (before, after) = break (\s -> not s.isOffice && s.stopCode == st.stopCode) r.stops
      ride = case session of
        DShuttleTrip.MORNING -> (\o -> o.minutesFromStart - st.minutesFromStart) <$> find (.isOffice) (drop 1 after)
        DShuttleTrip.EVENING -> (\o -> st.minutesFromStart - o.minutesFromStart) <$> lastMay (filter (.isOffice) before)
   in ShuttleInterestAPI.ShuttleAnalysisLeg
        { ShuttleInterestAPI.routeCode = r.routeCode,
          ShuttleInterestAPI.tripId = Just tid,
          ShuttleInterestAPI.stopCode = st.stopCode,
          ShuttleInterestAPI.stopName = st.name,
          ShuttleInterestAPI.walkMeters = walkM,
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
            inTime limits = fillInTime planner osrmDriving merchantOperatingCity limits placeOf kind
        (shs, leftOver) <- inTime lim (\l -> RP.fillWithAutos l matrix kind ridersIn)
        -- whoever no shuttle or auto took still rides, in an auto of their own: still their own stop and slot
        (shs2, left2) <- inTime lim {RP.limitSeats = lim.limitAutoSeats, RP.limitMinSeats = 1} (\l -> RP.fillShuttlesWith l matrix kind [(p, rider) | (p, rider) <- ridersIn, rider `elem` leftOver])
        -- but only when no other run can take them
        pure grp {grpShuttles = RP.shareLoneRides lim {RP.limitExtraSecs = planner.rules.loneRideExtraSecs} matrix kind ridersIn (shs <> shs2), grpLeft = left2}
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
    forM_ [sessionKey, sessionPlansKey, chosenPlanKey, droppedStopsKey, cutoffKey, confirmByKey, runsSentKey, dayStopsKey, Trips.noShowKey, Trips.crewKey] $ \k -> void (Redis.del (k cityId serviceDate session))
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
-- each route's road line (a maps call to make) with the stops it goes through. copyPlanKey: the plan its feed was made from
-- (planKeyNow); none when that is not known.
data BaseCopy = BaseCopy {copyPlanKey :: Maybe Text, copyTrips :: [TS.ShuttleTripStops], copyRiders :: [(Bool, TS.RiderPlace)], copyLines :: Map.Map Text RoadLine, copyAt :: UTCTime, copyNotInGims :: [Text]}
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
basePlanned :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> Environment.Flow Plan
basePlanned config merchantOperatingCity = loadBase config merchantOperatingCity >>= maybe (planCity config merchantOperatingCity False) (pure . (.savedPlan))

-- | The base, when it was made from this plan (its key): the routes as GIMS has them, read again once the copy is a day old,
-- with their riders from the forms. Nothing when the base was made from another plan, or is not saved yet.
baseMadeFrom :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> Text -> Environment.Flow (Maybe Plan)
baseMadeFrom config merchantOperatingCity planKey = do
  let copyKey = baseCopyKey merchantOperatingCity.id
  copy :: Maybe BaseCopy <- Redis.safeGet copyKey
  now <- getCurrentTime
  case copy of
    Just known | known.copyPlanKey == Just planKey -> do
      when (diffUTCTime now known.copyAt > 24 * 3600) . void $ refreshBase config merchantOperatingCity
      Redis.expire copyKey savedBaseTtl
      fmap (.savedPlan) <$> loadBase config merchantOperatingCity
    _ -> pure Nothing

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

-- | corporateInterests with each rider's places (allForms).
corporateForms :: DMOC.MerchantOperatingCity -> Environment.Flow [(DShuttleInterest.ShuttleInterest, Places.Places)]
corporateForms merchantOperatingCity = do
  companies <- QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id DPassType.RegularPass
  concat <$> forM (filter (\c -> not (null c.emailDomains)) companies) (allForms merchantOperatingCity)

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
      pure (Right (copy {copyRiders = copy.copyRiders <> others, copyPlanKey = old >>= (.copyPlanKey)}, unplaced))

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
  pure (BaseCopy {copyPlanKey = Nothing, copyTrips = trips, copyRiders = placed, copyLines = Map.fromList roadLines, copyAt = now, copyNotInGims = notInGims}, morningLeft <> eveningLeft)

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
  cfg <- replanConfigOf merchantOperatingCity
  let cityId = merchantOperatingCity.id
  kept <- Redis.safeGet (baseDraftKey cityId)
  -- which plan the base is made from: the draft's, else the one made now
  planKey <- if isJust kept then Redis.safeGet (baseDraftPlanKey cityId) else Just <$> planKeyNow merchantOperatingCity
  handPlaced <- handPlacedOf cityId
  draft <- maybe (planCity config merchantOperatingCity False) (withHandPlacedFor config merchantOperatingCity handPlaced) kept
  let kinds = tripKinds draft
      ridersWay way = map (way == "TO_OFFICE",) (planPlaces (filter (\(r, _) -> way `elem` map snd (Map.elems r.tripSlots)) draft))
      draftLines = Map.fromList [(r.routeCode, RoadLine {lineStops = lineSpots r.stops, lineShape = r.shape, lineMeters = r.distanceMeters}) | (r, _) <- draft]
  (draftTrips, missingIds) <- tripsFromGims config [(tid, (company, toOffice)) | (tid, (company, toOffice, _)) <- kinds] >>= either (throwError . InvalidRequest) pure
  -- GIMS's routes none of the draft's trips reach (a trip's time changed there, or the feed loaded is not the draft) are read
  -- by a trip of theirs: the base is every route GIMS has
  more <- otherGimsTrips config draft (Set.fromList (map (.routeCode) draftTrips))
  let trips = draftTrips <> more
      readCodes = Set.fromList (map (.routeCode) trips)
      routeOfTrip = Map.fromList [(tid, r.routeCode) | (r, _) <- draft, tid <- Map.keys r.tripSlots]
      missing = [tid | tid <- missingIds, maybe True (`Set.notMember` readCodes) (Map.lookup tid routeOfTrip)]
  when (null trips) $ throwError (InvalidRequest ("GIMS serves none of the base trips of " <> config.feedKey <> ": load the base feed into GIMS and commit it first"))
  (placed, unplaced) <- placeOnBase merchantOperatingCity (kinds <> [(t.tripId, (t.company, t.toOffice, t.slot)) | t <- more]) trips (ridersWay "TO_OFFICE" <> ridersWay "FROM_OFFICE") draftLines (nubOrd [r.routeCode | (r, _) <- draft, all (`elem` missing) (Map.keys r.tripSlots)])
  let copy = placed {copyPlanKey = planKey}
  interests <- corporateInterests merchantOperatingCity
  withBaseLock merchantOperatingCity $ do
    before :: Maybe BaseCopy <- Redis.safeGet (baseCopyKey cityId)
    saveBasePlaces True interests copy
    Redis.setExp (baseCopyKey cityId) copy savedBaseTtl
    -- riders not subscribed yet have their stop on the base alone (saveBasePlaces tells the subscribed): those whose stop
    -- moved are told too
    announceBaseStops before copy [i | i <- interests, isNothing i.startDate]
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

-- | A trip of each of the companies' GIMS routes not read yet (readCodes), as GIMS serves it now.
otherGimsTrips :: DIBC.IntegratedBPPConfig -> Plan -> Set.Set Text -> Environment.Flow [TS.ShuttleTripStops]
otherGimsTrips config draft readCodes = do
  baseUrl <- MM.getOTPRestServiceReq config.merchantId config.merchantOperatingCityId
  gimsCodes <- map (\(r :: NandiTypes.RouteInfoNandi) -> T.takeWhileEnd (/= ':') r.id) <$> NandiFlow.getRoutesByGtfsId baseUrl config.feedKey
  -- each company by its route codes' prefix (CORP-<ORG>-), with its office stop
  let companies = nubOrd [(T.dropWhileEnd (/= '-') r.routeCode, (r.passOrganizationId.getId, [st.stopCode | st <- r.stops, st.isOffice])) | (r, _) <- draft]
      wanted = [(code, company) | code <- nubOrd gimsCodes, Set.notMember code readCodes, company <- take 1 [c | (p, c) <- companies, p `T.isPrefixOf` code]]
  examples <- forM wanted $ \(code, (company, offices)) ->
    fmap (\t -> (t.tripId, (company, maybe False (\st -> st.stopCode `elem` offices) (lastMay t.stops)))) <$> NandiFlow.getExampleTrip baseUrl config.feedKey code
  tripsFromGims config (catMaybes examples) >>= \case
    Right (found, _) -> pure found
    Left err -> [] <$ logError ("Corporate shuttle: GIMS routes not in the draft could not be read: " <> err)

-- | Every form's row gets its employee's base route, trip and stop each way (none when they are not on the base, or have not
-- subscribed yet: the base copy holds their place until they do, subscribeToBase). Only those columns are written, and only
-- when they change.
-- announce: the riders whose stop changed are told their new stop (only they: a plan that kept their routes leaves them as they
-- were); one who left the base is not.
saveBasePlaces :: Bool -> [DShuttleInterest.ShuttleInterest] -> BaseCopy -> Environment.Flow ()
saveBasePlaces announce interests copy = allInParallel save interests
  where
    stopNames = Map.fromList [(c.code, c.name) | t <- copy.copyTrips, c <- t.calls]
    routeOf = Map.fromList [(t.tripId, t.routeCode) | t <- copy.copyTrips]
    placeOf = Map.fromList [((way, p.rider), p) | (way, p) <- copy.copyRiders]
    place way i = case Map.lookup (way, i.personId.getId) placeOf of
      Just p -> (Map.lookup p.plannedTrip routeOf, Just p.plannedTrip, Just p.stop)
      Nothing -> (Nothing, Nothing, Nothing)
    save listed = do
      -- the row as it is now: a list can miss one written a moment ago
      i <- fromMaybe listed <$> QShuttleInterest.findByPrimaryKey listed.personId
      let subscribed w = if isJust i.startDate then place w i else (Nothing, Nothing, Nothing)
          morning@(mRoute, mTrip, mStop) = subscribed True
          evening@(eRoute, eTrip, eStop) = subscribed False
      unless ((i.morningRouteId, i.morningTripId, i.morningStopCode) == morning && (i.eveningRouteId, i.eveningTripId, i.eveningStopCode) == evening) $
        QShuttleInterest.updateBaseByPersonId mRoute mTrip mStop eRoute eTrip eStop i.personId
      let newStop = listToMaybe [code | (old, Just code) <- [(i.morningStopCode, mStop), (i.eveningStopCode, eStop)], old /= Just code]
      when announce . forM_ newStop $ \code ->
        withTryCatch "shuttleBase:notify" (QPerson.findById i.personId >>= mapM_ (\person -> Notify.notifyShuttleStopReviewed person True (Just code) (Map.lookup code stopNames))) >>= \case
          Right () -> pure ()
          Left err -> logError ("Corporate shuttle: could not tell " <> i.personId.getId <> " their new stop: " <> show err)

-- | Tells each of the riders their new stop when the new base puts them at another stop than the base before (or puts them
-- on it for the first time).
announceBaseStops :: Maybe BaseCopy -> BaseCopy -> [DShuttleInterest.ShuttleInterest] -> Environment.Flow ()
announceBaseStops before after interests = forM_ interests $ \i ->
  forM_ (moved i.personId.getId) $ \code ->
    withTryCatch "shuttleBase:notifyUnsubscribed" (QPerson.findById i.personId >>= mapM_ (\person -> Notify.notifyShuttleStopReviewed person True (Just code) (Map.lookup code stopNames))) >>= \case
      Right () -> pure ()
      Left err -> logError ("Corporate shuttle: could not tell " <> i.personId.getId <> " their new stop: " <> show err)
  where
    stopsOf c = Map.fromList [((way, p.rider), p.stop) | (way, p) <- c.copyRiders]
    old = maybe Map.empty stopsOf before
    new = stopsOf after
    stopNames = Map.fromList [(c.code, c.name) | t <- after.copyTrips, c <- t.calls]
    moved rider = listToMaybe [code | way <- [True, False], Just code <- [Map.lookup (way, rider) new], Map.lookup (way, rider) old /= Just code]

-- | The rider's place on the saved base each way (True: to the office): route, trip and stop. Before they subscribe their
-- form has none of it (saveBasePlaces); this is where it is.
basePlacesOf :: Id.Id DMOC.MerchantOperatingCity -> Text -> Environment.Flow [(Bool, (Text, Text, Text))]
basePlacesOf cityId rider = do
  copy :: Maybe BaseCopy <- Redis.safeGet (baseCopyKey cityId)
  pure $ case copy of
    Nothing -> []
    Just c ->
      let routeOf = Map.fromList [(t.tripId, t.routeCode) | t <- c.copyTrips]
       in [(way, (route, p.plannedTrip, p.stop)) | (way, p) <- c.copyRiders, p.rider == rider, Just route <- [Map.lookup p.plannedTrip routeOf]]

-- | The rider subscribed: their form gets their base route, trip and stop each way from the saved base, so they ride from
-- their start date.
subscribeToBase :: Id.Id DMOC.MerchantOperatingCity -> Id.Id DPerson.Person -> Environment.Flow ()
subscribeToBase cityId personId =
  Redis.withWaitAndLockRedis ("CorporateShuttle:SaveBase:Lock:" <> cityId.getId) 300 100000 $ do
    copy :: Maybe BaseCopy <- Redis.safeGet (baseCopyKey cityId)
    row <- QShuttleInterest.findByPrimaryKey personId
    forM_ ((,) <$> copy <*> row) $ \(c, i) -> saveBasePlaces False [i] c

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
  cfg <- replanConfigOf merchantOperatingCity
  unless (testModeOf cfg) $ throwError (InvalidRequest "A test window needs planner.testMode in the city's corporateShuttleConfig")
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
  interests <- filter (\i -> isJust i.stopStatus && maybe True ((== i.stopStatus) . Just) mbStatus) . concat <$> forM mine (allInterestForms merchantOperatingCity)
  -- the places each way as the rider asked for them
  forms <- Places.loadAll interests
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
                ShuttleInterestAPI.homePickup = homePickupOf places,
                ShuttleInterestAPI.homeDrop = homeDropOf places,
                ShuttleInterestAPI.status = i.stopStatus,
                ShuttleInterestAPI.reviewNote = i.stopReviewNote,
                ShuttleInterestAPI.reviewedAt = i.stopReviewedAt,
                ShuttleInterestAPI.submittedAt = i.updatedAt
              }
            | (row, places) <- sortOn (Down . (.updatedAt) . fst) forms,
              let i = Places.withMorningColumns places row
          ]
      }

-- | What a request asked for; a form saved before requests were typed: a GIMS stop when it has one.
requestTypeOf :: DShuttleInterest.ShuttleInterest -> Maybe DShuttleInterest.ShuttleStopRequestType
requestTypeOf i = i.stopRequestType <|> Just (if isJust i.stopCode then DShuttleInterest.GIMS_STOP else DShuttleInterest.CUSTOM_LOCATION)

-- | Ops approve or reject a rider's request (their stop, place or commute); the rider is told either way. Approved: the
-- planner plans them on it (at their GIMS stop, or a stop it plans at their own location); rejected: they stay on the form
-- ops approved before, if any, else are not planned until they send a new request.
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
  -- approved with a base stop near enough every way they ride: they join those base trips now (their form's base route,
  -- trip and stop), nothing is planned; with a new stop on a base route passing near them, it is proposed to them; else the
  -- next plan after they subscribe places them, planning again only the routes near them
  -- a stop proposed before is no longer: the request was decided again
  void (Redis.del (proposedStopsKey req.personId.getId))
  joined <- if req.approve then requestFit merchantOperatingCity interest >>= maybe (pure Nothing) (approveFit merchantOperatingCity req.personId.getId) else pure Nothing
  let told = maybe (interest.stopCode, interest.stopName) (\(code, name) -> (Just code, Just name)) joined
  withTryCatch "shuttleStop:notify" (QPerson.findById req.personId >>= mapM_ (\person -> Notify.notifyShuttleStopReviewed person req.approve (fst told) (snd told))) >>= \case
    Right () -> pure ()
    Left err -> logError ("Corporate shuttle: could not tell " <> req.personId.getId <> " about their stop review: " <> show err)
  pure Success

-- | Run GIMS on riders' stop requests before ops review them: the city is planned as if the requests were approved (a
-- trial plan: the routes, the GTFS feed and the base are left as they are), and each rider gets the routes and stop it
-- puts them on, or why it does not serve them. While it is planning it says so (the control centre asks again).
postShuttleInterestStopRequestsGimsCheck :: Id.ShortId DMerchant.Merchant -> Context.City -> ShuttleInterestAPI.ShuttleStopGimsCheckReq -> Environment.Flow ShuttleInterestAPI.ShuttleStopGimsCheckResp
postShuttleInterestStopRequestsGimsCheck merchantShortId opCity req = do
  when (null req.personIds) $ throwError (InvalidRequest "Pick the requests to run GIMS on")
  merchantOperatingCity <- findCity merchantShortId opCity
  config <- findCorpConfig merchantOperatingCity >>= fromMaybeM (InvalidRequest "No corporate shuttle feed is configured for this city")
  let riders = nubOrd (map (.getId) req.personIds)
  -- first the base as it is: every way the rider rides, a base stop near enough, else a new stop on a base trip passing near
  -- them (requestFit); nothing is planned for it
  fits <- fmap catMaybes . forM riders $ \rider ->
    QShuttleInterest.findByPrimaryKey (Id.Id rider) >>= \case
      Just row | row.merchantOperatingCityId == merchantOperatingCity.id -> fmap (rider,) <$> requestFit merchantOperatingCity row
      _ -> pure Nothing
  hasBase <- isJust <$> (Redis.safeGet (baseCopyKey merchantOperatingCity.id) :: Environment.Flow (Maybe BaseCopy))
  let rest = filter (`notElem` map fst fits) riders
  -- with a base saved, a request no base route passes near is not planned here: it would change routes for a rider who may
  -- never subscribe (they are planned with the rest once they subscribe). With no base yet, a trial plan
  (planned, unservedList) <- if null rest || hasBase then pure ([], []) else planTrial config merchantOperatingCity (Set.fromList rest)
  let unserved = Map.fromList (map (\u -> (u.unservedRider, u)) unservedList)
  pure
    ShuttleInterestAPI.ShuttleStopGimsCheckResp
      { ShuttleInterestAPI.results =
          [ ShuttleInterestAPI.ShuttleStopGimsCheckItem
              { ShuttleInterestAPI.personId = Id.Id rider,
                ShuttleInterestAPI.served = True,
                ShuttleInterestAPI.routes =
                  [ ShuttleInterestAPI.ShuttleStopGimsRoute
                      { ShuttleInterestAPI.routeCode = o.offerRoute,
                        ShuttleInterestAPI.routeName = o.offerRouteName,
                        ShuttleInterestAPI.stopCode = o.offerCode,
                        ShuttleInterestAPI.stopName = o.offerName,
                        ShuttleInterestAPI.slots = [minutesToHHMM o.offerSlot]
                      }
                    | (_, x) <- fit,
                      let o = offerOf x
                  ],
                -- NEAR_BASE_STOP: a stop on the base as it is, every way; NEW_STOP_ON_ROUTE: a new stop on a base route passing
                -- near them (that route alone is planned again once they subscribe); detail: the longest walk, in metres
                -- along the roads
                ShuttleInterestAPI.reason = Just (if all (either (const True) (const False) . snd) fit then "NEAR_BASE_STOP" else "NEW_STOP_ON_ROUTE"),
                ShuttleInterestAPI.detail = Just (show (maximum (0 : [(offerOf x).offerWalk | (_, x) <- fit])))
              }
            | (rider, fit) <- fits
          ]
            <> [ ShuttleInterestAPI.ShuttleStopGimsCheckItem
                   { ShuttleInterestAPI.personId = Id.Id rider,
                     ShuttleInterestAPI.served = not (null routes),
                     ShuttleInterestAPI.routes = routes,
                     -- a rider served only some of the way (one slot, one direction) keeps the planner's reason for the rest
                     ShuttleInterestAPI.reason = (.unservedReason) <$> u <|> (if null routes then Just (if hasBase then "NO_ROUTE_NEARBY" else "NOT_PLANNED") else Nothing),
                     ShuttleInterestAPI.detail = (.unservedDetail) <$> u
                   }
                 | rider <- rest,
                   let routes = gimsRoutesOf planned rider
                       u = Map.lookup rider unserved
               ]
      }

-- | A stop the rider could ride from one way, on a base trip: one of its stops (a base stop near enough), or a new one on its
-- way (stopOffers); where it is, and the walk to it in metres along the roads.
data StopOffer = StopOffer {offerRoute :: Text, offerRouteName :: Text, offerTrip :: Text, offerSlot :: Int, offerCode :: Text, offerName :: Text, offerLat :: Double, offerLon :: Double, offerWalk :: Int}
  deriving (Generic, Show, Eq, ToJSON, FromJSON)

-- | A base stop near enough, as a StopOffer; a new stop as it is.
offerOf :: Either (TS.ShuttleTripStops, TS.TripStop, Int) StopOffer -> StopOffer
offerOf = either (\(t, st, m) -> StopOffer {offerRoute = t.routeCode, offerRouteName = routeName (callStops t), offerTrip = t.tripId, offerSlot = t.slot, offerCode = st.code, offerName = st.name, offerLat = st.lat, offerLon = st.lon, offerWalk = m}) identity

-- | Where the rider would ride each way they ride: a base stop near enough (Left: nearbyBaseLegs), else a new stop on a base
-- trip passing near them (Right: stopOffers). Nothing: no base is saved, or a way has neither.
requestFit :: DMOC.MerchantOperatingCity -> DShuttleInterest.ShuttleInterest -> Environment.Flow (Maybe [(Bool, Either (TS.ShuttleTripStops, TS.TripStop, Int) StopOffer)])
requestFit merchantOperatingCity row =
  nearbyBaseLegs merchantOperatingCity row >>= \case
    Nothing -> pure Nothing
    Just ways -> do
      offers <- stopOffers merchantOperatingCity row [w | (w, Nothing) <- ways]
      pure $ do
        guard (not (null ways))
        forM ways $ \(w, leg) -> (w,) <$> maybe (Right <$> join (lookup w offers)) (Just . Left) leg

-- | Each way given, a new stop on a base trip passing near the place the rider asked for: the point of the stretch between
-- two of its stops (as the crow flies) nearest that place, snapped to the road, within a walk of it along the roads
-- (roadWalks); of the base slot nearest their time, with a seat free. The nearest few stretches are walked to, at most.
stopOffers :: DMOC.MerchantOperatingCity -> DShuttleInterest.ShuttleInterest -> [Bool] -> Environment.Flow [(Bool, Maybe StopOffer)]
stopOffers _ _ [] = pure []
stopOffers merchantOperatingCity row ways = do
  copy :: Maybe BaseCopy <- Redis.safeGet (baseCopyKey merchantOperatingCity.id)
  planner <- getPlannerConfig merchantOperatingCity
  places <- Places.load row
  let minutesOf tod = todHour tod * 60 + todMin tod
      wantedOf way = minutesOf <$> (if way then row.pickupTime else row.dropTime)
      placeOf way = Places.pointOf (if way then DShuttleTrip.MORNING else DShuttleTrip.EVENING) places
      pointOfCall call = Maps.LatLong call.lat call.lon
      seated cp way trip = length [() | (x, rp) <- cp.copyRiders, x == way, rp.plannedTrip == trip.tripId, rp.rider /= row.personId.getId]
  forM ways $ \w -> fmap (w,) $ case (copy, wantedOf w) of
    (Just c, Just wanted) -> do
      let candidates =
            take nearbyStopsAsked . map snd . sortOn fst $
              [ (RP.metersBetween (placeOf w) q, (t, q))
                | t <- c.copyTrips,
                  t.toOffice == w,
                  t.company == row.passOrganizationId.getId,
                  slotFits planner c t wanted,
                  seated c w t < planner.seats,
                  (a, b) <- zip t.calls (drop 1 t.calls),
                  let q = Planning.closestOn (pointOfCall a) (pointOfCall b) (placeOf w),
                  RP.metersBetween (placeOf w) q <= planner.walkMeters
              ]
      snapped <- forM candidates $ \(t, q) -> (t,) . fromMaybe q <$> nearestRoad merchantOperatingCity q
      walks <- roadWalks merchantOperatingCity [(placeOf w, q) | (_, q) <- snapped]
      case sortOn fst [(metres, tq) | (tq, metres) <- zip snapped walks, metres <= planner.walkMeters] of
        (metres, (t, q)) : _ -> Just <$> offerAt t q metres
        [] -> do
          -- else a trip goes on to them: a new first stop to the office (last from it) at the road by their place, within the
          -- walk limit, when the shuttle drives at most endDetourSecs more for it and they ride no longer than the longest ride
          let ends =
                take nearbyStopsAsked . map snd . sortOn fst $
                  [ (RP.metersBetween (placeOf w) (pointOfCall e), (t, e))
                    | t <- c.copyTrips,
                      t.toOffice == w,
                      t.company == row.passOrganizationId.getId,
                      slotFits planner c t wanted,
                      seated c w t < planner.seats,
                      Just e <- [if w then listToMaybe t.calls else lastMay t.calls],
                      not e.office
                  ]
          q <- fromMaybe (placeOf w) <$> nearestRoad merchantOperatingCity (placeOf w)
          walk <- fromMaybe 0 . listToMaybe <$> roadWalks merchantOperatingCity [(placeOf w, q)]
          extended <-
            if null ends || walk > planner.walkMeters
              then pure []
              else forM ends $ \(t, e) -> do
                (secs, _, _) <- Planning.routeThrough merchantOperatingCity (if w then [q, pointOfCall e] else [pointOfCall e, q])
                let officeAt = maybe e.minutes (.minutes) (find (.office) t.calls)
                    ride = fromIntegral secs + 60 * fromIntegral (abs (officeAt - e.minutes))
                pure [(secs, t) | fromIntegral secs <= planner.rules.endDetourSecs, ride <= planner.maxRideSecs]
          case sortOn fst (concat extended) of
            (_, t) : _ -> Just <$> offerAt t q walk
            [] -> pure Nothing
    _ -> pure Nothing
  where
    offerAt t q metres = do
      org <- maybe "" (orgCode . (.name)) <$> QPassOrganization.findById row.passOrganizationId
      name <- Planning.stopName merchantOperatingCity q
      pure
        StopOffer
          { offerRoute = t.routeCode,
            offerRouteName = routeName (callStops t),
            offerTrip = t.tripId,
            offerSlot = t.slot,
            -- the code the planner gives a stop at that place
            offerCode = "CORP_" <> org <> "_" <> show (round (q.lat * 1e5) :: Integer) <> "_" <> show (round (q.lon * 1e5) :: Integer),
            offerName = name,
            offerLat = q.lat,
            offerLon = q.lon,
            offerWalk = round metres
          }

-- | The stops proposed to a rider on approval, each way (a new stop on a base route: it is planned there once they subscribe).
proposedStopsKey :: Text -> Text
proposedStopsKey rider = "CorporateShuttle:ProposedStops:" <> rider

proposedStopsOf :: Text -> Environment.Flow [(Bool, StopOffer)]
proposedStopsOf rider = fromMaybe [] <$> Redis.safeGet (proposedStopsKey rider)

-- | An approved request that fits the base: every way on a base stop as it is, the rider joins the base now (joinBase); with
-- a new stop on a base route, those stops are proposed to the rider (proposedStopsOf) and the route is planned again only
-- once they subscribe. The stop the rider is told of (code, name).
approveFit :: DMOC.MerchantOperatingCity -> Text -> [(Bool, Either (TS.ShuttleTripStops, TS.TripStop, Int) StopOffer)] -> Environment.Flow (Maybe (Text, Text))
approveFit merchantOperatingCity rider fit = case forM fit (\(w, x) -> either (\(t, st, m) -> Just (w, t, st, m)) (const Nothing) x) of
  Just legs -> fmap (\st -> (st.code, st.name)) . listToMaybe <$> joinBase merchantOperatingCity rider legs
  Nothing -> do
    let offers = [(w, offerOf x) | (w, x) <- fit]
    Redis.setExp (proposedStopsKey rider) offers savedBaseTtl
    logInfo ("Corporate shuttle: " <> rider <> " is proposed " <> T.intercalate ", " [o.offerCode <> " on " <> o.offerRoute | (_, o) <- offers])
    pure (listToMaybe [(o.offerCode, o.offerName) | (_, o) <- sortOn (not . fst) offers])

-- | The trial plan's routes that carry the rider, with the stop they board or leave at and their trips' slots.
gimsRoutesOf :: [(PlannedRoute, [DPlanTrip.PlanTrip])] -> Text -> [ShuttleInterestAPI.ShuttleStopGimsRoute]
gimsRoutesOf planned rider =
  [ ShuttleInterestAPI.ShuttleStopGimsRoute
      { ShuttleInterestAPI.routeCode = r.routeCode,
        ShuttleInterestAPI.routeName = r.name,
        ShuttleInterestAPI.stopCode = st.stopCode,
        ShuttleInterestAPI.stopName = st.name,
        ShuttleInterestAPI.slots = sort (nubOrd [slot | ((tid, _), ids) <- Map.toList r.tripRiders, rider `elem` ids, Just (slot, _) <- [Map.lookup tid r.tripSlots]])
      }
    | (r, _) <- planned,
      st <- r.stops,
      not st.isOffice,
      rider `elem` st.stopRiders
  ]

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
                        DShuttleTrip.chosenPlan = Just manualPlan,
                        -- the run they were on stays theirs while their trip is the same
                        DShuttleTrip.bppRideId = if x.tripId == Just tripId then x.bppRideId else Nothing
                      }
          )
          legs
    Trips.sendManualTrips merchantOperatingCity date session seatIds [(manualTripId r.routeCode, r.driverMobileNumber) | r <- routes]
  pure
    ShuttleInterestAPI.ShuttleManualRunsResp
      { trips = [ShuttleInterestAPI.ShuttleManualTrip {routeCode = r.routeCode, tripId = manualTripId r.routeCode, driverName = r.driverName, riders = length [() | (_, lr, _, _) <- legs, lr.routeCode == r.routeCode]} | r <- routes],
        created = res.created,
        existing = res.existing,
        newRiders = [],
        failures = res.failures
      }

-- Ops' route edits (control centre, Routes view) -----------------------------------------------------------------------
-- Ops reorder, move or take out a planned route's pickup stops and choose its vehicle. The edits are kept for the city and
-- laid over every plan of it (planCity): the routes shown, the GTFS feed published from them and the base saved from that
-- feed. An edit naming a stop its route no longer has (the planner changed the route since) leaves the route as planned.

-- | Ops' edit of one planned route: its pickup stops in the order driven, each with where it was moved to (none: where the
-- planner put it), and the vehicle chosen for it. No stops: the planner's stops, only the vehicle chosen.
data RouteEdit = RouteEdit {editStops :: [(Text, Maybe (Double, Double))], editVehicle :: Maybe Text}
  deriving (Generic, Show, Eq, ToJSON, FromJSON)

routeEditsKey :: Id.Id DMOC.MerchantOperatingCity -> Text
routeEditsKey cityId = "CorporateShuttle:RouteEdits:" <> cityId.getId

routeEditsOf :: Id.Id DMOC.MerchantOperatingCity -> Environment.Flow (Map.Map Text RouteEdit)
routeEditsOf cityId = fromMaybe Map.empty <$> Redis.safeGet (routeEditsKey cityId)

-- | A session plan's route code without the session's tag (CORP-NY-1-AM -> CORP-NY-1).
baseRouteCode :: Text -> Text
baseRouteCode code = fromMaybe code (T.stripSuffix "-AM" code <|> T.stripSuffix "-PM" code)

-- | A session plan's trip id without the session's tag (CORP-NY-1-AM-0830 -> CORP-NY-1-0830).
baseTripId :: Text -> Text
baseTripId = T.replace "-PM-" "-" . T.replace "-AM-" "-"

vehicles :: [Text]
vehicles = ["AUTO", "SEDAN", "SUV"]

vehicleOf :: Text -> Environment.Flow Text
vehicleOf v = let v' = T.toUpper (T.strip v) in if v' `elem` vehicles then pure v' else throwError (InvalidRequest ("Unknown vehicle " <> v <> ": AUTO, SEDAN or SUV"))

-- | The plan with ops' stop edits laid over it: each edited route through its stops as edited, driven again (retime, kept
-- for a day per set of stops) and its trips leaving so as to keep their slots.
withRouteEdits :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> Map.Map Text RouteEdit -> Plan -> Environment.Flow Plan
withRouteEdits config merchantOperatingCity edits plan
  | all (null . (.editStops)) (Map.elems edits) = pure plan
  | otherwise = do
    planner <- getPlannerConfig merchantOperatingCity
    now <- getCurrentTime
    forM plan $ \(route, rows) -> case Map.lookup route.routeCode edits >>= editedStops route of
      Nothing -> pure (route, rows)
      Just sts -> do
        let cacheKey = "CorporateShuttle:EditedRoute:" <> planVersion <> ":" <> merchantOperatingCity.id.getId <> ":" <> show (hash (show [(st.stopCode, st.lat, st.lon) | st <- sts] :: Text))
        (offsets, shape, meters) <-
          Redis.safeGet cacheKey >>= \case
            Just cached -> pure cached
            Nothing -> do
              (timed, shape, meters) <- retime planner merchantOperatingCity sts
              let driven = (map (.minutesFromStart) timed, shape, meters)
              Redis.setExp cacheKey driven (24 * 3600)
              pure driven
        let route' = routeThrough route (zipWith (\st o -> st {minutesFromStart = o}) sts offsets) shape meters route.tripRiders
        pure (route', [mkTripRow config merchantOperatingCity now route.routeCode row.tripId row.day (tripDeparture route' row.tripId) row.riders | row <- rows])

-- | Routes ops joined by moving stops. Ops decide here: no walking distance or ride-time rule is checked. A route whose stops
-- ops moved becomes part of another route of the same company, way and slots when ops put one of its stops on a stop of
-- that route (within mergeMeters), or every one of its stops on that route's road line, and everyone on the two fits the
-- largest vehicle. The route with more riders stays: the other's stops go where they add the least (one on a stop of it is
-- that stop), its riders onto the trip of the same slot, and the route is driven again (kept a day per set of stops).
joinMovedRoutes :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> Map.Map Text RouteEdit -> Plan -> Environment.Flow Plan
joinMovedRoutes config merchantOperatingCity edits plan0
  | null moved = pure plan0
  | otherwise = do
    planner <- getPlannerConfig merchantOperatingCity
    now <- getCurrentTime
    let seatsMost = maybe planner.seats (.vehicleSeats) (lastMay (RP.availableVehicles planner))
        near = planner.rules.mergeMeters
        pointOf st = Maps.LatLong st.lat st.lon
        pickupsOf r = filter (not . (.isOffice)) r.stops
        slotsOf r = sort (nubOrd (map fst (Map.elems r.tripSlots)))
        ridersOf' r = nubOrd (concat (Map.elems r.tripRiders))
        onLine b st = any (\case [la, lo] -> RP.metersBetween (pointOf st) (Maps.LatLong la lo) <= near; _ -> False) b.shape
        onStop b st = any (\y -> RP.metersBetween (pointOf st) (pointOf y) <= near) (pickupsOf b)
        -- the trip of route b in the slot of route a's trip
        sameSlot a b tid = do
          (slot, _) <- Map.lookup tid a.tripSlots
          fst <$> find ((== slot) . fst . snd) (Map.toList b.tripSlots)
        fits a b = and [length (nubOrd (ids <> Map.findWithDefault [] (tidB, day) b.tripRiders)) <= seatsMost | ((tid, day), ids) <- Map.toList a.tripRiders, Just tidB <- [sameSlot a b tid]]
        joins a b =
          a.routeCode /= b.routeCode && a.passOrganizationId == b.passOrganizationId && a.routeKind == b.routeKind && slotsOf a == slotsOf b
            && (any (onStop b) (pickupsOf a) || all (onLine b) (pickupsOf a))
            && fits a b
        joinInto keep gone = do
          let officeFirst = maybe False (.isOffice) (listToMaybe keep.stops)
              add sts x = case find (\y -> not y.isOffice && RP.metersBetween (pointOf x) (pointOf y) <= near) sts of
                Just y -> [if st.stopCode == y.stopCode then st {stopRiders = nubOrd (st.stopRiders <> x.stopRiders)} else st | st <- sts]
                Nothing ->
                  let (lo, hi) = if officeFirst then (1, length sts) else (0, length sts - 1)
                      pos = snd (RP.cheapestInsertion (map pointOf sts) lo hi (pointOf x))
                   in take pos sts <> [x] <> drop pos sts
              joined = foldl add keep.stops (pickupsOf gone)
              cacheKey = "CorporateShuttle:JoinedRoute:" <> planVersion <> ":" <> merchantOperatingCity.id.getId <> ":" <> show (hash (show [(st.stopCode, st.lat, st.lon) | st <- joined] :: Text))
          (offsets, shape, meters) <-
            Redis.safeGet cacheKey >>= \case
              Just cached -> pure cached
              Nothing -> do
                (timed, shape', meters') <- retime planner merchantOperatingCity joined
                let driven = (map (.minutesFromStart) timed, shape', meters')
                Redis.setExp cacheKey driven (24 * 3600)
                pure driven
          let goneTrips = Map.fromListWith (<>) [((tidB, day), ids) | ((tid, day), ids) <- Map.toList gone.tripRiders, Just tidB <- [sameSlot gone keep tid]]
              trips = Map.unionWith (\x y -> nubOrd (x <> y)) keep.tripRiders goneTrips
          pure (routeThrough keep (zipWith (\st o -> st {minutesFromStart = o}) joined offsets) shape meters trips)
        go plan [] = pure plan
        go plan (code : rest) = case find ((== code) . (.routeCode) . fst) plan of
          Nothing -> go plan rest
          Just (a, _) -> case find (joins a . fst) plan of
            Nothing -> go plan rest
            Just (b, _) -> do
              let (keep, gone) = if length (ridersOf' a) > length (ridersOf' b) then (a, b) else (b, a)
              merged <- joinInto keep gone
              let rowsOf r = maybe [] snd (find ((== r.routeCode) . (.routeCode) . fst) plan)
                  plan' = [if r.routeCode == keep.routeCode then (merged, recount (mkTripRow config merchantOperatingCity now) merged (rowsOf keep)) else x | x@(r, _) <- plan, r.routeCode /= gone.routeCode]
              go plan' (code : rest)
    go plan0 moved
  where
    moved = Map.keys (Map.filter (not . null . (.editStops)) edits)

-- | The route with these stops, road line and riders on its trips; the rest as it was.
routeThrough :: PlannedRoute -> [PlannedStop] -> [[Double]] -> Int -> Map.Map (Text, Text) [Text] -> PlannedRoute
routeThrough route sts shape meters trips =
  PlannedRoute
    { routeCode = route.routeCode,
      routeKind = route.routeKind,
      passOrganizationId = route.passOrganizationId,
      name = routeName sts,
      fareAmount = route.fareAmount,
      stops = sts,
      shape,
      distanceMeters = meters,
      tripSlots = route.tripSlots,
      tripRiders = trips
    }

-- | The route's stops as the edit has them: its pickup stops in ops' order, at their new places, the office where the
-- planner had it (first or last), and the riders of a stop left out at the nearest stop kept. Nothing when the edit has
-- no stops, or names a stop the route no longer has.
editedStops :: PlannedRoute -> RouteEdit -> Maybe [PlannedStop]
editedStops route edit = do
  guard (not (null edit.editStops))
  let pickups = filter (not . (.isOffice)) route.stops
      offices = filter (.isOffice) route.stops
      officeFirst = maybe False (.isOffice) (listToMaybe route.stops)
  kept <- forM edit.editStops $ \(code, moved) -> do
    st <- find ((== code) . (.stopCode)) pickups
    pure (maybe st (movedTo st) moved)
  let keptCodes = map (.stopCode) kept
      apart a b = distanceBetweenInMeters (Maps.LatLong a.lat a.lon) (Maps.LatLong b.lat b.lon)
      nearest st = (.stopCode) <$> listToMaybe (sortOn (apart st) kept)
      moving = Map.fromListWith (<>) [(code, st.stopRiders) | st <- pickups, st.stopCode `notElem` keptCodes, Just code <- [nearest st]]
      withMoved = [st {stopRiders = nubOrd (st.stopRiders <> Map.findWithDefault [] st.stopCode moving)} | st <- kept]
  pure (if officeFirst then offices <> withMoved else withMoved <> offices)
  where
    movedTo st (lat, lon) = PlannedStop {stopCode = st.stopCode, name = st.name, lat, lon, minutesFromStart = st.minutesFromStart, isOffice = st.isOffice, stopRiders = st.stopRiders}

-- | Ops' edits to the city's planned routes, kept and laid over every plan of it. A route sent with no stops and no vehicle
-- goes back to the planner's; the routes not sent keep their edits.
postShuttleInterestPublishedRoutesWithEdits :: Id.ShortId DMerchant.Merchant -> Context.City -> ShuttleInterestAPI.ShuttleRouteEditsReq -> Environment.Flow APISuccess
postShuttleInterestPublishedRoutesWithEdits merchantShortId opCity req = do
  merchantOperatingCity <- findCity merchantShortId opCity
  config <- requireCorpConfig merchantOperatingCity
  planned <- plannedCity config merchantOperatingCity
  let routes = Map.fromList [(r.routeCode, r) | (r, _) <- planned]
  edits <- forM req.edits $ \e -> do
    let code = T.strip e.routeCode
        bad :: Text -> Environment.Flow b
        bad why = throwError (InvalidRequest ("Route " <> code <> ": " <> why))
        codes = map (T.strip . (.stopCode)) e.stops
    route <- Map.lookup code routes & fromMaybeM (InvalidRequest ("No planned route " <> code))
    vehicle <- forM e.vehicle vehicleOf
    unless (length (nubOrd codes) == length codes) $ bad "a stop is named twice"
    forM_ codes $ \c -> unless (any (\st -> not st.isOffice && st.stopCode == c) route.stops) $ bad ("it has no pickup stop " <> c)
    stops <- forM e.stops $ \st -> case (st.lat, st.lon) of
      (Just lat, Just lon)
        | abs lat <= 90 && abs lon <= 180 -> pure (T.strip st.stopCode, Just (lat, lon))
      (Nothing, Nothing) -> pure (T.strip st.stopCode, Nothing)
      _ -> bad ("stop " <> st.stopCode <> " is moved to no valid place: give both lat and lon")
    pure (code, RouteEdit {editStops = stops, editVehicle = vehicle})
  old <- routeEditsOf merchantOperatingCity.id
  let keep m (code, e) = if null e.editStops && isNothing e.editVehicle then Map.delete code m else Map.insert code e m
      new = foldl keep old edits
  Redis.setExp (routeEditsKey merchantOperatingCity.id) new savedBaseTtl
  logInfo ("Corporate shuttle: route edits of " <> show (map fst edits) <> " saved; " <> show (Map.size new) <> " routes edited")
  pure Success

-- Ops' decisions on requests (control centre, Requests view) ------------------------------------------------------------

-- | A rider ops put on a route's stop one way, by hand.
data HandLeg = HandLeg {handRoute :: Text, handStop :: Text}
  deriving (Generic, Show, Eq, ToJSON, FromJSON)

-- | Every rider ops put on a route by hand, each way (rider, to the office, where): laid over every plan of the city
-- (planCity), so the feed and the base made from it keep them, and written on the saved base at once when there is one.
handPlacedKey :: Id.Id DMOC.MerchantOperatingCity -> Text
handPlacedKey cityId = "CorporateShuttle:HandPlaced:" <> cityId.getId

handPlacedOf :: Id.Id DMOC.MerchantOperatingCity -> Environment.Flow [(Text, Bool, HandLeg)]
handPlacedOf cityId = fromMaybe [] <$> Redis.safeGet (handPlacedKey cityId)

saveHandPlaced :: Id.Id DMOC.MerchantOperatingCity -> [(Text, Bool, HandLeg)] -> Environment.Flow ()
saveHandPlaced cityId placed = Redis.setExp (handPlacedKey cityId) placed savedBaseTtl

-- | The plan with the riders ops placed by hand on their route and stop, each way they ride (their form's riders: only
-- those the planner would plan).
withHandPlacedFor :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> [(Text, Bool, HandLeg)] -> Plan -> Environment.Flow Plan
withHandPlacedFor _ _ [] plan = pure plan
withHandPlacedFor config merchantOperatingCity placed plan = do
  riders <- ridersOf <$> corporateForms merchantOperatingCity
  now <- getCurrentTime
  let byId = Map.fromList [(r.riderId, r) | r <- riders]
  pure (foldl (placeByHand (mkTripRow config merchantOperatingCity now) byId) plan placed)

-- | One rider on the route's trip that way nearest the time they asked for, at the stop, on every day they ride; off the
-- other trips that way. Left as it is when the rider does not ride that way, or the route has no such stop or trip.
placeByHand :: (Text -> Text -> Text -> Int -> Int -> DPlanTrip.PlanTrip) -> Map.Map Text Rider -> Plan -> (Text, Bool, HandLeg) -> Plan
placeByHand mkRow riders plan (rider, toOffice, leg) = fromMaybe plan $ do
  r <- Map.lookup rider riders
  wanted <- if toOffice then r.toOffice else r.fromOffice
  (route, _) <- find ((== leg.handRoute) . (.routeCode) . fst) plan
  guard (any (\st -> not st.isOffice && st.stopCode == leg.handStop) route.stops)
  tid <- nearestTrip dir wanted route
  pure (map (move tid r.riderDays) plan)
  where
    dir = if toOffice then "TO_OFFICE" else "FROM_OFFICE"
    move tid days (x, rows) =
      let inDir t = (snd <$> Map.lookup t x.tripSlots) == Just dir
          isTarget = x.routeCode == leg.handRoute
          rode = or [rider `elem` ids | ((t, _), ids) <- Map.toList x.tripRiders, inDir t]
          off = Map.mapWithKey (\(t, _) ids -> if inDir t then filter (/= rider) ids else ids) x.tripRiders
          trips = Map.filter (not . null) (if isTarget then foldr (\d -> Map.insertWith (\new old -> nubOrd (old <> new)) (tid, d) [rider]) off days else off)
          atStop st
            | st.isOffice = st
            | isTarget && st.stopCode == leg.handStop = st {stopRiders = nubOrd (rider : st.stopRiders)}
            | otherwise = st {stopRiders = filter (/= rider) st.stopRiders}
          x' = routeThrough x (map atStop x.stops) x.shape x.distanceMeters trips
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

-- | Ops' decisions on shuttle requests, all checked before any is written: routes picked by hand, rejections (the rider is
-- told), rejections taken back, changes to riders' forms and leaves.
postShuttleInterestRequestsDecisions :: Id.ShortId DMerchant.Merchant -> Context.City -> ShuttleInterestAPI.ShuttleRequestDecisionsReq -> Environment.Flow APISuccess
postShuttleInterestRequestsDecisions merchantShortId opCity req = do
  merchantOperatingCity <- findCity merchantShortId opCity
  let cityId = merchantOperatingCity.id
      people = nubOrd (map (.personId) req.assignments <> map (.personId) req.rejections <> req.reconsiders <> map (.personId) req.preferences <> map (.personId) req.leaves)
      rejected = Set.fromList (map (.personId) req.rejections)
  forms <- fmap Map.fromList . forM people $ \pid -> do
    row <- QShuttleInterest.findByPrimaryKey pid >>= fromMaybeM (InvalidRequest ("No shuttle interest form for " <> pid.getId))
    unless (row.merchantOperatingCityId == cityId) $ throwError (InvalidRequest (pid.getId <> " rides in another city"))
    pure (pid, row)
  let contradictory = nubOrd [p | p <- req.reconsiders <> map (.personId) req.assignments, Set.member p rejected]
  unless (null contradictory) $ throwError (InvalidRequest ("Rejected and also put on a route or reconsidered: " <> T.intercalate ", " (map (.getId) contradictory)))
  forM_ req.rejections $ \r -> when (T.null (T.strip r.note)) $ throwError (InvalidRequest "Say why each request is rejected: the rider sees it")
  changes <- forM req.preferences $ \p -> (p.personId,) <$> preferenceChange p
  timeDiff <- SShuttleConfig.cityTimeDiff cityId
  now <- getCurrentTime
  let today = TripRules.localDay timeDiff now
  forM_ req.leaves $ \l -> do
    when (l.toDate < l.fromDate) $ throwError (InvalidRequest "A leave cannot end before it starts")
    when (l.toDate < today) $ throwError (InvalidRequest "A leave cannot end in the past")
  legs <- handLegsOf merchantOperatingCity forms req.assignments
  let current pid = QShuttleInterest.findByPrimaryKey pid >>= fromMaybeM (InvalidRequest ("No shuttle interest form for " <> pid.getId))
  forM_ changes $ \(pid, change) -> current pid >>= \i -> QShuttleInterest.updateByPrimaryKey (change i) {DShuttleInterest.updatedAt = now}
  -- the riders ops give (or no longer give) the vehicle they prefer, however it plans: the next plan goes by it
  let givenNow = [(p.personId.getId, ok) | p <- req.preferences, Just ok <- [p.vehicleApproved]]
  unless (null givenNow) $ do
    given <- vehiclesGivenOf cityId
    let given' = foldl (\g (pid, ok) -> if ok then Set.insert pid g else Set.delete pid g) given givenNow
    Redis.setExp (vehiclesGivenKey cityId) (Set.toList given') savedBaseTtl
  forM_ req.rejections $ \r -> do
    i <- current r.personId
    QShuttleInterest.updateByPrimaryKey i {DShuttleInterest.stopStatus = Just DShuttleInterest.REJECTED, DShuttleInterest.stopReviewNote = Just (T.strip r.note), DShuttleInterest.stopReviewedAt = Just now, DShuttleInterest.updatedAt = now}
    withTryCatch "shuttleRequest:notify" (QPerson.findById r.personId >>= mapM_ (\person -> Notify.notifyShuttleStopReviewed person False i.stopCode i.stopName)) >>= \case
      Right () -> pure ()
      Left err -> logError ("Corporate shuttle: could not tell " <> r.personId.getId <> " their request was rejected: " <> show err)
  forM_ req.reconsiders $ \pid -> do
    i <- current pid
    when (i.stopStatus == Just DShuttleInterest.REJECTED) $
      QShuttleInterest.updateByPrimaryKey i {DShuttleInterest.stopStatus = Just DShuttleInterest.PENDING_APPROVAL, DShuttleInterest.stopReviewNote = Nothing, DShuttleInterest.stopReviewedAt = Nothing, DShuttleInterest.updatedAt = now}
  forM_ req.leaves $ \l -> do
    i <- current l.personId
    QShuttleInterest.updateByPrimaryKey i {DShuttleInterest.pausedFrom = Just l.fromDate, DShuttleInterest.pausedUntil = Just l.toDate, DShuttleInterest.updatedAt = now}
    person <- QPerson.findById l.personId >>= fromMaybeM (PersonNotFound l.personId.getId)
    (cancelled, kept) <- cancelTripsInPause person (max today l.fromDate) (Just l.toDate)
    logInfo ("Corporate shuttle: " <> l.personId.getId <> " on leave " <> show l.fromDate <> " to " <> show l.toDate <> " (" <> l.reason <> "): " <> show cancelled <> " trips cancelled, " <> show kept <> " kept")
  -- a rejected rider is no longer planned: their routes picked by hand go
  placed <- handPlacedOf cityId
  let dropped = filter (\(rider, _, _) -> Set.notMember (Id.Id rider) rejected) placed
  when (length dropped /= length placed && null legs) $ saveHandPlaced cityId dropped
  unless (null legs) $ placeOnRoutes merchantOperatingCity dropped legs
  logInfo $
    "Corporate shuttle: decisions saved: " <> show (length legs) <> " routes picked, " <> show (length req.rejections) <> " rejected, " <> show (length req.reconsiders) <> " reconsidered, "
      <> show (length changes)
      <> " forms changed, "
      <> show (length req.leaves)
      <> " leaves"
  pure Success

-- | What ops change of a rider's form: only the fields given.
preferenceChange :: ShuttleInterestAPI.ShuttlePreferenceEdit -> Environment.Flow (DShuttleInterest.ShuttleInterest -> DShuttleInterest.ShuttleInterest)
preferenceChange p = do
  vehicle <- forM p.vehicle vehicleOf
  pickup <- forM p.pickupTime (timeOf "pickup")
  dropOff <- forM p.dropTime (timeOf "drop")
  trip <- forM p.tripType $ \t -> case T.toUpper (T.strip t) of
    "TO_OFFICE" -> pure DShuttleInterest.TO_OFFICE
    "TO_HOME" -> pure DShuttleInterest.TO_HOME
    "ROUND_TRIP" -> pure DShuttleInterest.ROUND_TRIP
    _ -> throwError (InvalidRequest ("Unknown trip type " <> t <> ": TO_OFFICE, TO_HOME or ROUND_TRIP"))
  days <- forM p.daysOfWeek $ \ds -> do
    parsed <- forM ds $ \d -> find ((== T.toLower (T.strip d)) . T.toLower . show) allDays & fromMaybeM (InvalidRequest ("Unknown day " <> d))
    when (null parsed) $ throwError (InvalidRequest "A rider rides on at least one day")
    pure (nubOrdOn fromEnum parsed)
  pure $ \i ->
    i
      { DShuttleInterest.vehiclePreference = if p.clearVehicle == Just True then Nothing else vehicle <|> i.vehiclePreference,
        DShuttleInterest.pickupTime = pickup <|> i.pickupTime,
        DShuttleInterest.dropTime = dropOff <|> i.dropTime,
        DShuttleInterest.daysOfWeek = fromMaybe i.daysOfWeek days,
        DShuttleInterest.tripType = fromMaybe i.tripType trip
      }
  where
    allDays = map toEnum [1 .. 7] :: [DayOfWeek]
    timeOf what t = case parseHHMM (T.strip t) of
      Just m | m < 1440 -> pure (TimeOfDay (m `div` 60) (m `mod` 60) 0)
      _ -> throwError (InvalidRequest ("The " <> what <> " time " <> t <> " is not HH:MM"))

-- | Each route picked by hand as the rider's place one way: checked against the base saved from GIMS when there is one (the
-- route's trip that way stopping there, nearest the rider's time), else against the planned routes.
handLegsOf :: DMOC.MerchantOperatingCity -> Map.Map (Id.Id DPerson.Person) DShuttleInterest.ShuttleInterest -> [ShuttleInterestAPI.ShuttleRouteAssignment] -> Environment.Flow [(Text, Bool, HandLeg, Maybe Text)]
handLegsOf _ _ [] = pure []
handLegsOf merchantOperatingCity forms assignments = do
  config <- requireCorpConfig merchantOperatingCity
  copy :: Maybe BaseCopy <- Redis.safeGet (baseCopyKey merchantOperatingCity.id)
  plan <- if isJust copy then pure [] else planCity config merchantOperatingCity False
  forM assignments $ \a -> do
    i <- Map.lookup a.personId forms & fromMaybeM (InvalidRequest ("No shuttle interest form for " <> a.personId.getId))
    let toOffice = a.session == DShuttleTrip.MORNING
        dir = sessionDirection a.session
        code = T.strip a.routeCode
        stop = T.strip a.stopCode
        wanted = (\t -> todHour t * 60 + todMin t) <$> (if toOffice then i.pickupTime else i.dropTime)
        ridesThatWay = i.tripType == DShuttleInterest.ROUND_TRIP || i.tripType == (if toOffice then DShuttleInterest.TO_OFFICE else DShuttleInterest.TO_HOME)
        bad :: Text -> Environment.Flow b
        bad why = throwError (InvalidRequest ("Cannot put " <> a.personId.getId <> " on " <> code <> " at " <> stop <> ": " <> why))
        nearest = fmap fst . listToMaybe . sortOn snd . map (\(t, s) -> (t, maybe 0 (abs . subtract s) wanted))
    unless (ridesThatWay && isJust wanted) $ bad "their form has no time that way"
    unless (SShuttleConfig.isPlannable i) $ bad "their request waits for ops or was rejected"
    case copy of
      Just c -> case nearest [(t.tripId, t.slot) | t <- c.copyTrips, t.routeCode == code, t.toOffice == toOffice, isJust (TS.legAt stop t)] of
        Just tid -> pure (a.personId.getId, toOffice, HandLeg code stop, Just tid)
        Nothing -> bad "the base has no trip of that route that way stopping there"
      Nothing -> case find ((== code) . (.routeCode) . fst) plan of
        Nothing -> bad "no such route"
        Just (r, _) -> do
          unless (any (\st -> not st.isOffice && st.stopCode == stop) r.stops) $ bad "the route does not stop there"
          unless (dir `elem` map snd (Map.elems r.tripSlots)) $ bad "the route does not run that way"
          pure (a.personId.getId, toOffice, HandLeg code stop, Nothing)

-- | The riders on the routes ops picked (kept beside the plans), and on the saved base at once when there is one: their
-- place in the base copy and their form's base route, trip and stop that way, as saving the base writes them.
placeOnRoutes :: DMOC.MerchantOperatingCity -> [(Text, Bool, HandLeg)] -> [(Text, Bool, HandLeg, Maybe Text)] -> Environment.Flow ()
placeOnRoutes merchantOperatingCity placed legs = do
  let cityId = merchantOperatingCity.id
      ways = Set.fromList [(rider, way) | (rider, way, _, _) <- legs]
  saveHandPlaced cityId ([x | x@(rider, way, _) <- placed, Set.notMember (rider, way) ways] <> [(rider, way, leg) | (rider, way, leg, _) <- legs])
  placeOnBaseCopy merchantOperatingCity True [(way, TS.RiderPlace {rider, plannedTrip = tid, stop = leg.handStop}) | (rider, way, leg, Just tid) <- legs]

-- | Riders put on base trips and stops at once: their place in the saved base copy, and their form's base route, trip and
-- stop that way, as saving the base writes them. announce: tell the riders whose stop changed (saveBasePlaces).
placeOnBaseCopy :: DMOC.MerchantOperatingCity -> Bool -> [(Bool, TS.RiderPlace)] -> Environment.Flow ()
placeOnBaseCopy _ _ [] = pure ()
placeOnBaseCopy merchantOperatingCity announce onBase =
  withBaseLock merchantOperatingCity $ do
    let cityId = merchantOperatingCity.id
    copy :: BaseCopy <- Redis.safeGet (baseCopyKey cityId) >>= fromMaybeM (InvalidRequest "The base changed meanwhile: save the decisions again")
    let replaced = Set.fromList [(way, p.rider) | (way, p) <- onBase]
        copy' = copy {copyRiders = [x | x@(way, p) <- copy.copyRiders, Set.notMember (way, p.rider) replaced] <> onBase}
        riders = Set.fromList [p.rider | (_, p) <- onBase]
    interests <- filter (\i -> Set.member i.personId.getId riders) <$> corporateInterests merchantOperatingCity
    saveBasePlaces announce interests copy'
    Redis.setExp (baseCopyKey cityId) copy' savedBaseTtl

-- | A rider whose request fits the base as it is (nearbyBaseLegs) joins it: on those trips and stops each way from the next
-- session, with no plan; a route ops picked for them by hand before goes. The stops they join, to tell them.
joinBase :: DMOC.MerchantOperatingCity -> Text -> [(Bool, TS.ShuttleTripStops, TS.TripStop, Int)] -> Environment.Flow [TS.TripStop]
joinBase merchantOperatingCity rider legs = do
  let cityId = merchantOperatingCity.id
  placed <- handPlacedOf cityId
  let ways = [w | (w, _, _, _) <- legs]
      kept = filter (\(r, w, _) -> r /= rider || w `notElem` ways) placed
  when (length kept /= length placed) $ saveHandPlaced cityId kept
  placeOnBaseCopy merchantOperatingCity False [(w, TS.RiderPlace {rider, plannedTrip = t.tripId, stop = st.code}) | (w, t, st, _) <- legs]
  logInfo ("Corporate shuttle: " <> rider <> " joins the base as it is: " <> T.intercalate ", " [t.tripId <> " at " <> st.code | (_, t, st, _) <- legs])
  pure [st | (_, _, st, _) <- legs]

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

-- | The stops ops moved riders to for a date and session (rider -> stop code), before its plan is fixed: the planner keeps
-- them there (sessionSubscribers), as it keeps a rider's own stop.
dayStopsKey :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Text
dayStopsKey cityId date session = "CorporateShuttle:DayStops:" <> cityId.getId <> ":" <> show date <> ":" <> show session

dayStopsOf :: Id.Id DMOC.MerchantOperatingCity -> Day -> DShuttleTrip.ShuttleSession -> Environment.Flow (Map.Map Text Text)
dayStopsOf cityId date session = fromMaybe Map.empty <$> Redis.safeGet (dayStopsKey cityId date session)

postShuttleInterestSessionReplan :: Id.ShortId DMerchant.Merchant -> Context.City -> ShuttleInterestAPI.ShuttleRideChangesReq -> Environment.Flow ShuttleInterestAPI.ShuttleRideChangesResp
postShuttleInterestSessionReplan merchantShortId opCity req = do
  merchantOperatingCity <- findCity merchantShortId opCity
  config <- requireCorpConfig merchantOperatingCity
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
      Just plan -> replanFixed config merchantOperatingCity timeDiff now req reschedules off plan
      Nothing -> do
        closed <- windowClosed cityId date session now
        when closed $ throwError (InvalidRequest "The session's window has closed: confirm its plan (FR or DR), then change its rides")
        replanOpen merchantOperatingCity req off
  where
    validMobile n = let n' = T.strip n in T.length n' == 10 && T.all isDigit n'

-- | The riders a set of days off takes off the session, by person id: those of the companies named (by name or email
-- domain); Nothing for everyone (a company '' is everyone off).
offDayRidersOf :: DMOC.MerchantOperatingCity -> [ShuttleInterestAPI.ShuttleOffDay] -> Environment.Flow (Maybe [Text])
offDayRidersOf _ [] = pure (Just [])
offDayRidersOf merchantOperatingCity offDays
  | any (T.null . T.strip . (.company)) offDays = pure Nothing
  | otherwise = do
    companies <- filter (\c -> not (null c.emailDomains)) <$> QPassOrganization.findByMerchantOperatingCityIdAndPassEnum merchantOperatingCity.id DPassType.RegularPass
    let named o = let n = T.toLower (T.strip o.company) in [c.id | c <- companies, T.toLower c.name == n || n `elem` map T.toLower c.emailDomains]
    forM_ offDays $ \o -> when (null (named o)) $ throwError (InvalidRequest ("No corporate shuttle company " <> o.company <> " in this city"))
    let ids = Set.fromList (concatMap named offDays)
    interests <- corporateInterests merchantOperatingCity
    pure (Just [i.personId.getId | i <- interests, Set.member i.passOrganizationId ids])

-- | The rider's row with no trip that session (cancelled); a cancelled one is left as it is.
cancelRow :: DShuttleTrip.ShuttleTrip -> Maybe DShuttleTrip.ShuttleTrip
cancelRow t = if t.status == DShuttleTrip.CANCELLED then Nothing else Just (withLeg Nothing t) {DShuttleTrip.status = DShuttleTrip.CANCELLED}

-- | Before the plan is confirmed: riders off, trips cancelled for their riders, riders moved to a base trip and stop for the day.
replanOpen :: DMOC.MerchantOperatingCity -> ShuttleInterestAPI.ShuttleRideChangesReq -> Maybe [Text] -> Environment.Flow ShuttleInterestAPI.ShuttleRideChangesResp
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
  unless (null placements) $ do
    moved <- rescheduledTrips cityId date session
    stops <- dayStopsOf cityId date session
    Redis.setExp (rescheduledKey cityId date session) (Map.union (Map.fromList [(rider, tid) | (rider, tid, _, _) <- placements]) moved) sessionTtl
    Redis.setExp (dayStopsKey cityId date session) (Map.union (Map.fromList [(rider, stop) | (rider, _, stop, _) <- placements]) stops) sessionTtl
    allInParallel (\(rider, _, _, leg) -> changeTrip merchantOperatingCity date session (Id.Id rider) (\t -> Just (withLeg (Just leg) t) {DShuttleTrip.status = DShuttleTrip.SCHEDULED})) placements
  when req.notify $ tellRiders merchantOperatingCity date session (Map.fromList [(rider, leg) | (rider, _, _, leg) <- placements])
  logEvent merchantOperatingCity date session "RIDES_CHANGED" Nothing (show (length (nubOrd leaving)) <> " riders off, " <> show (length placements) <> " moved, " <> show (length cancelled) <> " trips cancelled") Nothing
  pure ShuttleInterestAPI.ShuttleRideChangesResp {ShuttleInterestAPI.failures = [], ShuttleInterestAPI.newRiders = []}

-- | Once the plan is confirmed: the plan changed in place and every rider's row on it, the runs re-sent as needed.
replanFixed :: DIBC.IntegratedBPPConfig -> DMOC.MerchantOperatingCity -> Seconds -> UTCTime -> ShuttleInterestAPI.ShuttleRideChangesReq -> [(TripRef, Int)] -> Maybe [Text] -> Plan -> Environment.Flow ShuttleInterestAPI.ShuttleRideChangesResp
replanFixed _config merchantOperatingCity timeDiff now req reschedules off plan = do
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
      riding = Map.mapMaybe (\t -> if t.status == DShuttleTrip.CANCELLED then Nothing else tripPlace t) rowOf
      offRiders = filter (`Set.notMember` placedRiders) (nubOrd (map (.getId) req.absent <> fromMaybe (Map.keys rowOf) off))
      onCancelled = [rider | (rider, (rid, tid, _)) <- Map.toList riding, (rid, tid) `elem` cancelledTrips, Set.notMember rider placedRiders]
      leaving = nubOrd (offRiders <> onCancelled)
      takeOff p rider = maybe p (\(rid, tid, stop) -> reseat rider day stop (Just (rid, tid)) Nothing p) (Map.lookup rider riding)
      plan1 = foldl takeOff plan leaving
      plan2 = [(r, [row | row <- rows', not ((r.routeCode, row.tripId) `elem` cancelledTrips && row.day == day)]) | (r, rows') <- plan1]
      plan3 = foldl (\p (rider, (code, tid), stop) -> reseat rider day stop Nothing (Just (code, tid)) (takeOff p rider)) plan2 placed
      plan4 = foldl (\p ((code, tid), m) -> retimeTrip day code tid m p) plan3 retimed
  runsSent <- fromMaybe False <$> Redis.safeGet (runsSentKey cityId date session)
  let changedTrips = nubOrd (map fst retimed <> map fst crew)
      -- a trip whose run was sent gets a new run for a new time or driver: the driver platform fixes both when it makes a run
      renamed = if runsSent then [(trip, nextRunId tid) | trip@(_, tid) <- changedTrips] else []
      newIdOf trip@(_, tid) = fromMaybe tid (lookup trip renamed)
      plan5 = foldl renameTrip plan4 renamed
      legs = planLegs plan5
      onTrips ts = [rider | (rider, (rid, tid, _)) <- Map.toList riding, (rid, tid) `elem` ts, rider `notElem` leaving, Set.notMember rider placedRiders]
      moved = nubOrd ([rider | (rider, _, _) <- placed] <> onTrips (map fst retimed) <> onTrips (map fst renamed))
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
    ShuttleInterestAPI.ShuttleRideChangesResp
      { ShuttleInterestAPI.failures = maybe [] (.failures) sent,
        ShuttleInterestAPI.newRiders = [number | (number, (_, True)) <- guests]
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
