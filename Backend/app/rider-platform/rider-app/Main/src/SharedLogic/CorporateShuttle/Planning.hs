-- | Corporate shuttle planning: what the route planner (the shuttle-route-planner library,
-- Lib.ShuttleRoutePlanner.RoutePlanner, where every algorithm is) needs from outside, for any city:
--
--   config       the city's rider_config.corporateShuttleConfig, the only config the planner goes by (seatsPerShuttle and
--                its planner block: the base routes and each session's FR and DR)
--   maps         every road point, travel time, road line and address comes from the city's own maps providers through
--                Tools.Maps (getDistances, getRoutes, snapToRoad, getPlaceName), so OSRM, Google or any other provider a
--                city is configured with works; nothing is known about a city in code
--   candidates   where a shuttle may stop: the city's transit stops (its metro and bus GTFS feeds) and the main roads
--                near the homes, a road's class told by the speed the road network holds for it
--   caching      road points and their classes are kept in Redis for a week (road data barely changes)
module SharedLogic.CorporateShuttle.Planning
  ( -- * Config
    plannerConfigOf,
    plannerProblems,
    sessionReplanConfigOf,

    -- * Riders
    Rider (..),
    legRiders,
    riderOfLeg,
    Pickup (..),
    Unserved (..),
    showMeters,

    -- * Maps
    pickupPoints,
    placeLabel,
    nearestRoad,
    roadDistances,
    roadMatrix,
    driveThrough,
    fillInTime,
    matrixChunk,
    inParallel,
    chunksOf,
  )
where

import qualified BecknV2.OnDemand.Enums as BecknSpec
import Data.Char (isDigit)
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import qualified Data.IntMap.Strict as IntMap
import Data.List (partition, sortOn)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Utils as DU
import qualified Environment
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.Id as Id
import Kernel.Utils.Common (DistanceUnit (Meter), Meters (..), Seconds (..), withTryCatch)
import qualified Lib.ShuttleRoutePlanner.RoutePlanner as RP
import qualified SharedLogic.External.Nandi.Flow as NandiFlow
import qualified SharedLogic.External.Nandi.Types as NandiTypes
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import qualified Tools.Maps as Maps
import qualified Tools.MultiModal as MM

-- Config ---------------------------------------------------------------------------------------------------------------

-- | What the planner goes by, from the city's corporateShuttleConfig: its seats, and its optional planner block (a value
-- the block leaves out is the library's default).
plannerConfigOf :: DRC.CorporateShuttleConfig -> RP.PlannerConfig
plannerConfigOf cfg =
  RP.PlannerConfig
    { seats = cfg.seatsPerShuttle,
      minSeats = from (.minRidersPerShuttle) d.minSeats,
      walkMeters = maybe d.walkMeters fromIntegral (cfg.planner >>= (.maxWalkMeters)),
      isolatedMeters = maybe d.isolatedMeters fromIntegral (cfg.planner >>= (.isolatedMeters)),
      maxRideSecs = maybe d.maxRideSecs ((* 60) . fromIntegral) (cfg.planner >>= (.maxRideMinutes)),
      stopSecs = maybe d.stopSecs fromIntegral (cfg.planner >>= (.stopWaitSec)),
      autoSeats = from (.autoSeats) d.autoSeats,
      autoMinSeats = from (.minRidersPerAuto) d.autoMinSeats,
      fare = from (.seatFare) d.fare
    }
  where
    d = RP.defaultPlannerConfig
    from :: (DRC.ShuttlePlannerConfig -> Maybe a) -> a -> a
    from field whenLeftOut = fromMaybe whenLeftOut (cfg.planner >>= field)

-- | How the city's sessions are re-planned once their cancellation window closes, from the same config: DR fills shuttles
-- by the planner's own seats, fewest riders and longest ride; the planner block's defaultPlan, minRidersToRun,
-- maxPickupShiftMinutes, bufferWarnMinutes, bufferMaxMinutes and testMode set the rest.
sessionReplanConfigOf :: DRC.CorporateShuttleConfig -> RP.SessionReplanConfig
sessionReplanConfigOf cfg =
  RP.SessionReplanConfig
    { selected = fromMaybe d.selected (cfg.planner >>= (.defaultPlan) >>= RP.parsePlan),
      fixed = RP.FixedReplan {minRidersToRun = from (.minRidersToRun) d.fixed.minRidersToRun},
      dynamic = (d.dynamic) {RP.maxPickupShiftMinutes = from (.maxPickupShiftMinutes) d.dynamic.maxPickupShiftMinutes},
      buffer =
        RP.BufferConfig
          { maxExtraMinutes = from (.bufferMaxMinutes) d.buffer.maxExtraMinutes,
            warnExtraMinutes = from (.bufferWarnMinutes) d.buffer.warnExtraMinutes
          },
      testMode = from (.testMode) d.testMode
    }
  where
    d = RP.defaultSessionReplanConfig (plannerConfigOf cfg)
    from :: (DRC.ShuttlePlannerConfig -> Maybe a) -> a -> a
    from field whenLeftOut = fromMaybe whenLeftOut (cfg.planner >>= field)

-- | What is wrong with the city's planner settings, if anything.
plannerProblems :: DRC.CorporateShuttleConfig -> [Text]
plannerProblems cfg =
  ["planner.maxWalkMeters must be from 50 to 2000" | p.walkMeters < 50 || p.walkMeters > 2000]
    <> ["planner.isolatedMeters must be positive" | p.isolatedMeters <= 0]
    <> ["planner.maxRideMinutes must be positive" | p.maxRideSecs <= 0]
    <> ["planner.stopWaitSec must be from 0 to 600" | p.stopSecs < 0 || p.stopSecs > 600]
    <> ["planner.minRidersPerShuttle must be at least 1" | p.minSeats < 1]
    <> ["planner.minRidersPerAuto must be from 1 to planner.autoSeats" | p.autoMinSeats < 1 || p.autoMinSeats > p.autoSeats]
    <> ["planner.seatFare must be positive" | p.fare <= 0]
    <> ["planner.defaultPlan must be FR or DR" | Just plan <- [cfg.planner >>= (.defaultPlan)], isNothing (RP.parsePlan plan)]
    <> ["planner.minRidersToRun must be at least 1" | r.fixed.minRidersToRun < 1]
    <> ["planner.maxPickupShiftMinutes must not be negative" | r.dynamic.maxPickupShiftMinutes < 0]
    <> ["planner.bufferWarnMinutes must be from 0 to planner.bufferMaxMinutes" | r.buffer.warnExtraMinutes < 0 || r.buffer.warnExtraMinutes > r.buffer.maxExtraMinutes]
  where
    p = plannerConfigOf cfg
    r = sessionReplanConfigOf cfg

-- Riders ---------------------------------------------------------------------------------------------------------------

-- | An employee: where the morning shuttle picks them up (home: their saved pickup, exactly, or their stop) and where the
-- evening one drops them (eveningHome: the same place unless they set another), when they want to reach the office and
-- leave it (minutes after midnight), and on which days.
data Rider = Rider {riderId :: Text, home :: Maps.LatLong, eveningHome :: Maps.LatLong, toOffice :: Maybe Int, fromOffice :: Maybe Int, riderDays :: [Text]}

-- | The riders as the planner places them, one place each: a rider who is dropped in the evening where they are picked up
-- in the morning is one rider, at one pickup point both ways; one dropped somewhere else is two, the morning one (their
-- id) and the evening one (their id and eveningLegSuffix), each at their own point and riding only their own way. A
-- rider riding only one way is planned at that way's place. The plan's riders are the employees again with riderOfLeg.
legRiders :: [Rider] -> [Rider]
legRiders = concatMap split
  where
    split r
      | isNothing r.fromOffice = [r]
      | isNothing r.toOffice || samePlace r.home r.eveningHome = [r {home = if isNothing r.toOffice then r.eveningHome else r.home}]
      | otherwise = [r {fromOffice = Nothing}, r {riderId = r.riderId <> eveningLegSuffix, home = r.eveningHome, toOffice = Nothing}]
    samePlace a b = a.lat == b.lat && a.lon == b.lon

eveningLegSuffix :: Text
eveningLegSuffix = "#EVENING"

-- | The employee a planned rider (legRiders) is.
riderOfLeg :: Text -> Text
riderOfLeg rid = fromMaybe rid (T.stripSuffix eveningLegSuffix rid)

-- | A shared pickup point (also where the evening shuttle drops whoever it picks up there in the morning): a transit stop
-- or a main road, with the transit stop's name when it is one, and who uses it.
data Pickup = Pickup {pickupAt :: Maps.LatLong, pickupRoad :: Maybe Text, pickupRiders :: [Text]}

-- | Someone the plan does not serve (in one slot, or at all): who, why (a code) and the detail ops read.
data Unserved = Unserved {unservedRider :: Text, unservedReason :: Text, unservedDetail :: Text}
  deriving (Generic, Show, ToJSON, FromJSON)

-- | 300 m, 2.4 km
showMeters :: Double -> Text
showMeters m
  | m < 1000 = show (round m :: Int) <> " m"
  | otherwise = show (fromIntegral (round (m / 100) :: Int) / 10 :: Double) <> " km"

-- Maps -----------------------------------------------------------------------------------------------------------------

snapMaxMeters :: Double
snapMaxMeters = 200

matrixChunk, pairChunk :: Int
matrixChunk = 10
-- origin-destination pairs per request
pairChunk = 40

gridMeters, classProbeMeters :: Double
-- road points are sampled at grid points this far apart over everyone's walking area
gridMeters = 200
-- a road's speed is read over this stretch of it, along it either way
classProbeMeters = 100

-- | f over xs, up to parallelism at a time (independent maps-service calls). f must not fail: its result is dropped.
inParallel :: (a -> Environment.Flow b) -> [a] -> Environment.Flow [b]
inParallel f xs = concat <$> mapM (DU.mapConcurrently f) (chunksOf parallelism xs)

parallelism :: Int
parallelism = 16

chunksOf :: Int -> [a] -> [[a]]
chunksOf n xs = case splitAt n xs of
  ([], _) -> []
  (c, rest) -> c : chunksOf n rest

-- | The shared pickup points: per DBSCAN neighbourhood, chosen from the city's transit stops and main-road points within
-- walking distance; whoever no shared point suits walks to the best road near them. Never a side street or someone's
-- home.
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

-- | Where a shuttle may stop near the homes: the city's transit stops within walking distance of anyone (on the road
-- beside them), then the main roads the road network's speeds tell.
stopSites :: Double -> DMOC.MerchantOperatingCity -> [Maps.LatLong] -> Environment.Flow [RP.Site]
stopSites walkMeters merchantOperatingCity homesAt = do
  stops <- transitStopsNear walkMeters merchantOperatingCity homesAt
  hubs <- inParallel (\(stopAt, name) -> (\road -> RP.Site (fromMaybe stopAt road) (Just name) RP.hubClass) <$> nearestRoad merchantOperatingCity stopAt) stops
  roads <- filter (\st -> st.siteClass >= RP.mainRoadClass) <$> roadSites walkMeters merchantOperatingCity homesAt
  pure (hubs <> roads)

-- | The city's transit stops (its metro and bus GTFS feeds; not the corporate shuttle's own feed) within walking distance
-- of anyone, with their names: one nearby-stops call per walking-sized cell of homes per feed, kept for a week. A feed
-- that cannot answer gives none.
transitStopsNear :: Double -> DMOC.MerchantOperatingCity -> [Maps.LatLong] -> Environment.Flow [(Maps.LatLong, Text)]
transitStopsNear walkMeters merchantOperatingCity homesAt = do
  feeds <- fmap concat . forM [BecknSpec.METRO, BecknSpec.BUS] $ \category ->
    either (const []) (filter (\c -> not ("corp_" `T.isPrefixOf` c.feedKey))) <$> withTryCatch "shuttleRoutes:transitFeeds" (SIBC.findAllIntegratedBPPConfig merchantOperatingCity.id category DIBC.MULTIMODAL)
  found <- fmap concat . forM feeds $ \feed ->
    withTryCatch "shuttleRoutes:transitUrl" (MM.getOTPRestServiceReq feed.merchantId merchantOperatingCity.id) >>= \case
      Left _ -> pure []
      Right baseUrl -> concat <$> inParallel (nearby baseUrl feed.feedKey) centres
  let usable (stopAt, _) = any (\h -> RP.walkEstimate h stopAt <= walkMeters) homesAt
      key (stopAt, _) = (round (stopAt.lat * 1e5) :: Integer, round (stopAt.lon * 1e5) :: Integer)
  pure (filter usable (nubOrdOn key found))
  where
    -- straight-line reach of a walk; cells that wide, each asked about from its centre with room for its corners
    reach = walkMeters / 1.3
    lat0 = maybe 0 (.lat) (listToMaybe homesAt)
    dLat = reach / 111000
    dLon = dLat / max 0.2 (cos (lat0 * pi / 180))
    centres = [Maps.LatLong ((fromIntegral y + 0.5) * dLat) ((fromIntegral x + 0.5) * dLon) | (y, x) <- nubOrd [(floor (h.lat / dLat) :: Int, floor (h.lon / dLon) :: Int) | h <- homesAt]]
    nearby baseUrl gtfsId c = do
      let cacheKey = "CorporateShuttle:TransitStops:v1:" <> gtfsId <> ":" <> show (round reach :: Int) <> ":" <> show (round (c.lat * 1e5) :: Integer) <> ":" <> show (round (c.lon * 1e5) :: Integer)
      Redis.safeGet cacheKey >>= \case
        Just cached -> pure [(Maps.LatLong lat lon, name) | (lat, lon, name) <- cached]
        Nothing ->
          withTryCatch "shuttleRoutes:transitStops" (NandiFlow.operatorNearbyStops baseUrl gtfsId c.lat c.lon (Just (2 * reach)) (Just 50) (Just False)) >>= \case
            Right (stops :: [NandiTypes.EnrichedStop]) -> do
              let named = [(s.lat, s.lon, name) | s <- stops, Just name <- [mfilter (not . T.null) s.name]]
              Redis.setExp cacheKey named roadCacheSeconds
              pure [(Maps.LatLong lat lon, name) | (lat, lon, name) <- named]
            Left _ -> pure []

-- | A stop's name, as an address riders recognise: the transit stop it is at (when it is at one), then its address from
-- its coordinates (stopAddress: a landmark right there, the road, the area); else the road the maps service names.
placeLabel :: DMOC.MerchantOperatingCity -> Maybe Text -> Maps.LatLong -> Environment.Flow Text
placeLabel merchantOperatingCity hub p = do
  address <- stopAddress merchantOperatingCity p
  case (hub, address) of
    (Just name, Just addr) -> pure (name <> ", " <> addr)
    (Nothing, Just addr) -> pure addr
    (Just name, Nothing) -> pure name
    (Nothing, Nothing) -> stopName merchantOperatingCity p

-- | A stop's address from reverse geocoding its coordinates: a landmark right beside it when there is one, the road and
-- the area ("Near Forum Mall, Hosur Road, Koramangala 7th Block, Koramangala"). Never a house number, the city, the state
-- or the pin code.
stopAddress :: DMOC.MerchantOperatingCity -> Maps.LatLong -> Environment.Flow (Maybe Text)
stopAddress merchantOperatingCity p = do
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
      parts = nubOrd (catMaybes [("Near " <>) <$> landmark, named ["route"], named ["sublocality_level_2", "neighborhood", "sublocality_level_3"], named ["sublocality_level_1", "sublocality"]])
  pure (if null parts then Nothing else Just (T.intercalate ", " parts))
  where
    landmarkMeters = 150
    usable name = not (T.null name) && not (T.any isDigit (T.take 1 name)) && name /= "Unnamed Road"

-- | Every road point anyone could walk to: the road nearest each home and each grid point gridMeters apart over each
-- home's walking radius (one road per probe, so the probes cover the area), each classed by the road network
-- (classifyRoads).
roadSites :: Double -> DMOC.MerchantOperatingCity -> [Maps.LatLong] -> Environment.Flow [RP.Site]
roadSites walkMeters merchantOperatingCity homesAt = do
  let lat0 = maybe 0 (.lat) (listToMaybe homesAt)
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
      points = Map.elems (Map.fromList [(key r, r) | r <- found])
  classifyRoads merchantOperatingCity points

-- | The road nearest a point when it is within metres (the city's snap-to-road provider); none when the maps service
-- cannot answer.
roadsNear :: Double -> DMOC.MerchantOperatingCity -> Maps.LatLong -> Environment.Flow [(Maps.LatLong, Maybe Text)]
roadsNear metres merchantOperatingCity p = do
  road <- snapToRoad merchantOperatingCity p
  pure [(q, Nothing) | Just q <- [road], RP.metersBetween p q <= metres]

-- | The nearest road to a point, when it is within snapMaxMeters: where a stop (or the office) snaps to.
nearestRoad :: DMOC.MerchantOperatingCity -> Maps.LatLong -> Environment.Flow (Maybe Maps.LatLong)
nearestRoad merchantOperatingCity p = mfilter (\q -> RP.metersBetween p q <= snapMaxMeters) <$> snapToRoad merchantOperatingCity p

-- | The road nearest a point, from the city's snap-to-road provider (Tools.Maps.snapToRoad: OSRM, Google, or whichever
-- the city is configured with), kept for a week. The point is sent as a short trace of two points a few metres apart (a
-- provider snaps a trace, and OSRM needs two points); the first snapped point is where the point is on the road.
snapToRoad :: DMOC.MerchantOperatingCity -> Maps.LatLong -> Environment.Flow (Maybe Maps.LatLong)
snapToRoad merchantOperatingCity p = do
  let cacheKey = "CorporateShuttle:Snap:v1:" <> show (round (p.lat * 1e5) :: Integer) <> ":" <> show (round (p.lon * 1e5) :: Integer)
  Redis.safeGet cacheKey >>= \case
    Just (lat, lon) -> pure (Just (Maps.LatLong lat lon))
    Nothing -> do
      res <- withTryCatch "shuttleRoutes:snap" (Maps.snapToRoad merchantOperatingCity.merchantId merchantOperatingCity.id Nothing (Maps.SnapToRoadReq [p, offsetBy p 5 90] Meter Nothing))
      case res of
        Right resp | Just q <- listToMaybe resp.snappedPoints -> do
          -- "no road here" is not kept: it may only mean the maps service could not answer then
          Redis.setExp cacheKey (q.lat, q.lon) roadCacheSeconds
          pure (Just q)
        _ -> pure Nothing

-- | Each road point's class from the road network itself, not its name: the travel time along the road for
-- classProbeMeters either way (the city's distances provider, Tools.Maps.getDistances) gives the speed the network holds
-- for it (its road class: main roads are fast, lanes and service roads slow), classed by RP.roadClassOf.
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
  void . withTryCatch "shuttleRoutes:roadClassSave" $ forM_ todo $ \p -> whenJust (Map.lookup (key6 p) speeds) $ \kmh -> Redis.setExp (classKey p) (RP.roadClassOf kmh) roadCacheSeconds
  pure [RP.Site p name (fromMaybe (maybe 1 RP.roadClassOf (Map.lookup (key6 p) speeds)) c) | ((p, name), c) <- zip points' cached]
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

-- | Someone no shared point suits walks to the best road the maps service finds within their walk (the road nearest them
-- and nearest eight points around them, the biggest road first, then the nearest); failing that, the road nearest them,
-- however far.
ownStop :: Double -> DMOC.MerchantOperatingCity -> Maps.LatLong -> Environment.Flow RP.Site
ownStop walkMeters merchantOperatingCity p = do
  let reach = walkMeters / 1.3
      probes = p : [offsetBy p (reach / 2) bearing | bearing <- [0, 45 .. 315]]
  found <- concat <$> inParallel (roadsNear reach merchantOperatingCity) probes
  classified <- classifyRoads merchantOperatingCity (filter (\(q, _) -> RP.metersBetween p q <= reach) found)
  case sortOn (\s -> (negate s.siteClass, RP.metersBetween p s.siteAt)) classified of
    s : _ -> pure s
    [] -> maybe (RP.Site p Nothing 1) (\road -> RP.Site road Nothing 1) <$> snapToRoad merchantOperatingCity p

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

-- | The stops driven in order along the roads, every one where it is: minutes from the first at each (the driving, and the
-- wait at every stop, always later than the stop before), the road line, and the metres.
driveThrough :: RP.PlannerConfig -> DMOC.MerchantOperatingCity -> [Maps.LatLong] -> Environment.Flow ([Int], [[Double]], Int)
driveThrough planner merchantOperatingCity pts = do
  (secs, meters, line) <- routeThrough merchantOperatingCity pts
  let alongLine = scanl (+) 0 (zipWith RP.metersBetween line (drop 1 line))
      alongAt ix = fromMaybe 0 (listToMaybe (drop ix alongLine))
      total = max 1 (fromMaybe 1 (lastMay alongLine))
      ixs = anchorIndices line pts
      offsets = drop 1 (scanl (\prev (k, ix) -> if k == (0 :: Int) then 0 else max (prev + 1) (round (alongAt ix / total * fromIntegral secs / 60) + RP.waitedMinutes planner k)) 0 (zip [0 ..] ixs))
  pure (offsets, [[p.lat, p.lon] | p <- line], meters)

-- | Shuttles filled within the ride time as they are really driven. The filling goes by the drive between every two stops;
-- through all its stops a shuttle can take longer (it does not U-turn at one). Those that then take longer than
-- limitMaxRideSecs are filled again knowing what they take, until none does; one still too long after fillRounds is not
-- run, its riders are left off.
fillInTime :: RP.PlannerConfig -> DMOC.MerchantOperatingCity -> RP.PlannerLimits -> (Int -> Maps.LatLong) -> RP.RouteKind -> (RP.PlannerLimits -> ([([Int], [Text])], [Text])) -> Environment.Flow ([([Int], [Text])], [Text])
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

-- | The road (or the area) a stop is on, as the maps service names it, never a house number or an employee's address.
stopName :: DMOC.MerchantOperatingCity -> Maps.LatLong -> Environment.Flow Text
stopName merchantOperatingCity p = do
  -- the nearest road with a name within nameMaxMeters, as the city's road network names it (a maps service without
  -- nearest-road answers is skipped), else the road the place lookup names
  nearest <- withTryCatch "shuttleRoutes:roadName" (Maps.getNearestPoints merchantOperatingCity.merchantId merchantOperatingCity.id Nothing (Maps.GetNearestPointsReq p (Just 10)))
  case either (const Nothing) (\resp -> listToMaybe [name | w <- resp.waypoints, w.distance <= nameMaxMeters, Just name <- [mfilter (not . T.null) w.roadName]]) nearest of
    Just name -> pure name
    Nothing -> do
      res <- withTryCatch "shuttleRoutes:name" (Maps.getPlaceName merchantOperatingCity.merchantId merchantOperatingCity.id Nothing (Maps.GetPlaceNameReq (Maps.ByLatLong p) Nothing Nothing))
      let components = either (const []) (concatMap (.addressComponents)) res
          named kinds = listToMaybe [c.longName | c <- components, any (`elem` c.types) kinds]
      pure $ fromMaybe "Pickup point" (named ["route"])
  where
    nameMaxMeters = 500 :: Double
