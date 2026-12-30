-- | Corporate shuttle planning: what the route planner (the shuttle-route-planner library,
-- Lib.ShuttleRoutePlanner.RoutePlanner, where every algorithm is) needs from outside, for any city:
--
--   config       the city's rider_config.corporateShuttleConfig, the only config the planner goes by (its vehicles and
--                its planner block: the base routes and each session's FR and DR)
--   maps         the routes, with the traffic, and walks for the base plan from the provider the city's config names
--                (getRouteAtDeparture: Google, Disha or OSRM; "Google" below is that provider); the city's OSRM for the roads
--                themselves and whenever that one cannot answer. Nothing is known about a city in code
--   candidates   where a shuttle may stop: the city's transit stops (its metro and bus GTFS feeds) and the roads a
--                shuttle drives near the homes, a road's class told by the speed the road network holds for it
--   caching      road points, their classes, snapped stops and driven routes are kept in Redis (road data barely changes)
module SharedLogic.CorporateShuttle.Planning
  ( -- * Config
    plannerConfigOf,
    stopWaitSeconds,
    fleetLimits,
    plannerProblems,
    sessionReplanConfigOf,

    -- * Riders
    Rider (..),
    legRiders,
    riderOfLeg,
    Pickup (..),
    Unserved (..),

    -- * Maps
    KnownRoads,
    noRoadsYet,
    pickupPoints,
    Sides (..),
    sideOf,
    onTheWay,
    placeLabel,
    closestOn,
    unnamedStop,
    walkDistances,
    googleRoutes,
    nearestRoad,
    roadDistances,
    roadMatrix,
    driveThrough,
    fillInTime,
    Traffic (..),
    Driving (..),
    osrmDriving,
    trafficMatrix,
    nextDeparture,
    matrixChunk,
    inParallel,
    everyInParallel,
    chunksOf,
  )
where

import Control.Applicative ((<|>))
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.List (partition, sort, sortOn)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Time (DayOfWeek (Saturday, Sunday), UTCTime (..), addDays, addUTCTime, dayOfWeek, defaultTimeLocale, formatTime)
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.RiderConfig as DRC
import qualified Domain.Utils as DU
import qualified Environment
import qualified Kernel.External.Maps.OSRM.RoadsClient as OSRM
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Utils.Common (DistanceUnit (Meter), Meters (..), Seconds (..), logInfo, withTryCatch)
import qualified Lib.ShuttleRoutePlanner.RoutePlanner as RP
import qualified Tools.Maps as Maps

-- Config ---------------------------------------------------------------------------------------------------------------

-- | What the planner goes by, from the city's corporateShuttleConfig: its vehicles (the largest is the shuttle the planner
-- fills, the smallest the auto it fills with who is left), and its optional planner block (a value the block leaves out
-- is the library's default).
-- | How long the shuttle waits at each stop, in seconds (planner.stopWaitSec, or the library's default).
stopWaitSeconds :: DRC.CorporateShuttleConfig -> Int
stopWaitSeconds = round . (.stopSecs) . plannerConfigOf

plannerConfigOf :: DRC.CorporateShuttleConfig -> RP.PlannerConfig
plannerConfigOf cfg =
  RP.PlannerConfig
    { seats = maybe d.seats (.seats) largest,
      minSeats = maybe d.minSeats snd sizes,
      walkMeters = walk,
      maxRideSecs = maybe d.maxRideSecs ((* 60) . fromIntegral) (cfg.planner >>= (.maxRideMinutes)),
      stopSecs = maybe d.stopSecs fromIntegral (cfg.planner >>= (.stopWaitSec)),
      autoSeats = maybe d.autoSeats (.seats) smallest,
      autoMinSeats = maybe d.autoMinSeats (.minRiders) smallest,
      rules =
        d.rules
          { RP.extraRideShare = maybe d.rules.extraRideShare ((/ 100) . fromIntegral) (cfg.planner >>= (.extraRidePercent)),
            RP.loneRideExtraSecs = maybe d.rules.loneRideExtraSecs ((* 60) . fromIntegral) (cfg.planner >>= (.loneRideExtraMinutes)),
            RP.morningLeadMinutes = from (.morningLeadMinutes) d.rules.morningLeadMinutes,
            RP.farthestPickupMeters = maybe (max 1000 walk) (max walk . fromIntegral) (cfg.planner >>= (.maxWalkMetersCap)),
            RP.slotGapMinutes = from (.slotGapMinutes) d.rules.slotGapMinutes,
            RP.mergeMeters = maybe d.rules.mergeMeters fromIntegral (cfg.planner >>= (.mergeStopsMeters)),
            RP.endDetourSecs = maybe d.rules.endDetourSecs fromIntegral (cfg.planner >>= (.endStopDetourSec))
          }
    }
  where
    d = RP.defaultPlannerConfig
    walk = maybe d.walkMeters fromIntegral (cfg.planner >>= (.maxWalkMeters))
    (smallest, largest, sizes) = fleetSizes (fromMaybe [] cfg.vehicles)
    from :: (DRC.ShuttlePlannerConfig -> Maybe a) -> a -> a
    from field whenLeftOut = fromMaybe whenLeftOut (cfg.planner >>= field)

-- | The smallest and the largest vehicle there are any of, and the seats of a shuttle and the fewest riders it may run
-- with: as few as the vehicles between the two take (a sedan), as long as no size in between is left without a vehicle.
fleetSizes :: [DRC.ShuttleVehicle] -> (Maybe DRC.ShuttleVehicle, Maybe DRC.ShuttleVehicle, Maybe (Int, Int))
fleetSizes fleet = (listToMaybe vehicles, largest, (\top -> (top.seats, fewest top)) <$> largest)
  where
    vehicles = sortOn (.seats) (filter ((/= Just 0) . (.count)) fleet)
    largest = listToMaybe (reverse vehicles)
    fewest :: DRC.ShuttleVehicle -> Int
    fewest top = foldl (\low v -> if v.seats + 1 >= low then min low v.minRiders else low) top.minRiders (drop 1 (reverse (drop 1 vehicles)))

-- | The limits to fill by with only these vehicles.
fleetLimits :: [DRC.ShuttleVehicle] -> RP.PlannerLimits -> RP.PlannerLimits
fleetLimits fleet lim = case fleetSizes fleet of
  (Just smallest, _, Just (most, fewest)) -> lim {RP.limitSeats = most, RP.limitMinSeats = fewest, RP.limitAutoSeats = smallest.seats, RP.limitAutoMinSeats = smallest.minRiders}
  _ -> lim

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
    <> ["planner.maxRideMinutes must be positive" | p.maxRideSecs <= 0]
    <> ["planner.stopWaitSec must be from 0 to 600" | p.stopSecs < 0 || p.stopSecs > 600]
    <> ["planner.slotGapMinutes must be at least 30" | p.rules.slotGapMinutes < 30]
    <> ["planner.mergeStopsMeters must not be negative" | p.rules.mergeMeters < 0]
    <> ["planner.endStopDetourSec must not be negative" | p.rules.endDetourSecs < 0]
    <> ["planner.extraRidePercent must not be negative" | p.rules.extraRideShare < 0]
    <> ["planner.loneRideExtraMinutes must not be negative" | p.rules.loneRideExtraSecs < 0]
    <> ["planner.morningLeadMinutes must not be negative" | p.rules.morningLeadMinutes < 0]
    <> ["planner.farthestPickupMeters must be positive" | p.rules.farthestPickupMeters <= 0]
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

-- | A shared pickup point (also where the evening shuttle drops them): a transit stop or a main road, with the transit
-- stop's name when it is one, and who uses it; pickupAt on the side of its road the morning shuttle drives on,
-- pickupEveningAt on the evening's. At the door: on the road at someone's home, the shuttle going in to it
-- (a gated layout, say), because every main road is further than people walk.
data Pickup = Pickup {pickupAt :: Maps.LatLong, pickupEveningAt :: Maps.LatLong, pickupRoad :: Maybe Text, pickupRiders :: [Text], pickupAtDoor :: Bool}

-- | Someone the plan does not serve (in one slot, or at all): who, why (a code) and the detail ops read.
data Unserved = Unserved {unservedRider :: Text, unservedReason :: Text, unservedDetail :: Text}
  deriving (Generic, Show, ToJSON, FromJSON)

-- Maps -----------------------------------------------------------------------------------------------------------------

snapMaxMeters :: Double
snapMaxMeters = 200

matrixChunk :: Int
matrixChunk = 10

-- How hard the planner looks, and how near is near (metres and seconds)
classProbeMeters, passingSlackSecs, comesBackWithin, endStopShare, worthMovingSecs, onTheWayMeters, roadSpeedStretchMeters, ownStopSpacing :: Double
classProbeMeters = 100 -- a road's class is read on a route to a point this far east
passingSlackSecs = 30 -- how much the same drive may differ when asked for again
comesBackWithin = 1500 -- how far round a stop a shuttle coming back is looked for
endStopShare = 0.5 -- the drive to a route's end stop counts this much against the walk
worthMovingSecs = 5 -- a stop moves only for more than this
onTheWayMeters = 25 -- how near the way a stop counts as on it
roadSpeedStretchMeters = 30 -- a road's speed is read over this much of it
ownStopSpacing = 60 -- places nearer each other than this are one walk

spotsTried, placesTried, ownStopWalks, ownStopChecks, trafficSamples, fillRounds :: Int
spotsTried = 2 -- places on its shuttle's way a stop tries
placesTried = 10 -- places tried for a stop by OSRM, the nearest its homes
ownStopWalks = 8 -- places compared for one person's stop, by OSRM
ownStopChecks = 3 -- of those, walks Google is asked for at most: the best one, the next only when it is too far
trafficSamples = 6 -- drives Google is asked for to know how much the traffic slows a way down
fillRounds = 8 -- how often shuttles that take too long are filled again

-- | f over xs, up to parallelism at a time (independent maps-service calls). f must not fail: its result is dropped.
inParallel :: (a -> Environment.Flow b) -> [a] -> Environment.Flow [b]
inParallel f xs = concat <$> mapM (DU.mapConcurrently f) (chunksOf parallelism xs)

-- | inParallel keeping every answer, in order: a failure is thrown on, as forM would.
everyInParallel :: (a -> Environment.Flow b) -> [a] -> Environment.Flow [b]
everyInParallel f xs = inParallel (withTryCatch "corporateShuttle:inParallel" . f) xs >>= mapM (either throwM pure)

parallelism :: Int
parallelism = 16

chunksOf :: Int -> [a] -> [[a]]
chunksOf n xs = case splitAt n xs of
  ([], _) -> []
  (c, rest) -> c : chunksOf n rest

-- | The pickup points: everyone's stop on a main road they can walk to (ownStop), those near each other joined (mergeNear),
-- each on the side of the road its shuttle drives on (facingOffice). trafficFor: the traffic each way (True to the office).
pickupPoints :: KnownRoads -> RP.PlannerConfig -> (Bool -> Maybe Traffic) -> DMOC.MerchantOperatingCity -> Maps.LatLong -> [Rider] -> Environment.Flow [Pickup]
pickupPoints known planner trafficFor merchantOperatingCity officeAt riders = do
  let -- riders at one spot (to about ten metres: one building) are one home
      homes = [(r0.home, map (.riderId) rs) | rs@(r0 : _) <- Map.elems (Map.fromListWith (flip (<>)) [(spot r.home, [r]) | r <- riders])]
      homeOf = Map.fromList [(rid, homeAt) | (homeAt, rids) <- homes, rid <- rids]
      -- everyone at a pickup can walk to the place: within walkMeters, or no further than they walk now
      canWalkTo pk place = do
        let homesOf = nubOrdOn spot (mapMaybe (`Map.lookup` homeOf) pk.pickupRiders)
        guessed <- likelyWalks merchantOperatingCity [(h, place) | h <- homesOf]
        -- Google is asked only about a place everyone can likely walk to
        if any (> walkMeters) guessed
          then pure False
          else do
            there <- walkDistances (googleUnitsKey trafficFor) merchantOperatingCity [(h, place) | h <- homesOf]
            let far = [h | (h, walk) <- zip homesOf there, walk > walkMeters]
            now <- walkDistances (googleUnitsKey trafficFor) merchantOperatingCity [(h, pk.pickupAt) | h <- far]
            pure (and (zipWith (<=) (filter (> walkMeters) there) now))
  -- a few homes at a time: each looks at many roads at once itself
  stops <- fmap concat . forM (chunksOf 8 homes) . everyInParallel $ \(homeAt, rids) -> do
    (road, atDoor) <- ownStop known planner trafficFor merchantOperatingCity officeAt homeAt
    pure (Pickup {pickupAt = road.siteAt, pickupEveningAt = road.siteAt, pickupRoad = road.siteRoad, pickupRiders = rids, pickupAtDoor = atDoor}, not atDoor && road.siteClass >= RP.mainRoadClass)
  merged <- mergeNear planner.rules canWalkTo stops
  -- stops landing together once on the office's side of their road are one too
  facing <- inParallel (\(pk, onMain) -> (\q -> (pk {pickupAt = q}, onMain)) <$> facingSide canWalkTo True pk) merged
  together <- map fst <$> mergeNear planner.rules canWalkTo facing
  inParallel (\pk -> (\q -> pk {pickupEveningAt = q}) <$> facingSide canWalkTo False pk) together
  where
    walkMeters = planner.walkMeters
    spot p = (round (p.lat * 1e4) :: Integer, round (p.lon * 1e4) :: Integer)
    facingSide canWalkTo morning pk
      | pk.pickupAtDoor = pure pk.pickupAt
      | otherwise = do
        q <- facingOffice known planner.rules morning merchantOperatingCity officeAt pk.pickupAt
        -- the evening shuttle drops them at the morning's stop, over the road: fine even when the walk round to cross it is
        -- past the limit
        walkable <- if not morning || placeKey q == placeKey pk.pickupAt then pure True else canWalkTo pk q
        pure (if walkable then q else pk.pickupAt)

-- | Where a stop is each way: one place, or the two sides of a divided road.
data Sides = Sides {toOfficeSide :: Maps.LatLong, fromOfficeSide :: Maps.LatLong}
  deriving (Eq)

-- | A stop's side one way (True to the office).
sideOf :: Bool -> Sides -> Maps.LatLong
sideOf morning sides = if morning then sides.toOfficeSide else sides.fromOfficeSide

-- | Every stop where its shuttles lose the least time for it, on each of its routes (way, True to the office, and nodes in
-- driving order), never past the walk limit (but for the evening side of a stop that is within it). By OSRM
-- (settle, placeStop: a place to turn round at or come back past loses to any other; alongTheDrive, nearTheHome). Google is
-- asked only about where the stops ended up: the drives there (alongTheDrive tries other places by Google only when its
-- drive turns back) and at last the walks (backInReach). Gives every node where it is now. waysBefore, placedBefore: the routes
-- whose stops were placed already, and where: only the stops of the other routes are placed, the rest stay there.
onTheWay :: KnownRoads -> RP.PlannerConfig -> (Bool -> Maybe Traffic) -> DMOC.MerchantOperatingCity -> IntMap.IntMap Sides -> IntMap.IntMap [Maps.LatLong] -> ([(Bool, [Int])], IntMap.IntMap Sides) -> [(Bool, [Int])] -> Environment.Flow (IntMap.IntMap Sides)
onTheWay known planner trafficFor merchantOperatingCity nodes homesAt (waysBefore, placedBefore) ways = do
  asTheyWere <- flip everyInParallel toPlace $ \n -> (n,) . maximum . (walkMeters :) <$> walkDistances unitsKey merchantOperatingCity [(h, q) | Just q <- [placeOf nodes True n], h <- homesOf n]
  let allowedWalk = IntMap.fromList asTheyWere
  settled <- settle allowedWalk startAt
  let stopSides = [(morning, n) | morning <- [True, False], n <- toPlace, or [way == morning && n `elem` ns | (way, ns) <- ways]]
  -- the drives between the stops are asked for at once, for alongTheDrive to find kept
  forM_ [True, False] $ \morning -> whenJust (trafficFor morning) $ \t -> void $ trafficDrives t merchantOperatingCity (nubOrdOn (\(a, b) -> (placeKey a, placeKey b)) [leg | (way, ns) <- ways, way == morning, let pts = mapMaybe (placeOf settled morning) ns, leg <- zip pts (drop 1 pts)])
  along <- sideBySide alongTheDrive settled (byRoutes stopSides)
  atHomes <- sideBySide nearTheHome along (byRoutes stopSides)
  -- (their walks too are asked for at once)
  void $ walkDistances unitsKey merchantOperatingCity [(h, q) | (morning, n) <- stopSides, Just q <- [placeOf atHomes morning n], Just before <- [placeOf nodes morning n], placeKey q /= placeKey before, morning || not (acrossFromMorning atHomes n q), h <- homesOf n]
  -- the evenings after the mornings: an evening's stop is looked at by where its morning's is
  foldM (\placed way -> sideBySide (backInReach allowedWalk) placed [[side] | side <- stopSides, fst side == way]) atHomes [True, False]
  where
    -- the stops in parts, those of routes that share a stop one way together: where a stop goes depends on the others of its
    -- own part alone, so the parts are done at once and come out as they would one after the other
    byRoutes sides = [[side | side@(morning, n) <- sides, morning == way, n `elem` ks] | (way, ks) <- foldl joined [] ways]
    joined parts (morning, ns) =
      let own = filter (/= 0) ns
          (sharing, others) = partition (\(way, ks) -> way == morning && any (`elem` own) ks) parts
       in (morning, nubOrd (own <> concatMap snd sharing)) : others
    sideBySide step placed parts = do
      done <- everyInParallel (\part -> (part,) <$> foldM step placed part) parts
      pure (foldl (\soFar (part, after) -> foldl (\p (morning, n) -> maybe p (\q -> moveSide morning n q p) (placeOf after morning n)) soFar part) placed done)
    walkMeters = planner.walkMeters
    rules = planner.rules
    unitsKey = googleUnitsKey trafficFor
    stopNodes = nubOrd (filter (/= 0) (concatMap snd ways))
    toPlace = nubOrd (filter (/= 0) (concatMap snd (filter (`notElem` waysBefore) ways)))
    startAt = IntMap.union (IntMap.withoutKeys placedBefore (IntSet.fromList toPlace)) nodes
    placeOf placed morning k = sideOf morning <$> IntMap.lookup k placed
    homesOf n = IntMap.findWithDefault [] n homesAt
    roadLineOf pts = (\(_, _, line) -> line) <$> routeThrough merchantOperatingCity pts
    linesOf placed = everyInParallel (\(morning, ns) -> roadLineOf (mapMaybe (placeOf placed morning) ns)) ways
    -- every stop once: those with no route in common at once, as where a stop goes depends on the others of its routes
    settle allowedWalk placed = do
      routeLines <- linesOf placed
      let placeSome soFar these = do
            done <- everyInParallel (\n -> (n,) <$> placeStop allowedWalk routeLines soFar n) these
            pure (foldl (\p (n, after) -> maybe p (\sides -> IntMap.insert n sides p) (IntMap.lookup n after)) soFar done)
      foldM placeSome placed (concatMap (chunksOf 4) (foldl withoutMates [] toPlace))
    withoutMates batches n = case break (all (not . sameRoute n)) batches of
      (full, batch : rest) -> full <> ((batch <> [n]) : rest)
      (full, []) -> full <> [[n]]
    sameRoute n k = or [n `elem` ns && k `elem` ns | (_, ns) <- ways]
    -- the furthest anyone walks from the homes to each place
    furthestWalks mbUnitsKey homes places = do
      walks <- walkDistances mbUnitsKey merchantOperatingCity [(h, q) | q <- places, h <- homes]
      pure (map (maximum . (0 :)) (chunksOf (length homes) walks))
    -- the stop before n and the one after it, on each route
    neighbours placed n = [(morning, neighbour (ix - 1), neighbour (ix + 1)) | (morning, ns) <- ways, let neighbour ix = if ix < 0 then Nothing else placeOf placed morning =<< listToMaybe (drop ix ns), (ix, k) <- zip [0 :: Int ..] ns, k == n]
    -- a route's drive by Google from the stop before through a place to the stop after: its seconds and road lines
    googleThrough (morning, before, after) q = case trafficFor morning of
      Nothing -> pure Nothing
      Just t -> fmap (\legs -> (fromIntegral (sum [secs | (secs, _, _) <- legs]) :: Double, [line | (_, _, line) <- legs])) . sequence <$> trafficDrives t merchantOperatingCity ([(b, q) | Just b <- [before]] <> [(q, a) | Just a <- [after]])
    osrmThrough (_, before, after) q = do
      let pts = catMaybes [before, Just q, after]
      (secs, _, line) <- routeThrough merchantOperatingCity pts
      pure (fromIntegral secs :: Double, stopToStop line pts)
    moveSide morning n q = IntMap.adjust (\sides -> if morning then sides {toOfficeSide = q} else sides {fromOfficeSide = q}) n
    oneWay placed morning n = [way | way@(towards, _, _) <- neighbours placed n, towards == morning]
    furthestOf homes q = maximum (0 : [RP.metersBetween h q | h <- homes])
    roadLine parts = [(a, b) | part <- parts, (a, b) <- zip part (drop 1 part)]
    googleWalk homes q = maximum . (0 :) <$> furthestWalks unitsKey homes [q]
    osrmWalk homes q = maximum . (0 :) <$> furthestWalks Nothing homes [q]
    -- the evening side of the morning's stop (the mornings are looked at first)
    acrossFromMorning placed n stopNow = maybe False ((<= rules.acrossMeters) . RP.metersBetween stopNow) (placeOf placed True n)
    backInReach allowedWalk placed (morning, n) = case (placeOf placed morning n, placeOf nodes morning n) of
      (Just stopNow, Just before) | placeKey stopNow /= placeKey before,
                                    morning || not (acrossFromMorning placed n stopNow) -> do
        walk <- googleWalk (homesOf n) stopNow
        pure (if walk > IntMap.findWithDefault walkMeters n allowedWalk then moveSide morning n before placed else placed)
      _ -> pure placed
    -- a stop goes onto the way its shuttle drives without it, or just before the turn it would make for it (withoutSpur),
    -- where that is nearest its homes: when the shuttle turns back or drives less for it, or the walk is shorter
    alongTheDrive placed (morning, n) = case (placeOf placed morning n, homesOf n) of
      (Just stopNow, homes@(_ : _)) -> do
        let between = oneWay placed morning n
            googleNow q = sequence <$> forM between (\way -> googleThrough way q)
            osrmNow q = forM between (`osrmThrough` q)
            directOf way@(_, before, after) = case (before, after) of
              (Just b, Just a) -> osrmThrough (morning, Nothing, Just a) b
              _ -> osrmThrough way stopNow
        googleNow stopNow >>= \case
          Just googleDrives -> do
            googleProblems <- problemsOf googleDrives
            osrmDrives <- osrmNow stopNow
            directDrives <- forM between directOf
            -- other places are tried by Google only to get rid of what its drive does wrong here, else by OSRM; a place is
            -- always held against this one by the same maps
            let fixing = googleProblems > 0
                drivesNow = if fixing then googleDrives else osrmDrives
                drivesTo q = if fixing then googleNow q else Just <$> osrmNow q
            problemsNow <- if fixing then pure googleProblems else problemsOf osrmDrives
            walkNow <- osrmWalk homes stopNow
            let furthest = furthestOf homes
                secsOfAll = sum . map fst
                onWay = [(roadLine parts, if fixing then withoutSpur partsNow else []) | ((_, parts), (_, partsNow)) <- zip directDrives drivesNow]
                passes q (line, points) = or [RP.metersBetween q (closestOn a b q) <= onTheWayMeters | (a, b) <- line] || any ((<= onTheWayMeters) . RP.metersBetween q) points
                clearOf q = all (\o -> RP.metersBetween q o > 2 * onTheWayMeters) (concat [catMaybes [before, after] | (_, before, after) <- between]) && maybe True (\office -> RP.metersBetween q office >= rules.officeClearMeters) (placeOf nodes True 0)
                detour = fixing || secsOfAll osrmDrives > secsOfAll directDrives + rules.detourSecs
                spots = sortOn furthest [q | (line, points) <- onWay, q <- points <> concat [a : [closestOn a b h | h <- homes] | (a, b) <- line], furthest q <= walkMeters, detour || furthest q + rules.nearerMeters <= furthest stopNow, clearOf q, all (passes q) onWay]
                spaced = foldl (\taken q -> if all ((> 40) . RP.metersBetween q) taken then taken <> [q] else taken) [] spots
                better walk problems secs = problems < problemsNow || (problems == problemsNow && (secs < secsOfAll drivesNow - rules.detourSecs || (walk + rules.nearerMeters <= walkNow && secs <= secsOfAll drivesNow + passingSlackSecs)))
                firstBetter = \case
                  [] -> pure placed
                  q : rest -> do
                    walk <- osrmWalk homes q
                    if walk > walkMeters || (not detour && walk + rules.nearerMeters > walkNow)
                      then firstBetter rest
                      else
                        drivesTo q >>= \case
                          Nothing -> pure placed
                          Just there -> do
                            problems <- problemsOf there
                            if better walk problems (secsOfAll there) then pure (moveSide morning n q placed) else firstBetter rest
            sites <- sitesAt known rules merchantOperatingCity (take (2 * spotsTried) spaced)
            -- never in an underpass or on a flyover
            firstBetter (take spotsTried [site.siteAt | site <- sites, site.siteClass > 0])
          _ -> pure placed
      _ -> pure placed
    -- the first stop to the office (the last from it) of a single home goes to the home, unless the street has only one way in
    -- and out (goesThrough): then to the nearest place that does not. A stop on a main road stays there: no shuttle goes into
    -- a street for someone who can walk to a main road
    nearTheHome placed side@(morning, n) = do
      stopSite <- maybe (pure []) (sitesAt known rules merchantOperatingCity . pure) (placeOf placed morning n)
      if any ((>= RP.mainRoadClass) . (.siteClass)) stopSite then pure placed else goToTheHome placed side
    goToTheHome placed (morning, n) = case (placeOf placed morning n, nubOrdOn placeKey (homesOf n), oneWay placed morning n) of
      (Just stopNow, [homeAt], between@((_, before, after) : _))
        | all (\(_, b, a) -> isNothing (if morning then b else a)) between,
          Just next <- if morning then after else before,
          RP.metersBetween homeAt stopNow > rules.nearerMeters -> do
          let lineFrom q = case trafficFor morning of
                Nothing -> pure Nothing
                Just _ -> Just . second concat <$> osrmThrough (morning, if morning then Nothing else Just next, if morning then Just next else Nothing) q
          walkNow <- osrmWalk [homeAt] stopNow
          (,) <$> lineFrom homeAt <*> lineFrom stopNow >>= \case
            (Just (_, line), Just (secsNow, _)) -> do
              let outwards = if morning then line else reverse line
                  spots = map snd (takeWhile ((<= walkNow) . fst) (spacedAlong 40 walkMeters outwards))
              sites <- sitesAt known rules merchantOperatingCity spots
              let firstFit = \case
                    [] -> pure placed
                    q : rest -> do
                      through <- goesThrough morning merchantOperatingCity q next
                      walk <- if through then osrmWalk [homeAt] q else pure walkNow
                      if not through || walk + rules.nearerMeters > walkNow
                        then firstFit rest
                        else maybe placed (\(secs, _) -> if secs <= secsNow + rules.endDetourSecs then moveSide morning n q placed else placed) <$> lineFrom q
              firstFit [site.siteAt | site <- sites, site.siteClass >= 2]
            _ -> pure placed
      _ -> pure placed
    problemsOf drives = sum <$> forM drives (routeProblems rules merchantOperatingCity . snd)
    placeStop allowedWalk routeLines placed n = case (IntMap.lookup n placed, homesOf n) of
      (Just stopNow, homes@(_ : _)) -> do
        let allowed = IntMap.findWithDefault walkMeters n allowedWalk
            furthest q = maximum (0 : [RP.metersBetween h q | h <- homes])
            between = neighbours placed n
            -- the ways shuttles stop here, and the sides that makes it use
            waysHere = nubOrd [morning | (morning, _, _) <- between]
            sidesUsed sides = nubOrdOn placeKey [sideOf morning sides | morning <- waysHere]
            stopsOf ks = concat [[st.toOfficeSide, st.fromOfficeSide] | k <- nubOrd (filter (`notElem` [0, n]) ks), Just st <- [IntMap.lookup k placed]]
            sameRouteStops = stopsOf (concat [ns | (_, ns) <- ways, n `elem` ns])
            otherStops = stopsOf stopNodes
            -- no walk is shorter than the straight line: what is left is walked below
            allowedAt q =
              furthest q <= allowed
                && maybe True (\office -> RP.metersBetween q office >= rules.officeClearMeters) (placeOf nodes True 0)
                && all (\o -> RP.metersBetween q o > 2 * onTheWayMeters) sameRouteStops
            share before after = if isJust before && isJust after then 1 else endStopShare
            costOf walk site secs = placeCost walk (any ((<= onTheWayMeters) . RP.metersBetween site.siteAt) otherStops) site.siteClass secs
            -- the drives through a place on each route one way: their time, and their road lines stop to stop
            drive morning q = forM [way | way@(towards, _, _) <- between, towards == morning] $ \way@(_, before, after) -> first (share before after *) <$> osrmThrough way q
            driveSides sides = concat <$> everyInParallel (\morning -> drive morning (sideOf morning sides)) waysHere
            turnsAndTime drives = (sum (map (turnsBackAt . snd) drives), sum (map fst drives))
            offMainRoad site = if site.siteClass >= RP.mainRoadClass then 0 else 1 :: Int
            -- fewer things no shuttle should do, else a real gain
            betterThan (wrongNow, costNow) (wrong, cost) = wrong < wrongNow || (wrong == wrongNow && cost < costNow - worthMovingSecs)
            -- a place with the best side of its road each way, what it costs and the furthest walk to it
            judge (site, walk, across) = do
              chosen <- flip everyInParallel waysHere $ \morning -> do
                options <- forM ((site.siteAt, walk) : [side' | side'@(_, sideWalk) <- across, not morning || sideWalk <= allowed]) $ \(q, sideWalk) -> (\drives -> (turnsAndTime drives, (q, sideWalk))) <$> drive morning q
                pure (morning, foldl1 (\best option -> if betterThan (fst best) (fst option) then option else best) options)
              let side morning = maybe site.siteAt (fst . snd) (lookup morning chosen)
                  walkThere = maximum (walk : [sideWalk | (_, (_, (_, sideWalk))) <- chosen])
                  (turns, secs) = (sum [t | (_, ((t, _), _)) <- chosen], sum [t | (_, ((_, t), _)) <- chosen])
              pure ((offMainRoad site + turns, costOf walkThere site secs), (site, Sides {toOfficeSide = side True, fromOfficeSide = side False}))
        -- the way each shuttle would drive without the stop
        directLines <- forM [[before, after] | (_, Just before, Just after) <- between] roadLineOf
        let stopAt = fromMaybe stopNow.toOfficeSide (listToMaybe (sidesUsed stopNow))
            -- the routes' lines share roads: a place on two of them (to about ten metres) is tried once
            spot q = (round (q.lat * 1e4) :: Integer, round (q.lon * 1e4) :: Integer)
            tried = take placesTried . nubOrdOn spot . sortOn furthest . filter allowedAt $ sidesUsed stopNow <> otherStops <> concatMap (placesAlong homes) (directLines <> routeLines)
        sites <- sitesAt known rules merchantOperatingCity (stopAt : tried)
        walks <- furthestWalks Nothing homes (map (.siteAt) sites)
        let possible = [(site, walk) | (site, walk) <- drop 1 (zip sites walks), site.siteClass >= RP.mainRoadClass, walk <= allowed]
        across <- inParallel (\(site, _) -> acrossTheRoad known rules merchantOperatingCity site) possible
        acrossWalks <- furthestWalks Nothing homes (concat across)
        let walkTo = Map.fromList (zip (map placeKey (concat across)) acrossWalks)
            -- OSRM's walk is a car's, which can have far to go to turn: nobody walks much more than over the road
            overTheRoad site walk q = min (Map.findWithDefault walk (placeKey q) walkTo) (walk + 2 * RP.metersBetween site.siteAt q)
        drivesNow <- driveSides stopNow
        others <- inParallel (\((site, walk), sides) -> judge (site, walk, [(q, overTheRoad site walk q) | q <- sides])) (zip possible across)
        pure $ case zip sites walks of
          (siteNow, walkNow) : _
            | (turns, secs) <- turnsAndTime drivesNow,
              (best, (_, sides)) : _ <- sortOn fst others,
              betterThan (offMainRoad siteNow + turns, costOf walkNow siteNow secs) best ->
              IntMap.insert n sides placed
          _ -> placed
      _ -> pure placed

-- | Whether a shuttle can come to a place one way and leave it another (not in a street with one way in and out).
goesThrough :: Bool -> DMOC.MerchantOperatingCity -> Maps.LatLong -> Maps.LatLong -> Environment.Flow Bool
goesThrough morning merchantOperatingCity q next = do
  around <- catMaybes <$> inParallel (nearestRoad merchantOperatingCity . offsetBy q 400) [0, 45 .. 315]
  lineNext <- lineOf (if morning then [q, next] else [next, q])
  linesAround <- inParallel (\o -> lineOf (if morning then [o, q] else [q, o])) around
  -- one such way can be a loop through the same lanes
  pure (length (filter (\line -> not (if morning then turnsRound line lineNext else turnsRound lineNext line)) linesAround) >= 2)
  where
    lineOf pts = (\(_, _, line) -> line) <$> routeThrough merchantOperatingCity pts

-- | The other side of a place's road, when it is a divided one.
acrossTheRoad :: KnownRoads -> RP.PlannerRules -> DMOC.MerchantOperatingCity -> RP.Site -> Environment.Flow [Maps.LatLong]
acrossTheRoad known rules merchantOperatingCity site = do
  beside <- roadsNear (Just known) 4 rules.acrossMeters merchantOperatingCity site.siteAt
  classed <- classifyRoads rules merchantOperatingCity [road | road@(q, name) <- beside, name == site.siteRoad, RP.metersBetween q site.siteAt > 5]
  pure (nubOrdOn placeKey [s.siteAt | s <- classed, s.siteClass >= RP.mainRoadClass])

-- | How many things are wrong with a route (its road lines stop to stop): turning back at a stop, or a long narrow street.
routeProblems :: RP.PlannerRules -> DMOC.MerchantOperatingCity -> [[Maps.LatLong]] -> Environment.Flow Int
routeProblems rules merchantOperatingCity parts = do
  narrow <- inParallel (narrowMeters rules merchantOperatingCity) parts
  pure (turnsBackAt parts + length (filter (> rules.narrowStreetMeters) narrow))

-- | How many of the stops between these road lines the shuttle turns round at or comes back past.
turnsBackAt :: [[Maps.LatLong]] -> Int
turnsBackAt parts = length (filter identity (zipWith comesBack parts (drop 1 parts)))

-- | Whether a shuttle turns round at a stop, or after it drives back past where it was before it.
comesBack :: [Maps.LatLong] -> [Maps.LatLong] -> Bool
comesBack arriving leaving = turnsRound arriving leaving || or [near a b | (covered, a) <- cameBy, covered >= 100, (_, b) <- leavesBy]
  where
    cameBy = spacedAlong 25 comesBackWithin (reverse arriving)
    leavesBy = spacedAlong 25 comesBackWithin leaving
    near a b = abs (a.lat - b.lat) < 0.0005 && RP.metersBetween a b <= sameRoadMeters
    sameRoadMeters = 40

-- | Whether a shuttle leaves a stop by the road it came: 25 m before the stop and 25 m after it are nearly the same place.
turnsRound :: [Maps.LatLong] -> [Maps.LatLong] -> Bool
turnsRound arriving leaving = case (drop 1 (spacedAlong 25 50 (reverse arriving)), drop 1 (spacedAlong 25 50 leaving)) of
  ((_, a) : _, (_, b) : _) -> RP.metersBetween a b <= 12
  _ -> False

-- | The drive to a stop and on from it, without the road it goes both up and down for the stop.
withoutSpur :: [[Maps.LatLong]] -> [Maps.LatLong]
withoutSpur = \case
  [arriving, leaving] -> clearOf leaving (reverse arriving) <> clearOf arriving leaving
  _ -> []
  where
    clearOf other line = [q | (_, q) <- spacedAlong 20 comesBackWithin line, all (\(a, b) -> RP.metersBetween q (closestOn a b q) > spurMeters) (zip other (drop 1 other))]
    spurMeters = 30

-- | Points every so many metres along a road line, from its start to at most so far, with the metres to each.
spacedAlong :: Double -> Double -> [Maps.LatLong] -> [(Double, Maps.LatLong)]
spacedAlong spacing reach line = go 0 (zip3 starts line (drop 1 line))
  where
    starts = scanl (+) 0 (zipWith RP.metersBetween line (drop 1 line))
    go along segments
      | along > reach = []
      | otherwise = case dropWhile (\(start, a, b) -> start + RP.metersBetween a b < along) segments of
        [] -> []
        rest@((start, a, b) : _) ->
          let len = RP.metersBetween a b
              part = if len <= 0 then 0 else (along - start) / len
           in (along, Maps.LatLong (a.lat + part * (b.lat - a.lat)) (a.lon + part * (b.lon - a.lon))) : go (along + spacing) rest

-- | The metres of a road line on streets smaller than a main road, by OSRM's speeds; 0 when OSRM cannot follow it.
narrowMeters :: RP.PlannerRules -> DMOC.MerchantOperatingCity -> [Maps.LatLong] -> Environment.Flow Double
narrowMeters rules merchantOperatingCity line = case map snd (spacedAlong spacing lineMeters line) <> maybe [] pure (lastMay line) of
  a : rest@(_ : _) | lineMeters > rules.narrowStreetMeters -> do
    followed <- either (const Nothing) identity <$> withTryCatch "shuttleRoutes:narrowStreets" (Maps.getRoadDetails merchantOperatingCity.merchantId merchantOperatingCity.id (a :| rest))
    pure $ case followed of
      Just route
        | route.distance <= 1.3 * lineMeters ->
          sum
            [ metres
              | leg <- route.legs,
                Just annotation <- [leg.annotation],
                (speed, metres) <- zip (fromMaybe [] annotation.speed) (fromMaybe [] annotation.distance),
                speed > 0,
                RP.roadClassOf rules (speed * 3.6) < RP.mainRoadClass
            ]
      _ -> 0
  _ -> pure 0
  where
    lineMeters = sum (zipWith RP.metersBetween line (drop 1 line))
    -- OSRM takes a hundred points or so
    spacing = max 150 (lineMeters / 80)

-- | A route's road line cut at its stops, one part between each two.
stopToStop :: [Maps.LatLong] -> [Maps.LatLong] -> [[Maps.LatLong]]
stopToStop line pts = [take (to - from + 1) (drop from line) | (from, to) <- zip ixs (drop 1 ixs)]
  where
    ixs = anchorIndices line pts

-- | The road each point is on (within onTheWayMeters) and its class, the points where they are.
sitesAt :: KnownRoads -> RP.PlannerRules -> DMOC.MerchantOperatingCity -> [Maps.LatLong] -> Environment.Flow [RP.Site]
sitesAt known rules merchantOperatingCity points = classifyRoads rules merchantOperatingCity =<< inParallel (\q -> (\road -> (q, listToMaybe road >>= snd)) <$> roadsNear (Just known) 1 onTheWayMeters merchantOperatingCity q) points

-- | The sites in order, without those within metres of one already taken.
spreadOut :: Double -> [RP.Site] -> [RP.Site]
spreadOut metres = foldl (\taken s -> if all ((> metres) . RP.metersBetween s.siteAt . (.siteAt)) taken then taken <> [s] else taken) []

-- | What a place costs a stop, in seconds: the drive through it, a little for the walk, more on a lesser road.
placeCost :: Double -> Bool -> Int -> Double -> Double
placeCost walk shared roadClass driveSecs = driveSecs + walk * 0.1 + roadCost - (if shared then 15 else 0)
  where
    roadCost
      | roadClass >= RP.majorRoadClass = 0
      | roadClass >= RP.mainRoadClass = 20
      | otherwise = 120

-- | The places on a road line to try for a stop: one every placeSpacing, and the nearest to each home.
placesAlong :: [Maps.LatLong] -> [Maps.LatLong] -> [Maps.LatLong]
placesAlong homes roadLine = map snd . nubOrdOn fst $ concatMap nearestHomes legs <> concatMap spaced legs
  where
    placeSpacing = 30
    legs = zip roadLine (drop 1 roadLine)
    nearestHomes leg@(a, b) = [(spotOf leg q, q) | h <- homes, let q = closestOn a b h]
    spaced leg@(a, b) =
      let parts = max 1 (ceiling (RP.metersBetween a b / placeSpacing)) :: Int
       in [(spotOf leg q, q) | k <- [0 .. parts], let part = fromIntegral k / fromIntegral parts, let q = Maps.LatLong (a.lat + part * (b.lat - a.lat)) (a.lon + part * (b.lon - a.lon))]
    spotOf (a, b) q = (round (q.lat * 4000) :: Integer, round (q.lon * 4000) :: Integer, b.lat >= a.lat, b.lon >= a.lon)

-- | The point of the line from a to b nearest p.
closestOn :: Maps.LatLong -> Maps.LatLong -> Maps.LatLong -> Maps.LatLong
closestOn a b p =
  let k = cos (a.lat * pi / 180)
      (bx, by) = ((b.lon - a.lon) * k, b.lat - a.lat)
      (px, py) = ((p.lon - a.lon) * k, p.lat - a.lat)
      len2 = bx * bx + by * by
      t = if len2 <= 0 then 0 else max 0 (min 1 ((px * bx + py * by) / len2))
   in Maps.LatLong (a.lat + t * (b.lat - a.lat)) (a.lon + t * (b.lon - a.lon))

-- | Stops within mergeMeters of a stop on a main road (or at a door) join it, the busiest first, when their riders can walk
-- there.
mergeNear :: RP.PlannerRules -> (Pickup -> Maps.LatLong -> Environment.Flow Bool) -> [(Pickup, Bool)] -> Environment.Flow [(Pickup, Bool)]
mergeNear rules canWalkTo = go . sortOn (\(pk, onMain) -> (not onMain, negate (length pk.pickupRiders)))
  where
    go [] = pure []
    go ((pk, onMain) : rest)
      | not onMain && not pk.pickupAtDoor = ((pk, onMain) :) <$> go rest
      | otherwise = do
        joins <- forM rest $ \(o, _) -> if RP.metersBetween pk.pickupAt o.pickupAt <= rules.mergeMeters then canWalkTo o pk.pickupAt else pure False
        let joining = [o | ((o, _), True) <- zip rest joins]
        ((pk {pickupRiders = pk.pickupRiders <> concatMap (.pickupRiders) joining}, onMain) :) <$> go [o | (o, False) <- zip rest joins]

-- | A pickup on the side of its road with the shortest drive to the office (True) or from it.
facingOffice :: KnownRoads -> RP.PlannerRules -> Bool -> DMOC.MerchantOperatingCity -> Maps.LatLong -> Maps.LatLong -> Environment.Flow Maps.LatLong
facingOffice known rules morning merchantOperatingCity officeAt p = do
  beside <- roadsNear (Just known) 4 rules.acrossMeters merchantOperatingCity p
  classed <- classifyRoads rules merchantOperatingCity ((p, Nothing) : beside)
  let own = maybe 1 (.siteClass) (listToMaybe classed)
      candidates = nubOrdOn key (p : [s.siteAt | s <- drop 1 classed, s.siteClass >= own])
  drives <- if morning then roadDistances merchantOperatingCity Maps.CAR candidates [officeAt] else roadDistances merchantOperatingCity Maps.CAR [officeAt] candidates
  let secsFrom q = listToMaybe [secs | ((o, d), (secs, _)) <- drives, key (if morning then o else d) == key q]
  pure $ maybe p snd (listToMaybe (sortOn fst [(secs, q) | q <- candidates, Just secs <- [secsFrom q]]))
  where
    key q = (round (q.lat * 1e6) :: Integer, round (q.lon * 1e6) :: Integer)

-- | A stop's name: its road as the map names it, and the area from its address; else the road nearby (stopName). An address
-- is asked for only for a plan (its units key) and kept a day.
placeLabel :: Maybe Text -> DMOC.MerchantOperatingCity -> Maps.LatLong -> Environment.Flow Text
placeLabel mbUnitsKey merchantOperatingCity p = do
  kept <- either (const Nothing) (mfilter (not . throughRoad)) <$> withTryCatch "shuttleRoutes:placeLabelCache" (Redis.safeGet cacheKey)
  asked <- case (kept, mbUnitsKey) of
    (Nothing, Just unitsKey) -> do
      countUnits (unitsKey <> ":addresses") 1
      askAddress
    _ -> pure kept
  maybe (stopName merchantOperatingCity p) pure asked
  where
    cacheKey = "CorporateShuttle:StopLabel:v2:" <> placeKey p
    askAddress = do
      found <- either (const []) identity <$> withTryCatch "shuttleRoutes:address" (Maps.getPlaceName merchantOperatingCity.merchantId merchantOperatingCity.id Nothing (Maps.GetPlaceNameReq (Maps.ByLatLong p) Nothing Nothing))
      ownRoad <- listToMaybe . filter (not . throughRoad) . mapMaybe snd <$> roadsNear Nothing 3 onTheWayMeters merchantOperatingCity p
      let addresses = map (.addressComponents) found
          roads = filter (\r -> length (T.words r) > 1 && T.toLower r /= "unnamed road" && not (throughRoad r)) (mapMaybe (`part` "route") addresses)
          areas = mapMaybe (\parts -> asum (map (part parts) ["sublocality_level_1", "sublocality", "sublocality_level_2", "locality"])) addresses
          area = listToMaybe (sortOn (\a -> negate (length (filter (== a) areas))) (nubOrd areas))
          label = (\road -> maybe road (\a -> if a `T.isInfixOf` road then road else road <> ", " <> a) area) <$> (ownRoad <|> listToMaybe roads)
      -- no address came: not kept, it may come the next time
      when (not (null found)) . whenJust label $ \name -> void . withTryCatch "shuttleRoutes:placeLabelSave" $ Redis.setExp cacheKey name (24 * 3600)
      pure label
    part parts kind = listToMaybe [T.strip c.longName | c <- parts, kind `elem` c.types, not (T.null (T.strip c.longName))]

-- | What a stop is called when no road with a name is near it.
unnamedStop :: Text
unnamedStop = "Pickup point"

-- | The roads found near the places one plan has looked at, in memory while it is made: it looks at the same ones many times.
newtype KnownRoads = KnownRoads (IORef (Map.Map (Int, Double, Double) [(Maps.LatLong, Maybe Text)]))

noRoadsYet :: Environment.Flow KnownRoads
noRoadsYet = liftIO (KnownRoads <$> newIORef Map.empty)

-- | The roads nearest a point (up to howMany of them) within metres, with their names, from the city's OSRM; none when OSRM
-- cannot answer.
roadsNear :: Maybe KnownRoads -> Int -> Double -> DMOC.MerchantOperatingCity -> Maps.LatLong -> Environment.Flow [(Maps.LatLong, Maybe Text)]
roadsNear mbKnown howMany metres merchantOperatingCity p = do
  known <- maybe (pure Nothing) (\(KnownRoads ref) -> Map.lookup key <$> liftIO (readIORef ref)) mbKnown
  roads <- maybe askOsrm pure known
  pure [road | road@(q, _) <- roads, RP.metersBetween p q <= metres]
  where
    key = (howMany, p.lat, p.lon)
    askOsrm = do
      nearest <- withTryCatch "shuttleRoutes:nearest" (Maps.getNearestPoints merchantOperatingCity.merchantId merchantOperatingCity.id Nothing (Maps.GetNearestPointsReq p (Just howMany)))
      case nearest of
        -- a failure is not kept: OSRM may answer the next time
        Left _ -> pure []
        Right resp -> do
          let roads = [(w.location, mfilter (not . T.null) w.roadName) | w <- take howMany resp.waypoints]
          whenJust mbKnown $ \(KnownRoads ref) -> liftIO (atomicModifyIORef' ref (\m -> (Map.insert key roads m, ())))
          pure roads

-- | The nearest road to a point, when it is within snapMaxMeters: where a stop (or the office) snaps to.
nearestRoad :: DMOC.MerchantOperatingCity -> Maps.LatLong -> Environment.Flow (Maybe Maps.LatLong)
nearestRoad merchantOperatingCity p = mfilter (\q -> RP.metersBetween p q <= snapMaxMeters) <$> snapToRoad merchantOperatingCity p

-- | The road nearest a point, from the city's OSRM (its nearest road), kept for a week.
snapToRoad :: DMOC.MerchantOperatingCity -> Maps.LatLong -> Environment.Flow (Maybe Maps.LatLong)
snapToRoad merchantOperatingCity p = do
  let cacheKey = "CorporateShuttle:Snap:v3:" <> show (round (p.lat * 1e5) :: Integer) <> ":" <> show (round (p.lon * 1e5) :: Integer)
  Redis.safeGet cacheKey >>= \case
    Just (lat, lon) -> pure (Just (Maps.LatLong lat lon))
    Nothing -> do
      res <- withTryCatch "shuttleRoutes:snap" (Maps.getNearestPoints merchantOperatingCity.merchantId merchantOperatingCity.id Nothing (Maps.GetNearestPointsReq p (Just 1)))
      case res of
        Right resp | Just q <- (.location) <$> listToMaybe resp.waypoints -> do
          -- "no road here" is not kept: it may only mean the maps service could not answer then
          Redis.setExp cacheKey (q.lat, q.lon) roadCacheSeconds
          pure (Just q)
        _ -> pure Nothing

-- | Each road point's class by the speed OSRM holds for its road (RP.roadClassOf); 0, no stop there, for a tunnel, underpass
-- or flyover. Kept for a week; 1 and not kept when OSRM cannot answer.
classifyRoads :: RP.PlannerRules -> DMOC.MerchantOperatingCity -> [(Maps.LatLong, Maybe Text)] -> Environment.Flow [RP.Site]
classifyRoads rules merchantOperatingCity points =
  flip inParallel points $ \(p, name) -> do
    cached <- either (const Nothing) identity <$> withTryCatch "shuttleRoutes:roadClassCache" (Redis.safeGet (classKey p))
    roadClass <- case cached of
      Just roadClass -> pure roadClass
      Nothing -> do
        kind <- either (const Nothing) (>>= roadKindOf) <$> withTryCatch "shuttleRoutes:roadClass" (Maps.getRoadDetails merchantOperatingCity.merchantId merchantOperatingCity.id (p :| [offsetBy p classProbeMeters 90]))
        let roadClass = maybe 1 classOf kind
        when (isJust kind) . void . withTryCatch "shuttleRoutes:roadClassSave" $ Redis.setExp (classKey p) roadClass roadCacheSeconds
        pure roadClass
    pure (RP.Site p name (if maybe False throughRoad name then 0 else roadClass))
  where
    classKey p = "CorporateShuttle:RoadClass:v11:" <> show (round (p.lat * 1e5) :: Integer) <> ":" <> show (round (p.lon * 1e5) :: Integer)
    classOf (classes, speed)
      | "tunnel" `elem` classes = 0
      | otherwise = maybe 2 (RP.roadClassOf rules . (* 3.6)) speed

-- | The road a route starts on: OSRM's classes for it (a tunnel) and its speed (metres a second) before the first turn.
roadKindOf :: OSRM.OSRMRouteRoutes -> Maybe ([Text], Maybe Double)
roadKindOf route = do
  leg <- listToMaybe route.legs
  firstStep <- listToMaybe leg.steps
  crossing <- listToMaybe =<< firstStep.intersections
  let stepPoints = map (.getLatLong) firstStep.geometry.coordinates
      -- the route is on the point's own road up to its first turn
      ownRoadMeters = sum (zipWith RP.metersBetween stepPoints (drop 1 stepPoints))
      before = scanl (+) 0 . map snd
      speed = do
        annotation <- leg.annotation
        speeds <- annotation.speed
        lengths <- annotation.distance
        let segs = filter ((> 0) . fst) (zip speeds lengths)
            onOwnRoad = [seg | (seg@(_, len), covered) <- zip segs (before segs), covered + len <= ownRoadMeters + 1]
            -- past the stub of a few metres where the point was snapped onto the road
            clear = dropWhile ((< 5) . snd) onOwnRoad
            stretch = [seg | (seg, covered) <- zip clear (before clear), covered < roadSpeedStretchMeters]
            metres = sum (map snd stretch)
            secs = sum [len / sp | (sp, len) <- stretch]
        guard (metres >= roadSpeedStretchMeters && secs > 0)
        pure (metres / secs)
  pure (fromMaybe [] crossing.classes, speed)

-- | A road no shuttle stops on, by its name.
throughRoad :: Text -> Bool
throughRoad name = any (`T.isInfixOf` T.toLower name) ["underpass", "flyover", "fly over", "overpass", "elevated", "expressway"]

-- | Road data barely changes: a week.
roadCacheSeconds :: Redis.ExpirationTime
roadCacheSeconds = 7 * 24 * 3600

-- | The point metres away on a compass bearing (degrees).
offsetBy :: Maps.LatLong -> Double -> Double -> Maps.LatLong
offsetBy p meters bearing =
  let b = bearing * pi / 180
   in Maps.LatLong (p.lat + meters * cos b / 111000) (p.lon + meters * sin b / (111000 * max 0.2 (cos (p.lat * pi / 180))))

-- | Where someone is picked up: the main road with the shortest walk, walkMeters at most, of those on the drive from home to
-- the office and those nearest the home. OSRM compares them; Google is asked for the walk to the best one, and to the next
-- only when that is too far. With no main road that near the shuttle goes to their door (True).
ownStop :: KnownRoads -> RP.PlannerConfig -> (Bool -> Maybe Traffic) -> DMOC.MerchantOperatingCity -> Maps.LatLong -> Maps.LatLong -> Environment.Flow (RP.Site, Bool)
ownStop known planner trafficFor merchantOperatingCity officeAt p = do
  drives <- case trafficFor True <|> trafficFor False of
    -- (a line of two points is no road line: OSRM did not answer)
    Just _ -> (\(_, _, line) -> [line | length line > 2]) <$> routeThrough merchantOperatingCity [p, officeAt]
    Nothing -> pure []
  near <- mainRoadsNear known rules walkMeters merchantOperatingCity p
  -- of those, the ones the drive to the office passes, in the order it does
  let alongDrives = [[s | (_, s) <- sortOn fst [(ix, s) | s <- near, ix : _ <- [[i | (i, (a, b)) <- zip [0 :: Int ..] (zip line (drop 1 line)), RP.metersBetween s.siteAt (closestOn a b s.siteAt) <= onTheWayMeters]]]] | line <- map startOf drives]
  let found = spreadOut ownStopSpacing (sortOn atLeast (filter ((<= walkMeters) . away . (.siteAt)) (concatMap firstOnMainRoads (alongDrives <> [near]))))
  -- the far side of a divided road can be a long walk round: both sides are looked at
  withAcross <- flip everyInParallel found $ \s -> (\across -> s : [s {RP.siteAt = q} | q <- across]) <$> acrossTheRoad known rules merchantOperatingCity s
  let places = spreadOut 5 (sortOn atLeast (filter ((<= walkMeters) . away . (.siteAt)) (concat withAcross)))
      compared = take ownStopWalks places
  guessed <- likelyWalks merchantOperatingCity [(p, s.siteAt) | s <- compared]
  firstInReach (take ownStopChecks (map snd (sortOn fst [(walk + lesser s, s) | (s, walk) <- zip compared guessed, walk <= walkMeters]))) >>= \case
    Just s -> pure (s, False)
    Nothing -> do
      -- by Google's drive: it knows the roads inside a gated layout, where OSRM's starts at the gate
      byGoogle <- maybe (pure []) (\t -> trafficDrives t merchantOperatingCity [(p, officeAt)]) (trafficFor True <|> trafficFor False)
      let doors = mapMaybe listToMaybe ([line | Just (_, _, line) <- byGoogle] <> drives)
      door <- maybe (snapToRoad merchantOperatingCity p) (pure . Just) (listToMaybe doors)
      pure (RP.Site (fromMaybe p (mfilter ((<= walkMeters) . away) door)) Nothing 1, True)
  where
    walkMeters = planner.walkMeters
    rules = planner.rules
    away = RP.metersBetween p
    lesser s = if s.siteClass >= RP.majorRoadClass then 0 else rules.majorRoadExtraWalkMeters
    atLeast s = away s.siteAt + lesser s
    firstInReach :: [RP.Site] -> Environment.Flow (Maybe RP.Site)
    firstInReach = \case
      s : rest -> do
        walk <- maybe (away s.siteAt) identity . listToMaybe <$> walkDistances (googleUnitsKey trafficFor) merchantOperatingCity [(p, s.siteAt)]
        if walk <= walkMeters then pure (Just s) else firstInReach rest
      [] -> pure Nothing
    -- the first two places on a major road and the first two on another main road, not side by side
    firstOnMainRoads sites =
      take 2 (spreadOut 100 (filter ((>= RP.majorRoadClass) . (.siteClass)) sites))
        <> take 2 (spreadOut 100 (filter ((== RP.mainRoadClass) . (.siteClass)) sites))
    -- a drive as far as a pickup is looked for
    startOf line = map fst (takeWhile ((<= rules.farthestPickupMeters) . snd) (zip line (scanl (+) 0 (zipWith RP.metersBetween line (drop 1 line)))))

-- | The main roads round a home within the walk limit, nearest first: the roads one look from the home gives, and from
-- eight places round it when that does not reach the limit. The nearest are classed first, a few at a time, until one is a
-- major road.
mainRoadsNear :: KnownRoads -> RP.PlannerRules -> Double -> DMOC.MerchantOperatingCity -> Maps.LatLong -> Environment.Flow [RP.Site]
mainRoadsNear roads rules walkMeters merchantOperatingCity p = do
  here <- look p
  around <-
    if null here || maximum (map (away . fst) here) >= walkMeters
      then pure []
      else concat <$> inParallel look [offsetBy p (0.65 * walkMeters) bearing | bearing <- [0, 45 .. 315]]
  let found = sortOn (away . fst) (filter ((<= walkMeters) . away . fst) (here <> around))
      -- every road right by the home, then a road once every so often along it
      (beside, further) = splitAt nearestClassed (nubOrdOn (key . fst) found)
  sortOn (away . (.siteAt)) . filter ((>= RP.mainRoadClass) . (.siteClass)) <$> classed (chunksOf classedAtOnce (beside <> take furtherClassed (foldl apart [] further)))
  where
    look q = roadsNear (Just roads) mostRoads (2 * walkMeters) merchantOperatingCity q
    away = RP.metersBetween p
    key q = (round (q.lat * 1e4) :: Integer, round (q.lon * 1e4) :: Integer)
    apart taken road@(q, name) = if or [name == name' && RP.metersBetween q q' < 120 | (q', name') <- taken] then taken else taken <> [road]
    classed = \case
      [] -> pure []
      some : rest -> do
        sites <- classifyRoads rules merchantOperatingCity some
        if any ((>= RP.majorRoadClass) . (.siteClass)) sites then pure sites else (sites <>) <$> classed rest
    mostRoads = 100 -- the most the road network tells in one look
    nearestClassed = 12
    furtherClassed = 28
    classedAtOnce = 8

-- | The walk from each home to a place, in metres: Google's (asked for when there is a units key to count it under), else the
-- shorter of OSRM's drives there and back.
walkDistances :: Maybe Text -> DMOC.MerchantOperatingCity -> [(Maps.LatLong, Maps.LatLong)] -> Environment.Flow [Double]
walkDistances mbUnitsKey merchantOperatingCity pairs = do
  walks <- googleRoutes ((<> ":walks") <$> mbUnitsKey) Nothing merchantOperatingCity pairs
  -- a home's walks to several places are asked for at once, there and back
  let toAsk = Map.elems (Map.fromListWith (flip (<>)) [(placeKey homeAt, [pair]) | (pair@(homeAt, _), Nothing) <- zip pairs walks])
      requests = [(homeAt, map snd some) | asked@((homeAt, _) : _ : _) <- map (nubOrdOn (placeKey . snd)) toAsk, some <- chunksOf 25 asked]
  tables <- flip inParallel requests $ \(homeAt, places) -> do
    there <- roadDistances merchantOperatingCity Maps.CAR [homeAt] places
    back <- roadDistances merchantOperatingCity Maps.CAR places [homeAt]
    let backOf = Map.fromList [(placeKey place, metres) | ((place, _), (_, metres)) <- back]
    pure [((placeKey homeAt, placeKey place), min metres metresBack) | ((_, place), (_, metres)) <- there, Just metresBack <- [Map.lookup (placeKey place) backOf]]
  let known = Map.fromList (concat tables)
  flip inParallel (zip pairs walks) $ \((homeAt, place), walk) -> case (walk, Map.lookup (placeKey homeAt, placeKey place) known) of
    (Just (_, metres, _), _) -> pure (fromIntegral metres)
    (_, Just metres) -> pure (max (RP.metersBetween homeAt place) metres)
    _ -> do
      (_, there, _) <- routeThrough merchantOperatingCity [homeAt, place]
      (_, back, _) <- routeThrough merchantOperatingCity [place, homeAt]
      pure (max (RP.metersBetween homeAt place) (fromIntegral (min there back)))

-- | About how far the walks are, asking Google nothing: OSRM's, which is a car's and can go far round (one-way streets, no
-- U-turns), so never more than likelyWalkFactor times the straight line.
likelyWalks :: DMOC.MerchantOperatingCity -> [(Maps.LatLong, Maps.LatLong)] -> Environment.Flow [Double]
likelyWalks merchantOperatingCity pairs = zipWith (\(a, b) walk -> min walk (likelyWalkFactor * RP.metersBetween a b)) pairs <$> walkDistances Nothing merchantOperatingCity pairs
  where
    likelyWalkFactor = 1.5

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
  let known = Map.fromList [((i, j), secs) | ((o, d), (secs, _)) <- answered, Just i <- [Map.lookup (key o) indexOf], Just j <- [Map.lookup (key d) indexOf], i /= j]
      estimate a b = RP.metersBetween a b * 1.4 / 1000 / 20 * 3600
      full = Map.fromList [((i, j), Map.findWithDefault (estimate a b) (i, j) known) | (i, a) <- indexed, (j, b) <- indexed, i /= j]
  pure RP.Matrix {RP.travelSecs = full}

-- Traffic --------------------------------------------------------------------------------------------------------------

-- | Google with the traffic, for one plan: when its shuttles leave (one way), and the Redis key adding up the units the plan
-- has billed.
data Traffic = Traffic {departAt :: UTCTime, unitsKey :: Text}

-- | How a route's time is told: Google's with the traffic, else OSRM's times slowed down by this much.
data Driving = Driving {traffic :: Maybe Traffic, slowdown :: Double}

osrmDriving :: Driving
osrmDriving = Driving Nothing 1

-- | Where a plan's units are added up; none when it goes by OSRM alone.
googleUnitsKey :: (Bool -> Maybe Traffic) -> Maybe Text
googleUnitsKey trafficFor = (.unitsKey) <$> (trafficFor True <|> trafficFor False)

-- | Counts what a plan bills, to look at: nothing is held back by it.
countUnits :: Text -> Int -> Environment.Flow ()
countUnits unitsKey units = do
  void $ Redis.incrby Redis.ApproxCounter unitsKey (fromIntegral units)
  Redis.expire unitsKey (24 * 3600)

-- | The drives between pairs of points with the traffic, from Google (googleRoutes).
trafficDrives :: Traffic -> DMOC.MerchantOperatingCity -> [(Maps.LatLong, Maps.LatLong)] -> Environment.Flow [Maybe (Int, Int, [Maps.LatLong])]
trafficDrives t = googleRoutes (Just t.unitsKey) (Just t.departAt)

-- | Google's ways between pairs of points (seconds, metres, road line): driving with the traffic at a time, or walking (no
-- time). Each is kept a day; the others are asked for when there is a units key to count them under.
googleRoutes :: Maybe Text -> Maybe UTCTime -> DMOC.MerchantOperatingCity -> [(Maps.LatLong, Maps.LatLong)] -> Environment.Flow [Maybe (Int, Int, [Maps.LatLong])]
googleRoutes billTo mbDepartAt merchantOperatingCity pairs = do
  kept <- inParallel keptRoute pairs
  let missing = nubOrdOn cacheKey [pair | (pair, Nothing) <- zip pairs kept]
  asked <- case billTo of
    Just unitsKey | not (null missing) -> do
      countUnits unitsKey (length missing)
      Map.fromList <$> inParallel (\pair -> (cacheKey pair,) <$> askGoogle pair) missing
    _ -> pure Map.empty
  pure [known <|> join (Map.lookup (cacheKey pair) asked) | (pair, known) <- zip pairs kept]
  where
    cacheKey (a, b) = maybe "CorporateShuttle:Walk:v1:" (\t -> "CorporateShuttle:TrafficDrive:v1:" <> T.pack (formatTime defaultTimeLocale "%H%M" t) <> ":") mbDepartAt <> placeKey a <> "|" <> placeKey b
    keptRoute pair@(a, b)
      -- two points at one place: nothing to ask for (Google has no distance for them, which reads as a failed call)
      | placeKey a == placeKey b = pure (Just (0, 0, [a]))
      | RP.metersBetween a b <= samePlaceMeters = pure (Just (0, 0, [a, b]))
      | otherwise = either (const Nothing) (fmap fromKept) <$> withTryCatch "shuttleRoutes:googleRouteCache" (Redis.safeGet (cacheKey pair))
    samePlaceMeters = 5
    fromKept :: (Int, Int, [(Double, Double)]) -> (Int, Int, [Maps.LatLong])
    fromKept (secs, metres, line) = (secs, metres, [Maps.LatLong lat lon | (lat, lon) <- line])
    askGoogle pair =
      withTryCatch "shuttleRoutes:googleRoute" (Maps.getRouteAtDeparture merchantOperatingCity.merchantId merchantOperatingCity.id mbDepartAt pair) >>= \case
        Right (Just found@(secs, metres, line@(_ : _))) -> do
          void . withTryCatch "shuttleRoutes:googleRouteSave" $ Redis.setExp (cacheKey pair) (secs, metres, [(q.lat, q.lon) | q <- line]) (24 * 3600)
          pure (Just found)
        _ -> pure Nothing

-- | A point in a Redis key, to about a metre.
placeKey :: Maps.LatLong -> Text
placeKey q = show (round (q.lat * 1e5) :: Integer) <> "," <> show (round (q.lon * 1e5) :: Integer)

-- | The next weekday's moment at these minutes after midnight on the city's clock, an hour from now at the earliest
-- (Google predicts the traffic of a time to come).
nextDeparture :: Seconds -> UTCTime -> Int -> UTCTime
nextDeparture (Seconds offset) now minutesOfDay =
  fromMaybe soon $
    listToMaybe
      [ t
        | d <- [0 .. 7],
          let day = addDays d localToday,
          dayOfWeek day `notElem` [Saturday, Sunday],
          let t = addUTCTime (fromIntegral (minutesOfDay * 60 - offset)) (UTCTime day 0),
          t > soon
      ]
  where
    localToday = utctDay (addUTCTime (fromIntegral offset) now)
    soon = addUTCTime 3600 now

-- | The travel between a plan's nodes with the traffic: OSRM's, slowed down as much as Google says the traffic slows a few of
-- the drives between a stop and the office (trafficSamples, from the nearest stop to the furthest). Also how much that is.
trafficMatrix :: Traffic -> DMOC.MerchantOperatingCity -> RP.RouteKind -> [Maps.LatLong] -> RP.Matrix -> Environment.Flow (RP.Matrix, Double)
trafficMatrix t merchantOperatingCity kind nodes osrm = do
  let nodeAt = IntMap.fromList (zip [0 ..] nodes)
      officeWay k = if kind == RP.ToOffice then (k, 0) else (0, k)
      secsOf' = uncurry (RP.secsOf osrm)
      byDrive = sortOn (secsOf' . officeWay) [1 .. length nodes - 1]
      count = length byDrive
      sampled
        | count <= trafficSamples = byDrive
        | otherwise = [k | i <- [0 .. trafficSamples - 1], k <- take 1 (drop (i * (count - 1) `div` (trafficSamples - 1)) byDrive)]
      asked = map officeWay sampled
  drives <- trafficDrives t merchantOperatingCity [(nodeAt IntMap.! i, nodeAt IntMap.! j) | (i, j) <- asked]
  let ratios = sort [fromIntegral driveSecs / o | (pair, Just (driveSecs, _, _)) <- zip asked drives, let o = secsOf' pair, o > 30]
      slow = maybe 1 (max 1) (listToMaybe (drop (length ratios `div` 2) ratios))
  logInfo ("Corporate shuttle: Google traffic for " <> show kind <> ": " <> show (length ratios) <> " of " <> show (length asked) <> " drives asked, OSRM's times slowed " <> show slow <> " times")
  pure (RP.Matrix {RP.travelSecs = Map.map (* slow) osrm.travelSecs}, slow)

-- | The stops driven in order along the roads, every one where it is: minutes from the first at each (the driving, and the
-- wait at every stop, always later than the stop before), the road line, and the metres.
driveThrough :: RP.PlannerConfig -> Driving -> DMOC.MerchantOperatingCity -> [Maps.LatLong] -> Environment.Flow ([Int], [[Double]], Int)
driveThrough planner driving merchantOperatingCity pts = do
  (secs, legSecs, meters, line) <- drivenWith driving merchantOperatingCity pts
  let alongLine = scanl (+) 0 (zipWith RP.metersBetween line (drop 1 line))
      alongAt ix = fromMaybe 0 (listToMaybe (drop ix alongLine))
      total = max 1 (fromMaybe 1 (lastMay alongLine))
      ixs = anchorIndices line pts
      -- seconds driven to the stop: each part's own time when it is known, else the whole time by the distance
      legsDriven = scanl (+) 0 (map fromIntegral legSecs) :: [Double]
      reachedAt k ix = if length legSecs == length pts - 1 then fromMaybe (fromIntegral secs) (listToMaybe (drop k legsDriven)) else alongAt ix / total * fromIntegral secs
      offsets = drop 1 (scanl (\prev (k, ix) -> if k == (0 :: Int) then 0 else max (prev + 1) (round (reachedAt k ix / 60) + RP.waitedMinutes planner k)) 0 (zip [0 ..] ixs))
  pure (offsets, [[p.lat, p.lon] | p <- line], meters)

-- | Shuttles filled within the ride time as they are really driven. The filling goes by the drive between every two stops;
-- through all its stops a shuttle can take longer (it does not U-turn at one). Those that then take longer than
-- limitMaxRideSecs are filled again knowing what they take, until none does; one still too long after fillRounds is not
-- run, its riders are left off.
fillInTime :: RP.PlannerConfig -> Driving -> DMOC.MerchantOperatingCity -> RP.PlannerLimits -> (Int -> Maps.LatLong) -> RP.RouteKind -> (RP.PlannerLimits -> ([([Int], [Text])], [Text])) -> Environment.Flow ([([Int], [Text])], [Text])
fillInTime planner driving merchantOperatingCity limits pointAt kind fill = go fillRounds limits Set.empty
  where
    go n lim inTime = do
      let (shuttles, leftOff) = fill lim
          unknown = nubOrd [ps | (ps, _) <- shuttles, Set.notMember ps inTime, Map.notMember ps lim.limitDriven]
      times <- inParallel (\ps -> (\(offsets, _, _) -> (ps, 60 * fromIntegral (fromMaybe 0 (lastMay offsets)))) <$> driveThrough planner filling merchantOperatingCity (map pointAt (RP.nodesOf kind ps))) unknown
      let (late, fine) = partition ((> lim.limitMaxRideSecs) . snd) times
          driven = Map.union (Map.fromList late) lim.limitDriven
          (tooLong, kept) = partition ((`Map.member` driven) . fst) shuttles
      if null tooLong || n <= (0 :: Int)
        then pure (kept, leftOff <> concatMap snd tooLong)
        else go (n - 1) lim {RP.limitDriven = driven} (Set.union inTime (Set.fromList (map fst fine)))
    -- the filling tries many shuttles: OSRM's times slowed by the traffic, Google only for the routes planned
    filling = driving {traffic = Nothing}

-- | The trip through its stops: Google's when it has every part, else OSRM's slowed down. Seconds, each part's seconds (Google
-- only), metres and road line.
drivenWith :: Driving -> DMOC.MerchantOperatingCity -> [Maps.LatLong] -> Environment.Flow (Int, [Int], Int, [Maps.LatLong])
drivenWith driving merchantOperatingCity pts = do
  drives <- maybe (pure []) (\t -> trafficDrives t merchantOperatingCity (zip pts (drop 1 pts))) driving.traffic
  case sequence drives of
    Just legs@((_, _, firstLine) : others) -> pure (sum [secs | (secs, _, _) <- legs], [secs | (secs, _, _) <- legs], sum [metres | (_, metres, _) <- legs], firstLine <> concat [drop 1 line | (_, _, line) <- others])
    _ -> byOsrm
  where
    byOsrm = (\(secs, meters, line) -> (round (fromIntegral secs * driving.slowdown), [], meters, line)) <$> routeThrough merchantOperatingCity pts

-- | The whole trip as one route through its stops, from the city's OSRM (so the road network's no-U-turn-at-a-stop rule
-- holds at every stop): (seconds, metres, its whole road line, every bend); estimated from the straight lines when OSRM
-- cannot answer.
routeThrough :: DMOC.MerchantOperatingCity -> [Maps.LatLong] -> Environment.Flow (Int, Int, [Maps.LatLong])
routeThrough merchantOperatingCity pts = case pts of
  a : rest@(_ : _) ->
    Redis.safeGet cacheKey >>= \case
      Just (secs, meters, line) -> pure (secs, meters, [Maps.LatLong lat lon | (lat, lon) <- line])
      Nothing -> do
        res <- withTryCatch "shuttleRoutes:route" (Maps.getRoadDetails merchantOperatingCity.merchantId merchantOperatingCity.id (a :| rest))
        case res of
          Right (Just route) | line@(_ : _) <- map (.getLatLong) route.geometry.coordinates -> do
            let driven@(secs, metres, _) = (round route.duration :: Int, round route.distance :: Int, line)
            -- a route driven is kept for a day (a plan is): planning again asks nothing new
            void . withTryCatch "shuttleRoutes:routeSave" $ Redis.setExp cacheKey (secs, metres, [(q.lat, q.lon) | q <- line]) (24 * 3600)
            pure driven
          _ -> pure (round (fromIntegral estimateMeters / 1000 / 20 * 3600 :: Double), estimateMeters, pts)
  _ -> pure (0, 0, pts)
  where
    estimateMeters = round (sum (zipWith RP.metersBetween pts (drop 1 pts)) * 1.4) :: Int
    cacheKey = "CorporateShuttle:Route:v4:" <> T.intercalate "|" [show (round (q.lat * 1e5) :: Integer) <> "," <> show (round (q.lon * 1e5) :: Integer) | q <- pts]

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

-- | The road a stop is on, as the city's OSRM names it (the nearest road with a name within nameMaxMeters), never a house
-- number or an employee's address; unnamedStop when none is.
stopName :: DMOC.MerchantOperatingCity -> Maps.LatLong -> Environment.Flow Text
stopName merchantOperatingCity p = do
  nearest <- withTryCatch "shuttleRoutes:roadName" (Maps.getNearestPoints merchantOperatingCity.merchantId merchantOperatingCity.id Nothing (Maps.GetNearestPointsReq p (Just 10)))
  pure . fromMaybe unnamedStop $ either (const Nothing) (\resp -> listToMaybe [name | w <- resp.waypoints, w.distance <= nameMaxMeters, Just name <- [mfilter (not . T.null) w.roadName]]) nearest
  where
    nameMaxMeters = 500 :: Double
