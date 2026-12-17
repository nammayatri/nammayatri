-- | Corporate shuttle route planning, the pure part: every algorithm and rule the planner goes by, with no database,
-- Redis or maps service. The caller (rider-app's SharedLogic.CorporateShuttle.Planning) asks the city's maps service for
-- the road points, travel times and road lines, and passes them in with the city's config. Nothing here knows a city.
--
--   road class     a road point's class from the speed the road network holds for it (roadClassOf), never its name
--   shuttles       each slot's riders fill shuttles each way within the seats and the ride time (fillShuttlesWith: a greedy
--                  fill and Clarke-Wright savings, the better kept; moves and swaps between shuttles; VND orders the
--                  stops), then autos take who is left (fillWithAutos); someone alone shares whenever any run can take
--                  them (shareLoneRides)
--   slots          the two half-hour slots each way that best fit everyone's times (twoSlots)
--   FR / DR        a session's fixed routes keep the base routes; its dynamic routes fill the shuttles again
--                  (fillWithAutos) within the same limits (SessionReplanConfig); a stop added to a route goes where it
--                  adds the least (cheapestInsertion)
module Lib.ShuttleRoutePlanner.RoutePlanner
  ( -- * Pickup points
    Site (..),
    metersBetween,
    mainRoadClass,
    majorRoadClass,
    roadClassOf,

    -- * Routes
    Matrix (..),
    secsOf,
    RouteKind (..),
    routeKindText,
    nodesOf,
    pathSecs,
    fillShuttlesWith,
    fillWithAutos,
    shareLoneRides,
    mergeRuns,
    PlannerLimits (..),
    withinBuffer,
    straightOn,
    cheapestInsertion,
    twoSlots,

    -- * Config
    PlannerConfig (..),
    defaultPlannerConfig,
    Vehicle (..),
    availableVehicles,
    vehicleFor,
    assignVehicles,
    PlannerRules (..),
    defaultPlannerRules,
    baseLimits,
    waitedMinutes,
    ReplanPlan (..),
    FixedReplan (..),
    DynamicReplan (..),
    BufferConfig (..),
    SessionReplanConfig (..),
    defaultSessionReplanConfig,
    dynamicLimits,
    minRidersToRunOf,
    selectedPlanOf,
    bufferMaxOf,
    bufferWarnOf,
    maxPickupShiftOf,
    dynamicSeatsOf,
    testModeOf,
    planText,
    parsePlan,
  )
where

import Control.Applicative ((<|>))
import Data.Containers.ListUtils (nubOrd)
import qualified Data.IntMap.Strict as IM
import Data.List (partition, sortOn)
import qualified Data.Map.Strict as Map
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney)
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)

-- Pickup points -------------------------------------------------------------------------------------------------------

-- | A point on a road where a shuttle can stop, the road's name (for the stop's name only) and its class from the road
-- network: 4 a major road (secondary and up), 3 a main
-- road, 2 an ordinary road, 1 a lane or side street (roadClassOf).
data Site = Site {siteAt :: LatLong, siteRoad :: Maybe Text, siteClass :: Int}

mainRoadClass, majorRoadClass :: Int
-- the least a shared pickup's road is: a main road (roadClassOf: as fast as the rules' mainRoadKmh)
mainRoadClass = 3
-- a major road (roadClassOf: as fast as the rules' majorRoadKmh): secondary roads and up, the ones the map shows in yellow and orange
majorRoadClass = 4

metersBetween :: LatLong -> LatLong -> Double
metersBetween a b = realToFrac (distanceBetweenInMeters a b)

-- Routes ---------------------------------------------------------------------------------------------------------------

-- | Road travel between the planning nodes (0 the office, the rest pickup points), each way, in seconds.
newtype Matrix = Matrix {travelSecs :: Map.Map (Int, Int) Double}

secsOf :: Matrix -> Int -> Int -> Double
secsOf m i j
  | i == j = 0
  | otherwise = Map.findWithDefault 1e7 (i, j) m.travelSecs

-- | TO_OFFICE: the pickups then the office; FROM_OFFICE: the office then the drops; LOOP: from the office round the stops
-- and back, both directions' riders on it.
data RouteKind = ToOffice | FromOffice | Loop deriving (Eq, Ord, Show)

routeKindText :: RouteKind -> Text
routeKindText = \case
  ToOffice -> "TO_OFFICE"
  FromOffice -> "FROM_OFFICE"
  Loop -> "LOOP"

-- | The route's nodes in driving order, the office (0) included.
nodesOf :: RouteKind -> [Int] -> [Int]
nodesOf ToOffice ps = ps <> [0]
nodesOf FromOffice ps = 0 : ps
nodesOf Loop ps = 0 : ps <> [0]

-- | What one more shuttle costs, in driving seconds, when stops are moved between shuttles.
routeFixedSecs :: Double
routeFixedSecs = 30 * 60

-- | Driving the nodes in order, with this long (seconds) at every pickup.
pathSecs :: Double -> Matrix -> [Int] -> Double
pathSecs stopSecs m ns = sum (zipWith (secsOf m) ns (drop 1 ns)) + stopSecs * fromIntegral (length (filter (/= 0) ns))

-- | Variable neighbourhood descent on a stop order: move one to three consecutive stops elsewhere (or-opt, also
-- reversed), swap two stops, reverse a stretch (2-opt); the first improving move of the first neighbourhood that has one,
-- until none does. An infeasible order takes any feasible one first.
vnd :: ([Int] -> Double) -> ([Int] -> Bool) -> [Int] -> [Int]
vnd cost ok = go (300 :: Int)
  where
    go 0 xs = xs
    go k xs = maybe xs (go (k - 1)) (improving xs)
    improving xs =
      let c = cost xs
          okx = ok xs
          better ys = ys /= xs && ok ys && (not okx || cost ys < c - 1e-6)
       in find better (orOpt xs) <|> find better (swaps xs) <|> find better (twoOpt xs)
    orOpt xs =
      [ take j rest <> s <> drop j rest
        | len <- [1, 2, 3],
          i <- [0 .. length xs - len],
          let seg = take len (drop i xs)
              rest = take i xs <> drop (i + len) xs,
          j <- [0 .. length rest],
          s <- if len > 1 then [seg, reverse seg] else [seg]
      ]
    swaps xs =
      let a = IM.fromList (zip [0 ..] xs)
       in [IM.elems (IM.insert i (a IM.! j) (IM.insert j (a IM.! i) a)) | i <- IM.keys a, j <- IM.keys a, i < j]
    twoOpt xs = [take i xs <> reverse (take (j - i + 1) (drop i xs)) <> drop (j + 1) xs | i <- [0 .. length xs - 2], j <- [i + 1 .. length xs - 1]]

-- | One slot's shuttles in one direction (ToOffice or FromOffice), each carrying limitMinSeats to limitSeats riders and never more
-- than limitMaxRideSecs from its first stop to the office (or from the office to its last): riders are (pickup point, rider
-- id).
--
--   1. fill     the farthest point still waiting seeds a shuttle and gives up to the seats there; then the point that adds
--               the least driving (at its best place in the order, within limitMaxRideSecs) gives the next riders, part of
--               them when fewer seats are left, until the shuttle is full or nothing more fits
--   2. repair   a shuttle with fewer than limitMinSeats riders is dissolved: each of its riders joins the shuttle with a free
--               seat that it adds the least driving to (within limitMaxRideSecs); failing that it is merged with another small
--               shuttle; failing that its riders are left off (too few, too far apart to share a shuttle)
--   3. order    VND orders each shuttle's stops for the least driving, both ways round
--   4. improve  between shuttles: a stop (its riders) moves to another shuttle, or two stops swap, while it saves driving
--               (emptying a shuttle counts as routeFixedSecs saved)
--
-- Steps 2-4 run on two starts, the greedy fill above and Clarke-Wright savings (each point's riders beyond whole
-- shuttles its own route, routes joined end to start in order of the driving saved, within the seats and limitMaxRideSecs);
-- the better is kept: the fewest riders left off, then the fewest shuttles, then the least driving.
--
-- Gives the shuttles (pickup points in driving order, their riders) and the riders left off.
fillShuttlesWith :: PlannerLimits -> Matrix -> RouteKind -> [(Int, Text)] -> ([([Int], [Text])], [Text])
fillShuttlesWith lim m kind allRiders =
  case sortOn score [solve (fill byPoint), solve (savingsFill byPoint)] of
    (shuttles, leftOff) : _ -> ([(ps, map snd ids) | (ps, ids) <- shuttles], leftOff <> map snd tooFar)
    [] -> ([], map snd tooFar)
  where
    -- a point further than the ride time even driven straight is on no shuttle
    (riders, tooFar) = partition (\(p, _) -> inTime [p]) allRiders
    byPoint = IM.fromListWith (flip (<>)) [(p, [r]) | (p, r) <- riders]
    solve shs0 =
      let (shs1, leftOff) = repair shs0
       in ([(order ps, ids) | (ps, ids) <- improveShuttles [(order ps, ids) | (ps, ids) <- shs1]], leftOff)
    score (shs, leftOff) = (length leftOff, length shs, sum [cost ps | (ps, _) <- shs])
    -- Clarke-Wright savings on open routes: joining a route ending at i to one starting at j saves the drive from i to the
    -- office (to the office) or from the office to j (from it), less the drive from i to j
    savingsFill waiting =
      let chunk xs = if null xs then [] else take lim.limitSeats xs : chunk (drop lim.limitSeats xs)
          whole = [([p], [(p, r) | r <- c]) | (p, rs) <- IM.toList waiting, c <- chunk rs, length c == lim.limitSeats]
          rest = IM.filter (not . null) (IM.map (\rs -> drop (lim.limitSeats * (length rs `div` lim.limitSeats)) rs) waiting)
          pts = IM.keys rest
          link i j = (if kind == ToOffice then secsOf m i 0 else secsOf m 0 j) - secsOf m i j
          candidates = map snd (sortOn fst [(negate (link i j), (i, j)) | i <- pts, j <- pts, i /= j])
          ridersIn ps = sum [length (IM.findWithDefault [] p rest) | p <- ps]
          join' (routes, owner) (i, j) = fromMaybe (routes, owner) $ do
            ri <- IM.lookup i owner
            rj <- IM.lookup j owner
            guard (ri /= rj)
            a <- IM.lookup ri routes
            b <- IM.lookup rj routes
            guard (lastMay a == Just i && listToMaybe b == Just j)
            let ab = a <> b
            guard (ridersIn ab <= lim.limitSeats && inTime ab)
            pure (IM.insert ri ab (IM.delete rj routes), foldr (`IM.insert` ri) owner b)
          routes0 = IM.elems (fst (foldl join' (IM.fromList [(p, [p]) | p <- pts], IM.fromList [(p, p) | p <- pts]) candidates))
       in whole <> [(ps, [(p, r) | p <- ps, r <- IM.findWithDefault [] p rest]) | ps <- routes0]
    -- 4.
    improveShuttles = go (60 :: Int)
      where
        go 0 shs = shs
        go k shs = maybe shs (go (k - 1)) (relocateMove shs <|> swapMove shs)
        withIx = zip [0 :: Int ..]
        others shs ia ib = [sh | (i, sh) <- withIx shs, i /= ia, i /= ib]
        ridersAt p ids = [x | x@(q, _) <- ids, q == p]
        dropStop p (ps, ids) = (filter (/= p) ps, filter ((/= p) . fst) ids)
        bestInsert ps p = take 1 (sortOn cost [order ps' | ps' <- insertions ps p, inTime ps'])
        kept (ps, ids) = [(ps, ids) | not (null ids)]
        gain before after = before - after > 1
        shuttleCost (ps, ids) = if null ids then 0 else cost ps + routeFixedSecs
        relocateMove shs =
          listToMaybe
            [ kept a' <> [b'] <> others shs ia ib
              | (ia, a@(psA, idsA)) <- withIx shs,
                p <- psA,
                let moving = ridersAt p idsA
                    (psA0, idsA') = dropStop p a,
                null idsA' || (length idsA' >= lim.limitMinSeats && inTime psA0),
                let a' = (if null idsA' then [] else order psA0, idsA'),
                (ib, b@(psB, idsB)) <- withIx shs,
                ib /= ia,
                length idsB + length moving <= lim.limitSeats,
                psB' <- bestInsert psB p,
                let b' = (psB', idsB <> moving),
                gain (shuttleCost a + shuttleCost b) (shuttleCost a' + shuttleCost b')
            ]
        swapMove shs =
          listToMaybe
            [ [a', b'] <> others shs ia ib
              | (ia, a@(psA, idsA)) <- withIx shs,
                (ib, b@(psB, idsB)) <- withIx shs,
                ia < ib,
                p <- psA,
                p `notElem` psB,
                q <- psB,
                q `notElem` psA,
                let (psA0, idsA0) = dropStop p a
                    (psB0, idsB0) = dropStop q b
                    idsA' = idsA0 <> ridersAt q idsB
                    idsB' = idsB0 <> ridersAt p idsA,
                length idsA' <= lim.limitSeats,
                length idsB' <= lim.limitSeats,
                psA' <- bestInsert psA0 q,
                psB' <- bestInsert psB0 p,
                let a' = (psA', idsA')
                    b' = (psB', idsB'),
                gain (cost psA + cost psB) (cost psA' + cost psB')
            ]
    cost = rideSecs lim m kind
    -- within the longest ride, nobody on board more than limitExtraRide longer than driving there straight, and never
    -- past the office and back
    inTime ps = cost ps <= lim.limitMaxRideSecs && withinBuffer lim m kind ps && straightOn m kind ps
    farness p = secsOf m p 0 + secsOf m 0 p
    order ps = maybe ps snd (listToMaybe (sortOn fst [(cost o, o) | o <- [vnd cost inTime ps, vnd cost inTime (reverse ps)]]))
    insertions ps n = if n `elem` ps then [ps] else [take i ps <> [n] <> drop i ps | i <- [0 .. length ps]]
    -- 1.
    fill waiting = case sortOn (negate . farness) (IM.keys waiting) of
      [] -> []
      seed : _ ->
        let (ps, ids, rest) = grow [seed] [(seed, r) | r <- take lim.limitSeats (waiting IM.! seed)] (takeFrom seed lim.limitSeats waiting)
         in (ps, ids) : fill rest
    takeFrom p k w = let remaining = drop k (IM.findWithDefault [] p w) in if null remaining then IM.delete p w else IM.insert p remaining w
    grow ps ids waiting
      | length ids >= lim.limitSeats = (ps, ids, waiting)
      | otherwise =
        -- a stop is taken whole: all its riders on this shuttle, never some on it and the rest on another
        case sortOn fst [(cost ps' - cost ps, (c, ps')) | (c, waitingThere) <- IM.toList waiting, c `notElem` ps, length waitingThere <= lim.limitSeats - length ids, ps' <- insertions ps c, inTime ps'] of
          (_, (c, ps')) : _ ->
            let k = lim.limitSeats - length ids
             in grow ps' (ids <> [(c, r) | r <- take k (waiting IM.! c)]) (takeFrom c k waiting)
          [] -> (ps, ids, waiting)
    -- 2.
    repair shs = case sortOn (length . snd . snd) [(i, sh) | (i, sh) <- zip [0 :: Int ..] shs, length (snd sh) < lim.limitMinSeats] of
      [] -> (shs, [])
      (i, small) : _ ->
        let others = [sh | (j, sh) <- zip [0 ..] shs, j /= i]
         in case foldM placeRider others (snd small) <|> mergeInto small others of
              Just shs' -> repair shs'
              Nothing -> let (kept, dropped) = repair others in (kept, dropped <> map snd (snd small))
    placeRider shs r = insertRider shs r <|> exchangeRider shs r
    insertRider shs (n, rid) =
      fmap snd . listToMaybe . sortOn fst $
        [ (cost ps' - cost ps, [if j == k then (ps', ids <> [(n, rid)]) else sh | (k, sh) <- zip [0 :: Int ..] shs])
          | (j, (ps, ids)) <- zip [0 ..] shs,
            length ids < lim.limitSeats,
            ps' <- insertions ps n,
            inTime ps'
        ]
    -- a rider no shuttle has room or time for as it is: a shuttle hands one of its stops (all its riders there) to another
    -- shuttle that has room and time for it, and takes the rider instead
    exchangeRider shs (n, rid) =
      fmap snd . listToMaybe . sortOn fst $
        [ ( cost psJ' + cost psK' - cost psJ - cost psK,
            [if i == j then (psJ', idsJ' <> [(n, rid)]) else if i == k then (psK', idsK <> handed) else sh | (i, sh) <- zip [0 :: Int ..] shs]
          )
          | (j, (psJ, idsJ)) <- zip [0 ..] shs,
            q <- psJ,
            q /= n,
            let handed = [x | x@(p, _) <- idsJ, p == q]
                idsJ' = [x | x@(p, _) <- idsJ, p /= q],
            length idsJ' + 1 >= lim.limitMinSeats,
            length idsJ' + 1 <= lim.limitSeats,
            psJ' <- take 1 (sortOn cost [ps | ps <- insertions (filter (/= q) psJ) n, inTime ps]),
            (k, (psK, idsK)) <- zip [0 ..] shs,
            k /= j,
            length idsK + length handed <= lim.limitSeats,
            psK' <- take 1 (sortOn cost [ps | ps <- insertions psK q, inTime ps])
        ]
    mergeInto (sps, sids) shs =
      fmap snd . listToMaybe . sortOn fst $
        [ (cost merged, [if j == k then (merged, ids <> sids) else sh | (k, sh) <- zip [0 :: Int ..] shs])
          | (j, (ps, ids)) <- zip [0 ..] shs,
            length ids + length sids <= lim.limitSeats,
            let merged = order (nubOrd (ps <> sps)),
            inTime merged
        ]

-- | fillShuttlesWith, then autos for the riders it left off: limitAutoMinSeats to limitAutoSeats of them share one, within the same
-- ride time. Someone still alone is paired with a rider of a shuttle or auto that can spare one (a shuttle keeps its
-- limitMinSeats, an auto its limitAutoMinSeats): seven riders go as five and two, not six and one left off.
--
-- Gives the shuttles and autos (pickup points in driving order, their riders) and the riders left off.
fillWithAutos :: PlannerLimits -> Matrix -> RouteKind -> [(Int, Text)] -> ([([Int], [Text])], [Text])
fillWithAutos lim m kind riders = foldl pairUp (shuttles <> autos, []) alone
  where
    (shuttles, leftOver) = fillShuttlesWith lim m kind riders
    (autos, alone) = fillShuttlesWith lim {limitSeats = lim.limitAutoSeats, limitMinSeats = lim.limitAutoMinSeats} m kind [x | x@(_, r) <- riders, r `elem` leftOver]
    pointOf = Map.fromList [(r, p) | (p, r) <- riders]
    cost = rideSecs lim m kind
    pairUp (runs, off) r = case sortOn fst (joinings runs r) <> sortOn fst (pairings runs r) of
      (_, runs') : _ -> (runs', off)
      [] -> (runs, off <> [r])
    -- someone alone first takes a free seat on a shuttle or an auto that has time for their stop
    joinings runs r =
      [ ((False, cost ps' - cost ps), take i runs <> [(ps', ids <> [r])] <> drop (i + 1) runs)
        | Just p <- [Map.lookup r pointOf],
          (i, (ps, ids)) <- zip [0 :: Int ..] runs,
          length ids < (if length ids >= lim.limitMinSeats then lim.limitSeats else lim.limitAutoSeats),
          ps' <- if p `elem` ps then [ps] else [take k ps <> [p] <> drop k ps | k <- [0 .. length ps]],
          cost ps' <= lim.limitMaxRideSecs,
          withinBuffer lim m kind ps',
          straightOn m kind ps'
      ]
    -- a pairing that leaves others of x's stop on its run sends two vehicles to one stop: only when no other pairing will do
    pairings runs r =
      [ ((any (\y -> Map.lookup y pointOf == Just q) ids', cost rest + cost pair - cost ps), take i runs <> [(rest, ids')] <> drop (i + 1) runs <> [(pair, [r, x])])
        | Just p <- [Map.lookup r pointOf],
          (i, (ps, ids)) <- zip [0 :: Int ..] runs,
          length ids > lim.limitMinSeats || length ids == lim.limitAutoSeats,
          x <- ids,
          Just q <- [Map.lookup x pointOf],
          let ids' = filter (/= x) ids
              rest = filter (`elem` mapMaybe (`Map.lookup` pointOf) ids') ps,
          pair <- if p == q then [[p]] else [[p, q], [q, p]],
          cost pair <= lim.limitMaxRideSecs,
          withinBuffer lim m kind pair,
          straightOn m kind pair,
          cost rest <= lim.limitMaxRideSecs
      ]

-- | Half-empty runs joined: two runs whose riders together fit the largest vehicle (limitSeats) become one run when it keeps
-- the ride limits (the ride time, every rider's buffer, no turning back), its stops in the best order (vnd); the pair that
-- adds the least driving first, until no two can join. Fewer vehicles, fuller seats: two riders in an SUV and two in an auto
-- going the same way are one run of four.
mergeRuns :: PlannerLimits -> Matrix -> RouteKind -> [([Int], [Text])] -> [([Int], [Text])]
mergeRuns lim m kind runs = case sortOn fst joins of
  (_, runs') : _ -> mergeRuns lim m kind runs'
  [] -> runs
  where
    cost = rideSecs lim m kind
    fits ps = cost ps <= lim.limitMaxRideSecs && withinBuffer lim m kind ps && straightOn m kind ps
    bestOrder ps = listToMaybe (sortOn cost (filter fits [vnd cost fits ps, vnd cost fits (reverse ps)]))
    joins =
      [ (cost ps - cost a - cost b, (ps, ida <> idb) : [r | (k, r) <- zip [0 :: Int ..] runs, k /= i, k /= j])
        | (i, (a, ida)) <- zip [0 ..] runs,
          (j, (b, idb)) <- zip [0 ..] runs,
          i < j,
          length ida + length idb <= lim.limitSeats,
          Just ps <- [bestOrder (nubOrd (a <> b))]
      ]

-- | The runs with as few riders alone as can be: someone with a run to themselves joins another run with a free seat, or
-- someone from another run comes along with them (whoever that leaves alone joins a run in turn), whichever drives least,
-- until nobody alone can share. Within the limits given: the caller allows more extra ride here (limitExtraSecs) than
-- when the shuttles are filled. A vehicle for one is left only for whom no run can take.
shareLoneRides :: PlannerLimits -> Matrix -> RouteKind -> [(Int, Text)] -> [([Int], [Text])] -> [([Int], [Text])]
shareLoneRides lim m kind riders runs = case sortOn driving (concatMap (uncurry shared) (picks runs)) of
  best : _ -> shareLoneRides lim m kind riders best
  [] -> runs
  where
    pointOf = Map.fromList [(r, p) | (p, r) <- riders]
    cost = rideSecs lim m kind
    driving = sum . map ((+ routeFixedSecs) . cost . fst)
    fits ps = cost ps <= lim.limitMaxRideSecs && withinBuffer lim m kind ps && straightOn m kind ps
    -- each of them with the others
    picks xs = [(x, take i xs <> drop (i + 1) xs) | (i, x) <- zip [0 ..] xs]
    -- every way the run's only rider shares: each leaves fewer riders alone
    shared run others = case snd run of
      [_] -> joined run others <> broughtAlong run others
      _ -> []
    joined run others = [run' : rest | r <- snd run, (other, rest) <- picks others, Just run' <- [with r other]]
    broughtAlong run others =
      [ pair : rest'
        | (other@(_, ids), rest) <- picks others,
          length ids > 1,
          x <- ids,
          Just pair <- [with x run],
          let others' = without x other,
          rest' <- if length ids == 2 then joined others' rest else [others' : rest | fits (fst others')]
      ]
    -- the run with the rider on it too, their stop where it adds the least
    with r (ps, ids) = do
      p <- Map.lookup r pointOf
      guard (length ids < lim.limitSeats)
      ps' <- listToMaybe (sortOn cost (filter fits (if p `elem` ps then [ps] else [take k ps <> [p] <> drop k ps | k <- [0 .. length ps]])))
      pure (ps', ids <> [r])
    without x (ps, ids) =
      let ids' = filter (/= x) ids
       in (filter (`elem` mapMaybe (`Map.lookup` pointOf) ids') ps, ids')

-- | Every rider on these pickup points rides at most limitExtraRide (a share of the drive), or limitExtraSecs when that is more, longer
-- than driving there straight, the waits at the other stops on the way included (their own stop's wait is not riding). A loop is not checked.
withinBuffer :: PlannerLimits -> Matrix -> RouteKind -> [Int] -> Bool
withinBuffer lim m kind ps = case kind of
  ToOffice -> and [endT - t - stopSecs <= allowed (secsOf m p 0) | (p, t) <- zip ps times]
  FromOffice -> and [t <= allowed (secsOf m 0 p) | (p, t) <- zip ps (drop 1 times)]
  Loop -> True
  where
    stopSecs = lim.limitStopSecs
    ns = nodesOf kind ps
    -- seconds from the first node to each, with the wait at every pickup passed on the way
    times = scanl (\t (a, b) -> t + secsOf m a b + (if a /= 0 then stopSecs else 0)) 0 (zip ns (drop 1 ns))
    endT = fromMaybe 0 (lastMay times)
    allowed direct = max (direct * (1 + lim.limitExtraRide)) (direct + lim.limitExtraSecs) + 1

-- | A shuttle never goes past the office and back for a rider: to the office, each next pickup is no further from the one
-- before than the office is from it (else the shuttle would rather be at the office); from the office, each next drop is no
-- further from the one before than it is from the office (else it would rather have gone there from the office).
straightOn :: Matrix -> RouteKind -> [Int] -> Bool
straightOn m kind ps = and (zipWith onTheWay ps (drop 1 ps))
  where
    onTheWay a b = case kind of
      ToOffice -> secsOf m a b <= secsOf m a 0
      FromOffice -> secsOf m a b <= secsOf m 0 b
      Loop -> True

-- | How long a shuttle takes through these pickup points: as it was driven when that is known, else the drives between them.
rideSecs :: PlannerLimits -> Matrix -> RouteKind -> [Int] -> Double
rideSecs lim m kind ps = fromMaybe (pathSecs lim.limitStopSecs m (nodesOf kind ps)) (Map.lookup ps lim.limitDriven)

-- | The limits shuttles are filled within: the seats, the fewest riders one runs with, and the longest from its first stop to
-- the office (or from the office to its last stop), stops included; an auto's seats and fewest riders; how much longer than
-- driving straight there anyone rides, as a share of that drive, and the seconds it may always be;
-- and the seconds known for pickup points in an order that takes longer than the drives between them say. The base routes
-- use baseLimits; a session's dynamic re-plan dynamicLimits.
data PlannerLimits = PlannerLimits {limitSeats :: Int, limitMinSeats :: Int, limitMaxRideSecs :: Double, limitStopSecs :: Double, limitAutoSeats :: Int, limitAutoMinSeats :: Int, limitExtraRide :: Double, limitExtraSecs :: Double, limitDriven :: Map.Map [Int] Double}
  deriving (Show, Eq)

-- Road class -----------------------------------------------------------------------------------------------------------

-- | A road point's class from the speed along it (km/h), by the rules' speeds: majorRoadClass a major road, mainRoadClass a
-- main road, 2 an ordinary road, 1 a lane or side street.
roadClassOf :: PlannerRules -> Double -> Int
roadClassOf r kmh
  | kmh >= r.majorRoadKmh = majorRoadClass
  | kmh >= r.mainRoadKmh = mainRoadClass
  | kmh >= r.ordinaryRoadKmh = 2
  | otherwise = 1

-- Slots and stops ------------------------------------------------------------------------------------------------------

-- | The two slot times that best fit the times employees asked for (minutes after midnight): on the half hour, the pair
-- that leaves everyone the least total time from the slot nearer to them, the two at least slotGapMinutes apart (one slot
-- when everyone's times are within that).
twoSlots :: PlannerRules -> [Int] -> [Int]
twoSlots _ [] = []
twoSlots r wishes =
  let halfHour w = 30 * round (fromIntegral w / 30 :: Double)
      candidates = nubOrd (map halfHour wishes)
      misfit a b = sum [min (abs (w - a)) (abs (w - b)) | w <- wishes]
   in case sortOn fst [((misfit a b, a, b), [a, b]) | a <- candidates, b <- candidates, b - a >= r.slotGapMinutes] of
        (_, best) : _ -> best
        [] -> take 1 (map snd (sortOn fst [((misfit a a, a), a) | a <- candidates]))

-- | Where one more point goes on a path (positions lo to hi, the point before the one at that position) so that it adds
-- the fewest metres, as the straight lines go: (metres added, position). Nothing fits when lo > hi: (1e12, lo).
cheapestInsertion :: [LatLong] -> Int -> Int -> LatLong -> (Double, Int)
cheapestInsertion path lo hi x = minimum ((1e12, lo) : [(detour p, p) | p <- [lo .. hi]])
  where
    detour p =
      case (if p > 0 then listToMaybe (drop (p - 1) path) else Nothing, listToMaybe (drop p path)) of
        (Just a, Just b) -> metersBetween a x + metersBetween x b - metersBetween a b
        (Just a, Nothing) -> metersBetween a x
        (Nothing, Just b) -> metersBetween x b
        _ -> 0

-- Config ---------------------------------------------------------------------------------------------------------------

-- | What the planner goes by: the caller reads it from the city's rider_config.corporateShuttleConfig (seatsPerShuttle and
-- its optional planner block); a value the block leaves out is defaultPlannerConfig's. The base routes and a session's
-- dynamic routes both go by it.
data PlannerConfig = PlannerConfig
  { -- | riders one shuttle carries
    seats :: Int,
    -- | the fewest riders a shuttle runs with (a shuttle of fewer seats runs when full)
    minSeats :: Int,
    -- | the furthest anyone walks to their pickup point, along the streets
    walkMeters :: Double,
    -- | the longest a route takes from its first stop to the office, or from the office to its last, stops included
    maxRideSecs :: Double,
    -- | how long the shuttle waits at each stop
    stopSecs :: Double,
    -- | an auto's seats, and the fewest riders one runs with
    autoSeats :: Int,
    autoMinSeats :: Int,
    -- | the seat fare of every route
    fare :: HighPrecMoney,
    rules :: PlannerRules,
    -- | the vehicles ops have, smallest first (the city's settings)
    vehicles :: [Vehicle],
    -- | how much longer than driving straight there anyone rides on a route planned to give riders the vehicle they prefer
    preferenceExtraRideShare :: Double
  }
  deriving (Show, Eq)

-- | A kind of vehicle (AUTO, SEDAN, SUV): its seats, the fewest riders it runs with, and how many there are at one time
-- (Nothing: as many as needed). A vehicle is used again in another slot or the other way.
data Vehicle = Vehicle {vehicleKind :: Text, vehicleSeats :: Int, vehicleMinSeats :: Int, vehicleCount :: Maybe Int}
  deriving (Show, Eq)

-- | The vehicles there are any of, smallest first.
availableVehicles :: PlannerConfig -> [Vehicle]
availableVehicles p = sortOn (.vehicleSeats) (filter (\v -> v.vehicleCount /= Just 0 && v.vehicleSeats > 0) p.vehicles)

-- | The vehicle a trip of this many riders runs: the smallest there is that seats them (two riders an auto; a sedan only
-- when there are no autos). Nothing: none seats them.
vehicleFor :: [Vehicle] -> Int -> Maybe Vehicle
vehicleFor vs n = find (\v -> v.vehicleSeats >= n) vs

-- | Each trip's vehicle within the vehicles there are at one time (the trips are of one slot one way on one day: key, riders):
-- the larger trips first; a trip whose vehicle has run out takes the next larger one left. Nothing: none is left that seats
-- it.
assignVehicles :: Ord k => [Vehicle] -> [(k, Int)] -> Map.Map k (Maybe Vehicle)
assignVehicles vs trips = snd (foldl pick (Map.empty :: Map.Map Text Int, Map.empty) (sortOn (negate . snd) trips))
  where
    pick (used, out) (k, n) =
      let fromHere = maybe [] (\v -> dropWhile ((/= v.vehicleKind) . (.vehicleKind)) vs) (vehicleFor vs n)
          free v = maybe True (> Map.findWithDefault 0 v.vehicleKind used) v.vehicleCount
       in case find (\v -> v.vehicleSeats >= n && free v) fromHere of
            Just v -> (Map.insertWith (+) v.vehicleKind 1 used, Map.insert k (Just v) out)
            Nothing -> (used, Map.insert k Nothing out)

-- | What the planner holds the stops and routes to. slotGapMinutes, mergeMeters and endDetourSecs can be set in
-- the same planner block; the rest are defaultPlannerRules' in every city.
data PlannerRules = PlannerRules
  { -- | how much longer than driving straight there anyone rides, as a share of that drive
    extraRideShare :: Double,
    -- | how much longer anyone may ride so that someone alone can share (shareLoneRides)
    loneRideExtraSecs :: Double,
    -- | the traffic to the office is the one this long before the first slot
    morningLeadMinutes :: Int,
    -- | how far apart the two slots each way are at least
    slotGapMinutes :: Int,
    -- | how far from the office a stop stays
    officeClearMeters :: Double,
    -- | how far apart two pickups may be and still be one stop
    mergeMeters :: Double,
    -- | how far from someone's home their pickup is looked for
    farthestPickupMeters :: Double,
    -- | how much further someone walks for a major road than for a lesser main road
    majorRoadExtraWalkMeters :: Double,
    -- | a stop moves to where its shuttle drives by when that is this much nearer
    nearerMeters :: Double,
    -- | how far apart the two sides of a divided road may be
    acrossMeters :: Double,
    -- | a stop costs its shuttle a detour when the drive through it is this much longer than without it
    detourSecs :: Double,
    -- | how much longer the shuttle may drive to go to the home at the end of its route
    endDetourSecs :: Double,
    -- | a shuttle goes no further than this along narrow streets between two stops when another place or road spares it
    narrowStreetMeters :: Double,
    -- | the speed the road network holds for a road (km/h) from which it counts as a major road (secondary and up), a main
    -- road (tertiary and up), and an ordinary road (residential); slower is a lane or side street
    majorRoadKmh :: Double,
    mainRoadKmh :: Double,
    ordinaryRoadKmh :: Double
  }
  deriving (Show, Eq)

defaultPlannerRules :: PlannerRules
defaultPlannerRules =
  PlannerRules
    { extraRideShare = 0.3,
      loneRideExtraSecs = 15 * 60,
      morningLeadMinutes = 30,
      slotGapMinutes = 60,
      officeClearMeters = 250,
      mergeMeters = 150,
      farthestPickupMeters = 1500,
      majorRoadExtraWalkMeters = 100,
      nearerMeters = 30,
      acrossMeters = 50,
      detourSecs = 60,
      endDetourSecs = 600,
      narrowStreetMeters = 200,
      majorRoadKmh = 45,
      mainRoadKmh = 28,
      ordinaryRoadKmh = 17
    }

defaultPlannerConfig :: PlannerConfig
defaultPlannerConfig =
  PlannerConfig
    { seats = 6,
      minSeats = 4,
      walkMeters = 500,
      maxRideSecs = 40 * 60,
      stopSecs = 60,
      autoSeats = 3,
      autoMinSeats = 2,
      fare = 40,
      rules = defaultPlannerRules,
      vehicles = [Vehicle "AUTO" 3 2 Nothing, Vehicle "SUV" 6 4 Nothing],
      preferenceExtraRideShare = 0.35
    }

-- | The limits the base routes' shuttles and autos are filled within: the largest vehicle there is fills first (with the
-- fewest riders any but the smallest runs with), the smallest takes who is left.
baseLimits :: PlannerConfig -> PlannerLimits
baseLimits p =
  PlannerLimits
    { limitSeats = big.vehicleSeats,
      limitMinSeats = min big.vehicleSeats (minimum (map (.vehicleMinSeats) shared)),
      limitMaxRideSecs = p.maxRideSecs,
      limitStopSecs = p.stopSecs,
      limitAutoSeats = small.vehicleSeats,
      limitAutoMinSeats = small.vehicleMinSeats,
      limitExtraRide = p.rules.extraRideShare,
      limitExtraSecs = 0,
      limitDriven = mempty
    }
  where
    -- none there at all: the seats as set
    vs = case availableVehicles p of
      [] -> [Vehicle "AUTO" p.autoSeats p.autoMinSeats Nothing, Vehicle "SUV" p.seats p.minSeats Nothing]
      xs -> xs
    small = fromMaybe (Vehicle "" p.autoSeats p.autoMinSeats Nothing) (listToMaybe vs)
    big = fromMaybe small (lastMay vs)
    shared = case drop 1 vs of
      [] -> [big]
      xs -> xs

-- | The minutes waited at this many stops.
waitedMinutes :: PlannerConfig -> Int -> Int
waitedMinutes planner stops = round (fromIntegral stops * planner.stopSecs / 60)

-- | How a corporate shuttle session is re-planned once its cancellation window closes; the caller reads it from the same
-- city config (corporateShuttleConfig's planner block).
--
--   FR (fixed routes)    every base route as it is, the same stops in the same order, stops nobody is coming to skipped
--   DR (dynamic routes)  the same stops (those with riders coming), the shuttles filled again within each slot and
--                        direction, so routes merge, split and reorder; a rider never moves to another slot or stop
--
-- @selected@ is the plan a session is confirmed on when ops have not chosen in time.
data ReplanPlan = FR | DR
  deriving (Show, Read, Eq, Ord, Generic, ToJSON, FromJSON, ToSchema)

-- | Fixed routes: a route left with fewer riders than this is not run that session.
newtype FixedReplan = FixedReplan {minRidersToRun :: Int}
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | Dynamic routes: the shuttles' seats, the fewest riders one runs with, the longest ride from the first stop to the
-- office (or from it to the last), and how far a rider's pickup may move from the base plan's.
data DynamicReplan = DynamicReplan {seats :: Int, minSeats :: Int, maxRideMinutes :: Int, maxPickupShiftMinutes :: Int}
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | The riders' ride-time buffer: the minutes a shuttle ride may take over driving straight there, and when to warn.
data BufferConfig = BufferConfig {maxExtraMinutes :: Int, warnExtraMinutes :: Int}
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data SessionReplanConfig = SessionReplanConfig
  { selected :: ReplanPlan,
    fixed :: FixedReplan,
    dynamic :: DynamicReplan,
    buffer :: BufferConfig,
    -- | allows short test windows and resetting a session from the control centre; never on in production
    testMode :: Bool
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- | The re-plan config of a city with this planner config and nothing else set.
defaultSessionReplanConfig :: PlannerConfig -> SessionReplanConfig
defaultSessionReplanConfig planner =
  SessionReplanConfig
    { selected = FR,
      fixed = FixedReplan {minRidersToRun = 1},
      dynamic =
        DynamicReplan
          { seats = planner.seats,
            minSeats = planner.minSeats,
            maxRideMinutes = round (planner.maxRideSecs / 60),
            maxPickupShiftMinutes = 15
          },
      buffer = BufferConfig {maxExtraMinutes = 20, warnExtraMinutes = 15},
      testMode = False
    }

-- | The dynamic re-plan's limits, as the planner takes them (an auto is the city's).
dynamicLimits :: PlannerConfig -> SessionReplanConfig -> PlannerLimits
dynamicLimits planner cfg =
  PlannerLimits
    { limitSeats = cfg.dynamic.seats,
      limitMinSeats = cfg.dynamic.minSeats,
      limitMaxRideSecs = fromIntegral cfg.dynamic.maxRideMinutes * 60,
      limitStopSecs = planner.stopSecs,
      limitAutoSeats = planner.autoSeats,
      limitAutoMinSeats = planner.autoMinSeats,
      limitExtraRide = planner.rules.extraRideShare,
      limitExtraSecs = 0,
      limitDriven = mempty
    }

-- | Fixed routes: the fewest riders a route runs with.
minRidersToRunOf :: SessionReplanConfig -> Int
minRidersToRunOf cfg = cfg.fixed.minRidersToRun

selectedPlanOf :: SessionReplanConfig -> ReplanPlan
selectedPlanOf cfg = cfg.selected

bufferMaxOf, bufferWarnOf, maxPickupShiftOf, dynamicSeatsOf :: SessionReplanConfig -> Int
bufferMaxOf cfg = cfg.buffer.maxExtraMinutes
bufferWarnOf cfg = cfg.buffer.warnExtraMinutes
maxPickupShiftOf cfg = cfg.dynamic.maxPickupShiftMinutes
dynamicSeatsOf cfg = cfg.dynamic.seats

testModeOf :: SessionReplanConfig -> Bool
testModeOf cfg = cfg.testMode

planText :: ReplanPlan -> Text
planText = \case
  FR -> "FR"
  DR -> "DR"

parsePlan :: Text -> Maybe ReplanPlan
parsePlan = \case
  "FR" -> Just FR
  "DR" -> Just DR
  _ -> Nothing
