{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Measures a navigation route against the route quoted at search: how much of it it covers, how long it is, and
-- where it loops. Nothing here calls OSRM; "SharedLogic.Navigation.MatchCover" does.
module SharedLogic.Navigation.RouteChecks
  ( Line,
    SearchRoute (..),
    MatchedPoints,
    Loop (..),
    LoopKind (..),
    Gap (..),
    OffQuote (..),
    routeLine,
    lineMeters,
    metersBetween,
    quoteLength,
    isLongerBy,
    isTooLong,
    coverage,
    findLoops,
    loopKinds,
    loopStretches,
    loopExtents,
    missedStretches,
    offQuoteStretches,
    simplifyLine,
    dropCloserThan,
    dropNearEnds,
    thinTo,
    splitAtMeters,
    lineBetween,
    resampleLine,
    metersFromLine,
    JoinPoint (..),
    joinPoints,
    cutRouteAt,
    endRouteAt,
    stopWithinMeters,
    previousStopOn,
    restAfterStop,
    stopOnRoute,
    quoteFingerprint,
    quoteSecondsFor,
    routeTraffic,
  )
where

import qualified Data.IntMap.Strict as IM
import Data.List (groupBy, nub, sortOn, tails)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import qualified Data.Vector as V
import qualified Kernel.External.Maps.Google.PolyLinePoints as PolyLine
import qualified Kernel.External.Maps.Interface.OSRM as OSRMRoutes
import qualified Kernel.External.Maps.Interface.Types as MapsTypes
import Kernel.External.Maps.OSRM.Config (OSRMTrafficConfig (minSegmentLengthMeters), RoadTier, roadTierFromClass)
import qualified Kernel.External.Maps.OSRM.RoadsClient as OSRM
import qualified Kernel.External.Maps.Types as Maps
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMeters (..), Meters (..))
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)

type Line = [Maps.LatLong]

-- | The route quoted to the customer at search, as cached for the ride: its points, origin first, and its
-- length in metres.
data SearchRoute = SearchRoute
  { quotedPoints :: Line,
    -- | The quote's length (see 'quoteLength'): always known, so a route is always checked against it.
    quotedMeters :: Double,
    -- | The quote's travel time as cached at search (Google's, where the city's quotes are routed by Google), when
    -- known: shown as the time left on a route on the quote ('quoteSecondsFor').
    quotedSeconds :: Maybe Double
  }

-- | The points sent to /match, each with where it landed on the road.
type MatchedPoints = [(Maps.LatLong, Maybe Maps.LatLong)]

-- Lengths

-- | A route's line, from its polyline6 geometry.
routeLine :: OSRM.NavigationRoute -> Line
routeLine route = fromPolyline6 route.geometry

fromPolyline6 :: Text -> Line
fromPolyline6 = map (\(Maps.LatLong lat lon) -> Maps.LatLong (lat / 10) (lon / 10)) . PolyLine.decode

-- | Points are first put on the 1e-6 degree grid, so no rounding builds up along the line.
toPolyline6 :: Line -> Text
toPolyline6 = PolyLine.encode . map (\(Maps.LatLong lat lon) -> Maps.LatLong (onGrid lat * 10) (onGrid lon * 10))
  where
    onGrid :: Double -> Double
    onGrid x = fromIntegral (round (x * 1e6) :: Integer) / 1e6

metersBetween :: Maps.LatLong -> Maps.LatLong -> Double
metersBetween a b = realToFrac (getHighPrecMeters (distanceBetweenInMeters a b))

lineMeters :: Line -> Double
lineMeters points = sum (zipWith metersBetween points (drop 1 points))

-- | The quote's length in metres: the length cached with it, or, when that is missing ('RI.RouteInfo''s distance
-- is optional), the length of the line through its points, which on real quotes is within about 0.1 % of it.
quoteLength :: Maybe Meters -> Line -> Double
quoteLength mbCachedMeters points = maybe (lineMeters points) (fromIntegral . getMeters) mbCachedMeters

-- | Whether @meters@ is more than @expected@ by over 50 m and by over @share@ of it. The 50 m allows for the two
-- maps drawing the same road a little differently.
isLongerBy :: Double -> Double -> Double -> Bool
isLongerBy share expected meters = meters - expected > max 50 (share * expected)

-- | Whether a route @meters@ long is too long to be the quoted one.
isTooLong :: SearchRoute -> Double -> Bool
isTooLong quote = isLongerBy 0.1 quote.quotedMeters

-- Lines as points on a flat map, in metres, one every 'sampleMeters': a point's position in the list is then
-- also how far along the line it is.

type Spot = (Double, Double)

sampleMeters :: Double
sampleMeters = 5

-- | Samples in @meters@ of line.
samplesIn :: Double -> Int
samplesIn meters = round (meters / sampleMeters)

metersAt :: Int -> Double
metersAt index = fromIntegral index * sampleMeters

-- | @points@ on a flat map around the quote's start.
flatten :: SearchRoute -> Line -> [Spot]
flatten quote = maybe (const []) flattenAround (headMay quote.quotedPoints)

flattenAround :: Maps.LatLong -> Line -> [Spot]
flattenAround centre = map \point -> ((point.lon - centre.lon) * metersPerDegree * cos (centre.lat * pi / 180), (point.lat - centre.lat) * metersPerDegree)

metersPerDegree :: Double
metersPerDegree = 111195

sample :: SearchRoute -> Line -> V.Vector Spot
sample quote points = case flatten quote points of
  [] -> V.empty
  start : rest -> V.fromList (start : go sampleMeters start rest)
  where
    go _ _ [] = []
    go untilNext a (b : rest)
      | meters < untilNext = go (untilNext - meters) b rest
      | otherwise = let spot = between a b (untilNext / meters) in spot : go sampleMeters spot (b : rest)
      where
        meters = apart a b

apart :: Spot -> Spot -> Double
apart (ax, ay) (bx, by) = sqrt ((bx - ax) * (bx - ax) + (by - ay) * (by - ay))

-- | How far along a line each of its spots is.
metersTo :: [Spot] -> [Double]
metersTo spots = scanl (+) 0 (zipWith apart spots (drop 1 spots))

-- | The spot @part@ of the way (0 to 1) from @a@ to @b@.
between :: Spot -> Spot -> Double -> Spot
between (ax, ay) (bx, by) part = (ax + part * (bx - ax), ay + part * (by - ay))

-- | How far along the piece of line from @a@ to @b@ (0 to 1) it passes closest to a spot.
closestPart :: Spot -> Spot -> Spot -> Double
closestPart (px, py) (ax, ay) (bx, by)
  | lengthSquared <= 0 = 0
  | otherwise = max 0 (min 1 (((px - ax) * dx + (py - ay) * dy) / lengthSquared))
  where
    (dx, dy) = (bx - ax, by - ay)
    lengthSquared = dx * dx + dy * dy

metersToPiece :: Spot -> Spot -> Spot -> Double
metersToPiece spot a b = apart spot (between a b (closestPart spot a b))

-- | The direction from one spot to another, in radians.
heading :: Spot -> Spot -> Double
heading (ax, ay) (bx, by) = atan2 (by - ay) (bx - ax)

-- | Whether two headings are nearly opposite: over 150 degrees apart.
areOpposite :: Double -> Double -> Bool
areOpposite a b = min turn (2 * pi - turn) >= 150 * pi / 180
  where
    turn = abs (a - b)

-- | Samples by map square, so the ones near a spot are found without looking at all of them.
data Grid = Grid {nearMeters :: Double, squares :: M.Map (Int, Int) [(Int, Spot)]}

-- | A grid for finding the samples within @meters@ of a spot.
gridFor :: Double -> V.Vector Spot -> Grid
gridFor meters spots = Grid meters $ M.fromListWith (<>) [(squareOf meters spot, [(index, spot)]) | (index, spot) <- zip [0 ..] (V.toList spots)]

squareOf :: Double -> Spot -> (Int, Int)
squareOf meters (x, y) = (floor (x / meters), floor (y / meters))

-- | The positions of the grid's samples near a spot.
samplesNear :: Grid -> Spot -> [Int]
samplesNear grid spot =
  [ index
    | dx <- [-1, 0, 1],
      dy <- [-1, 0, 1],
      (index, other) <- M.findWithDefault [] (column + dx, row + dy) grid.squares,
      apart spot other <= grid.nearMeters
  ]
  where
    (column, row) = squareOf grid.nearMeters spot

-- Coverage

-- | How much the route and the quote drive the same roads, from 0 to 1: the share of each within 20 m of the
-- other, whichever is lower, so both a missed part of the quote and an added part of the route count. Road driven
-- twice counts once, so a route that doubles back covers less.
coverage :: SearchRoute -> Line -> Double
coverage quote points = min (shareNear quoteSamples routeSamples) (shareNear routeSamples quoteSamples)
  where
    quoteSamples = sample quote quote.quotedPoints
    routeSamples = sample quote points

-- | The share of @spots@ within 20 m of @others@, not counting the ones where the line had already been.
shareNear :: V.Vector Spot -> V.Vector Spot -> Double
shareNear spots others
  | V.null spots = 0
  | otherwise = fromIntegral (length (filter isNear (zip [0 ..] (V.toList spots)))) / fromIntegral (V.length spots)
  where
    grid = gridFor 20 others
    ownGrid = gridFor (sampleMeters / 2) spots
    isNear (index, spot) = not (null (samplesNear grid spot)) && all (> index - samplesIn 20) (samplesNear ownGrid spot)

-- | A part of the quote a route misses, with the quoted points just before and after it.
data Gap = Gap {gapStart :: Maps.LatLong, missedPoints :: Line, gapEnd :: Maps.LatLong}
  deriving (Show, Eq)

-- | Where the quote is more than 50 m from the route, in travel order.
missedStretches :: SearchRoute -> Line -> [Gap]
missedStretches quote points = go [(point, isMissed spot) | (point, spot) <- zip quote.quotedPoints (flatten quote quote.quotedPoints)]
  where
    route = flatten quote points
    isMissed spot = all (> 50) (zipWith (metersToPiece spot) route (drop 1 route))
    go quoted =
      let (followed, rest) = break snd quoted
          (missed, after) = break (not . snd) rest
       in case (headMay missed, lastMay missed) of
            (Just (missedFirst, _), Just (missedLast, _)) ->
              Gap (maybe missedFirst fst (lastMay followed)) (map fst missed) (maybe missedLast fst (headMay after)) : go after
            _ -> []

-- Loops

data LoopKind
  = -- | Between two quoted points the route drives further than the quote and comes back over itself.
    Detour
  | -- | At least two more U-turns than the quote.
    UTurns
  | -- | The route turns back on itself within 60 m, where the quote doesn't.
    DoublesBack
  | -- | The route leaves the quote, drives much further than it, and rejoins it.
    TurnsBack
  deriving (Show, Eq, Ord)

-- | A loop, and where on the route it is, in metres along it; unknown for 'UTurns'.
data Loop = Loop {kind :: LoopKind, stretch :: Maybe Stretch}
  deriving (Show, Eq)

type Stretch = (Double, Double)

-- | Every loop in a route.
findLoops :: SearchRoute -> MatchedPoints -> Line -> [Loop]
findLoops quote matchedPoints points =
  map (Loop Detour . Just) (detours quote matchedPoints points)
    <> [Loop UTurns Nothing | countUTurns (flatten quote points) - countUTurns (flatten quote quote.quotedPoints) >= 2]
    <> map (Loop DoublesBack . Just) (doubledBack quoted route)
    <> map (Loop TurnsBack . Just) (turnedBack quoted route)
  where
    quoted = sample quote quote.quotedPoints
    route = sample quote points

loopKinds :: [Loop] -> [LoopKind]
loopKinds = nub . map (.kind)

loopStretches :: [Loop] -> [Stretch]
loopStretches = mapMaybe (.stretch)

-- | 'Detour' loops. Each matched point is found on the route in order, so the route's distance between two of them
-- can be compared with the quote's; consecutive pairs that gained distance count together, from 50 m.
detours :: SearchRoute -> MatchedPoints -> Line -> [Stretch]
detours quote matchedPoints points =
  [ (fromMeters, toMeters)
    | pairs <- gaining excesses,
      sum (map (\(_, _, extra) -> extra) pairs) > 50,
      Just (fromMeters, _, _) <- [headMay pairs],
      Just (_, toMeters, _) <- [lastMay pairs],
      coversGroundTwice (zip routeMetersTo routeSpots) fromMeters toMeters
  ]
  where
    quotedSpots = flatten quote (map fst matchedPoints)
    routeSpots = flatten quote points
    routeMetersTo = metersTo routeSpots
    pieces = zip3 routeMetersTo routeSpots (drop 1 routeSpots)
    placed = [(quotedAt, spot) | (quotedAt, (_, Just landed)) <- zip (metersTo quotedSpots) matchedPoints, spot <- flatten quote [landed]]
    located = [(quotedAt, routeAt) | ((quotedAt, _), routeAt) <- zip placed (metersAlong pieces (map snd placed))]
    excesses = [(a, b, (b - a) - (quotedB - quotedA)) | ((quotedA, a), (quotedB, b)) <- zip located (drop 1 located)]
    gaining pairs = case dropWhile (not . gains) pairs of
      [] -> []
      rest -> let (gained, others) = break (not . gains) rest in gained : gaining others
    gains (_, _, extra) = extra > 0

-- | How far along the route's pieces (metres at the start, start, end) each spot is, looking only onwards from the
-- spot before it, so the second pass of a loop is not taken for the first.
metersAlong :: [(Double, Spot, Spot)] -> [Spot] -> [Double]
metersAlong _ [] = []
metersAlong pieces (spot : spots) = case closest Nothing pieces of
  Nothing -> []
  Just (_, metres, onwards) -> metres : metersAlong onwards spots
  where
    closest best [] = best
    closest best rest@((startMeters, a, b) : others)
      | Just (nearest, _, _) <- best, nearest <= 1, distance > nearest + 50 = best
      | maybe True (\(nearest, _, _) -> distance < nearest) best = closest (Just (distance, startMeters + part * apart a b, rest)) others
      | otherwise = closest best others
      where
        part = closestPart spot a b
        distance = apart spot (between a b part)

-- | Whether a line, given as how far along it each spot is, passes the same place twice, 100 m or more of driving
-- apart, between two positions along it (and 50 m either side).
coversGroundTwice :: [(Double, Spot)] -> Double -> Double -> Bool
coversGroundTwice spots fromMeters toMeters =
  or [b - a >= 100 && apart spotA spotB < 25 | (a, spotA) : later <- tails within, (b, spotB) <- later]
  where
    within = takeWhile ((<= toMeters + 50) . fst) (dropWhile ((< fromMeters - 50) . fst) spots)

-- | U-turns in a line: where the way to a spot from 25 m before it and the way on from it to 25 m after are opposite.
countUTurns :: [Spot] -> Int
countUTurns spots = fst $ foldl' count (0, 0) [0 .. V.length line - 1]
  where
    line = V.fromList spots
    meters = V.fromList (metersTo spots)
    count :: (Int, Double) -> Int -> (Int, Double)
    count (uTurns, nextFrom) i
      | here < nextFrom = (uTurns, nextFrom)
      | Just before <- listToMaybe [j | j <- [i - 1, i - 2 .. 0], here - meters V.! j >= 25],
        Just after <- listToMaybe [j | j <- [i + 1 .. V.length line - 1], meters V.! j - here >= 25],
        areOpposite (heading (line V.! before) (line V.! i)) (heading (line V.! i) (line V.! after)) =
        (uTurns + 1, here + 25)
      | otherwise = (uTurns, nextFrom)
      where
        here = meters V.! i

-- | How sharply each 60 m of a line doubles back: 1 when straight, 60 when it ends where it began.
sharpness :: V.Vector Spot -> V.Vector Double
sharpness spots = V.zipWith (\a b -> doubleBackMeters / max 1 (apart a b)) spots (V.drop (samplesIn doubleBackMeters) spots)

-- | The length of line a 'DoublesBack' loop turns round in.
doubleBackMeters :: Double
doubleBackMeters = 60

-- | 'DoublesBack' loops.
doubledBack :: V.Vector Spot -> V.Vector Spot -> [Stretch]
doubledBack quoted route =
  [ (metersAt start, metersAt end + doubleBackMeters)
    | (start, end) <- consecutive [i | (i, sharp) <- zip [0 ..] (V.toList sharpnesses), sharp > 8],
      let peak = start + V.maxIndex (V.slice start (end - start + 1) sharpnesses),
      coversGroundTwice (zip (map metersAt [0 ..]) (V.toList route)) (metersAt peak - 100) (metersAt peak + doubleBackMeters + 100),
      not (quoteDoublesBackToo quoted route (sharpnesses V.! peak) (start, peak, end))
  ]
  where
    sharpnesses = sharpness route

-- | Runs of consecutive numbers, each as its first and last.
consecutive :: [Int] -> [(Int, Int)]
consecutive = foldr add []
  where
    add i ((start, end) : runs) | start == i + 1 = (i, end) : runs
    add i runs = (i, i) : runs

-- | Whether the quote doubles back where the route does (first, sharpest and last sample of the turn): the route is
-- then only following it, as into a U-turn at the drop.
quoteDoublesBackToo :: V.Vector Spot -> V.Vector Spot -> Double -> (Int, Int, Int) -> Bool
quoteDoublesBackToo quoted route peakSharpness (start, peak, end) = fromMaybe False $ do
  (peakOffMeters, quoteAt) <- closestSample (route V.! min (V.length route - 1) (peak + samplesIn doubleBackMeters `div` 2))
  let turn = V.toList (V.slice turnStart (turnEnd - turnStart + 1) route)
      onQuote = [i | Just (offMeters, i) <- map closestSample turn, offMeters <= 30]
      reach = length turn `div` 2 + samplesIn 100
      quotedTurn = V.slice (max 0 (quoteAt - reach)) (min (V.length quoted) (quoteAt + reach + 1) - max 0 (quoteAt - reach)) quoted
      quoteSharpness = fromMaybe 0 (maximumMay (V.toList (sharpness quotedTurn)))
      quoteMeters = metersAt (fromMaybe 0 (maximumMay onQuote) - fromMaybe 0 (minimumMay onQuote))
  pure $
    quoteSharpness >= 0.5 * peakSharpness
      && fromIntegral (length onQuote) >= (0.9 :: Double) * fromIntegral (length turn)
      && peakOffMeters <= 10
      && metersAt (turnEnd - turnStart) <= 1.15 * max 1 quoteMeters
  where
    turnStart = max 0 (start - samplesIn 100)
    turnEnd = min (V.length route - 1) (end + samplesIn (doubleBackMeters + 100))
    closestSample spot = minimumMay (zip (map (apart spot) (V.toList quoted)) [0 :: Int ..])

-- | 'TurnsBack' loops: where the route left the quote and drove 450 m further than it, or 150 m if it also came
-- back beside itself. A wide way round never comes back beside itself, so there only the distance shows it.
turnedBack :: V.Vector Spot -> V.Vector Spot -> [Stretch]
turnedBack quoted route =
  [ (metersAt (max 0 start), metersAt (min (V.length route - 1) end))
    | ((start, end), (quoteStart, quoteEnd)) <- offQuote quoted route,
      let extra = metersAt ((end - start) - (quoteEnd - quoteStart)),
      extra >= 150,
      extra >= 450 || comesBackBesideItself (V.slice (max 0 (start - pad)) (min (V.length route) (end + pad) - max 0 (start - pad)) route)
  ]
  where
    pad = samplesIn 40

-- | Whether at least 20 m of a line is driven the opposite way to an earlier part of it, within 40 m of it.
comesBackBesideItself :: V.Vector Spot -> Bool
comesBackBesideItself spots = metersAt (length (filter comesBack [0 .. V.length spots - 1])) >= 20
  where
    grid = gridFor 40 spots
    headingAt i = heading (spots V.! max 0 (i - 2)) (spots V.! min (V.length spots - 1) (i + 2))
    comesBack i = any (\earlier -> i - earlier >= samplesIn 40 && areOpposite (headingAt earlier) (headingAt i)) (samplesNear grid (spots V.! i))

-- | A stretch where the route leaves the quote and rejoins it, in metres along each.
data OffQuote = OffQuote
  { routeFrom :: Double,
    routeTo :: Double,
    quoteFrom :: Double,
    quoteTo :: Double,
    -- | How much further the route drives there than the quote.
    extraMeters :: Double
  }
  deriving (Show, Eq)

-- | Every stretch where the route is off the quote, in travel order: where a loop that never passes the same place
-- twice begins and ends.
offQuoteStretches :: SearchRoute -> Line -> [OffQuote]
offQuoteStretches quote points =
  [ OffQuote
      { routeFrom = metersAt (max 0 start),
        routeTo = metersAt (min (V.length route - 1) end),
        quoteFrom = metersAt (max 0 quoteStart),
        quoteTo = metersAt (min (V.length quoted - 1) quoteEnd),
        extraMeters = metersAt ((end - start) - (quoteEnd - quoteStart))
      }
    | ((start, end), (quoteStart, quoteEnd)) <- offQuote quoted route
  ]
  where
    quoted = sample quote quote.quotedPoints
    route = sample quote points

-- | Where the route is off the quote, as the first and last sample of each. Stretches under 60 m apart are one.
offQuote :: V.Vector Spot -> V.Vector Spot -> [((Int, Int), (Int, Int))]
offQuote quoted route = reverse $ foldl' add [] (zip together (drop 1 together))
  where
    together = [(-1, -1)] <> drivenTogether quoted route <> [(V.length route, V.length quoted)]
    add stretches ((a, quoteA), (b, quoteB))
      | b - a <= 3 && quoteB - quoteA <= 3 = stretches
    add (((start, end), (quoteStart, _)) : others) ((a, _), (b, quoteB))
      | a - end < samplesIn 60 = ((start, b), (quoteStart, quoteB)) : others
    add stretches ((a, quoteA), (b, quoteB)) = ((a, b), (quoteA, quoteB)) : stretches

-- | The longest list of (route sample, quote sample) within 13 m of each other where both only go forwards: which
-- part of the quote the route is driving. By distance alone a loop's second pass would match the quote too.
drivenTogether :: V.Vector Spot -> V.Vector Spot -> [(Int, Int)]
drivenTogether quoted route = reverse . maybe [] snd . IM.lookupMax $ foldl' extend IM.empty pairs
  where
    grid = gridFor 13 quoted
    -- a route sample's quote samples highest first, so it cannot extend its own list
    pairs = [(i, j) | (i, spot) <- zip [0 ..] (V.toList route), j <- sortOn negate (samplesNear grid spot)]
    -- the lists so far, by their last quote sample; the longer the list, the higher that sample
    extend longest (i, j) = case IM.lookupGE j longest of
      Just (replaced, _)
        | replaced == j -> longest
        | otherwise -> add (IM.delete replaced longest)
      Nothing -> add longest
      where
        add = IM.insert j ((i, j) : maybe [] snd (IM.lookupLT j longest))

-- | What to cut out of a route to remove its loops, in travel order. A loop's stretch is only where it was noticed;
-- the whole loop lies between two passes of the same place (25 m, else 45 m, else 65 m apart). Loops that never
-- pass the same place twice are left out.
loopExtents :: SearchRoute -> Line -> [Loop] -> [Stretch]
loopExtents quote points loops = merge . sortOn fst $ foldl' add [] (loopStretches loops)
  where
    route = sample quote points
    grids = [(meters, gridFor meters route) | meters <- [25, 45, 65]]
    add found stretch = case listToMaybe [(meters, extent) | (meters, grid) <- grids, Just extent <- [samePlaceTwice route grid stretch]] of
      Just (meters, extent)
        | meters <= (25 :: Double) || not (any (overlaps extent) found) -> extent : found
      _ -> found
    overlaps (a, b) (c, d) = a <= d && c <= b
    merge ((a, b) : (c, d) : rest)
      | c <= b = merge ((a, max b d) : rest)
      | otherwise = (a, b) : merge ((c, d) : rest)
    merge extents = extents

-- | The longest part of the route around the middle of @stretch@ that ends where it began: at least 100 m, and not
-- over half the route, as a round trip would be.
samePlaceTwice :: V.Vector Spot -> Grid -> Stretch -> Maybe Stretch
samePlaceTwice route grid (fromMeters, toMeters) = (\(_, i, j) -> (metersAt i, metersAt j)) <$> maximumMay candidates
  where
    middle = min (V.length route - 1) (samplesIn ((fromMeters + toMeters) / 2))
    candidates =
      [ (j - i, i, j)
        | i <- [0 .. middle],
          j <- samplesNear grid (route V.! i),
          j >= middle,
          j - i >= samplesIn 100,
          2 * (j - i) <= V.length route
      ]

-- Changing a line

-- | The line without the points that are within @meters@ of the straight line through their neighbours
-- (Ramer-Douglas-Peucker): the bends stay, the straights go.
simplifyLine :: Double -> Line -> Line
simplifyLine meters points = case (points, lastMay points) of
  (start : _ : _ : _, Just end)
    | furthestMeters > meters -> dropLast (simplifyLine meters (take (furthest + 1) points)) <> simplifyLine meters (drop furthest points)
    | otherwise -> [start, end]
    where
      (furthestMeters, furthest) = maximum (zip (map (metersOff start end) (dropLast (drop 1 points))) [1 ..])
  _ -> points
  where
    dropLast xs = take (length xs - 1) xs
    metersOff start end point = case flattenAround point [start, end] of
      [a, b] -> metersToPiece (0, 0) a b
      _ -> 0

-- | The line without the points closer than @meters@ to the one kept before them; both ends stay.
dropCloserThan :: Double -> Line -> Line
dropCloserThan meters = \case
  start : rest@(_ : _) -> start : go start rest
  points -> points
  where
    go kept (point : rest)
      | null rest || metersBetween kept point >= meters = point : go point rest
      | otherwise = go kept rest
    go _ [] = []

-- | The line without the points within @meters@ of either end; both ends stay. A line too short for that is kept.
dropNearEnds :: Double -> Line -> Line
dropNearEnds meters points
  | total <= 4 * meters = points
  | otherwise = [point | (point, pointMeters) <- zip points along, pointMeters <= 0 || pointMeters >= total || (pointMeters >= meters && pointMeters <= total - meters)]
  where
    along = scanl (+) 0 (zipWith metersBetween points (drop 1 points))
    total = fromMaybe 0 (lastMay along)

-- | At most @count@ of the points, evenly spread, with both ends.
thinTo :: Int -> [a] -> [a]
thinTo count points
  | count < 2 || length points <= count = points
  | otherwise = [spread V.! round (fromIntegral (i * (length points - 1)) / fromIntegral (count - 1) :: Double) | i <- [0 .. count - 1]]
  where
    spread = V.fromList points

-- | The line up to @meters@ along it, and from there on. Both include the point they meet at.
splitAtMeters :: SearchRoute -> Double -> Line -> (Line, Line)
splitAtMeters quote meters points = go meters (zip points (flatten quote points))
  where
    go metersLeft ((a, spotA) : rest@((b, spotB) : _))
      | metersLeft > pieceMeters = let (before, after) = go (metersLeft - pieceMeters) rest in (a : before, after)
      | otherwise = let cut = cutPoint a b (if pieceMeters <= 0 then 0 else max 0 metersLeft / pieceMeters) in ([a, cut], cut : map fst rest)
      where
        pieceMeters = apart spotA spotB
    go _ rest = (map fst rest, map fst rest)
    cutPoint a b part = let (lat, lon) = between (a.lat, a.lon) (b.lat, b.lon) part in Maps.LatLong lat lon

-- | The part of a line between two distances along it, both ends included.
lineBetween :: SearchRoute -> Double -> Double -> Line -> Line
lineBetween quote fromMeters toMeters points = fst (splitAtMeters quote (toMeters - max 0 fromMeters) (snd (splitAtMeters quote fromMeters points)))

-- | Points evenly spread along a line, about @spacing@ metres apart and at most @maxPoints@, both ends kept: a uniform
-- trace of it whatever its own points are.
resampleLine :: SearchRoute -> Double -> Int -> Line -> Line
resampleLine quote spacing maxPoints points = case (points, lastMay points) of
  (_ : _ : _, Just end) | total > 0 -> mapMaybe pointAt [0 .. segments - 1] <> [end]
  _ -> points
  where
    -- on the flat map, as 'splitAtMeters' measures
    total = fromMaybe 0 (lastMay (metersTo (flatten quote points)))
    segments = max 1 (min (floor (total / spacing)) (maxPoints - 1))
    pointAt :: Int -> Maybe Maps.LatLong
    pointAt i = lastMay (fst (splitAtMeters quote (total * fromIntegral i / fromIntegral segments) points))

-- Joining a route

-- | How far @from@ is from a line, in a straight line to its nearest point. Nothing for a line of fewer than two points.
metersFromLine :: Maps.LatLong -> Line -> Maybe Double
metersFromLine from line = minimumMay (zipWith (metersToPiece (0, 0)) spots (drop 1 spots))
  where
    spots = flattenAround from line

-- | A point where a driver can join a route: on piece @pieceIndex@ (from that point of the step's line to the next)
-- of a step, @partAlong@ of the way along it (0 to 1).
data JoinPoint = JoinPoint
  { legIndex :: Int,
    stepIndex :: Int,
    pieceIndex :: Int,
    partAlong :: Double,
    point :: Maps.LatLong,
    -- | From the driver, in a straight line.
    metersOff :: Double,
    -- | From the route's start.
    alongMeters :: Double,
    -- | The route there runs against the driver's heading: the other side of a divided road, or the route coming back.
    againstHeading :: Bool
  }
  deriving (Show, Eq)

-- | Each time the route passes within @withinMeters@ of @from@, the point of that pass nearest to it, in route order.
-- Within a pass, a point along the driver's heading (@mbBearing@, degrees) is taken over a nearer one against it.
joinPoints :: Double -> Maybe Double -> Maps.LatLong -> OSRM.NavigationRoute -> [JoinPoint]
joinPoints withinMeters mbBearing from route =
  mapMaybe (headMay . sortOn (\j -> (j.againstHeading, j.metersOff)) . map fst) passes
  where
    passes = filter (all snd) (groupBy (\a b -> snd a == snd b) [(j, j.metersOff <= withinMeters) | j <- nearestOnPieces])
    nearestOnPieces =
      [ JoinPoint {legIndex = legAt, stepIndex = stepAt, pieceIndex = pieceAt, partAlong = part, point = pointBetween a b part, metersOff = apart (0, 0) (between sa sb part), alongMeters = startMeters + part * pieceMeters, againstHeading = isAgainst sa sb}
        | ((legAt, stepAt, pieceAt, a, b, sa, sb), startMeters) <- zip pieces (scanl (+) 0 (map pieceLength pieces)),
          let pieceMeters = apart sa sb,
          pieceMeters > 0,
          let part = closestPart (0, 0) sa sb
      ]
    pieces =
      [ (legAt, stepAt, pieceAt, a, b, sa, sb)
        | (legAt, leg) <- zip [0 ..] route.legs,
          (stepAt, step) <- zip [0 ..] leg.steps,
          let points = fromPolyline6 step.geometry,
          (pieceAt, (a, b), (sa, sb)) <- zip3 [0 ..] (zip points (drop 1 points)) (let spots = flattenAround from points in zip spots (drop 1 spots))
      ]
    pieceLength (_, _, _, _, _, sa, sb) = apart sa sb
    isAgainst sa sb = maybe False (\bearing -> angleApart bearing (compassHeading sa sb) > maxHeadingApart) mbBearing

pointBetween :: Maps.LatLong -> Maps.LatLong -> Double -> Maps.LatLong
pointBetween a b part = Maps.LatLong (a.lat + part * (b.lat - a.lat)) (a.lon + part * (b.lon - a.lon))

-- | Degrees clockwise from north.
compassHeading :: Spot -> Spot -> Double
compassHeading (ax, ay) (bx, by) = atan2 (bx - ax) (by - ay) * 180 / pi

angleApart :: Double -> Double -> Double
angleApart x y = let d = abs (x - y) - 360 * fromIntegral (floor (abs (x - y) / 360) :: Int) in min d (360 - d)

-- | Further than this from the driver's heading, a road runs the other way.
maxHeadingApart :: Double
maxHeadingApart = 120

-- | The route from a join point on, for a driver joining it there: the steps before it are dropped and the step it is on
-- starts there as a departure, with lengths, times, the line and the per-piece annotation cut to match.
cutRouteAt :: JoinPoint -> OSRM.NavigationRoute -> OSRM.NavigationRoute
cutRouteAt joinAt route
  | joinAt.legIndex == 0 && joinAt.stepIndex == 0 && joinAt.pieceIndex == 0 && joinAt.partAlong <= 0 = route
  | otherwise = case drop joinAt.legIndex route.legs of
    leg : laterLegs -> routeOfLegs (legFrom leg : laterLegs)
    [] -> route
  where
    legFrom leg = case splitAt joinAt.stepIndex leg.steps of
      (before, step : after) ->
        legOfSteps (stepFrom step : after) (leg.annotation >>= annotationFrom (sum (map piecesIn leg.steps)) (sum (map piecesIn before) + joinAt.pieceIndex))
      _ -> leg
    piecesIn step = max 0 (length (fromPolyline6 step.geometry) - 1)
    stepFrom step =
      let points = fromPolyline6 step.geometry
          kept = joinAt.point : drop (joinAt.pieceIndex + 1) points
          share = if lineMeters points > 0 then lineMeters kept / lineMeters points else 1
       in OSRM.NavigationStep
            { geometry = toPolyline6 kept,
              distance = step.distance * share,
              duration = step.duration * share,
              name = step.name,
              maneuver =
                OSRM.NavigationManeuver
                  { location = OSRM.Location joinAt.point,
                    bearingBefore = 0,
                    bearingAfter = maybe step.maneuver.bearingAfter (headingFrom joinAt.point) (find (/= joinAt.point) (drop 1 kept)),
                    maneuverType = "depart",
                    modifier = Nothing,
                    exit = Nothing
                  },
              intersections = OSRM.NavigationIntersection {location = OSRM.Location joinAt.point, classes = classesAtJoin} NE.:| junctionsAfter
            }
      where
        -- a junction is on a point of the line: those up to the join's piece are behind the driver, the last of them
        -- giving the road joined on; those after it are kept, as the road can change class there
        junctionsAlong = sortOn fst [(junctionIndex (fromPolyline6 step.geometry) junction, junction) | junction <- toList step.intersections]
        junctionsBefore = [junction | (pointIndex, junction) <- junctionsAlong, pointIndex <= joinAt.pieceIndex]
        junctionsAfter = [junction | (pointIndex, junction) <- junctionsAlong, pointIndex > joinAt.pieceIndex]
        classesAtJoin = maybe (NE.head step.intersections).classes (.classes) (lastMay junctionsBefore)
    headingFrom a b = case flattenAround a [a, b] of
      [sa, sb] -> let h = compassHeading sa sb in if h < 0 then h + 360 else h
      _ -> 0
    -- the piece joined on keeps the part after the join; an annotation that doesn't fit the steps is left out
    annotationFrom :: Int -> Int -> OSRM.NavigationAnnotation -> Maybe OSRM.NavigationAnnotation
    annotationFrom pieceCount dropped annotation
      | any (maybe False ((/= pieceCount) . length)) [annotation.distance, annotation.duration, annotation.speed] = Nothing
      | maybe False ((/= pieceCount + 1) . length) annotation.nodes = Nothing
      | otherwise =
        Just
          OSRM.NavigationAnnotation
            { distance = shortenFirst <$> (drop dropped <$> annotation.distance),
              duration = shortenFirst <$> (drop dropped <$> annotation.duration),
              speed = drop dropped <$> annotation.speed,
              nodes = drop dropped <$> annotation.nodes
            }
    shortenFirst = \case
      x : rest -> x * (1 - joinAt.partAlong) : rest
      [] -> []

-- | Further than this from a ride's stop, a route does not pass it.
stopWithinMeters :: Double
stopWithinMeters = 50

-- | Passes of a route near a stop that start within this along the route of the first are weighed against it
-- ('stopOnRoute'): enough for a U-turn at the next gap of a divided road, too little to reach a later leg.
stopPassesWithinMeters :: Double
stopPassesWithinMeters = 1500

-- | A later pass of a route near a stop is taken over an earlier one only when it comes closer by more than this.
clearlyCloserMeters :: Double
clearlyCloserMeters = 5

-- | Where a route reaches @stop@, from @afterMeters@ along it on: of its passes within 'stopWithinMeters', the one that
-- comes closest, among the first and those within 'stopPassesWithinMeters' after it; an earlier pass wins unless a
-- later one is closer by more than 'clearlyCloserMeters'. A route that arrives on the far side of a divided road,
-- U-turns at the next gap and comes back to the stop reaches it on the way back, on the stop's side. Each pass is at
-- its point nearest the stop. Nothing when the route does not pass within 'stopWithinMeters' after @afterMeters@.
stopOnRoute :: Double -> Maps.LatLong -> OSRM.NavigationRoute -> Maybe JoinPoint
stopOnRoute afterMeters stop route =
  case filter ((>= afterMeters) . (.alongMeters)) (joinPoints stopWithinMeters Nothing stop route) of
    [] -> Nothing
    firstPass : laterPasses -> Just (foldl' closer firstPass (takeWhile (withinOf firstPass) laterPasses))
  where
    withinOf firstPass pass = pass.alongMeters - firstPass.alongMeters <= stopPassesWithinMeters
    closer best pass = if pass.metersOff < best.metersOff - clearlyCloserMeters then pass else best

-- | Where a route reaches the stop before @stop@, for a ride whose legs end at @legEnds@ (its stops in order, then its
-- drop): the route is cut there ('cutRouteAt') for the leg to @stop@, as the app asks for a stop only once the driver
-- has left the ones before it. Each stop is found as 'endRouteAt' finds one ('stopOnRoute'), after the stop before, so
-- a route that comes back over a road it took to an earlier stop is not taken for this leg. @Just Nothing@ for the first leg (nothing to cut); Nothing when @stop@ is none of the leg ends,
-- or the route does not pass a stop before it.
previousStopOn :: [Maps.LatLong] -> Maps.LatLong -> OSRM.NavigationRoute -> Maybe (Maybe JoinPoint)
previousStopOn legEnds stop route = go Nothing legEnds
  where
    go _ [] = Nothing
    go reachedBefore (legEnd : later)
      | metersBetween legEnd stop <= stopWithinMeters = Just reachedBefore
      | otherwise = do
        reached <- stopOnRoute (maybe 0 (.alongMeters) reachedBefore) legEnd route
        go (Just reached) later

-- | The rest of a route after @stop@, for a ride whose legs end at @legEnds@ (its stops in order, then its drop): the
-- route from where it reaches the stop on, with where it reaches each leg end after it. Each stop is found as
-- 'previousStopOn' finds one, after the stop before, so where the leg to @stop@ ends is where the rest starts. Nothing
-- when @stop@ is the last leg end or none of them, or when the route does not pass every leg end: a route made before
-- a stop was added is not the way to it.
restAfterStop :: [Maps.LatLong] -> Maps.LatLong -> OSRM.NavigationRoute -> Maybe (OSRM.NavigationRoute, [Maps.LatLong])
restAfterStop legEnds stop route = do
  reached <- reachInOrder 0 legEnds
  case dropWhile (\(legEnd, _) -> metersBetween legEnd stop > stopWithinMeters) (zip legEnds reached) of
    (_, atStop) : later@(_ : _) -> Just (cutRouteAt atStop route, map (\(_, atLegEnd) -> atLegEnd.point) later)
    _ -> Nothing
  where
    reachInOrder :: Double -> [Maps.LatLong] -> Maybe [JoinPoint]
    reachInOrder _ [] = Just []
    reachInOrder afterMeters (legEnd : later) = do
      atLegEnd <- stopOnRoute afterMeters legEnd route
      (atLegEnd :) <$> reachInOrder atLegEnd.alongMeters later

-- | The route up to where it reaches @stop@ ('stopOnRoute'), for a leg of a ride with stops: the
-- steps after that point are dropped and the step it is on ends there, followed by an arrival, with lengths, times, the
-- line and the per-piece annotation cut to match (the mirror of 'cutRouteAt'). Nothing when the route never passes that
-- close to the stop.
endRouteAt :: Maps.LatLong -> OSRM.NavigationRoute -> Maybe OSRM.NavigationRoute
endRouteAt stop route = endAt <$> stopOnRoute 0 stop route
  where
    endAt endPoint = case splitAt endPoint.legIndex route.legs of
      (earlier, leg : _) -> routeOfLegs (earlier <> [legUpTo endPoint leg])
      _ -> route
    legUpTo endPoint leg = case splitAt endPoint.stepIndex leg.steps of
      (before, step : _) ->
        let points = fromPolyline6 step.geometry
            kept = take (endPoint.pieceIndex + 1) points <> [endPoint.point]
            keptPieces = sum (map piecesIn before) + endPoint.pieceIndex + 1
         in legOfSteps
              (before <> [stepUpTo points kept endPoint.pieceIndex step, arrivalAt endPoint.point (lastHeading kept) step.name])
              (leg.annotation >>= annotationUpTo (sum (map piecesIn leg.steps)) keptPieces endPoint.partAlong)
      _ -> leg
    piecesIn step = max 0 (length (fromPolyline6 step.geometry) - 1)
    stepUpTo points kept lastPiece step =
      let share = if lineMeters points > 0 then lineMeters kept / lineMeters points else 1
       in OSRM.NavigationStep
            { geometry = toPolyline6 kept,
              distance = step.distance * share,
              duration = step.duration * share,
              name = step.name,
              maneuver = step.maneuver,
              -- the junctions past the stop are dropped with the line there; the step's first is always kept
              intersections = fromMaybe step.intersections (NE.nonEmpty (filter ((<= lastPiece) . junctionIndex points) (toList step.intersections)))
            }
    arrivalAt stopPoint before stepName =
      OSRM.NavigationStep
        { geometry = toPolyline6 [stopPoint, stopPoint],
          distance = 0,
          duration = 0,
          name = stepName,
          maneuver =
            OSRM.NavigationManeuver
              { location = OSRM.Location stopPoint,
                bearingBefore = before,
                bearingAfter = 0,
                maneuverType = "arrive",
                modifier = Nothing,
                exit = Nothing
              },
          intersections = OSRM.NavigationIntersection {location = OSRM.Location stopPoint, classes = Nothing} NE.:| []
        }
    lastHeading kept = case reverse kept of
      b : a : _ -> case flattenAround a [a, b] of
        [sa, sb] -> let h = compassHeading sa sb in if h < 0 then h + 360 else h
        _ -> 0
      _ -> 0
    -- the piece the stop is on keeps the part before the stop; an annotation that doesn't fit the steps is left out
    annotationUpTo :: Int -> Int -> Double -> OSRM.NavigationAnnotation -> Maybe OSRM.NavigationAnnotation
    annotationUpTo pieceCount keptPieces lastPart annotation
      | any (maybe False ((/= pieceCount) . length)) [annotation.distance, annotation.duration, annotation.speed] = Nothing
      | maybe False ((/= pieceCount + 1) . length) annotation.nodes = Nothing
      | otherwise =
        Just
          OSRM.NavigationAnnotation
            { distance = shortenLast lastPart . take keptPieces <$> annotation.distance,
              duration = shortenLast lastPart . take keptPieces <$> annotation.duration,
              speed = take keptPieces <$> annotation.speed,
              nodes = take (keptPieces + 1) <$> annotation.nodes
            }
    shortenLast lastPart values = case reverse values of
      x : rest -> reverse (x * lastPart : rest)
      [] -> []

-- | The road tier of every piece of a leg, in the order of its annotation, as the rider's route has it
-- (shared-kernel's @legTiers@): OSRM gives road classes per junction (a step's intersections) and speeds per piece, and a
-- junction's tier holds over the pieces from it up to the next junction. A step can pass several junctions, as OSRM
-- starts a step only where there is something to say, so a road can change class part-way along one. The last step,
-- the arrival, has no pieces of the annotation.
legTiers :: [OSRM.NavigationStep] -> [Maybe RoadTier]
legTiers steps = concatMap stepTiers (dropLast steps)
  where
    dropLast = reverse . drop 1 . reverse
    stepTiers step =
      let points = fromPolyline6 step.geometry
          pieceCount = max 0 (length points - 1)
       in spread pieceCount (sortOn fst [(junctionIndex points junction, junctionTier junction) | junction <- toList step.intersections])
    junctionTier junction = listToMaybe . mapMaybe roadTierFromClass =<< junction.classes
    spread pieceCount marks = case marks of
      [] -> replicate pieceCount Nothing
      (firstIndex, _) : _ ->
        replicate (clampTo pieceCount firstIndex) Nothing
          <> concat (zipWith (tierRun pieceCount) marks (map fst (drop 1 marks) <> [pieceCount]))
    tierRun pieceCount (fromIndex, tier) toIndex = replicate (clampTo pieceCount toIndex - clampTo pieceCount fromIndex) tier
    clampTo pieceCount pointIndex = max 0 (min pieceCount pointIndex)

-- | Which point of a step's line a junction of the step is at: OSRM puts each junction on a point of the line, so the
-- nearest one.
junctionIndex :: Line -> OSRM.NavigationIntersection -> Int
junctionIndex points junction =
  let OSRM.Location junctionPoint = junction.location
   in maybe 0 fst (headMay (sortOn snd (zip [0 ..] (map (metersBetween junctionPoint) points))))

routeOfLegs :: [OSRM.NavigationRouteLeg] -> OSRM.NavigationRoute
routeOfLegs legs =
  OSRM.NavigationRoute
    { geometry = toPolyline6 (map NE.head (NE.group (concatMap (concatMap (fromPolyline6 . (.geometry)) . (.steps)) legs))),
      distance = sum (map (.distance) legs),
      duration = sum (map (.duration) legs),
      legs
    }

legOfSteps :: [OSRM.NavigationStep] -> Maybe OSRM.NavigationAnnotation -> OSRM.NavigationRouteLeg
legOfSteps steps annotation = OSRM.NavigationRouteLeg {distance = sum (map (.distance) steps), duration = sum (map (.duration) steps), steps, annotation}

-- | Tells one quote from another, for a route made from a quote that may since have changed (a ride's quote is
-- replaced when its destination is edited): its point count, length and ends.
quoteFingerprint :: SearchRoute -> Text
quoteFingerprint quote = show (length quote.quotedPoints, round quote.quotedMeters :: Int, headMay quote.quotedPoints, lastMay quote.quotedPoints)

-- | The quote's travel time for what is left of it on @route@, a guided route (made from the quote's points), with the
-- quote's whole length, for the app to count down that time instead of OSRM's when the quote is long enough for it:
-- the quote's time shared out by length, since a route made after the trip started is cut at the driver and runs only
-- the rest of the quote. Never more than the quote's whole time. Nothing when the quote has no time cached.
quoteSecondsFor :: SearchRoute -> OSRM.NavigationRoute -> Maybe (Double, Double)
quoteSecondsFor quote route = do
  seconds <- quote.quotedSeconds
  guard (seconds > 0 && quote.quotedMeters > 0)
  pure (seconds * min 1 (route.distance / quote.quotedMeters), quote.quotedMeters)

-- Traffic

-- | The stretches of a route in slow or jammed traffic, as (metres from the route's start where each begins, where it
-- ends, 'MapsTypes.TrafficSlow' or 'MapsTypes.TrafficJam'), judged as the rider's route is ('OSRMRoutes.classifySpeed'):
-- by the speed OSRM gives each piece and the tier of its road ('legTiers'). Neighbouring pieces in the same traffic
-- make one stretch, and one shorter than the config's 'minSegmentLengthMeters' is left out. A leg without speeds has
-- none.
routeTraffic :: OSRMTrafficConfig -> OSRM.NavigationRoute -> [(Double, Double, MapsTypes.TrafficSpeed)]
routeTraffic cfg route =
  filter longEnough . mapMaybe stretchOf . groupBy (\a b -> snd a == snd b) . concat $
    zipWith legPieces (scanl (+) 0 (map (.distance) route.legs)) route.legs
  where
    legPieces legStart leg = case (leg.annotation >>= (.speed), leg.annotation >>= (.distance)) of
      (Just speeds, Just distances)
        | length speeds == length distances ->
          let tiers = legTiers leg.steps
              -- steps that don't line up with the annotation give no tiers rather than wrong ones
              pieceTiers = if length tiers == length speeds then tiers else map (const Nothing) speeds
           in zipWith3
                (\pieceStart pieceMeters (pieceSpeed, pieceTier) -> ((legStart + pieceStart, legStart + pieceStart + pieceMeters), OSRMRoutes.classifySpeed cfg pieceTier pieceSpeed))
                (scanl (+) 0 distances)
                distances
                (zip speeds pieceTiers)
      _ -> []
    stretchOf runOfPieces = case (runOfPieces, lastMay runOfPieces) of
      (((runStart, _), trafficLevel) : _, Just ((_, runEnd), _))
        | trafficLevel `elem` [MapsTypes.TrafficSlow, MapsTypes.TrafficJam] -> Just (runStart, runEnd, trafficLevel)
      _ -> Nothing
    longEnough (runStart, runEnd, _) = runEnd - runStart >= cfg.minSegmentLengthMeters
