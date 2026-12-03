{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.UI.Route
  ( Maps.GetRoutesReq,
    Maps.GetRoutesResp,
    getRoutes,
    getPickupRoutes,
    getTripRoutes,
    NavigationRouteReq (..),
    getNavigationRoute,
    divergenceGuidePoints,
    addsDetour,
    quoteLength,
    matchWindow,
    packWindows,
    maxMatchPoints,
    NavigationTilesResp (..),
    getNavigationTiles,
    TilesRelease (..),
    TilesFetchFailure (..),
    tilesFailureForStatus,
    cdnPrefixSignature,
    tilesFileUrl,
  )
where

import Control.Applicative ((<|>))
import qualified Crypto.Hash as Hash
import qualified Crypto.MAC.HMAC as HMAC
import qualified Data.Aeson as A
import qualified Data.Bifunctor as Bifunctor
import qualified Data.ByteArray as BA
import qualified Data.ByteString.Base64.URL as B64U
import qualified Data.List.NonEmpty as NE
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Domain.Action.UI.Ride.EndRide.Internal (pickNWayPoints)
import qualified Domain.Types.Merchant as Merchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as Fields
import qualified Domain.Types.RideRoute as RI
import Environment (NavigationTilesCfg (..))
import qualified EulerHS.Language as L
import qualified Kernel.External.Maps.Google.PolyLinePoints as PolyLine
import Kernel.External.Maps.OSRM.Config (OSRMCfg (..))
import qualified Kernel.External.Maps.OSRM.RoadsClient as OSRM
import Kernel.External.Types (ServiceFlow)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Common (HighPrecMeters (..), Meters (..))
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Types.SlidingWindowLimiter (APIRateLimitOptions (..))
import Kernel.Types.Time (MonadTime (..))
import Kernel.Types.TryException (withTryCatch)
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Error.Throwing
import Kernel.Utils.Logging
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions)
import qualified Network.HTTP.Client as Http
import qualified Network.HTTP.Client.TLS as Http
import qualified Network.HTTP.Types as HttpTypes
import SharedLogic.Ride (searchRequestKey)
import qualified Storage.Queries.QueriesExtra.BookingLite as QBookingLite
import qualified Storage.Queries.Ride as QRide
import qualified Tools.Maps as Maps

getRoutes :: ServiceFlow m r => (Id DP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) -> Maybe Text -> Maps.GetRoutesReq -> m Maps.GetRoutesResp
getRoutes (_, merchantId, merchantOpCityId) enityId req = do
  Maps.getRoutes merchantId merchantOpCityId enityId req

getPickupRoutes :: ServiceFlow m r => (Id DP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) -> Maybe Text -> Maps.GetRoutesReq -> m Maps.GetRoutesResp
getPickupRoutes (_, merchantId, merchantOpCityId) enityId req = do
  Maps.getPickupRoutes merchantId merchantOpCityId enityId req

getTripRoutes :: ServiceFlow m r => (Id DP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) -> Maybe Text -> Maps.GetRoutesReq -> m Maps.GetRoutesResp
getTripRoutes (personId, merchantId, merchantOpCityId) entityId req = do
  ride' <- QRide.getInProgressByDriverId personId
  case ride' of
    Just ride -> do
      booking <- QBookingLite.findByIdLite ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
      let entityId' = Just $ fromMaybe (getId ride.id) entityId
      let key = searchRequestKey booking.transactionId
      let rideHasStops = fromMaybe False ride.hasStops
      mbRouteInfo :: Maybe RI.RouteInfo <- Redis.runInMultiCloudRedisMaybeResult $ Redis.withMasterRedis $ Redis.get key
      case mbRouteInfo of
        Just routeInfo -> do
          let src = (NE.head req.waypoints) :: Maps.LatLong
          let points = fromMaybe [] routeInfo.points
          selectedWaypoints <- if rideHasStops then pure [] else getSelectedWaypoints src points -- picks 5 points from the sreq ride route, skip if ride has stops
          let req' :: Maps.GetRoutesReq =
                Maps.GetRoutesReq
                  { waypoints = NE.fromList ([src] ++ selectedWaypoints ++ [NE.last req.waypoints]), -- this is done to ensure same route is shown to driver as was in sreq
                    mode = req.mode,
                    calcPoints = req.calcPoints
                  }
          Maps.getTripRoutes merchantId merchantOpCityId entityId' req'
        Nothing -> do
          logDebug $ "No route info found in redis"
          Maps.getTripRoutes merchantId merchantOpCityId entityId' req
    Nothing -> do
      Maps.getTripRoutes merchantId merchantOpCityId entityId req

getSelectedWaypoints :: ServiceFlow m r => Maps.LatLong -> [Maps.LatLong] -> m [Maps.LatLong]
getSelectedWaypoints src waypoints =
  case waypoints of
    (pt : pts) -> do
      let distance = distanceBetweenInMeters src pt
      if distance < (50 :: HighPrecMeters)
        then pure $ pickNWayPoints 5 pts
        else do
          logDebug $ "Distance between src and pt is greater than 50 meters, so not picking any waypoints"
          pure []
    [] -> do
      logDebug $ "No waypoints to pick"
      pure []

-- | Turn-by-turn navigation routes for the driver app's in-app navigation.
--
-- The @/route@, @/pickup/route@ and @/trip/route@ APIs above convert OSRM's answer into
-- 'Maps.GetRoutesResp', which keeps only the route points and totals: the turn type, direction,
-- road names and per-step distances that navigation needs are dropped. @/navigation/route@ calls this
-- city's OSRM server directly and returns 'OSRM.NavigationRouteResp': every step, with only the fields
-- the app's navigation engine reads, under OSRM's own names.

-- | Route from the driver's position through the remaining stops; the last waypoint is the destination.
data NavigationRouteReq = NavigationRouteReq
  { origin :: Maps.LatLong,
    -- | The driver's heading in degrees, when known. OSRM then starts the route in that direction,
    -- which avoids a route that begins with a U-turn behind the driver after a reroute.
    bearing :: Maybe Double,
    waypoints :: [Maps.LatLong],
    avoidTolls :: Maybe Bool,
    -- | For logging only: ties the call to a ride.
    rideId :: Maybe Text
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

-- | Returns this city's OSRM route for the request. On the drop leg it keeps to the route quoted at search
-- where OSRM's own route would leave it: the plain route is fetched first, and only where the quoted route
-- runs away from it are guide points added (see 'divergenceGuidePoints'). @followsSearchRoute@ is true only
-- for such a guided route. A guided route that comes out longer than the quote (see 'quoteLength') by more
-- than 'guideMaxExtraMeters' (see 'addsDetour') is dropped for the plain one.
--
-- Rate limited per driver as a safety net: the app already asks at most once per reroute, and
-- reroutes are at least 8 s apart. Calling OSRM, the toll fallback, the guide points' fallback and the
-- flags live in 'OSRM.getOsrmNavigationRoute'.
getNavigationRoute ::
  ServiceFlow m r =>
  (Id DP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) ->
  NavigationRouteReq ->
  m OSRM.NavigationRouteResp
getNavigationRoute (personId, _merchantId, merchantOpCityId) req = do
  when (null req.waypoints) $ throwError $ InvalidRequest "waypoints must not be empty"
  checkSlidingWindowLimitWithOptions (navigationRouteHitsKey personId) navigationRouteRateLimitOptions
  osrmCfg <- Maps.getNavigationRoutingConfig merchantOpCityId
  searchRouteOrReason <- searchRouteToFollow personId req
  let fetchRoute viaPointsToUse =
        OSRM.getOsrmNavigationRoute
          (req.rideId <|> Just personId.getId)
          (Just merchantOpCityId.getId)
          osrmCfg.osrmUrl
          Maps.CAR
          req.origin
          req.waypoints
          OSRM.NavigationRouteOptions {originBearing = req.bearing, avoidTolls = fromMaybe False req.avoidTolls, viaPoints = viaPointsToUse}
  plain <- fetchRoute []
  let logDecision decision why details =
        logInfo $
          "NavigationRouteDecision decision=" <> decision <> " reason=" <> why
            <> " rideId="
            <> fromMaybe "-" req.rideId
            <> " plainMeters="
            <> routeMeters plain
            <> foldMap (\(label, amount) -> " " <> label <> "=" <> amount) details
  case searchRouteOrReason of
    Left skipReason -> do
      logDecision "PLAIN" skipReason []
      pure plain
    Right searchRoute -> do
      let guidePositions = divergenceGuidePositions searchRoute.quotedPoints (routeLine plain)
          quoteDetails = [("quoteMeters", show (roundMeters searchRoute.quotedMeters)), ("guidePoints", show (length guidePositions))]
      if null guidePositions
        then do
          logDecision "PLAIN" "follows_quote" quoteDetails
          pure plain
        else do
          viaPoints <- hintedGuidePoints (req.rideId <|> Just personId.getId) merchantOpCityId.getId osrmCfg searchRoute.quotedPoints guidePositions
          guided <- fetchRoute viaPoints
          let matchDetails = quoteDetails <> [("hintedGuidePoints", show (length (filter (isJust . (.viaHint)) viaPoints)))]
              -- stretches where the guided route still leaves the quote by more than 'divergenceMeters', for
              -- monitoring only: how often one guide point per stretch is not enough
              remainingDivergences = length (divergenceGuidePositions searchRoute.quotedPoints (routeLine guided))
              guidedDetails = matchDetails <> [("guidedMeters", routeMeters guided), ("remainingDivergences", show remainingDivergences)]
          if not guided.followsSearchRoute
            then do
              logDecision "PLAIN" "guide_points_refused" matchDetails
              pure plain
            else
              if addsDetour searchRoute.quotedMeters guided
                then do
                  logDecision "PLAIN" "guided_too_long" guidedDetails
                  pure plain
                else do
                  logDecision "GUIDED" "follows_quote_through_guide_points" guidedDetails
                  pure guided

-- | The route quoted to the customer at search, as cached for the ride: its points, origin first, and its
-- length in metres.
data SearchRoute = SearchRoute
  { quotedPoints :: [Maps.LatLong],
    -- | The quote's length (see 'quoteLength'): always known, so the guided route is always checked against it.
    quotedMeters :: Double
  }

-- | The route quoted to the customer at search (cached in Redis for an hour) for the drop leg to keep to,
-- so the driver takes the same roads as the quote and the distance driven, and with it the fare, stays
-- close to it.
--
-- Left, with the reason logged for monitoring, when the route is to be made without guidance: no ride in
-- progress (the pickup leg), a ride with stops, more than one destination asked for, the quote no longer
-- cached, or the driver further than 'guideStartMaxMeters' from its start.
searchRouteToFollow :: ServiceFlow m r => Id DP.Person -> NavigationRouteReq -> m (Either Text SearchRoute)
searchRouteToFollow personId req =
  QRide.getInProgressByDriverId personId >>= \case
    Nothing -> pure $ Left "no_ride_in_progress"
    Just ride
      | fromMaybe False ride.hasStops -> pure $ Left "ride_has_stops"
      | [_] <- req.waypoints -> do
        mbBooking <- QBookingLite.findByIdLite ride.bookingId
        mbRouteInfo :: Maybe RI.RouteInfo <-
          join <$> forM mbBooking (\booking -> Redis.runInMultiCloudRedisMaybeResult $ Redis.withMasterRedis $ Redis.get (searchRequestKey booking.transactionId))
        pure $ case mbRouteInfo of
          Nothing -> Left "quote_not_cached"
          Just routeInfo -> case routeInfo.points of
            Just searchRoutePoints@(start : _)
              | distanceBetweenInMeters req.origin start < guideStartMaxMeters ->
                Right SearchRoute {quotedPoints = searchRoutePoints, quotedMeters = quoteLength routeInfo.distance searchRoutePoints}
              | otherwise -> Left "driver_away_from_quote_start"
            _ -> Left "quote_has_no_points"
      | otherwise -> pure $ Left "multiple_waypoints"

-- | How far the driver may be from the start of the quoted route for the drop leg to keep to it.
guideStartMaxMeters :: HighPrecMeters
guideStartMaxMeters = 50

-- | How far a point of the quoted route must be from OSRM's own route for the quote to count as taking
-- another road there. Above the few metres the two maps draw the same road apart.
divergenceMeters :: Double
divergenceMeters = 50

-- | No guide point this close to either end, measured along the quoted route: the driver may still be on a
-- side road at the start, and a point next to the destination could snap to the other side of its road.
-- Not measured as a straight line to the destination: a route that passes near the drop and comes back to
-- it (a U-turn further on, round the block) would lose its guide points in the middle of the trip.
guideEndMarginMeters :: Double
guideEndMarginMeters = 200

maxGuidePoints :: Int
maxGuidePoints = 25

-- | Most a guided route may be longer than the quoted one: 'guideMaxExtraMeters', or 3 % of the quote on a
-- longer route, where the two maps' small differences in drawing the same roads add up. A guide point
-- snapped to a side road adds a trip into that road and back, which is longer than this.
guideMaxExtraMeters :: Double
guideMaxExtraMeters = 50

-- | Whether the @guided@ route is longer than the quoted route (@quoteMetres@ long, see 'quoteLength') by more
-- than 'guideMaxExtraMeters' (or 3 % of the quote). The quote's length is always known, so the check always runs.
addsDetour :: Double -> OSRM.NavigationRouteResp -> Bool
addsDetour quoteMetres guided = case listToMaybe guided.routes of
  Just guidedRoute -> guidedRoute.distance - quoteMetres > max guideMaxExtraMeters (0.03 * quoteMetres)
  Nothing -> False

-- | The quote's length in metres: the length cached with it, or, when that is missing ('RI.RouteInfo''s distance
-- is optional), the length of the line through its points, which on real quotes is within about 0.1 % of it.
quoteLength :: Maybe Meters -> [Maps.LatLong] -> Double
quoteLength mbCachedMeters linePoints =
  maybe (sum (zipWith metersBetween linePoints (drop 1 linePoints))) (fromIntegral . getMeters) mbCachedMeters

-- | The guide points, each with the OSRM hint that puts it on the road the quoted route follows there.
--
-- Sent alone, a guide point is snapped to the nearest road, which near a service road, at a junction, under a
-- flyover or beside the other carriageway may not be the quote's road; the route then drives into that road
-- and back. Map matching instead places the quoted route's points around each guide point ('matchWindow')
-- together, on the road that fits them all in order, and its hint makes OSRM's route use exactly that road.
-- A guide point /match could not place, or every guide point when /match fails, goes without a hint and is
-- snapped as before: hints only ever improve on the guide points alone.
hintedGuidePoints :: ServiceFlow m r => Maybe Text -> Text -> OSRMCfg -> [Maps.LatLong] -> [(Maps.LatLong, Double)] -> m [OSRM.ViaPoint]
hintedGuidePoints entityId cityId osrmCfg quoted positions = do
  let along = scanl (+) 0 (zipWith metersBetween quoted (drop 1 quoted))
      windows = map (matchWindow quoted along) positions
  matched <- forM (packWindows windows) $ \batch -> do
    result <-
      withTryCatch "navigationRouteMatchedPoints" $
        OSRM.getOsrmMatchedPoints entityId (Just cityId) osrmCfg.osrmUrl Maps.CAR (round matchRadiusMeters) (concatMap fst batch)
    case result of
      Right points -> pure $ zipWith guideResult batch (splitPlaces (map (length . fst) batch) points)
      Left err -> do
        logWarning $ "Navigation route guide points sent without hints, /match failed: " <> show err
        pure (Nothing <$ batch)
  pure $ zipWith (\(point, _) mbMatched -> OSRM.ViaPoint point ((.hint) <$> mbMatched)) positions (concat matched)
  where
    guideResult (_, guideIndex) results = join (listToMaybe (drop guideIndex results))

-- | The quoted route's points sent to /match for one guide point (@guide@, @guideMetres@ along @quoted@): a point
-- every 'matchSpacingMeters' from 'matchWindowMeters' before it to 'matchWindowMeters' after it (fewer near
-- either end), with the guide point itself exactly as it will be sent to /route, since OSRM accepts a hint only
-- for the same coordinate. Google draws a straight road with few points, hundreds of metres apart, and the
-- points in between lie on the straight line between them; /match needs them close together to tell a road
-- from one running beside it. Returned with the guide point's position in the list.
matchWindow :: [Maps.LatLong] -> [Double] -> (Maps.LatLong, Double) -> ([Maps.LatLong], Int)
matchWindow quoted along (guide, guideMetres) = (map (pointAlong quoted along) before <> [guide] <> map (pointAlong quoted along) after, length before)
  where
    total = fromMaybe 0 (lastMay along)
    steps = [1 .. floor (matchWindowMeters / matchSpacingMeters)] :: [Int]
    before = reverse [metres | step <- steps, let metres = guideMetres - fromIntegral step * matchSpacingMeters, metres >= 0]
    after = [metres | step <- steps, let metres = guideMetres + fromIntegral step * matchSpacingMeters, metres <= total]

-- | The point @metres@ along @line@ (@along@: each of its points' distance from its start).
pointAlong :: [Maps.LatLong] -> [Double] -> Double -> Maps.LatLong
pointAlong line along metres = go (zip3 line (drop 1 line) (zip along (drop 1 along)))
  where
    go ((a, b, (fromMetres, toMetres)) : rest)
      | toMetres >= metres =
        let t = if toMetres - fromMetres <= 0 then 0 else (metres - fromMetres) / (toMetres - fromMetres)
         in Maps.LatLong (a.lat + t * (b.lat - a.lat)) (a.lon + t * (b.lon - a.lon))
      | otherwise = go rest
    go [] = fromMaybe (Maps.LatLong 0 0) (lastMay line)

-- | Windows grouped, in order, into /match calls of at most 'maxMatchPoints' points.
packWindows :: [([a], Int)] -> [[([a], Int)]]
packWindows = reverse . map reverse . foldl' add []
  where
    add (current : done) window
      | sum (map (length . fst) current) + length (fst window) <= maxMatchPoints = (window : current) : done
    add groups window = [window] : groups

-- | @xs@ cut into consecutive pieces of the given lengths.
splitPlaces :: [Int] -> [a] -> [[a]]
splitPlaces [] _ = []
splitPlaces (count : counts) xs = let (piece, rest) = splitAt count xs in piece : splitPlaces counts rest

-- | How far before and after a guide point the quoted route is sent to /match.
matchWindowMeters :: Double
matchWindowMeters = 200

-- | Distance between the points sent to /match.
matchSpacingMeters :: Double
matchSpacingMeters = 20

-- | How far from its road a point sent to /match may be: Google's and OpenStreetMap's drawings of a road are
-- usually within a few metres of each other.
matchRadiusMeters :: Double
matchRadiusMeters = 20

-- | Most points in one /match call: the OSRM servers' @--max-matching-size@.
maxMatchPoints :: Int
maxMatchPoints = 99

-- | Guide points for where the quoted route (@quoted@, origin first) leaves OSRM's own route (@plainLine@):
-- for each run of quoted route points more than 'divergenceMeters' from the plain route, the one furthest
-- from it, which lies clearly on the quote's other road. None where the two agree, so a route OSRM already
-- takes the quote's way gets no guide points at all; none within 'guideEndMarginMeters' of either end; at
-- most 'maxGuidePoints'. Only the quote's own points are used, never points between them: Google draws a
-- road with few points, and the straight line between two of them can cut across other roads.
divergenceGuidePoints :: [Maps.LatLong] -> [Maps.LatLong] -> [Maps.LatLong]
divergenceGuidePoints quoted plainLine = map fst (divergenceGuidePositions quoted plainLine)

-- | 'divergenceGuidePoints', each with how far along the quoted route it is, in metres.
--
-- Both routes are driven in order, so the quote's points are matched to the plain route in order too: a
-- pointer on the plain route marks where the last quoted point matched, and the next one is looked for
-- only from there on, no further than 'trackAheadMeters'. A quoted point counts as near the plain route
-- only if the plain route passes it around the same part of the trip, not if it passes it much later
-- (an out-and-back, a loop round a block, a junction gone through twice), which measuring the whole route
-- would take for agreement. Comparing how far along each route the points are would not do: the two
-- routes' lengths drift apart (different geometry, and every stretch where they take other roads), and
-- the pointer follows the plain route wherever it has got to instead.
divergenceGuidePositions :: [Maps.LatLong] -> [Maps.LatLong] -> [(Maps.LatLong, Double)]
divergenceGuidePositions quoted plainLine
  | length quoted < 2 || length plainLine < 2 = []
  | otherwise = stretchGuidePositions . catMaybes . snd $ mapAccumL track (plainPieces, 0) (zip3 [0 :: Int ..] quoted along)
  where
    along = scanl (+) 0 (zipWith metersBetween quoted (drop 1 quoted))
    total = fromMaybe 0 (lastMay along)
    -- the plain route's pieces, each with how far along the plain route it starts
    plainPieces = zip3 (scanl (+) 0 (zipWith metersBetween plainLine (drop 1 plainLine))) plainLine (drop 1 plainLine)
    -- @pointer@: the plain route from the piece the last matched quoted point is on; @matchedMetres@: how far
    -- along the quote that point is
    track (pointer, matchedMetres) (index, point, metres) =
      let pointerMetres = maybe 0 (\(startMetres, _, _) -> startMetres) (listToMaybe pointer)
          reachable = takeWhile (\(startMetres, _, _) -> startMetres - pointerMetres <= trackAheadMeters (metres - matchedMetres)) pointer
       in case break (\(_, a, b) -> segmentMeters point a b <= divergenceMeters) reachable of
            (passed, _ : _) -> ((drop (length passed) pointer, metres), Nothing)
            (_, []) ->
              let gap = fromMaybe (metersToLine plainLine point) (minimumMay (map (\(_, a, b) -> segmentMeters point a b) reachable))
                  divergent = if metres >= guideEndMarginMeters && metres <= total - guideEndMarginMeters then Just (index, point, metres, gap) else Nothing
               in ((pointer, matchedMetres), divergent)

-- | How far along the plain route, from where the last quoted point matched it, the next quoted point is
-- looked for, when the quote has gone @quotedMetres@ since that point. The plain route may take a longer road
-- to the same place (up to twice as long) and go a little further round a junction or a U-turn (200 m);
-- looking further than that could match a part of the plain route that only passes by much later.
trackAheadMeters :: Double -> Double
trackAheadMeters quotedMetres = 2 * quotedMetres + 200

-- | From the divergent quoted points (index, point, metres along the quote, metres from the plain route),
-- each run of consecutive ones is a stretch on another road: its furthest point from the plain route, with
-- how far along the quote it is; at most 'maxGuidePoints'.
stretchGuidePositions :: [(Int, Maps.LatLong, Double, Double)] -> [(Maps.LatLong, Double)]
stretchGuidePositions = take maxGuidePoints . map furthest . runs
  where
    runs = foldr addToRun []
    addToRun item@(index, _, _, _) ((next@((nextIndex, _, _, _) : _)) : rest)
      | nextIndex == index + 1 = (item : next) : rest
    addToRun item grouped = [item] : grouped
    furthest run =
      let (_, point, metres, _) = maximumBy (\(_, _, _, gapA) (_, _, _, gapB) -> compare gapA gapB) run
       in (point, metres)

-- | The plain route's line, from its polyline6 geometry.
routeLine :: OSRM.NavigationRouteResp -> [Maps.LatLong]
routeLine resp = case listToMaybe resp.routes of
  Just route -> map (\(Maps.LatLong lat lon) -> Maps.LatLong (lat / 10) (lon / 10)) (PolyLine.decode route.geometry)
  Nothing -> []

-- | Distance in metres from @point@ to the nearest part of @line@ (every piece of it is measured).
metersToLine :: [Maps.LatLong] -> Maps.LatLong -> Double
metersToLine line point = minimum (zipWith (segmentMeters point) line (drop 1 line))

-- | Distance in metres from @point@ to the piece of route from @a@ to @b@, on a flat projection around @point@.
segmentMeters :: Maps.LatLong -> Maps.LatLong -> Maps.LatLong -> Double
segmentMeters point a b =
  let (ax, ay) = toMeters a
      (bx, by) = toMeters b
      (dx, dy) = (bx - ax, by - ay)
      lengthSquared = dx * dx + dy * dy
      t = if lengthSquared <= 0 then 0 else max 0 (min 1 (- (ax * dx + ay * dy) / lengthSquared))
      (cx, cy) = (ax + t * dx, ay + t * dy)
   in sqrt (cx * cx + cy * cy)
  where
    toMeters q = ((q.lon - point.lon) * metersPerDegree * cos (point.lat * pi / 180), (q.lat - point.lat) * metersPerDegree)

metersPerDegree :: Double
metersPerDegree = 111195

metersBetween :: Maps.LatLong -> Maps.LatLong -> Double
metersBetween a b = realToFrac (getHighPrecMeters (distanceBetweenInMeters a b))

-- | A route's length in whole metres, for the log.
routeMeters :: OSRM.NavigationRouteResp -> Text
routeMeters resp = maybe "-" (show . roundMeters . (.distance)) (listToMaybe resp.routes)

roundMeters :: Double -> Int
roundMeters = round

-- | Route requests allowed per driver: 10 a minute, above the most a driver can need (the app reroutes
-- at most once every 8 s).
navigationRouteRateLimitOptions :: APIRateLimitOptions
navigationRouteRateLimitOptions = APIRateLimitOptions {limit = 10, limitResetTimeInSec = 60}

navigationRouteHitsKey :: Id DP.Person -> Text
navigationRouteHitsKey personId = "NavigationRouteHits:" <> personId.getId <> ":hitsCount"

-- | Map tiles for the driver app's in-app navigation: Disha builds them weekly as one PMTiles file per
-- version, under a folder Cloud CDN serves only to signed requests.
--
-- The app keeps the plain file URL in its map style (so its tile cache is keyed without any signature) and
-- adds 'signature' to each tile request on the way out. One signature covers the whole folder, so every
-- version Disha keeps stays readable while the app moves to a newer one. The app renews it at map open once
-- it is two days old, and on a 403. The signature, and any URL carrying it, is never logged.
data NavigationTilesResp = NavigationTilesResp
  { -- | The latest tiles file, unsigned.
    tilesUrl :: Text,
    -- | Cloud CDN signed-URL query (@URLPrefix@, @Expires@, @KeyName@, @Signature@) for every file under
    -- 'tilesBaseUrl'.
    signature :: Text,
    -- | Seconds until the CDN stops accepting 'signature'.
    expiresInSeconds :: Int
  }
  deriving (Generic, FromJSON, ToJSON, ToSchema)

-- | The tiles build @latest.json@ points at: its file name (without @.pmtiles@) and version folder.
data TilesRelease = TilesRelease
  { name :: Text,
    version :: Text
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

getNavigationTiles ::
  (ServiceFlow m r, HasField "navigationTilesCfg" r (Maybe NavigationTilesCfg)) =>
  Id DP.Person ->
  m NavigationTilesResp
getNavigationTiles personId = do
  checkSlidingWindowLimitWithOptions (navigationTilesHitsKey personId) navigationTilesRateLimitOptions
  cfg <- asks (.navigationTilesCfg) >>= fromMaybeM (InternalError "Navigation tiles are not configured")
  now <- getCurrentTime
  release <- latestTilesRelease cfg now
  let validFor = tilesSignatureHours * 3600
  signature <- either (throwError . InternalError) pure $ cdnPrefixSignature tilesBaseUrl cfg.keyName cfg.key (posixSeconds now + fromIntegral validFor)
  logInfo $ "NavigationTiles version=" <> release.version
  pure NavigationTilesResp {tilesUrl = tilesFileUrl tilesBaseUrl release, signature, expiresInSeconds = validFor}

-- | The tiles build in use: from Redis for up to an hour, else read from @latest.json@. If that read fails for a
-- passing reason, the last version read before is used, and kept for a few minutes so drivers are not each made
-- to wait on it. If the CDN refuses the key, the request fails instead: every signature made with that key would be
-- refused too, so returning one would only hide the problem. Nothing is cached then, so it works again once the
-- key is fixed.
latestTilesRelease :: (ServiceFlow m r) => NavigationTilesCfg -> UTCTime -> m TilesRelease
latestTilesRelease cfg now =
  Redis.safeGet latestTilesKey >>= \case
    Just release -> pure release
    Nothing ->
      fetchLatestTilesRelease cfg now >>= \case
        Right release -> do
          Redis.setExp latestTilesKey release latestTilesCacheSeconds
          Redis.set lastKnownTilesKey release
          pure release
        Left (TilesKeyRefused err) -> do
          logError $ "NavigationTiles key refused by the CDN (" <> err <> "): check keyName and key against the CDN's signed-URL keys"
          throwError (InternalError "Navigation tiles key refused")
        Left (TilesUnavailable err) -> do
          mbLastKnown <- Redis.safeGet lastKnownTilesKey
          logError $ "NavigationTiles latest.json not read (" <> err <> "), " <> maybe "no version known" (("using last known version=" <>) . (.version)) mbLastKnown
          release <- fromMaybeM (InternalError "Navigation tiles version unavailable") mbLastKnown
          Redis.setExp latestTilesKey release latestTilesRetrySeconds
          pure release

-- | Why @latest.json@ could not be read. The text names only the failure, never the request, which carries the
-- signature.
data TilesFetchFailure
  = -- | The CDN refused our key (401 or 403), or the key cannot sign at all: a configuration problem.
    TilesKeyRefused Text
  | -- | A timeout, a connection error, a 5xx, a missing or unreadable @latest.json@: the last known version still works.
    TilesUnavailable Text
  deriving (Show, Eq)

-- | A non-200 answer to the @latest.json@ request: 401 and 403 are the CDN refusing the key, anything else is passing.
tilesFailureForStatus :: Int -> TilesFetchFailure
tilesFailureForStatus status
  | status == 401 || status == 403 = TilesKeyRefused ("HTTP " <> show status)
  | otherwise = TilesUnavailable ("HTTP " <> show status)

-- | Reads @latest.json@ through the CDN, with a short signature of its own.
fetchLatestTilesRelease :: (ServiceFlow m r) => NavigationTilesCfg -> UTCTime -> m (Either TilesFetchFailure TilesRelease)
fetchLatestTilesRelease cfg now =
  case cdnPrefixSignature tilesBaseUrl cfg.keyName cfg.key (posixSeconds now + latestTilesSignatureSeconds) of
    Left err -> pure (Left (TilesKeyRefused err))
    Right pointerSignature -> L.runIO . handle (pure . Left . TilesUnavailable . describe) $ do
      manager <- Http.getGlobalManager
      request <- Http.parseRequest (T.unpack (tilesBaseUrl <> "latest.json?" <> pointerSignature))
      response <- Http.httpLbs request {Http.responseTimeout = Http.responseTimeoutMicro (latestTilesTimeoutSeconds * 1000000)} manager
      let status = HttpTypes.statusCode (Http.responseStatus response)
      pure $
        if status /= 200
          then Left (tilesFailureForStatus status)
          else Bifunctor.first (const (TilesUnavailable "latest.json not understood")) (A.eitherDecode (Http.responseBody response))
  where
    describe :: SomeException -> Text
    describe e = case fromException e of
      Just (Http.HttpExceptionRequest _ content) -> T.takeWhile (/= ' ') (show content)
      Just (Http.InvalidUrlException _ _) -> "invalid URL"
      Nothing -> "request failed"

-- | Cloud CDN's signed-URL query for every URL starting with @prefix@, valid until @expires@ (Unix seconds):
-- @URLPrefix=<base64url prefix>&Expires=<expires>&KeyName=<keyName>&Signature=<base64url HMAC-SHA1>@, the
-- HMAC keyed with the base64url-decoded @keyBase64@ over everything before @&Signature@. As Google's reference
-- code does, both base64url values keep their padding.
cdnPrefixSignature :: Text -> Text -> Text -> Integer -> Either Text Text
cdnPrefixSignature prefix keyName keyBase64 expires = do
  key <- Bifunctor.first (const "Navigation tiles signing key is not valid base64url") (B64U.decode (TE.encodeUtf8 keyBase64))
  let policy = "URLPrefix=" <> TE.decodeUtf8 (B64U.encode (TE.encodeUtf8 prefix)) <> "&Expires=" <> show expires <> "&KeyName=" <> keyName
      digest = HMAC.hmac key (TE.encodeUtf8 policy) :: HMAC.HMAC Hash.SHA1
  pure $ policy <> "&Signature=" <> TE.decodeUtf8 (B64U.encode (BA.convert digest))

-- | The unsigned URL of a tiles build's file, as Disha lays it out: @<base><version>/<name>.pmtiles@.
tilesFileUrl :: Text -> TilesRelease -> Text
tilesFileUrl base release = base <> release.version <> "/" <> release.name <> ".pmtiles"

posixSeconds :: UTCTime -> Integer
posixSeconds = floor . utcTimeToPOSIXSeconds

-- | The tiles folder behind Cloud CDN, ending in @/@ (a CDN URL prefix is a plain string match: without the
-- slash it would also allow sibling folders). Disha's @latest.json@ and every version folder are under it.
tilesBaseUrl :: Text
tilesBaseUrl = "https://tiles.moving.tech/basemap/southern-india/"

-- | How long a signature works. The app renews it at map open once it is 48 hours old, so it must last well
-- past that.
tilesSignatureHours :: Int
tilesSignatureHours = 72

latestTilesKey :: Text
latestTilesKey = "NavigationTiles:latestRelease"

lastKnownTilesKey :: Text
lastKnownTilesKey = "NavigationTiles:lastKnownRelease"

-- | How long a version read from @latest.json@ is used before reading it again: Disha builds weekly.
latestTilesCacheSeconds :: Int
latestTilesCacheSeconds = 3600

-- | After a failed read, how long the last known version is used before trying again.
latestTilesRetrySeconds :: Int
latestTilesRetrySeconds = 300

latestTilesSignatureSeconds :: Integer
latestTilesSignatureSeconds = 300

latestTilesTimeoutSeconds :: Int
latestTilesTimeoutSeconds = 5

-- | Tiles requests allowed per driver: 10 an hour, far above the app's one every two days.
navigationTilesRateLimitOptions :: APIRateLimitOptions
navigationTilesRateLimitOptions = APIRateLimitOptions {limit = 10, limitResetTimeInSec = 3600}

navigationTilesHitsKey :: Id DP.Person -> Text
navigationTilesHitsKey personId = "NavigationTilesHits:" <> personId.getId <> ":hitsCount"
