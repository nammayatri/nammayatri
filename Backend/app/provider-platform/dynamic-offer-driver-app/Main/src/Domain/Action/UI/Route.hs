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
  )
where

import Control.Applicative ((<|>))
import qualified Data.List.NonEmpty as NE
import Domain.Action.UI.Ride.EndRide.Internal (pickNWayPoints)
import qualified Domain.Types.Merchant as Merchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as Fields
import qualified Domain.Types.RideRoute as RI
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
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Error.Throwing
import Kernel.Utils.Logging
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions)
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
-- for such a guided route. A guided route that comes out longer than the quote by more than
-- 'guideMaxExtraMeters' (see 'addsDetour') is dropped for the plain one.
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
      let guidePoints = divergenceGuidePoints searchRoute.quotedPoints (routeLine plain)
          quoteDetails = [("quoteMeters", maybe "-" (show . roundMeters) searchRoute.quotedMeters), ("guidePoints", show (length guidePoints))]
      if null guidePoints
        then do
          logDecision "PLAIN" "follows_quote" quoteDetails
          pure plain
        else do
          guided <- fetchRoute guidePoints
          let guidedDetails = quoteDetails <> [("guidedMeters", routeMeters guided)]
          if not guided.followsSearchRoute
            then do
              logDecision "PLAIN" "guide_points_refused" quoteDetails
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
    quotedMeters :: Maybe Double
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
                Right SearchRoute {quotedPoints = searchRoutePoints, quotedMeters = fromIntegral . getMeters <$> routeInfo.distance}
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

-- | No guide point this close to either end: the driver may still be on a side road at the start, and a
-- point next to the destination could snap to the other side of its road.
guideEndMarginMeters :: Double
guideEndMarginMeters = 200

maxGuidePoints :: Int
maxGuidePoints = 25

-- | Most a guided route may be longer than the quoted one: 'guideMaxExtraMeters', or 3 % of the quote on a
-- longer route, where the two maps' small differences in drawing the same roads add up. A guide point
-- snapped to a side road adds a trip into that road and back, which is longer than this.
guideMaxExtraMeters :: Double
guideMaxExtraMeters = 50

-- | Whether the @guided@ route is longer than the quoted route by more than 'guideMaxExtraMeters' (or 3 %
-- of the quote). Without the quote's length there is nothing to compare with, and the route is kept.
addsDetour :: Maybe Double -> OSRM.NavigationRouteResp -> Bool
addsDetour mbQuotedMeters guided = case (mbQuotedMeters, listToMaybe guided.routes) of
  (Just quoteLength, Just guidedRoute) -> guidedRoute.distance - quoteLength > max guideMaxExtraMeters (0.03 * quoteLength)
  _ -> False

-- | Guide points for where the quoted route (@quoted@, origin first) leaves OSRM's own route (@plainLine@):
-- for each run of quoted route points more than 'divergenceMeters' from the plain route, the one furthest
-- from it, which lies clearly on the quote's other road. None where the two agree, so a route OSRM already
-- takes the quote's way gets no guide points at all; none within 'guideEndMarginMeters' of either end; at
-- most 'maxGuidePoints'. Only the quote's own points are used, never points between them: Google draws a
-- road with few points, and the straight line between two of them can cut across other roads.
divergenceGuidePoints :: [Maps.LatLong] -> [Maps.LatLong] -> [Maps.LatLong]
divergenceGuidePoints quoted plainLine
  | length quoted < 2 || length plainLine < 2 = []
  | otherwise = take maxGuidePoints . map furthest $ runs divergent
  where
    along = scanl (+) 0 (zipWith metersBetween quoted (drop 1 quoted))
    total = fromMaybe 0 (lastMay along)
    destination = fromMaybe (Maps.LatLong 0 0) (lastMay quoted)
    divergent =
      [ (index, point, gap)
        | (index, point, metres) <- zip3 [0 :: Int ..] quoted along,
          metres >= guideEndMarginMeters,
          metres <= total - guideEndMarginMeters,
          metersBetween point destination >= guideEndMarginMeters,
          let gap = metersToLine plainLine point,
          gap > divergenceMeters
      ]
    runs = foldr addToRun []
    addToRun item@(index, _, _) ((next@((nextIndex, _, _) : _)) : rest)
      | nextIndex == index + 1 = (item : next) : rest
    addToRun item grouped = [item] : grouped
    furthest run = let (_, point, _) = maximumBy (\(_, _, gapA) (_, _, gapB) -> compare gapA gapB) run in point

-- | The plain route's line, from its polyline6 geometry.
routeLine :: OSRM.NavigationRouteResp -> [Maps.LatLong]
routeLine resp = case listToMaybe resp.routes of
  Just route -> map (\(Maps.LatLong lat lon) -> Maps.LatLong (lat / 10) (lon / 10)) (PolyLine.decode route.geometry)
  Nothing -> []

-- | Distance in metres from @point@ to the nearest part of @line@.
metersToLine :: [Maps.LatLong] -> Maps.LatLong -> Double
metersToLine line point = minimum (zipWith segmentDistance line (drop 1 line))
  where
    segmentDistance a b =
      let (ax, ay) = toMeters a
          (bx, by) = toMeters b
          (dx, dy) = (bx - ax, by - ay)
          lengthSquared = dx * dx + dy * dy
          t = if lengthSquared <= 0 then 0 else max 0 (min 1 (- (ax * dx + ay * dy) / lengthSquared))
          (cx, cy) = (ax + t * dx, ay + t * dy)
       in sqrt (cx * cx + cy * cy)
    toMeters q = ((q.lon - point.lon) * metersPerDegree * cos (point.lat * pi / 180), (q.lat - point.lat) * metersPerDegree)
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
