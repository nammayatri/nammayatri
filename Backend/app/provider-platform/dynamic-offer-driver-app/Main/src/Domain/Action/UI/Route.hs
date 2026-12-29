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
    NavigationRouteRes (..),
    TrafficStretch (..),
    LaterRoute (..),
    getNavigationRoute,
    prepareGuidedRoute,
    NavigationTilesResp (..),
    getNavigationTiles,
    NavigationIssueReq (..),
    reportNavigationIssue,
    navigationIssueErrors,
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
import Data.List (sortOn)
import qualified Data.List.NonEmpty as NE
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (diffUTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Domain.Action.UI.Ride.EndRide.Internal (pickNWayPoints)
import qualified Domain.Types.Location as DLoc
import qualified Domain.Types.Merchant as Merchant
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.NavigationSdkIssue as DNSI
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideRoute as RI
import Environment (NavigationTilesCfg (..))
import qualified EulerHS.Language as L
import qualified Kernel.External.Maps.Interface.OSRM as OSRMRoutes
import qualified Kernel.External.Maps.Interface.Types as MapsTypes
import Kernel.External.Maps.OSRM.Config (OSRMCfg (..), OSRMTrafficConfig)
import qualified Kernel.External.Maps.OSRM.RoadsClient as OSRM
import Kernel.External.Types (ServiceFlow)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.APISuccess (APISuccess (..))
import Kernel.Types.Common (HighPrecMeters (..), Meters (..), Seconds (..))
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Types.SlidingWindowLimiter (APIRateLimitOptions (..))
import Kernel.Types.Time (MonadTime (..))
import Kernel.Types.TryException (withTryCatch)
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common (generateGUID)
import Kernel.Utils.Error.Throwing
import Kernel.Utils.Logging
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions)
import qualified Network.HTTP.Client as Http
import qualified Network.HTTP.Client.TLS as Http
import qualified Network.HTTP.Types as HttpTypes
import SharedLogic.ClientFeatures (ClientFeature (IN_APP_NAVIGATION), supportsClientFeature)
import SharedLogic.Navigation.MatchCover (MatchedRoute (..), matchCover, matchedRouteResp)
import SharedLogic.Navigation.RouteChecks (JoinPoint (..), SearchRoute (..), cutRouteAt, endRouteAt, joinPoints, lineMeters, metersBetween, metersFromLine, previousStopOn, quoteFingerprint, quoteLength, quoteSecondsFor, restAfterStop, routeLine, routeTraffic)
import SharedLogic.Ride (searchRequestKey)
import qualified Storage.Queries.NavigationSdkIssue as QNSI
import qualified Storage.Queries.Person as QPerson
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

-- | What @/navigation/route@ returns: OSRM's route, with the same fields as 'OSRM.NavigationRouteResp', and on the
-- drop leg, when the driver is a little off the route at the ride's start, the road from the driver onto it; and the
-- traffic on the route, when the city's routing config has a 'trafficConfig'.
data NavigationRouteRes = NavigationRouteRes
  { code :: Text,
    routes :: [OSRM.NavigationRoute],
    tollsAvoided :: Bool,
    followsSearchRoute :: Bool,
    -- | The road from the driver to the route's start, driver first, for the app to draw as dots until they are on
    -- the route. It has no turns of its own. Absent when the driver is on the route already, and on every leg but
    -- the drop leg.
    leadIn :: Maybe [Maps.LatLong],
    -- | The stretches of the route in slow or jammed traffic, in metres from its start. Absent when the city has no
    -- 'trafficConfig'; empty when the route has no such stretch.
    traffic :: Maybe [TrafficStretch],
    -- | When OSRM gave the speeds the traffic is from: a route made at pickup is as old as that.
    trafficAsOf :: Maybe UTCTime,
    -- | On a guided route (made from the quote's own points), the quote's travel time for this route
    -- ('quoteSecondsFor'), which the app counts down as the time left instead of OSRM's on a long enough quote.
    -- Absent on every plain route, OSRM's own even when it covers the quote as well: it may still be another road.
    googleSeconds :: Maybe Double,
    -- | The quote's whole length, sent with 'googleSeconds', for the app to tell a long ride from a short one.
    quoteMeters :: Maybe Double,
    -- | On a ride with stops, the rest of its guided route after the stop asked for, for the app to draw as the way on
    -- (see 'laterRouteOf'). Absent on the way to the drop, on a ride without stops, and without a guided route.
    laterRoute :: Maybe LaterRoute
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

-- | The way on from a stop, only to be drawn: the app asks for each leg, with its turns, when the driver starts it.
data LaterRoute = LaterRoute
  { -- | The line from the stop to the drop, as polyline6 like a route's.
    geometry :: Text,
    -- | Where the line reaches each stop after that one, in order, then the drop.
    places :: [Maps.LatLong]
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

-- | A stretch of the route in slow or jammed traffic, in metres from the route's start.
data TrafficStretch = TrafficStretch
  { fromMeters :: Double,
    toMeters :: Double,
    -- | @TrafficSlow@ or @TrafficJam@, the values the rider's route is coloured by.
    level :: MapsTypes.TrafficSpeed
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

-- | The response for a route, with its road onto it and, given the city's traffic config and when the route's speeds
-- are from, its traffic.
withLeadIn :: Maybe (OSRMTrafficConfig, UTCTime) -> Maybe [Maps.LatLong] -> OSRM.NavigationRouteResp -> NavigationRouteRes
withLeadIn mbTraffic mbLeadIn resp =
  NavigationRouteRes
    { code = resp.code,
      routes = resp.routes,
      tollsAvoided = resp.tollsAvoided,
      followsSearchRoute = resp.followsSearchRoute,
      leadIn = mbLeadIn,
      traffic = do
        (trafficCfg, _) <- mbTraffic
        route <- listToMaybe resp.routes
        pure [TrafficStretch {fromMeters = stretchStart, toMeters = stretchEnd, level = trafficLevel} | (stretchStart, stretchEnd, trafficLevel) <- routeTraffic trafficCfg route],
      trafficAsOf = snd <$> mbTraffic,
      googleSeconds = Nothing,
      quoteMeters = Nothing,
      laterRoute = Nothing
    }

-- | The response with the quote's travel time for its route and the quote's length ('quoteSecondsFor'), or without.
withQuoteSeconds :: Maybe (Double, Double) -> NavigationRouteRes -> NavigationRouteRes
withQuoteSeconds quoteTime res = res {googleSeconds = fst <$> quoteTime, quoteMeters = snd <$> quoteTime}

-- | The rest of a ride's guided route after the stop asked for ('restAfterStop'), with its length for the log.
laterRouteOf :: Maybe [Maps.LatLong] -> NavigationRouteReq -> OSRM.NavigationRouteResp -> (Maybe LaterRoute, [(Text, Text)])
laterRouteOf mbLegEnds req guided = fromMaybe (Nothing, []) $ do
  legEnds <- mbLegEnds
  route <- listToMaybe guided.routes
  stop <- case req.waypoints of
    [onlyStop] -> Just onlyStop
    _ -> Nothing
  (rest, placesOnRest) <- restAfterStop legEnds stop route
  pure (Just LaterRoute {geometry = rest.geometry, places = placesOnRest}, [("laterMeters", show (roundMeters rest.distance))])

-- | The response with the way on after the stop asked for ('laterRouteOf'), or without.
withLaterRoute :: Maybe LaterRoute -> NavigationRouteRes -> NavigationRouteRes
withLaterRoute mbLater res = res {laterRoute = mbLater}

-- | The quote's travel time for a route, as logged: nothing when the route has none.
quoteSecondsDetails :: Maybe (Double, Double) -> [(Text, Text)]
quoteSecondsDetails = maybe [] (\(seconds, _) -> [("googleSeconds", show (round seconds :: Int))])

-- | Returns this city's OSRM route for the request. On the drop leg it keeps to the route quoted at search: the
-- quote is matched to OSRM's roads (see 'matchCover'), and OSRM's own route is used only when that finds nothing
-- better. @followsSearchRoute@ is true only for a matched route. The match is usually made already, while the
-- driver waited at pickup (see 'prepareGuidedRoute'); a driver a little off it gets a 'leadIn' onto it.
--
-- Rate limited per driver as a safety net: the app already asks at most once per reroute, and
-- reroutes are at least 8 s apart. Calling OSRM, the toll fallback and the flags live in
-- 'OSRM.getOsrmNavigationRoute'.
getNavigationRoute ::
  ServiceFlow m r =>
  (Id DP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) ->
  NavigationRouteReq ->
  m NavigationRouteRes
getNavigationRoute (personId, _merchantId, merchantOpCityId) req = do
  startedAt <- getCurrentTime
  when (null req.waypoints) $ throwError $ InvalidRequest "waypoints must not be empty"
  checkSlidingWindowLimitWithOptions (navigationRouteHitsKey personId) navigationRouteRateLimitOptions
  osrmCfg <- Maps.getNavigationRoutingConfig merchantOpCityId
  dropLegOrReason <- dropLegToFollow personId req
  let entityId = req.rideId <|> Just personId.getId
      cityId = merchantOpCityId.getId
  plain <-
    OSRM.getOsrmNavigationRoute
      entityId
      (Just cityId)
      osrmCfg.osrmUrl
      Maps.CAR
      req.origin
      req.waypoints
      OSRM.NavigationRouteOptions {originBearing = req.bearing, avoidTolls = fromMaybe False req.avoidTolls, viaPoints = []}
  let logDecision decision why details = do
        now <- getCurrentTime
        logInfo $
          "NavigationRouteDecision decision=" <> decision <> " reason=" <> why
            <> " rideId="
            <> fromMaybe "-" req.rideId
            <> " plainMeters="
            <> routeMeters plain
            <> " tookMs="
            <> show (millisBetween startedAt now)
            <> foldMap (\(label, amount) -> " " <> label <> "=" <> amount) details
      trafficAt speedsAt = (,speedsAt) <$> osrmCfg.trafficConfig
      usePlain why details = logDecision "PLAIN" why details >> pure (withLeadIn (trafficAt startedAt) Nothing plain)
  case dropLegOrReason of
    Left skipReason -> usePlain skipReason []
    Right (rideId, mbLegEnds, searchRoute) -> do
      (cacheState, mbMadeAt, guidedOrReason) <- guidedRouteFor entityId cityId osrmCfg rideId searchRoute plain
      let quoteDetails = [("quoteMeters", show (roundMeters searchRoute.quotedMeters)), ("cached", cacheState)]
      case guidedOrReason of
        Left reason -> usePlain reason quoteDetails
        Right (guided, guidedDetails) -> do
          -- The way on after the stop is the guided route's also when this leg itself is OSRM's own.
          let (mbLater, laterDetails) = laterRouteOf mbLegEnds req guided
              foundDetails = quoteDetails <> guidedDetails <> laterDetails
              usePlainLeg why details = withLaterRoute mbLater <$> usePlain why (foundDetails <> details)
          case legToRequestedStop mbLegEnds req guided of
            Left reason -> usePlainLeg reason []
            Right (legRoute, legDetails) ->
              joinGuided entityId cityId osrmCfg req plain legRoute >>= \case
                Left (reason, joinLogged) -> usePlainLeg reason (legDetails <> joinLogged)
                Right joined -> case endAtRequestedStop (isJust mbLegEnds) req joined.routeResp of
                  Left reason -> usePlainLeg reason legDetails
                  Right (routeResp, stopDetails) -> do
                    let quoteSeconds = quoteSecondsFor searchRoute =<< listToMaybe routeResp.routes
                    logDecision "GUIDED" "matches_quote" $
                      foundDetails <> legDetails <> [("joinedAt", show (roundMeters joined.joinedAtMeters)), ("leadInMeters", show (roundMeters joined.leadInMeters))] <> joined.joinLog <> stopDetails <> quoteSecondsDetails quoteSeconds
                    pure $ withLaterRoute mbLater (withQuoteSeconds quoteSeconds (withLeadIn (trafficAt (fromMaybe startedAt mbMadeAt)) joined.dots routeResp))

-- | For a ride with stops, its guided route from the stop before the one asked for ('previousStopOn'), as Google Maps
-- would start the leg there: the driver is joined only on that leg, never on a leg already done that the route comes
-- back over, and a driver pulled off the road at the stop gets the road onto it as at the ride's start. @legFrom@ in the
-- log is where the cut is on the whole route; @joinedAt@ is from there. A ride without stops keeps its route as it is.
-- Left, for OSRM's own route instead, when the stop asked for is none of the ride's or the route does not pass a stop
-- before it.
legToRequestedStop :: Maybe [Maps.LatLong] -> NavigationRouteReq -> OSRM.NavigationRouteResp -> Either Text (OSRM.NavigationRouteResp, [(Text, Text)])
legToRequestedStop Nothing _ guided = Right (guided, [])
legToRequestedStop (Just legEnds) req guided = case (guided.routes, req.waypoints) of
  (route : others, [stop]) -> case previousStopOn legEnds stop route of
    Nothing -> Left "stop_leg_not_on_route"
    Just Nothing -> Right (guided, [("legFrom", "0")])
    Just (Just stopBefore) ->
      Right
        ( OSRM.NavigationRouteResp {code = guided.code, routes = cutRouteAt stopBefore route : others, tollsAvoided = guided.tollsAvoided, followsSearchRoute = guided.followsSearchRoute},
          [("legFrom", show (roundMeters stopBefore.alongMeters))]
        )
  _ -> Left "stop_leg_not_on_route"

-- | A ride with stops is navigated one leg at a time, to the stop asked for: its guided route, made from the quote
-- through every stop, is ended where it first reaches that stop ('endRouteAt'). Left, for OSRM's own route instead,
-- when it never passes within 'stopWithinMeters' of it. A ride without stops keeps its route as it is.
endAtRequestedStop :: Bool -> NavigationRouteReq -> OSRM.NavigationRouteResp -> Either Text (OSRM.NavigationRouteResp, [(Text, Text)])
endAtRequestedStop hasStops req resp
  | not hasStops = Right (resp, [])
  | otherwise = case (resp.routes, req.waypoints) of
    (route : others, [stop])
      | Just ended <- endRouteAt stop route ->
        Right (OSRM.NavigationRouteResp {code = resp.code, routes = ended : others, tollsAvoided = resp.tollsAvoided, followsSearchRoute = resp.followsSearchRoute}, [("endsAtStop", "yes")])
    _ -> Left "stop_not_on_route"

-- | The drop leg's ride and quote, for the route to keep to the route quoted to the customer at search (cached in
-- Redis for an hour), so the driver takes the same roads as the quote and the distance driven, and with it the
-- fare, stays close to it.
--
-- Left, with the reason logged for monitoring, when the route is to be made without guidance: no ride in
-- progress (the pickup leg), more than one destination asked for, the quote no longer cached, or the driver further
-- than 'leadInMaxMeters' in a straight line from the quote. A ride with stops is guided too, on the quote through its
-- stops; its leg ends (the stops in order, then the drop) come back with it, for the route to keep to the leg to the
-- stop asked for ('legToRequestedStop') and end there ('endAtRequestedStop'). Nothing for a ride without stops.
--
-- Tolls to be avoided (the app asks it for autos and bikes) do not stop the guidance: search offers an auto or a bike
-- only on a quote with no toll it may not use, so the quote is a road the vehicle may take.
dropLegToFollow :: ServiceFlow m r => Id DP.Person -> NavigationRouteReq -> m (Either Text (Id DRide.Ride, Maybe [Maps.LatLong], SearchRoute))
dropLegToFollow personId req =
  QRide.getInProgressByDriverId personId >>= \case
    Nothing -> pure $ Left "no_ride_in_progress"
    Just ride
      | [_] <- req.waypoints ->
        cachedQuote ride <&> \case
          Left reason -> Left reason
          Right searchRoute
            | maybe False (<= leadInMaxMeters) (metersFromLine req.origin searchRoute.quotedPoints) -> Right (ride.id, legEndsOf ride, searchRoute)
            | otherwise -> Left "driver_away_from_quote"
      | otherwise -> pure $ Left "multiple_waypoints"

-- | Where a ride with stops ends each leg: its stops, in order, then its drop. Nothing for a ride without stops.
legEndsOf :: DRide.Ride -> Maybe [Maps.LatLong]
legEndsOf ride
  | fromMaybe False ride.hasStops = Just (map latLongOf (ride.stops <> maybeToList ride.toLocation))
  | otherwise = Nothing
  where
    latLongOf :: DLoc.Location -> Maps.LatLong
    latLongOf legEndAt = Maps.LatLong legEndAt.lat legEndAt.lon

-- | The ride's quote, as cached at search.
cachedQuote :: ServiceFlow m r => DRide.Ride -> m (Either Text SearchRoute)
cachedQuote ride = do
  mbBooking <- QBookingLite.findByIdLite ride.bookingId
  mbRouteInfo :: Maybe RI.RouteInfo <-
    join <$> forM mbBooking (\booking -> Redis.runInMultiCloudRedisMaybeResult $ Redis.withMasterRedis $ Redis.get (searchRequestKey booking.transactionId))
  pure $ case mbRouteInfo of
    Nothing -> Left "quote_not_cached"
    Just routeInfo -> case routeInfo.points of
      Just searchRoutePoints@(_ : _) -> Right SearchRoute {quotedPoints = searchRoutePoints, quotedMeters = quoteLength routeInfo.distance searchRoutePoints, quotedSeconds = (\(Seconds seconds) -> fromIntegral seconds) <$> routeInfo.duration}
      _ -> Left "quote_has_no_points"

-- | The quote's route along OSRM's roads, or why there is none: the one made at pickup when it was made from this
-- quote (@cached=hit@, with when it was made), else made now (@miss@, or @stale@ when the quote has changed since,
-- e.g. a new destination).
guidedRouteFor ::
  ServiceFlow m r =>
  Maybe Text ->
  Text ->
  OSRMCfg ->
  Id DRide.Ride ->
  SearchRoute ->
  OSRM.NavigationRouteResp ->
  m (Text, Maybe UTCTime, Either Text (OSRM.NavigationRouteResp, [(Text, Text)]))
guidedRouteFor entityId cityId osrmCfg rideId searchRoute plain = do
  mbPrepared :: Maybe PreparedGuidedRoute <- Redis.runInMultiCloudRedisMaybeResult $ Redis.withMasterRedis $ Redis.get (preparedGuidedRouteKey rideId)
  case mbPrepared of
    Just prepared | prepared.madeFromQuote == quoteFingerprint searchRoute -> pure ("hit", prepared.madeAt, prepared.outcome)
    _ -> (maybe "miss" (const "stale") mbPrepared,Nothing,) <$> matchGuided entityId cityId osrmCfg searchRoute plain

-- | 'matchCover', with what the log shows of the route it finds.
matchGuided :: ServiceFlow m r => Maybe Text -> Text -> OSRMCfg -> SearchRoute -> OSRM.NavigationRouteResp -> m (Either Text (OSRM.NavigationRouteResp, [(Text, Text)]))
matchGuided entityId cityId osrmCfg searchRoute plain =
  matchCover entityId cityId osrmCfg searchRoute plain <&> fmap \matched ->
    (matchedRouteResp matched, [("matchedMeters", show (roundMeters matched.route.distance)), ("covered", show matched.covered), ("madeBy", matched.madeBy)])

-- | The guided route as sent: from where the driver joins it, and the road onto it drawn as dots.
data JoinedRoute = JoinedRoute
  { routeResp :: OSRM.NavigationRouteResp,
    joinedAtMeters :: Double,
    leadInMeters :: Double,
    dots :: Maybe [Maps.LatLong],
    -- | For the log: how far OSRM's own route starts from where the driver is joined ('sameRoadMeters').
    joinLog :: [(Text, Text)]
  }

-- | The guided route from where the driver joins it, the part behind them cut off. On it anywhere
-- ('leadInSkipMeters', heading along it, as after navigation is reopened): joined where they are. Off it, only at the
-- route's start (a join within 'dotsWithinMeters' of it: the ride's start, or the stop a leg starts at, see
-- 'legToRequestedStop'): the shortest road onto it, if within
-- 'leadInMaxMeters', drawn as dots. Left, for OSRM's own route instead, otherwise: a reroute is OSRM's.
--
-- Within 'leadInSkipMeters' of the guided route is not always on it: a service road or the other carriageway of a
-- split road runs 10-15 m beside it, going the same way. OSRM's own route ('plain', asked for with the driver's heading)
-- starts on the road the driver is on, so when it starts further than 'sameRoadMeters' from the guided route there,
-- and nearer the driver than the guided route is, the driver is on another road: they get OSRM's route from it
-- (@on_other_road@), not the guided road beside them, or at the route's start the road onto it as above. Without a
-- heading OSRM may start on any road near, so it is not judged then.
joinGuided :: ServiceFlow m r => Maybe Text -> Text -> OSRMCfg -> NavigationRouteReq -> OSRM.NavigationRouteResp -> OSRM.NavigationRouteResp -> m (Either (Text, [(Text, Text)]) JoinedRoute)
joinGuided entityId cityId osrmCfg req plain guided = case guided.routes of
  [] -> pure $ Left ("guided_route_has_no_line", [])
  route : _ -> do
    let joins = joinPoints leadInMaxMeters req.bearing req.origin route
        plainStart = listToMaybe plain.routes >>= listToMaybe . routeLine
        -- How far OSRM's own route starts from a join, and from the driver, when the driver's heading is known.
        snapApart joinPoint = case (req.bearing, plainStart) of
          (Just _, Just plainBegins) -> Just (metersBetween plainBegins joinPoint.point, metersBetween req.origin plainBegins)
          _ -> Nothing
        -- On another road: OSRM starts away from the guided road, and nearer the driver than it is. Nearer the guided
        -- road it is not the driver's road but one OSRM's own profile does not take, the driver being on the guided one.
        onSameRoad joinPoint = case snapApart joinPoint of
          Just (metersApart, plainOff) -> metersApart <= sameRoadMeters || plainOff >= joinPoint.metersOff
          Nothing -> True
        snapDetails joinPoint =
          maybe [] (\(metersApart, plainOff) -> [("snapApart", show (roundMeters metersApart)), ("plainOff", show (roundMeters plainOff))]) (snapApart joinPoint)
        joinedAt joinPoint roadMetersOnto mbDots joinNotes =
          JoinedRoute
            { routeResp = OSRM.NavigationRouteResp {code = guided.code, routes = [cutRouteAt joinPoint route], tollsAvoided = guided.tollsAvoided, followsSearchRoute = guided.followsSearchRoute},
              joinedAtMeters = joinPoint.alongMeters,
              leadInMeters = roadMetersOnto,
              dots = mbDots,
              joinLog = joinNotes
            }
        nearStart = filter (\joinPoint -> joinPoint.alongMeters <= dotsWithinMeters) joins
        onGuided = filter (\joinPoint -> joinPoint.metersOff <= leadInSkipMeters && not joinPoint.againstHeading) joins
        otherRoadDetails = maybe [] snapDetails (listToMaybe onGuided)
    case filter onSameRoad onGuided of
      onRoute : _ -> pure $ Right (joinedAt onRoute 0 Nothing (snapDetails onRoute))
      []
        | null nearStart -> pure $ Left (if null onGuided then "off_guided_route" else "on_other_road", otherRoadDetails)
        | otherwise -> do
          roads <- forM (take maxJoinsTried (sortOn (.metersOff) nearStart)) \joinPoint -> fmap (joinPoint,) <$> roadTo joinPoint.point
          pure $ case sortOn (\(joinPoint, (_, meters)) -> (meters, joinPoint.alongMeters)) (catMaybes roads) of
            (joinPoint, (line, meters)) : _
              | meters <= leadInMaxMeters -> Right (joinedAt joinPoint meters (Just line) otherRoadDetails)
              | otherwise -> Left ("lead_in_too_long", otherRoadDetails)
            [] -> Left ("lead_in_failed", otherRoadDetails)
  where
    roadTo target = do
      result <- withTryCatch "navigation:leadIn" $ OSRMRoutes.getRoutes entityId (Just cityId) osrmCfg Maps.GetRoutesReq {waypoints = req.origin NE.:| [target], mode = Just Maps.CAR, calcPoints = True}
      pure $ headMay (sortOn snd [(routeInfo.points, roadMeters routeInfo) | routeInfo <- either (const []) identity result, length routeInfo.points >= 2])

-- | A route's length by road: OSRM's, or measured along its points when OSRM gives none.
roadMeters :: MapsTypes.RouteInfo -> Double
roadMeters routeInfo = maybe (lineMeters routeInfo.points) (fromIntegral . getMeters) routeInfo.distance

-- | The longest road from the driver onto the route; further, OSRM's own route is used.
leadInMaxMeters :: Double
leadInMaxMeters = 150

-- | Closer than this to the route the driver is on it, and gets no 'leadIn'.
leadInSkipMeters :: Double
leadInSkipMeters = 15

-- | OSRM's own route starting within this of the guided route is on the same road; further, on a road beside it (a
-- service road, the other carriageway). On one road the two are usually the same point, but up to about 10 m apart
-- beside an underpass or a service road, with the GPS between the two (Bengaluru rides, December 2026).
sameRoadMeters :: Double
sameRoadMeters = 10

-- | Join points checked by road, nearest first: one OSRM call each.
maxJoinsTried :: Int
maxJoinsTried = 3

-- | A join this near the route's start is at the ride's start, the only time the way onto the route is drawn as dots.
dotsWithinMeters :: Double
dotsWithinMeters = 300

-- Made ahead of the ride's start

-- | The drop leg's route, made while the driver waits at pickup, for the quote it was made from.
data PreparedGuidedRoute = PreparedGuidedRoute
  { -- | 'quoteFingerprint' of the quote it was made from.
    madeFromQuote :: Text,
    -- | The route with what the log shows of it, or why the quote has none.
    outcome :: Either Text (OSRM.NavigationRouteResp, [(Text, Text)]),
    -- | When it was made, so its traffic shows its age. Absent on routes stored before it was added.
    madeAt :: Maybe UTCTime
  }
  deriving (Generic, FromJSON, ToJSON)

-- | Makes the drop leg's route when the driver arrives at pickup, so that the route at the ride's start is ready at
-- once. Only for a ride whose driver's app navigates in the app: it declares 'IN_APP_NAVIGATION' (saved when the ride
-- was accepted); every other ride stops at that check. The route is made from the quote's start, where the ride
-- starts; 'getNavigationRoute' adds the road from wherever the driver is then.
prepareGuidedRoute :: ServiceFlow m r => DRide.Ride -> m ()
prepareGuidedRoute ride = do
  navigatesInApp <- maybe False (supportsClientFeature IN_APP_NAVIGATION) <$> QPerson.findById ride.driverId
  when navigatesInApp $ do
    startedAt <- getCurrentTime
    cachedQuote ride >>= \case
      Left reason -> logInfo $ "NavigationGuidedRoutePrepared rideId=" <> ride.id.getId <> " decision=NONE reason=" <> reason
      Right searchRoute -> case (headMay searchRoute.quotedPoints, lastMay searchRoute.quotedPoints) of
        (Just quoteStart, Just quoteEnd) -> do
          let entityId = Just ride.id.getId
              cityId = ride.merchantOperatingCityId.getId
          osrmCfg <- Maps.getNavigationRoutingConfig ride.merchantOperatingCityId
          plain <- OSRM.getOsrmNavigationRoute entityId (Just cityId) osrmCfg.osrmUrl Maps.CAR quoteStart [quoteEnd] OSRM.NavigationRouteOptions {originBearing = Nothing, avoidTolls = False, viaPoints = []}
          outcome <- matchGuided entityId cityId osrmCfg searchRoute plain
          Redis.setExp (preparedGuidedRouteKey ride.id) PreparedGuidedRoute {madeFromQuote = quoteFingerprint searchRoute, outcome, madeAt = Just startedAt} preparedRouteSeconds
          now <- getCurrentTime
          logInfo $
            "NavigationGuidedRoutePrepared rideId=" <> ride.id.getId
              <> either (" decision=PLAIN reason=" <>) (const " decision=GUIDED reason=matches_quote") outcome
              <> " tookMs="
              <> show (millisBetween startedAt now)
        _ -> pure ()

preparedGuidedRouteKey :: Id DRide.Ride -> Text
preparedGuidedRouteKey rideId = "NavigationGuidedRoute:" <> rideId.getId

-- | How long the prepared route is kept: as long as the quote it is made from is cached at search (see
-- 'cachedQuote'), since the route is used only while that quote is there to check it against.
preparedRouteSeconds :: Int
preparedRouteSeconds = 3600

millisBetween :: UTCTime -> UTCTime -> Int
millisBetween from to = round (1000 * diffUTCTime to from)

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

-- Issues the driver reports from in-app navigation

-- | What the driver reports from in-app navigation ('DNSI.NavigationSdkIssue'): a road issue, with where they were
-- ('location'), the road ('roadName'), its OSM node pairs ('segments', the driver's own first, as Disha keys road
-- blocks) and the route ahead ('routeGeometry', polyline6), or written feedback ('description'). 'rideId' is the
-- ride being navigated, when there is one.
data NavigationIssueReq = NavigationIssueReq
  { issueType :: DNSI.NavigationSdkIssueType,
    rideId :: Maybe (Id DRide.Ride),
    description :: Maybe Text,
    roadName :: Maybe Text,
    location :: Maybe Maps.LatLong,
    segments :: Maybe [Text],
    routeGeometry :: Maybe Text
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

-- | @POST /ui/navigation/issue@: keeps the report for the dashboard to check and solve, status @OPEN@. Written
-- feedback needs a description. A ride given must be the driver's. Rate limited per driver
-- ('navigationIssueRateLimitOptions'); the sizes of what is kept are bounded ('navigationIssueErrors').
reportNavigationIssue ::
  ServiceFlow m r =>
  (Id DP.Person, Id Merchant.Merchant, Id DMOC.MerchantOperatingCity) ->
  NavigationIssueReq ->
  m APISuccess
reportNavigationIssue (personId, merchantId, merchantOpCityId) req = do
  case navigationIssueErrors req of
    [] -> pure ()
    errors -> throwError . InvalidRequest $ T.intercalate "; " errors
  checkSlidingWindowLimitWithOptions (navigationIssueHitsKey personId) navigationIssueRateLimitOptions
  forM_ req.rideId $ \rideId -> do
    ride <- QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
    unless (ride.driverId == personId) $ throwError (RideDoesNotExist rideId.getId)
  issueId <- generateGUID
  now <- getCurrentTime
  QNSI.create
    DNSI.NavigationSdkIssue
      { id = issueId,
        driverId = personId,
        rideId = req.rideId,
        issueType = req.issueType,
        description = T.strip <$> req.description,
        roadName = req.roadName,
        lat = (.lat) <$> req.location,
        lon = (.lon) <$> req.location,
        segments = req.segments,
        routeGeometry = req.routeGeometry,
        status = DNSI.OPEN,
        merchantId,
        merchantOperatingCityId = merchantOpCityId,
        createdAt = now,
        updatedAt = now
      }
  logInfo $ "NavigationIssue id=" <> issueId.getId <> " type=" <> show req.issueType <> " ride=" <> maybe "none" (.getId) req.rideId
  pure Success

-- | What is wrong with a report, if anything: written feedback without text, a position off the globe, or a field
-- longer than is kept ('navigationIssueMaxDescription', 'navigationIssueMaxRoadName', 'navigationIssueMaxSegments',
-- 'navigationIssueMaxRouteGeometry').
navigationIssueErrors :: NavigationIssueReq -> [Text]
navigationIssueErrors req =
  catMaybes
    [ guardError (req.issueType == DNSI.WRITTEN_FEEDBACK && maybe True (T.null . T.strip) req.description) "description is needed for written feedback",
      guardError (maybe False ((> navigationIssueMaxDescription) . T.length) req.description) "description is too long",
      guardError (maybe False ((> navigationIssueMaxRoadName) . T.length) req.roadName) "roadName is too long",
      guardError (maybe False (\l -> abs l.lat > 90 || abs l.lon > 180) req.location) "location is not a valid position",
      guardError (maybe False (\s -> length s > navigationIssueMaxSegments || any ((> navigationIssueMaxSegment) . T.length) s) req.segments) "segments are too many or too long",
      guardError (maybe False ((> navigationIssueMaxRouteGeometry) . T.length) req.routeGeometry) "routeGeometry is too long"
    ]
  where
    guardError failed message = if failed then Just message else Nothing

navigationIssueMaxDescription, navigationIssueMaxRoadName, navigationIssueMaxSegments, navigationIssueMaxSegment, navigationIssueMaxRouteGeometry :: Int
navigationIssueMaxDescription = 1000
navigationIssueMaxRoadName = 200
navigationIssueMaxSegments = 50
navigationIssueMaxSegment = 50
-- A polyline6 of about 3 km of route, the most the app sends, is well under this.
navigationIssueMaxRouteGeometry = 20000

-- | At most 10 reports an hour per driver.
navigationIssueRateLimitOptions :: APIRateLimitOptions
navigationIssueRateLimitOptions = APIRateLimitOptions {limit = 10, limitResetTimeInSec = 3600}

navigationIssueHitsKey :: Id DP.Person -> Text
navigationIssueHitsKey personId = "NavigationIssueHits:" <> personId.getId <> ":hitsCount"
