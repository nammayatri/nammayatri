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
import Kernel.External.Maps.OSRM.Config (OSRMCfg (..))
import qualified Kernel.External.Maps.OSRM.RoadsClient as OSRM
import Kernel.External.Types (ServiceFlow)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Common (HighPrecMeters (..))
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Types.SlidingWindowLimiter (APIRateLimitOptions (..))
import Kernel.Types.Time (MonadTime (..))
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Error.Throwing
import Kernel.Utils.Logging
import Kernel.Utils.SlidingWindowLimiter (checkSlidingWindowLimitWithOptions)
import qualified Network.HTTP.Client as Http
import qualified Network.HTTP.Client.TLS as Http
import qualified Network.HTTP.Types as HttpTypes
import SharedLogic.Navigation.MatchCover (MatchedRoute (..), matchCover, matchedRouteResp)
import SharedLogic.Navigation.RouteChecks (SearchRoute (..), quoteLength)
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

-- | Returns this city's OSRM route for the request. On the drop leg it keeps to the route quoted at search: the
-- quote is matched to OSRM's roads (see 'matchCover'), and OSRM's own route is used only when that finds nothing
-- better. @followsSearchRoute@ is true only for a matched route.
--
-- Rate limited per driver as a safety net: the app already asks at most once per reroute, and
-- reroutes are at least 8 s apart. Calling OSRM, the toll fallback and the flags live in
-- 'OSRM.getOsrmNavigationRoute'.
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
  let entityId = req.rideId <|> Just personId.getId
  plain <-
    OSRM.getOsrmNavigationRoute
      entityId
      (Just merchantOpCityId.getId)
      osrmCfg.osrmUrl
      Maps.CAR
      req.origin
      req.waypoints
      OSRM.NavigationRouteOptions {originBearing = req.bearing, avoidTolls = fromMaybe False req.avoidTolls, viaPoints = []}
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
      let quoteDetails = [("quoteMeters", show (roundMeters searchRoute.quotedMeters))]
      matchCover entityId merchantOpCityId.getId osrmCfg searchRoute plain >>= \case
        Left reason -> do
          logDecision "PLAIN" reason quoteDetails
          pure plain
        Right matched -> do
          logDecision "GUIDED" "matches_quote" $
            quoteDetails <> [("matchedMeters", show (roundMeters matched.route.distance)), ("covered", show matched.covered), ("madeBy", matched.madeBy)]
          pure $ matchedRouteResp matched

-- | The route quoted to the customer at search (cached in Redis for an hour) for the drop leg to keep to,
-- so the driver takes the same roads as the quote and the distance driven, and with it the fare, stays
-- close to it.
--
-- Left, with the reason logged for monitoring, when the route is to be made without guidance: no ride in
-- progress (the pickup leg), a ride with stops, more than one destination asked for, tolls to be avoided (the
-- quote may use them), the quote no longer cached, or the driver further than 'guideStartMaxMeters' from its start.
searchRouteToFollow :: ServiceFlow m r => Id DP.Person -> NavigationRouteReq -> m (Either Text SearchRoute)
searchRouteToFollow personId req =
  QRide.getInProgressByDriverId personId >>= \case
    Nothing -> pure $ Left "no_ride_in_progress"
    Just ride
      | fromMaybe False ride.hasStops -> pure $ Left "ride_has_stops"
      | fromMaybe False req.avoidTolls -> pure $ Left "tolls_to_be_avoided"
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
