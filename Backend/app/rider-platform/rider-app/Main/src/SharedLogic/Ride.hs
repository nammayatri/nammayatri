module SharedLogic.Ride where

import qualified Beckn.ACL.Status as StatusACL
import qualified Beckn.OnDemand.Utils.Common as Common
import qualified BecknV2.OnDemand.Types as Fields
import qualified BecknV2.OnDemand.Utils.Common as Utils
import Control.Applicative ((<|>))
import qualified Data.HashMap.Strict as HM
import Data.List (findIndex)
import qualified Data.List.NonEmpty as NE
import qualified Data.Text as Text
import qualified Domain.Action.Beckn.OnTrack as OnTrack
import qualified Domain.Action.UI.Route as DRoute
import qualified Domain.Types.Booking as DB
import qualified Domain.Types.Location as DL
import qualified Domain.Types.Merchant as DMerchant
import qualified Domain.Types.MerchantOperatingCity as Fields
import qualified Domain.Types.Ride as SRide
import Domain.Types.RideStatus
import qualified Domain.Types.RiderConfig as Fields
import qualified Domain.Types.StopInformation as DSI
import qualified Domain.Types.Trip as DTC
import Kernel.Beam.Functions as B
import Kernel.External.Encryption
import qualified Kernel.External.Maps as Maps
import Kernel.External.Types (ServiceFlow)
import Kernel.Prelude hiding (HasField)
import Kernel.Sms.Config (SmsConfig)
import Kernel.Storage.Esqueleto hiding (isNothing)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (KafkaProducerTools)
import qualified Kernel.Types.Beckn.Context as Context
import qualified Kernel.Types.Beckn.Gps as Fields
import Kernel.Types.Id
import qualified Kernel.Utils.CalculateDistance as CD
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Lib.ShuttleRoutePlanner.RoutePlanner as RP
import qualified SharedLogic.CallBPP as CallBPP
import qualified SharedLogic.CorporateShuttle.Planning as Planning
import qualified SharedLogic.SharedRoute.Passengers as Passengers
import qualified Storage.CachedQueries.EtaRoute as CQEtaRoute
import qualified Storage.CachedQueries.Merchant as CQMerchant
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.ValueAddNP as CQVAN
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.StopInformation as QSI
import qualified Storage.Queries.Transformers.Booking as TBooking
import Tools.Error
import qualified Tools.Maps as MapSearch
import Tools.Metrics (CoreMetrics)
import TransactionLogs.Types

data GetDriverLocResp = GetDriverLocResp
  { lat :: Double,
    lon :: Double,
    lastUpdate :: UTCTime,
    pickupEtaInMinutes :: Maybe Int, -- says pickup but can be on ride values as well
    pickupDist :: Meters
  }
  deriving (Show, Generic, ToJSON, FromJSON, ToSchema)

getDriverLoc ::
  ( CacheFlow m r,
    EncFlow m r,
    EsqDBFlow m r,
    MonadCatch m,
    CoreMetrics m,
    HasRequestId r,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl, "smsCfg" ::: SmsConfig],
    EsqDBReplicaFlow m r,
    HasFlowEnv m r '["ondcTokenHashMap" ::: HM.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasLongDurationRetryCfg r c,
    HasShortDurationRetryCfg r c
  ) =>
  Id SRide.Ride ->
  m GetDriverLocResp
getDriverLoc rideId = do
  ride <- B.runInReplica $ QRide.findById rideId >>= fromMaybeM (RideDoesNotExist rideId.getId)
  when
    (ride.status == COMPLETED || ride.status == CANCELLED)
    $ throwError $ RideInvalidStatus ("Cannot track this ride" <> Text.pack (show ride.status))
  booking <- B.runInReplica $ QRB.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist ride.bookingId.getId)
  isValueAddNP <- CQVAN.isValueAddNP booking.providerId
  res <-
    if isValueAddNP && isJust ride.trackingUrl
      then CallBPP.callGetDriverLocation ride.trackingUrl `catch` (handleStaleRideOnTrackUrlError ride booking)
      else do
        withLongRetry $ CallBPP.callTrack booking ride
        trackingLoc :: OnTrack.TrackingLocation <- (Redis.runInMultiCloudRedisMaybeResult $ Redis.get (Common.mkRideTrackingRedisKey ride.id.getId)) >>= fromMaybeM (InvalidRequest "Driver location not updated")
        return $
          CallBPP.GetLocationRes
            { currPoint = MapSearch.LatLong {lat = trackingLoc.gps.lat, lon = trackingLoc.gps.lon},
              lastUpdate = trackingLoc.updatedAt
            }

  (mbEta, distRemaining) <- calculateETA False ride booking res

  return $
    GetDriverLocResp
      { lat = res.currPoint.lat,
        lon = res.currPoint.lon,
        lastUpdate = res.lastUpdate,
        pickupEtaInMinutes = mbEta <&> \eta -> ceiling (fromIntegral eta / 60 :: Double),
        pickupDist = Meters $ round distRemaining
      }

handleStaleRideOnTrackUrlError ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    MonadFlow m,
    MonadCatch m,
    CoreMetrics m,
    HasRequestId r,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl, "smsCfg" ::: SmsConfig],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HM.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasLongDurationRetryCfg r c,
    HasShortDurationRetryCfg r c
  ) =>
  SRide.Ride ->
  DB.Booking ->
  TrackUrlError ->
  m CallBPP.GetLocationRes
handleStaleRideOnTrackUrlError ride booking trackUrlErr = do
  when (trackUrlErr == InvalidRideRequest) $
    Redis.whenWithLockRedis (staleRideSyncLockKey ride.id) 60 $
      fork ("sync ride status after TrackUrlError for rideId: " <> ride.id.getId) $ do
        merchant <- CQMerchant.findById booking.merchantId >>= fromMaybeM (MerchantNotFound booking.merchantId.getId)
        city <- CQMOC.findById booking.merchantOperatingCityId >>= fmap (.city) . fromMaybeM (MerchantOperatingCityNotFound booking.merchantOperatingCityId.getId)
        callOnStatus Nothing booking merchant city
  throwM trackUrlErr

staleRideSyncLockKey :: Id SRide.Ride -> Text
staleRideSyncLockKey rideId = "DriverLoc:StaleRideSync:" <> rideId.getId

callOnStatus ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    MonadFlow m,
    CoreMetrics m,
    HasRequestId r,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl, "smsCfg" ::: SmsConfig],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HM.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasLongDurationRetryCfg r c,
    HasShortDurationRetryCfg r c
  ) =>
  Maybe (Text -> m ()) ->
  DB.Booking ->
  DMerchant.Merchant ->
  Context.City ->
  m ()
callOnStatus mbSetSyncKey booking merchant city = do
  becknStatusReq <- StatusACL.buildStatusReqV2 (StatusACL.DStatusReq booking merchant city)
  whenJust mbSetSyncKey $ \setSyncKey -> do
    messageId <- Utils.getMessageId becknStatusReq.statusReqContext
    setSyncKey messageId
  void $ withShortRetry $ CallBPP.callStatusV2 booking.providerUrl becknStatusReq merchant.id

etaRetryAfterFailureSeconds :: Seconds
etaRetryAfterFailureSeconds = 10

maxPlausibleSpeedInMPS :: Double
maxPlausibleSpeedInMPS = 28 -- 100 km/h

-- | The leg of the trip whose ETA the driver-location ping is currently reporting, and
-- the point that leg ends at.
data EtaLegTarget = EtaLegTarget
  { leg :: CQEtaRoute.EtaLeg,
    target :: MapSearch.LatLong
  }

isOnReturnLeg :: SRide.Ride -> DB.Booking -> Bool
isOnReturnLeg ride booking =
  isJust ride.returnStartedAt
    && isJust booking.returnTime
    && (case booking.tripCategory of Just (DTC.InterCity _ _) -> True; _ -> False)

resolveLeg :: SRide.Ride -> DB.Booking -> Maybe EtaLegTarget
resolveLeg ride booking =
  case ride.status of
    NEW ->
      Just
        EtaLegTarget
          { leg = CQEtaRoute.PickupLeg,
            target = MapSearch.LatLong {lat = booking.fromLocation.lat, lon = booking.fromLocation.lon}
          }
    INPROGRESS
      | isOnReturnLeg ride booking -> -- round trip case
        Just
          EtaLegTarget
            { leg = CQEtaRoute.DropLeg,
              target = MapSearch.LatLong {lat = booking.fromLocation.lat, lon = booking.fromLocation.lon}
            }
      | otherwise -> do
        dropLocation <- case ride.toLocation of
          Just rideDropLocation -> Just rideDropLocation
          Nothing -> TBooking.getToLocation booking.bookingDetails
        Just
          EtaLegTarget
            { leg = CQEtaRoute.DropLeg,
              target = MapSearch.LatLong {lat = dropLocation.lat, lon = dropLocation.lon}
            }
    _ -> Nothing

calculateETA ::
  ( ServiceFlow m r,
    EsqDBReplicaFlow m r,
    CacheFlow m r,
    MonadFlow m
  ) =>
  Bool -> -- fetch now, even if the cached ETA is still fresh
  SRide.Ride ->
  DB.Booking ->
  CallBPP.GetLocationRes ->
  m (Maybe Seconds, Double)
calculateETA fetchNow ride booking location = do
  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
  let stopWaitSec = stopWaitSecOf mbRiderConfig booking
  if fromMaybe False (mbRiderConfig >>= (.enableDynamicPickupEta))
    then calculateDynamicETA fetchNow ride booking location stopWaitSec (mbRiderConfig >>= (.pickupEtaRefreshIntervalSeconds))
    else calculateFlatSpeedPickupETA ride booking location.currPoint stopWaitSec

isLocationStale :: UTCTime -> CallBPP.GetLocationRes -> Bool
isLocationStale now location = diffUTCTime now location.lastUpdate > 120

stopWaitSecOf :: Maybe Fields.RiderConfig -> DB.Booking -> Int
stopWaitSecOf mbRiderConfig booking
  | DTC.hasSharedRouteTrip booking.tripCategory = maybe (round (RP.defaultPlannerConfig).stopSecs) Planning.stopWaitSeconds (mbRiderConfig >>= (.corporateShuttleConfig))
  | otherwise = 0

calculateFlatSpeedPickupETA ::
  ( ServiceFlow m r,
    EsqDBReplicaFlow m r,
    CacheFlow m r,
    MonadFlow m
  ) =>
  SRide.Ride ->
  DB.Booking ->
  MapSearch.LatLong ->
  Int ->
  m (Maybe Seconds, Double)
calculateFlatSpeedPickupETA ride booking driverLocation stopWaitSec = do
  now <- getCurrentTime
  let mbEstimatedSpeed = ride.pickupSpeedInMPS
  let pickupLocation = MapSearch.LatLong {lat = booking.fromLocation.lat, lon = booking.fromLocation.lon}
      pickupLegTarget = EtaLegTarget {leg = CQEtaRoute.PickupLeg, target = pickupLocation}
  mbCachedRoute <- CQEtaRoute.getRouteFromCache CQEtaRoute.PickupLeg ride.id
  routePoints <- case mbCachedRoute of
    Just cachedRoutePoints -> do
      return cachedRoutePoints
    Nothing -> do
      logInfo $ "No cached route found, fetching route as fallback for rideId: " <> ride.id.getId
      fetchedRoute <- fetchLegRoute ride booking driverLocation stopWaitSec now pickupLegTarget
      case fetchedRoute of
        Just route -> do
          CQEtaRoute.cacheRoute CQEtaRoute.PickupLeg ride.id route.points
          logInfo $ "Cached pickup route (fallback fetch) for rideId: " <> ride.id.getId
          return route.points
        Nothing -> do
          logWarning $ "Failed to fetch route, will use straight-line distance for rideId: " <> ride.id.getId
          return []

  distanceToPickup <-
    if null routePoints
      then do
        logWarning $ "No cached route found, using straight-line distance for rideId: " <> ride.id.getId
        return $ realToFrac $ getHighPrecMeters $ CD.distanceBetweenInMeters driverLocation pickupLocation
      else do return $ calculateDistanceAlongRoute driverLocation pickupLocation routePoints
  case mbEstimatedSpeed of
    Nothing -> do
      logInfo $ "Cannot calculate pickup ETA: missing pickup speed for rideId: " <> ride.id.getId
      return (Nothing, distanceToPickup)
    Just estimatedSpeedInMps
      | estimatedSpeedInMps <= 0 -> do
        logInfo $ "Cannot calculate pickup ETA: invalid speed for rideId: " <> ride.id.getId
        return (Nothing, distanceToPickup)
      | ride.status == NEW -> do
        waitSeconds <- if stopWaitSec > 0 then (.waitSeconds) <$> legStopsOnWay ride booking stopWaitSec now CQEtaRoute.PickupLeg else return 0
        return (Just $ ceiling (distanceToPickup / estimatedSpeedInMps) + waitSeconds, distanceToPickup)
      | otherwise -> return (Nothing, distanceToPickup)

-- Will Use Disha instead of OSRM.
calculateDynamicETA ::
  ( ServiceFlow m r,
    EsqDBReplicaFlow m r,
    CacheFlow m r,
    MonadFlow m
  ) =>
  Bool ->
  SRide.Ride ->
  DB.Booking ->
  CallBPP.GetLocationRes ->
  Int ->
  Maybe Seconds ->
  m (Maybe Seconds, Double)
calculateDynamicETA fetchNow ride booking location stopWaitSec mbRefreshInterval = do
  case resolveLeg ride booking of
    Nothing -> return (Nothing, 0)
    Just legTarget -> do
      now <- getCurrentTime
      let driverLocation = location.currPoint
          pingedAt = min now location.lastUpdate
          distanceAlong pts
            | null pts = realToFrac $ getHighPrecMeters $ CD.distanceBetweenInMeters driverLocation legTarget.target
            | otherwise = calculateDistanceAlongRoute driverLocation legTarget.target pts
      mbCachedRoute <- CQEtaRoute.getRouteFromCache legTarget.leg ride.id
      mbCachedBasis <- CQEtaRoute.getEtaBasis legTarget.leg ride.id

      let targetMoved = maybe False (CQEtaRoute.isBasisTargetStale legTarget.target) mbCachedBasis
          mbBasis = if targetMoved then Nothing else mbCachedBasis
          mbUsableRoute = if targetMoved then Nothing else mbCachedRoute
      when targetMoved $ do
        CQEtaRoute.invalidateRouteCache legTarget.leg ride.id
        CQEtaRoute.invalidateEtaBasis legTarget.leg ride.id
      isThrottled <- not <$> CQEtaRoute.isRefreshDue legTarget.leg ride.id
      -- A missing route must not bypass the throttle
      let refreshDue = fetchNow || targetMoved || not isThrottled
          -- from a stale location only when there is no ETA to count down
          needsRoute = refreshDue && (not (isLocationStale now location) || isNothing mbBasis)
      when (refreshDue && not needsRoute) $
        logInfo $ "Driver location is stale, not fetching " <> show legTarget.leg <> " route for rideId: " <> ride.id.getId
      mbFetched <-
        if needsRoute
          then do
            logInfo $ "Fetching " <> show legTarget.leg <> " route for rideId: " <> ride.id.getId <> " (cachedRoute=" <> show (isJust mbUsableRoute) <> " basis=" <> show (isJust mbBasis) <> " targetMoved=" <> show targetMoved <> ")"
            fetchedRoute <- fetchLegRoute ride booking driverLocation stopWaitSec pingedAt legTarget
            let nextRefresh = case fetchedRoute of
                  Just _ -> mbRefreshInterval
                  Nothing -> if isJust mbBasis then mbRefreshInterval else Just etaRetryAfterFailureSeconds
            CQEtaRoute.markRefreshed legTarget.leg ride.id nextRefresh
            case fetchedRoute of
              Just routeInfo -> do
                unless (null routeInfo.points) $ CQEtaRoute.cacheRoute legTarget.leg ride.id routeInfo.points
                whenJust routeInfo.duration $ \duration ->
                  CQEtaRoute.cacheEtaBasis legTarget.leg ride.id duration pingedAt (Just legTarget.target)
              Nothing -> logWarning $ "Failed to fetch " <> show legTarget.leg <> " route, falling back for rideId: " <> ride.id.getId
            return fetchedRoute
          else return Nothing

      let freshPoints = maybe [] (.points) mbFetched
          routePoints = if null freshPoints then fromMaybe [] mbUsableRoute else freshPoints
      when (null routePoints) $
        logWarning $ "No cached route found, using straight-line distance for rideId: " <> ride.id.getId
      let distanceRemaining = distanceAlong routePoints

      -- counted down from the ping the route was fetched from, not from the maps call
      let mbFreshEta = (,pingedAt) <$> (mbFetched >>= (.duration))
          mbSavedEta = mbBasis <&> \basis -> (basis.durationSeconds, basis.computedAt)
      case mbFreshEta <|> mbSavedEta of
        Nothing -> do
          logInfo $ "Cannot calculate ETA: no duration measured yet for rideId: " <> ride.id.getId
          return (Nothing, distanceRemaining)
        Just (duration, since) -> do
          let remaining = fromIntegral duration - realToFrac (diffUTCTime now since)
          return (Just . ceiling $ max remaining (distanceRemaining / maxPlausibleSpeedInMPS), distanceRemaining)

data StopsOnWay = StopsOnWay
  { stopPoints :: [MapSearch.LatLong],
    waitSeconds :: Seconds
  }

legStopsOnWay ::
  ( ServiceFlow m r,
    EsqDBReplicaFlow m r,
    MonadFlow m
  ) =>
  SRide.Ride ->
  DB.Booking ->
  Int ->
  UTCTime ->
  CQEtaRoute.EtaLeg ->
  m StopsOnWay
legStopsOnWay ride booking stopWaitSec waitsAt = \case
  CQEtaRoute.PickupLeg -> do
    stopsBeforePickup <- pendingStopsBefore ride booking stopWaitSec waitsAt CQEtaRoute.PickupLeg
    return stopsBeforePickup {stopPoints = maybe [] (\prevDropLoc -> [prevDropLoc]) ride.driversPreviousRideDropLoc <> stopsBeforePickup.stopPoints}
  CQEtaRoute.DropLeg
    -- On the way back the outbound stops are behind the driver
    | isOnReturnLeg ride booking -> return StopsOnWay {stopPoints = [], waitSeconds = 0}
    | otherwise -> pendingStopsBefore ride booking stopWaitSec waitsAt CQEtaRoute.DropLeg

-- | The booking's stops the vehicle still makes before the rider's pickup (pickup leg) or drop (drop leg). A booking
-- lists the stops after its pickup, so its pickup leg has none and its drop leg the unreached ones; a seat on a
-- shared-route run lists the whole run with the rider's own pickup and drop among them, and its progress is the run's.
pendingStopsBefore ::
  ( ServiceFlow m r,
    EsqDBReplicaFlow m r,
    MonadFlow m
  ) =>
  SRide.Ride ->
  DB.Booking ->
  Int ->
  UTCTime ->
  CQEtaRoute.EtaLeg ->
  m StopsOnWay
pendingStopsBefore ride booking stopWaitSec waitsAt leg = do
  progress <- filter (\row -> DSI.waitingTimeStart row <= waitsAt || isJust (DSI.waitingTimeEnd row)) <$> B.runInReplica stopProgress
  let stops = bookingStops booking.bookingDetails
      pickupIndex = findIndex (Passengers.sameStop booking.fromLocation) stops
      afterPickup = maybe stops (\i -> drop (i + 1) stops) pickupIndex
      beforeDrop = maybe afterPickup (\d -> takeWhile (not . Passengers.sameStop d) afterPickup) (TBooking.getToLocation booking.bookingDetails)
      legStops = case leg of
        CQEtaRoute.PickupLeg -> maybe [] (`take` stops) pickupIndex
        CQEtaRoute.DropLeg -> beforeDrop
      reachedStopIds = map DSI.stopId progress

      stopsAhead = reverse $ takeWhile (\stop -> stop.id `notElem` reachedStopIds) (reverse legStops)
      standingSince = [DSI.waitingTimeStart row | row <- progress, isNothing (DSI.waitingTimeEnd row), any (\stop -> stop.id == DSI.stopId row) legStops]
  return
    StopsOnWay
      { stopPoints = [MapSearch.LatLong {lat = stop.lat, lon = stop.lon} | stop <- stopsAhead],
        waitSeconds = Seconds $ stopWaitLeft stopWaitSec waitsAt (length stopsAhead) standingSince
      }
  where
    -- a seat reads the run's stop progress, kept once under the run's BPP booking id
    stopProgress
      | DTC.hasSharedRouteTrip booking.tripCategory = maybe (pure []) (QSI.findAllByRideId . cast) booking.bppBookingId
      | otherwise = QSI.findAllByRideId ride.id

stopWaitLeft :: Int -> UTCTime -> Int -> [UTCTime] -> Int
stopWaitLeft stopWaitSec now stopsAhead standingSince = stopWaitSec * stopsAhead + sum (map leftSince standingSince)
  where
    leftSince reachedAt = max 0 . min stopWaitSec $ stopWaitSec - floor (diffUTCTime now reachedAt)

bookingStops :: DB.BookingDetails -> [DL.Location]
bookingStops = \case
  DB.OneWayDetails details -> details.stops
  DB.DriverOfferDetails details -> details.stops
  DB.OneWaySpecialZoneDetails details -> details.stops
  DB.InterCityDetails details -> details.stops
  _ -> []

fetchLegRoute ::
  ( ServiceFlow m r,
    EsqDBReplicaFlow m r,
    MonadFlow m
  ) =>
  SRide.Ride ->
  DB.Booking ->
  MapSearch.LatLong ->
  Int ->
  UTCTime -> -- when to measure the waits from
  EtaLegTarget ->
  m (Maybe Maps.RouteInfo)
fetchLegRoute ride booking driverLoc stopWaitSec waitsAt legTarget = do
  stopsOnWay <- legStopsOnWay ride booking stopWaitSec waitsAt legTarget.leg
  let waypointsList = driverLoc : (stopsOnWay.stopPoints <> [legTarget.target])
      waypoints = NE.fromList waypointsList
  logInfo $ "Fetching " <> show legTarget.leg <> " route for rideId: " <> ride.id.getId <> " with waypoints: " <> show (length waypointsList) <> " points (driverLoc, " <> show (length stopsOnWay.stopPoints) <> " via points, target), waits on the way: " <> show stopsOnWay.waitSeconds <> "s"
  routeResp <- try @_ @SomeException $ case legTarget.leg of
    CQEtaRoute.PickupLeg ->
      DRoute.getPickupRoutes (booking.riderId, booking.merchantId) (Just booking.riderId.getId) $
        DRoute.GetPickupRoutesReq
          { waypoints = waypoints,
            mode = Just Maps.CAR,
            calcPoints = True,
            rideId = Just ride.id
          }
    CQEtaRoute.DropLeg ->
      DRoute.getTripRoutes (booking.riderId, booking.merchantId) (Just booking.riderId.getId) $
        MapSearch.GetRoutesReq
          { waypoints = waypoints,
            mode = Just Maps.CAR,
            calcPoints = True
          }
  case routeResp of
    Left err -> do
      logError $ "Error fetching " <> show legTarget.leg <> " route for rideId: " <> ride.id.getId <> ", error: " <> show err
      return Nothing
    Right routes -> do
      case routes of
        -- the duration counts the waits on the way
        (Maps.RouteInfo {..} : _) -> return $ Just Maps.RouteInfo {duration = (+ stopsOnWay.waitSeconds) <$> duration, ..}
        [] -> do
          logWarning $ "Empty route response for rideId: " <> ride.id.getId
          return Nothing

-- Calculate distance along route points from driver to pickup
calculateDistanceAlongRoute :: MapSearch.LatLong -> MapSearch.LatLong -> [MapSearch.LatLong] -> Double
calculateDistanceAlongRoute driverLoc pickupLoc routePoints =
  let nearestToDriver = findNearestPoint driverLoc routePoints
      nearestToPickup = findNearestPoint pickupLoc routePoints
      routeSegment = case (findIndex (== nearestToDriver) routePoints, findIndex (== nearestToPickup) routePoints) of
        (Just si, Just ei)
          | si <= ei -> take (ei - si + 1) $ drop si routePoints
          | otherwise -> reverse $ take (si - ei + 1) $ drop ei routePoints
        _ -> routePoints
      sumDistances points = case points of
        [] -> 0
        [_] -> 0
        p : ps -> sum $ zipWith distanceBetween points (NE.tail (p NE.:| ps))
   in sumDistances routeSegment
  where
    distanceBetween :: MapSearch.LatLong -> MapSearch.LatLong -> Double
    distanceBetween p1 p2 = realToFrac $ getHighPrecMeters $ CD.distanceBetweenInMeters p1 p2

    findNearestPoint :: MapSearch.LatLong -> [MapSearch.LatLong] -> MapSearch.LatLong
    findNearestPoint loc points = case points of
      [] -> loc
      _ -> foldl1 (\p1 p2 -> if distanceBetween loc p1 <= distanceBetween loc p2 then p1 else p2) points
