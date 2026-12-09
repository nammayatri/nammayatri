{-
 Copyright 2022-23, Juspay India Pvt Ltd
 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program
 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of
 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Mirrors the BPP ride lifecycle into Google Fleet Engine trips. Best-effort:
-- a no-op when the city has no Fleet Engine service config, and callers must
-- 'fork' entry points so failures never disturb the ride flow.
--
-- tripId = BPP rideId (1:1); vehicleId = driverId (1:1).
module SharedLogic.FleetEngine
  ( mkDriverToken,
    notifyDriverOnline,
    notifyTripCreated,
    notifyTripCreatedInternal,
    notifyDriverArrived,
    notifyDriverArrivedInternal,
    notifyRideStarted,
    notifyRideStartedInternal,
    notifyRideCompleted,
    notifyTripCancelled,
    notifyTripStatus,
    notifyDropoffChanged,
    notifyDropoffChangedInternal,
    notifyPickupChanged,
    notifyPickupChangedInternal,
    notifyStopsChanged,
    notifyStopsChangedInternal,
    notifyStopsChangedInternalWithAdvance,
    resolveStopsForFleetEngine,
    getCurrentTripStatus,
    notifyStopArrived,
    notifyStopArrivedInternal,
    notifyStopDeparted,
    notifyStopDepartedInternal,
    enqueueFleetEngineRetry,
    feRetryMaxAttempts,
    isFleetEngineEnabled,
    FleetEngineFlow,
    FleetEngineRetryFlow,
  )
where

import qualified Data.Text as T
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.Location as Fields
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantServiceConfig as DOSC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as SRide
import qualified Domain.Types.Vehicle as DVeh
import qualified Domain.Types.VehicleCategory as DVC
import qualified Domain.Types.VehicleVariant as DVV
import Kernel.External.Encryption (decrypt)
import qualified Kernel.External.FleetEngine.Auth as FEAuth
import qualified Kernel.External.FleetEngine.Client as FEClient
import Kernel.External.FleetEngine.Config (FleetEngineCfg)
import qualified Kernel.External.FleetEngine.Config as FEConfig
import Kernel.External.FleetEngine.Types (Trip (..))
import qualified Kernel.External.FleetEngine.Types as FETypes
import Kernel.External.Maps (LatLong (..))
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Error (GenericError (..))
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import SharedLogic.Allocator (AllocatorJobType (..), FleetEngineRetryJobData (..), FleetEngineRetryOperation (..))
import qualified SharedLogic.Allocator as Alloc
import qualified Storage.Beam.SchedulerJob ()
import qualified Storage.CachedQueries.Merchant.MerchantServiceConfig as QOMSC
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.LocationMapping as QLM
import qualified Storage.Queries.Vehicle as QVeh

type FleetEngineFlow m r =
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    EncFlow m r,
    CoreMetrics m,
    HasRequestId r,
    HasKafkaProducer r
  )

getFleetEngineCfg ::
  (CacheFlow m r, EsqDBFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  m (Maybe FleetEngineCfg)
getFleetEngineCfg merchantOpCityId = do
  mbServiceConfig <- QOMSC.findByServiceAndCity (DOSC.FleetEngineService DOSC.GoogleFleetEngine) merchantOpCityId
  pure $ case mbServiceConfig of
    Just sc -> case sc.serviceConfig of
      DOSC.FleetEngineServiceConfig cfg | cfg.enabled == Just True -> Just cfg
      _ -> Nothing
    Nothing -> Nothing

-- | Returns 'Nothing' when Fleet Engine is off for the city, or on config/token
-- errors (logged, not thrown) — callers decide how to surface each case.
mkDriverToken ::
  FleetEngineFlow m r =>
  Id DMOC.MerchantOperatingCity ->
  Id DP.Person ->
  m (Maybe (Text, Text, Text))
mkDriverToken merchantOpCityId driverId = do
  mbCfg <- getFleetEngineCfg merchantOpCityId
  case mbCfg of
    Nothing -> pure Nothing -- no config for this city
    Just cfg | cfg.enabled /= Just True -> pure Nothing -- config present but kill switch off (Nothing / Just False both = off)
    Just cfg -> do
      saText <- decrypt cfg.driverServiceAccountJson
      case FEAuth.parseServiceAccount saText of
        Left err -> do
          logError $ "FleetEngine: invalid driver service account for city " <> merchantOpCityId.getId <> ": " <> T.pack err
          pure Nothing
        Right sa -> do
          let vehicleId = driverId.getId -- Fleet Engine vehicleId is the driverId (driver<->vehicle is 1:1)
              ttl = fromMaybe FEConfig.defaultDriverTokenTtl cfg.driverTokenTtlSeconds
          eToken <- liftIO $ FEAuth.mintFleetEngineToken sa (FEAuth.DriverToken vehicleId) ttl
          case eToken of
            Left err -> do
              logError $ "FleetEngine: driver token mint failed for city " <> merchantOpCityId.getId <> ": " <> T.pack err
              pure Nothing
            Right token -> pure $ Just (token, vehicleId, cfg.providerId)

-- | Registers the vehicle so a pool trip landing before this driver's first ride finds it.
-- Not retry-wrapped: driverOnline fires each time the driver goes online — a lost registration
-- self-heals on the next online event, and if a trip is assigned first the createTrip retry
-- covers vehicle creation transitively.
notifyDriverOnline ::
  FleetEngineFlow m r =>
  Id DMOC.MerchantOperatingCity ->
  Id DP.Person ->
  m ()
notifyDriverOnline merchantOpCityId driverId =
  withFleetEngine merchantOpCityId $ \providerId token baseUrl -> do
    logInfo $ "FleetEngine: driverOnline provider=" <> providerId <> " driverId=" <> driverId.getId
    mbVeh <- QVeh.findById driverId
    ok <- ensureVehicleExists (Just merchantOpCityId.getId) baseUrl providerId token driverId.getId mbVeh
    unless ok $ logError $ "FleetEngine: ensureVehicleExists failed for driver " <> driverId.getId

-- | Silent skip when Fleet Engine is off; logs (never throws) on config/token errors.
withFleetEngine ::
  FleetEngineFlow m r =>
  Id DMOC.MerchantOperatingCity ->
  (Text -> Text -> BaseUrl -> m ()) -> -- providerId -> serverToken -> baseUrl
  m ()
withFleetEngine merchantOpCityId action = void $ withFleetEngineResult merchantOpCityId $ \pid tok url -> action pid tok url >> pure (Just ())

withFleetEngineResult ::
  FleetEngineFlow m r =>
  Id DMOC.MerchantOperatingCity ->
  (Text -> Text -> BaseUrl -> m (Maybe a)) ->
  m (Maybe a)
withFleetEngineResult merchantOpCityId action = do
  mbCfg <- getFleetEngineCfg merchantOpCityId
  case mbCfg of
    Nothing -> pure Nothing
    Just cfg | cfg.enabled /= Just True -> pure Nothing
    Just cfg -> do
      saText <- decrypt cfg.serverServiceAccountJson
      case FEAuth.parseServiceAccount saText of
        Left err -> do
          logError $ "FleetEngine: invalid server service account for city " <> merchantOpCityId.getId <> ": " <> T.pack err
          pure Nothing
        Right sa -> do
          let ttl = fromMaybe FEConfig.defaultServerTokenTtl cfg.serverTokenTtlSeconds
          eToken <- liftIO $ FEAuth.mintFleetEngineToken sa FEAuth.ServerToken ttl
          case eToken of
            Left err -> do
              logError $ "FleetEngine: server token mint failed for city " <> merchantOpCityId.getId <> ": " <> T.pack err
              pure Nothing
            Right token -> action cfg.providerId token (fromMaybe FEClient.defaultFleetEngineBaseUrl cfg.fleetEngineUrl)

-- | Ensure the vehicle exists, then create the trip and assign it (NEW -> ENROUTE_TO_PICKUP).
-- Each FEClient call returns a success signal so failures propagate as throws for retry.
-- FE createTrip / createVehicle are idempotent per id (ALREADY_EXISTS falls back to a
-- getTrip inside FEClient.createTrip), so replaying the whole sequence is safe.
--
-- If the booking has intermediate stops they are uploaded here so Fleet Engine
-- knows about them before any ENROUTE_TO_INTERMEDIATE_DESTINATION transition,
-- and the returned @intermediateDestinationsVersion@ is cached for the
-- optimistic-lock on subsequent mutations.
notifyTripCreatedInternal :: FleetEngineFlow m r => DRB.Booking -> SRide.Ride -> m ()
notifyTripCreatedInternal booking ride =
  withFleetEngine booking.merchantOperatingCityId $ \providerId token baseUrl -> do
    let tripId = ride.id.getId
        vehicleId = ride.driverId.getId -- driver<->vehicle is 1:1
        pickupPoint = Just (FETypes.LatLng booking.fromLocation.lat booking.fromLocation.lon)
        dropoffPoint = (\loc -> FETypes.LatLng loc.lat loc.lon) <$> booking.toLocation
    intermediatePts <- resolveStopsForFleetEngine ride.id
    let intermediatePtsFE = map (\ll -> FETypes.LatLng {latitude = ll.lat, longitude = ll.lon}) intermediatePts
    mbVeh <- QVeh.findById ride.driverId
    vehOk <- ensureVehicleExists (Just booking.merchantOperatingCityId.getId) baseUrl providerId token vehicleId mbVeh
    unless vehOk $ throwError (InternalError $ "FleetEngine ensureVehicleExists failed for ride " <> tripId)
    mbCreatedTrip <-
      FEClient.createTrip (Just booking.merchantOperatingCityId.getId) baseUrl providerId token tripId $
        FETypes.mkCreateTripBody (bookingToTripType booking) pickupPoint intermediatePtsFE dropoffPoint (bookingToNumberOfPassengers booking)
    when (isNothing mbCreatedTrip) $ throwError (InternalError $ "FleetEngine createTrip failed for ride " <> tripId)
    whenJust (mbCreatedTrip >>= (.intermediateDestinationsVersion)) $ \v ->
      Redis.setExp (intermediateDestinationsVersionKey ride.id) v (24 * 60 * 60)
    let feStatus = mbCreatedTrip >>= (.tripStatus)
    if feStatus == Just FETypes.CANCELED || feStatus == Just FETypes.COMPLETE
      then logInfo $ "FleetEngine: trip " <> tripId <> " already terminal (" <> show feStatus <> "); skipping assignVehicleAndStart"
      else do
        assignOk <- FEClient.assignVehicleAndStart (Just booking.merchantOperatingCityId.getId) baseUrl providerId token tripId vehicleId
        unless assignOk $ throwError (InternalError $ "FleetEngine assignVehicleAndStart failed for ride " <> tripId)

-- | Resolve a ride's intermediate stops (via LocationMapping) to 'LatLong'
-- values in route order. Locations whose row cannot be found are skipped.
resolveStopsForFleetEngine :: FleetEngineFlow m r => Id SRide.Ride -> m [LatLong]
resolveStopsForFleetEngine rideId = do
  lms <- QLM.getLatestStopsByEntityId rideId.getId
  mbLocs <- traverse (\lm -> QL.findById lm.locationId) lms
  pure [LatLong {lat = loc.lat, lon = loc.lon} | Just loc <- mbLocs]

notifyTripCreated :: FleetEngineRetryFlow m r => DRB.Booking -> SRide.Ride -> m ()
notifyTripCreated booking ride =
  withRetry "notifyTripCreated" (Just booking.providerId) booking.merchantOperatingCityId FEOpCreateTrip ride.id Nothing Nothing Nothing $
    notifyTripCreatedInternal booking ride

-- | GET-first: don't overwrite state the Driver SDK may set once mobile integration lands.
-- Returns True if vehicle already existed or was successfully created; False if createVehicle failed.
ensureVehicleExists :: FleetEngineFlow m r => Maybe Text -> BaseUrl -> Text -> Text -> Text -> Maybe DVeh.Vehicle -> m Bool
ensureVehicleExists merchantCityId baseUrl providerId token vehicleId mbVeh = do
  mbFleetVeh <- FEClient.getVehicle merchantCityId baseUrl providerId token vehicleId
  case mbFleetVeh of
    Just _ -> pure True
    Nothing -> FEClient.createVehicle merchantCityId baseUrl providerId token vehicleId (mkFleetEngineVehicle mbVeh)

mkFleetEngineVehicle :: Maybe DVeh.Vehicle -> FETypes.Vehicle
mkFleetEngineVehicle mbVeh =
  FETypes.Vehicle
    { vehicleState = FETypes.OFFLINE,
      supportedTripTypes = [FETypes.EXCLUSIVE, FETypes.SHARED],
      maximumCapacity = fromMaybe 4 (mbVeh >>= (.capacity)),
      vehicleType = FETypes.VehicleType {category = mapVehicleCategory mbVeh}
    }

mapVehicleCategory :: Maybe DVeh.Vehicle -> FETypes.VehicleCategory
mapVehicleCategory Nothing = FETypes.UNKNOWN_VEHICLE_CATEGORY
mapVehicleCategory (Just veh) = case DVV.castVehicleVariantToVehicleCategory veh.variant of
  DVC.CAR -> FETypes.TAXI
  DVC.MOTORCYCLE -> FETypes.TWO_WHEELER
  DVC.AUTO_CATEGORY -> FETypes.AUTO
  DVC.TRUCK -> FETypes.TRUCK
  DVC.TOTO -> FETypes.AUTO
  _ -> FETypes.UNKNOWN_VEHICLE_CATEGORY

bookingToTripType :: DRB.Booking -> FETypes.TripType
bookingToTripType _booking = FETypes.EXCLUSIVE

bookingToNumberOfPassengers :: DRB.Booking -> Maybe Int
bookingToNumberOfPassengers _booking = Nothing

notifyTripStatus :: FleetEngineFlow m r => Id DMOC.MerchantOperatingCity -> Id SRide.Ride -> FETypes.TripStatus -> m ()
notifyTripStatus merchantOpCityId rideId status =
  withFleetEngine merchantOpCityId $ \providerId token baseUrl -> do
    logInfo $ "FleetEngine: updateTripStatus provider=" <> providerId <> " tripId=" <> rideId.getId <> " status=" <> show status
    -- Bypasses FEClient.updateTripStatus (which void's the Maybe) so retry-wrapper callers can catch and enqueue.
    result <- FEClient.updateTrip (Just merchantOpCityId.getId) baseUrl providerId token rideId.getId "tripStatus" (FETypes.emptyTrip {FETypes.tripStatus = Just status})
    when (isNothing result) $
      throwError (InternalError $ "FleetEngine updateTripStatus returned no body for ride " <> rideId.getId <> " status " <> show status)

notifyDriverArrivedInternal :: FleetEngineFlow m r => DRB.Booking -> SRide.Ride -> m ()
notifyDriverArrivedInternal booking ride = notifyTripStatus booking.merchantOperatingCityId ride.id FETypes.ARRIVED_AT_PICKUP

-- Trips with intermediates must transition ENROUTE_TO_INTERMEDIATE_DESTINATION first (per FE multi-destination docs).
notifyRideStartedInternal :: FleetEngineFlow m r => DRB.Booking -> SRide.Ride -> m ()
notifyRideStartedInternal booking ride =
  withFleetEngine booking.merchantOperatingCityId $ \providerId token baseUrl -> do
    stops <- QLM.getLatestStopsByEntityId ride.id.getId
    if null stops
      then do
        logInfo $ "FleetEngine: rideStarted (enroute to dropoff) provider=" <> providerId <> " tripId=" <> ride.id.getId
        -- Bypass FEClient.updateTripStatus (silent m ()) so caller can catch and retry.
        result <-
          FEClient.updateTrip (Just booking.merchantOperatingCityId.getId) baseUrl providerId token ride.id.getId "tripStatus" $
            FETypes.emptyTrip {tripStatus = Just FETypes.ENROUTE_TO_DROPOFF}
        when (isNothing result) $
          throwError (InternalError $ "FleetEngine rideStarted (enroute to dropoff) returned no body for ride " <> ride.id.getId)
      else do
        mbVersion <- Redis.safeGet (intermediateDestinationsVersionKey ride.id)
        logInfo $ "FleetEngine: rideStarted (enroute to intermediate, index=0) provider=" <> providerId <> " tripId=" <> ride.id.getId
        result <-
          FEClient.updateTrip (Just booking.merchantOperatingCityId.getId) baseUrl providerId token ride.id.getId "tripStatus,intermediateDestinationIndex" $
            FETypes.emptyTrip
              { tripStatus = Just FETypes.ENROUTE_TO_INTERMEDIATE_DESTINATION,
                intermediateDestinationIndex = Just 0,
                intermediateDestinationsVersion = mbVersion
              }
        when (isNothing result) $
          throwError (InternalError $ "FleetEngine rideStarted (enroute to intermediate) returned no body for ride " <> ride.id.getId)

notifyDriverArrived :: FleetEngineRetryFlow m r => DRB.Booking -> SRide.Ride -> m ()
notifyDriverArrived booking ride =
  withRetry "notifyDriverArrived" (Just booking.providerId) booking.merchantOperatingCityId FEOpDriverArrived ride.id Nothing Nothing Nothing $
    notifyDriverArrivedInternal booking ride

notifyRideStarted :: FleetEngineRetryFlow m r => DRB.Booking -> SRide.Ride -> m ()
notifyRideStarted booking ride =
  withRetry "notifyRideStarted" (Just booking.providerId) booking.merchantOperatingCityId FEOpRideStarted ride.id Nothing Nothing Nothing $
    notifyRideStartedInternal booking ride

-- | Constraints required to enqueue a retry job on failure.
-- Combines FleetEngineFlow (for FE HTTP calls) + SchedulerJobFlow (for createJobIn).
type FleetEngineRetryFlow m r = (FleetEngineFlow m r, Alloc.SchedulerJobFlow r)

-- | Enqueue a delayed retry of a FE notification. The retry handler self-enqueues
-- subsequent attempts (Pattern B) up to 'feRetryMaxAttempts', so this is called from
-- notify wrappers (attemptCount=1) and from the handler itself (attemptCount=n+1).
enqueueFleetEngineRetry ::
  FleetEngineRetryFlow m r =>
  Maybe (Id DM.Merchant) ->
  Id DMOC.MerchantOperatingCity ->
  FleetEngineRetryOperation ->
  Id SRide.Ride ->
  Maybe LatLong ->
  Maybe [LatLong] ->
  Maybe Int ->
  Int -> -- attemptCount
  m ()
enqueueFleetEngineRetry mbMerchantId mocId op rideId mbLL mbStops mbIdx attempt =
  createJobIn @_ @'FleetEngineRetry mbMerchantId (Just mocId) feRetryDelay $
    FleetEngineRetryJobData
      { merchantOperatingCityId = mocId,
        operation = op,
        rideId = rideId,
        mbLatLong = mbLL,
        mbStops = mbStops,
        mbStopIndex = mbIdx,
        attemptCount = Just attempt
      }

-- | Fixed 60-second gap between attempts (10 attempts * 60s ~ 10 min retry horizon).
feRetryDelay :: NominalDiffTime
feRetryDelay = 60

-- | Hard cap on total attempts. After this many failures the handler logs and terminates.
feRetryMaxAttempts :: Int
feRetryMaxAttempts = 5

-- | Runs the notify body and enqueues a retry job on any exception.
withRetry ::
  FleetEngineRetryFlow m r =>
  Text ->
  Maybe (Id DM.Merchant) ->
  Id DMOC.MerchantOperatingCity ->
  FleetEngineRetryOperation ->
  Id SRide.Ride ->
  Maybe LatLong ->
  Maybe [LatLong] ->
  Maybe Int ->
  m () ->
  m ()
withRetry opLabel mbMerchantId mocId op rideId mbLL mbStops mbIdx action = do
  result <- try action
  case result of
    Right () -> pure ()
    Left (e :: SomeException) -> do
      logError $ "FleetEngine: " <> opLabel <> " failed for ride " <> rideId.getId <> ": " <> T.pack (show e) <> ". Enqueueing retry (attempt 1)."
      enqueueFleetEngineRetry mbMerchantId mocId op rideId mbLL mbStops mbIdx 1

notifyRideCompleted :: FleetEngineRetryFlow m r => DRB.Booking -> SRide.Ride -> m ()
notifyRideCompleted booking ride =
  withRetry "notifyRideCompleted" (Just booking.providerId) booking.merchantOperatingCityId FEOpCompleteTrip ride.id Nothing Nothing Nothing $
    notifyTripStatus booking.merchantOperatingCityId ride.id FETypes.COMPLETE

notifyTripCancelled :: FleetEngineRetryFlow m r => Id DMOC.MerchantOperatingCity -> Id SRide.Ride -> m ()
notifyTripCancelled merchantOpCityId rideId =
  withRetry "notifyTripCancelled" Nothing merchantOpCityId FEOpCancelTrip rideId Nothing Nothing Nothing $
    notifyTripStatus merchantOpCityId rideId FETypes.CANCELED

notifyDropoffChangedInternal :: FleetEngineFlow m r => Id DMOC.MerchantOperatingCity -> Id SRide.Ride -> LatLong -> m ()
notifyDropoffChangedInternal merchantOpCityId rideId newDrop =
  withFleetEngine merchantOpCityId $ \providerId token baseUrl -> do
    logInfo $ "FleetEngine: updateDropoff provider=" <> providerId <> " tripId=" <> rideId.getId
    let newDropTL = FETypes.TerminalLocation {point = FETypes.LatLng {latitude = newDrop.lat, longitude = newDrop.lon}}
    result <-
      FEClient.updateTrip (Just merchantOpCityId.getId) baseUrl providerId token rideId.getId "dropoffPoint" $
        FETypes.emptyTrip {dropoffPoint = Just newDropTL}
    when (isNothing result) $
      throwError (InternalError $ "FleetEngine updateDropoff returned no body for ride " <> rideId.getId)

notifyDropoffChanged :: FleetEngineRetryFlow m r => Id DMOC.MerchantOperatingCity -> Id SRide.Ride -> LatLong -> m ()
notifyDropoffChanged merchantOpCityId rideId newDrop =
  withRetry "notifyDropoffChanged" Nothing merchantOpCityId FEOpDropoffChanged rideId (Just newDrop) Nothing Nothing $
    notifyDropoffChangedInternal merchantOpCityId rideId newDrop

-- | Only valid while trip is ENROUTE_TO_PICKUP; Fleet Engine rejects after ARRIVED_AT_PICKUP.
notifyPickupChangedInternal :: FleetEngineFlow m r => Id DMOC.MerchantOperatingCity -> Id SRide.Ride -> LatLong -> m ()
notifyPickupChangedInternal merchantOpCityId rideId newPickup =
  withFleetEngine merchantOpCityId $ \providerId token baseUrl -> do
    logInfo $ "FleetEngine: updatePickup provider=" <> providerId <> " tripId=" <> rideId.getId
    let newPickupTL = FETypes.TerminalLocation {point = FETypes.LatLng {latitude = newPickup.lat, longitude = newPickup.lon}}
    result <-
      FEClient.updateTrip (Just merchantOpCityId.getId) baseUrl providerId token rideId.getId "pickupPoint" $
        FETypes.emptyTrip {pickupPoint = Just newPickupTL}
    when (isNothing result) $
      throwError (InternalError $ "FleetEngine updatePickup returned no body for ride " <> rideId.getId)

notifyPickupChanged :: FleetEngineRetryFlow m r => Id DMOC.MerchantOperatingCity -> Id SRide.Ride -> LatLong -> m ()
notifyPickupChanged merchantOpCityId rideId newPickup =
  withRetry "notifyPickupChanged" Nothing merchantOpCityId FEOpPickupChanged rideId (Just newPickup) Nothing Nothing $
    notifyPickupChangedInternal merchantOpCityId rideId newPickup

-- | Cached Fleet Engine version token for intermediateDestinations optimistic-lock.
intermediateDestinationsVersionKey :: Id SRide.Ride -> Text
intermediateDestinationsVersionKey rideId = "fleetengine:trip:" <> rideId.getId <> ":iDestVersion"

isFleetEngineEnabled :: FleetEngineFlow m r => Id DMOC.MerchantOperatingCity -> m Bool
isFleetEngineEnabled merchantOpCityId = do
  mbCfg <- getFleetEngineCfg merchantOpCityId
  pure $ maybe False (\cfg -> cfg.enabled == Just True) mbCfg

-- | Peek the Fleet Engine trip's current @tripStatus@. Used to decide whether a
-- mid-ride stop addition should also atomically advance the index + status.
-- 'Nothing' when the status cannot be read (unconfigured city, NOT_FOUND,
-- transport failure, decode failure) — caller treats this as "unknown state"
-- and falls back to a non-advancing update.
getCurrentTripStatus :: FleetEngineFlow m r => Id DMOC.MerchantOperatingCity -> Id SRide.Ride -> m (Maybe FETypes.TripStatus)
getCurrentTripStatus merchantOpCityId rideId = do
  mbTrip <- withFleetEngineResult merchantOpCityId $ \providerId token baseUrl ->
    FEClient.getTrip (Just merchantOpCityId.getId) baseUrl providerId token rideId.getId
  pure (mbTrip >>= (.tripStatus))

notifyStopsChangedInternal :: FleetEngineFlow m r => Id DMOC.MerchantOperatingCity -> Id SRide.Ride -> [LatLong] -> m ()
notifyStopsChangedInternal merchantOpCityId rideId stops =
  notifyStopsChangedInternalWithAdvance merchantOpCityId rideId stops Nothing

-- | Same as 'notifyStopsChangedInternal' but can atomically advance
-- @intermediateDestinationIndex@ + @tripStatus@ in the same mutation. Used when
-- a stop is added after the driver has already arrived at (or passed) the
-- previous stop — Fleet Engine would otherwise be stuck in
-- ARRIVED_AT_INTERMEDIATE_DESTINATION / ENROUTE_TO_DROPOFF with a stale index.
notifyStopsChangedInternalWithAdvance ::
  FleetEngineFlow m r =>
  Id DMOC.MerchantOperatingCity ->
  Id SRide.Ride ->
  [LatLong] ->
  Maybe (Int, FETypes.TripStatus) ->
  m ()
notifyStopsChangedInternalWithAdvance merchantOpCityId rideId stops mbAdvance =
  withFleetEngine merchantOpCityId $ \providerId token baseUrl -> do
    mbVersion <- Redis.safeGet (intermediateDestinationsVersionKey rideId)
    let stopsTL = map (\ll -> FETypes.TerminalLocation {point = FETypes.LatLng {latitude = ll.lat, longitude = ll.lon}}) stops
    logInfo $ "FleetEngine: updateIntermediateDestinations provider=" <> providerId <> " tripId=" <> rideId.getId <> " count=" <> show (length stops)
    mbResp <-
      FEClient.updateTrip (Just merchantOpCityId.getId) baseUrl providerId token rideId.getId "intermediateDestinations" $
        FETypes.emptyTrip
          { intermediateDestinations = Just stopsTL,
            intermediateDestinationsVersion = mbVersion
          }
    when (isNothing mbResp) $
      throwError (InternalError $ "FleetEngine updateIntermediateDestinations returned no body for ride " <> rideId.getId)
    whenJust (mbResp >>= (.intermediateDestinationsVersion)) $ \newVersion ->
      Redis.setExp (intermediateDestinationsVersionKey rideId) newVersion (24 * 60 * 60)

notifyStopsChanged :: FleetEngineRetryFlow m r => Id DMOC.MerchantOperatingCity -> Id SRide.Ride -> [LatLong] -> m ()
notifyStopsChanged merchantOpCityId rideId stops =
  withRetry "notifyStopsChanged" Nothing merchantOpCityId FEOpStopsChanged rideId Nothing (Just stops) Nothing $
    notifyStopsChangedInternal merchantOpCityId rideId stops

-- Version goes in body but not in updateMask (per FE docs).
notifyStopArrivedInternal :: FleetEngineFlow m r => Id DMOC.MerchantOperatingCity -> Id SRide.Ride -> Int -> m ()
notifyStopArrivedInternal merchantOpCityId rideId stopIndex =
  withFleetEngine merchantOpCityId $ \providerId token baseUrl -> do
    mbVersion <- Redis.safeGet (intermediateDestinationsVersionKey rideId)
    logInfo $ "FleetEngine: stopArrived tripId=" <> rideId.getId <> " index=" <> show stopIndex
    result <-
      FEClient.updateTrip (Just merchantOpCityId.getId) baseUrl providerId token rideId.getId "tripStatus,intermediateDestinationIndex" $
        FETypes.emptyTrip
          { tripStatus = Just FETypes.ARRIVED_AT_INTERMEDIATE_DESTINATION,
            intermediateDestinationIndex = Just stopIndex,
            intermediateDestinationsVersion = mbVersion
          }
    when (isNothing result) $
      throwError (InternalError $ "FleetEngine stopArrived returned no body for ride " <> rideId.getId)

notifyStopArrived :: FleetEngineRetryFlow m r => Id DMOC.MerchantOperatingCity -> Id SRide.Ride -> Int -> m ()
notifyStopArrived merchantOpCityId rideId stopIndex =
  withRetry "notifyStopArrived" Nothing merchantOpCityId FEOpStopArrived rideId Nothing Nothing (Just stopIndex) $
    notifyStopArrivedInternal merchantOpCityId rideId stopIndex

-- Nothing = no more stops (drop is next); Just idx = enroute to the next intermediate at that FE index.
notifyStopDepartedInternal :: FleetEngineFlow m r => Id DMOC.MerchantOperatingCity -> Id SRide.Ride -> Maybe Int -> m ()
notifyStopDepartedInternal merchantOpCityId rideId mbNextIdx =
  withFleetEngine merchantOpCityId $ \providerId token baseUrl -> case mbNextIdx of
    Nothing -> do
      logInfo $ "FleetEngine: stopDeparted (enroute to dropoff) tripId=" <> rideId.getId
      -- Bypass FEClient.updateTripStatus (silent m ()) so caller can catch and retry.
      result <-
        FEClient.updateTrip (Just merchantOpCityId.getId) baseUrl providerId token rideId.getId "tripStatus" $
          FETypes.emptyTrip {tripStatus = Just FETypes.ENROUTE_TO_DROPOFF}
      when (isNothing result) $
        throwError (InternalError $ "FleetEngine stopDeparted (to dropoff) returned no body for ride " <> rideId.getId)
    Just nextIdx -> do
      mbVersion <- Redis.safeGet (intermediateDestinationsVersionKey rideId)
      logInfo $ "FleetEngine: stopDeparted (enroute to intermediate) tripId=" <> rideId.getId <> " nextIndex=" <> show nextIdx
      result <-
        FEClient.updateTrip (Just merchantOpCityId.getId) baseUrl providerId token rideId.getId "tripStatus,intermediateDestinationIndex" $
          FETypes.emptyTrip
            { tripStatus = Just FETypes.ENROUTE_TO_INTERMEDIATE_DESTINATION,
              intermediateDestinationIndex = Just nextIdx,
              intermediateDestinationsVersion = mbVersion
            }
      when (isNothing result) $
        throwError (InternalError $ "FleetEngine stopDeparted (to intermediate) returned no body for ride " <> rideId.getId)

notifyStopDeparted :: FleetEngineRetryFlow m r => Id DMOC.MerchantOperatingCity -> Id SRide.Ride -> Maybe Int -> m ()
notifyStopDeparted merchantOpCityId rideId mbNextIdx =
  withRetry "notifyStopDeparted" Nothing merchantOpCityId FEOpStopDeparted rideId Nothing Nothing mbNextIdx $
    notifyStopDepartedInternal merchantOpCityId rideId mbNextIdx
