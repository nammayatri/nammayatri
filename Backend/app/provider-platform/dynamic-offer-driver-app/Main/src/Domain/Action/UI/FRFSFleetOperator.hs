module Domain.Action.UI.FRFSFleetOperator
  ( getV2FrfsRoute,
    getV2FrfsTripRouteManifest,
    postFrfsFleetOperatorTripAction,
    postFrfsFleetOperatorTripAction',
    postFrfsFleetOperatorCurrentOperation,
    postFrfsFleetOperatorCurrentOperation',
    postFrfsFleetOperatorActiveManifest,
    getV2FrfsBusTripSchedule,
    postFrfsFleetOperatorReportIncident,
    postFrfsFleetOperatorSubmitInspection,
    postFrfsFleetOperatorMarkAttendance,
    postFrfsFleetOperatorAttendanceHistory,
    postFrfsFleetOperatorIssueOnboardTickets,
    postFrfsFleetOperatorVoidOnboardTickets,
    postFrfsFleetOperatorOnboardDutyPack,
    postFrfsFleetOperatorCreateOnboardUpiSale,
    postFrfsFleetOperatorOnboardUpiSaleStatus,
  )
where

import API.Types.UI.FRFSFleetOperator
import BecknV2.FRFS.Enums (VehicleCategory (..))
import qualified Data.ByteString as BS
import qualified Data.HashMap.Strict as HashMap
import qualified Data.Map as M
import Data.Text (unpack)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (NominalDiffTime, diffUTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import qualified Data.UUID as UUID
import qualified Data.UUID.V5 as UUIDV5
import qualified Domain.Types.Extra.MerchantServiceConfig as DMSC
import Domain.Types.FleetOperatorIncidentType (FleetOperatorIncidentType (..), toBmsAlertType)
import Domain.Types.FleetOperatorTripAction (FleetOperatorTripAction (..))
import Domain.Types.IntegratedBPPConfig (PlatformType (..))
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Message as DMessage
import qualified Domain.Types.MessageReport as DMessageReport
import qualified Domain.Types.Person
import Domain.Types.TranslationKeys (DriverPushKey (..))
import Environment (Flow)
import qualified Environment as Fields
import EulerHS.Prelude hiding (id, unpack)
import qualified Kernel.External.Maps.Google.MapsClient.Types as Fields
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.External.MultiModal.Utils (decode)
import qualified Kernel.External.Notification.FCM.Types as FCM
import Kernel.Prelude (BaseUrl, listToMaybe)
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Types.APISuccess (APISuccess (..))
import qualified Kernel.Types.Beckn.Context
import Kernel.Types.Common (Meters (..), Minutes (..), Seconds (..))
import Kernel.Types.Error (AuthError (AccessDenied), MerchantError (MerchantOperatingCityNotFound), PersonError (..))
import Kernel.Types.Id (Id (..), cast, getId)
import Kernel.Types.TimeBound (TimeBound (..))
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common (fork, fromMaybeM, generateGUID, getCurrentTime, highPrecMetersToMeters, logError, logInfo, logWarning, throwError, withTryCatch)
import qualified Lib.BmsBackend.Flow as BmsFlow
import qualified Lib.BmsBackend.Types as BmsTypes
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.GtfsDataServer.Domain.Types.RouteStopMapping as Fields
import qualified Lib.GtfsDataServer.Flow as NandiFlow
import Lib.GtfsDataServer.Types
import SharedLogic.CallBAPInternal (getFrfsTripManifest, notifyFrfsTripEnded, notifyFrfsTripStarted)
import qualified SharedLogic.CallBAPInternal as CallBAPInternal
import SharedLogic.IntegratedBPPConfig (findFirstIbppConfigByCityAndVehicle, findIntegratedBPPConfig, findMaybeIntegratedBPPConfig, getGimsBaseUrl)
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import Storage.ConfigPilot.Config.MerchantServiceConfig (MerchantServiceConfigDimensions (..))
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Message as MQuery
import qualified Storage.Queries.MessageReport as MRQuery
import qualified Storage.Queries.Person as QPerson
import Tools.Error (FRFSFleetOperatorTripActionError (..), GenericError (InternalError, InvalidRequest), MerchantError (MerchantServiceConfigNotFound))
import qualified Tools.Fields as Fields
import Tools.Metrics (incrementGenericMetrics')
import Tools.Notifications (buildMerchantPNContentWithFallback, mkNotifReq, notifyDriverOnEvents)

getV2FrfsRoute ::
  ( ( Maybe (Id Domain.Types.Person.Person),
      Id Domain.Types.Merchant.Merchant,
      Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Text ->
    Maybe Text ->
    Maybe Text ->
    Kernel.Types.Beckn.Context.City ->
    VehicleCategory ->
    Flow FRFSRouteAPI
  )
getV2FrfsRoute (_, _merchantId, merchantOpCityId) routeCode mbConfigId mbPlatformType _city vehicleType = do
  logInfo $ "FRFSFleetOperator: Fetching route for routeCode: " <> routeCode

  platformType <- case mbPlatformType of
    Nothing -> return APPLICATION
    Just txt -> case readMaybe (unpack txt) of
      Just pt -> return pt
      Nothing -> throwError $ InvalidRequest $ "Invalid platformType: " <> txt

  let vehicleCategoryText = show vehicleType

  integratedBPPConfig <-
    findIntegratedBPPConfig
      (Id <$> mbConfigId)
      merchantOpCityId
      vehicleCategoryText
      platformType

  route <- OTPRest.getRouteByRouteId integratedBPPConfig routeCode >>= fromMaybeM (InvalidRequest $ "Route not found: " <> routeCode)
  routeStops <- OTPRest.getRouteStopMappingByRouteCode routeCode integratedBPPConfig

  let serviceableStops = filter (\stop -> stop.timeBounds == Unbounded) routeStops
      stopsSortedBySequenceNumber = sortBy (compare `on` (\s -> s.sequenceNum)) serviceableStops
      firstStop = listToMaybe stopsSortedBySequenceNumber

  stops <-
    if isJust firstStop
      then do
        tripDetails <- OTPRest.getExampleTrip integratedBPPConfig route.id
        case tripDetails of
          Just tripInfo -> do
            let tripStops = tripInfo.stops
                stopSchedules = map (\stop -> Lib.GtfsDataServer.Types.StopSchedule stop.stopCode stop.scheduledArrival stop.scheduledDeparture stop.stopPosition) tripStops
                stopInfos = map (\stop -> Lib.GtfsDataServer.Types.StopInfo stop.stopId stop.stopCode (fromMaybe stop.stopCode stop.stopName) stop.stopPosition stop.lat stop.lon) tripStops
                hashmapSchedule = HashMap.fromList $ map (\stop -> (stop.stopCode, stop)) stopSchedules
                hashmapStop = HashMap.fromList $ map (\stop -> (stop.stopCode, stop)) stopInfos
            foldM
              ( \processedStops stop -> do
                  let stopSchedule = HashMap.lookup stop.stopCode hashmapSchedule
                      stopInfo = HashMap.lookup stop.stopCode hashmapStop
                  let (_, timeTakenToTravelUpcomingStop) =
                        case processedStops of
                          (nextStopSchedule, _) : _ ->
                            case (stopSchedule, nextStopSchedule) of
                              (Just currentSchedule, Just nextSchedule) ->
                                let delta = nextSchedule.arrivalTime - currentSchedule.arrivalTime
                                    adjustedDelta = if delta < 0 then delta + 86400 else delta
                                    validDelta =
                                      if adjustedDelta >= 0 && adjustedDelta <= 14400
                                        then Just adjustedDelta
                                        else Nothing
                                 in (stopSchedule, validDelta)
                              _ -> (stopSchedule, Nothing)
                          [] -> (stopSchedule, Just 0)
                  case stopInfo of
                    Just info ->
                      return $
                        ( stopSchedule,
                          FRFSStationAPI
                            { name = Just info.stopName,
                              code = info.stopCode,
                              routeCodes = Just [route.id],
                              lat = Just info.lat,
                              lon = Just info.lon,
                              timeTakenToTravelUpcomingStop = Seconds <$> timeTakenToTravelUpcomingStop,
                              stationType = Nothing,
                              sequenceNum = Just info.sequenceNum,
                              address = Nothing,
                              distance = Nothing,
                              color = Nothing,
                              towards = Nothing,
                              integratedBppConfigId = stop.integratedBppConfigId,
                              parentStopCode = Nothing
                            }
                        ) :
                        processedStops
                    Nothing -> return processedStops
              )
              []
              (reverse stopsSortedBySequenceNumber)
          Nothing -> return []
      else return []

  return $
    FRFSRouteAPI
      { code = route.id,
        shortName = fromMaybe "" route.shortName,
        longName = fromMaybe "" route.longName,
        startPoint = route.startPoint,
        endPoint = route.endPoint,
        totalStops = Just $ length stops,
        stops = Just $ map snd stops,
        timeBounds = Nothing,
        waypoints = route.encodedPolyline <&> decode <&> fmap (\point -> LatLong {lat = point.latitude, lon = point.longitude}),
        integratedBppConfigId = getId integratedBPPConfig.id
      }

-- | Get bus trip schedule (per-stop ETAs) directly from GIMS for a given waybill/trip/route.
-- Unlike the manifest above (proxied to rider-app), this hits GIMS' `bus-trip-schedule` endpoint
-- directly via OTPRest, the same way route/stop lookups do.
getV2FrfsBusTripSchedule ::
  ( ( Maybe (Id Domain.Types.Person.Person),
      Id Domain.Types.Merchant.Merchant,
      Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Text ->
    Int ->
    Text ->
    Flow BusTripScheduleResp
  )
getV2FrfsBusTripSchedule (_, _merchantId, merchantOpCityId) routeId tripNumber waybillNo = do
  logInfo $ "FRFSFleetOperator: Getting bus trip schedule for routeId: " <> routeId <> ", waybillNo: " <> waybillNo <> ", tripNumber: " <> show tripNumber
  integratedBPPConfig <-
    findFirstIbppConfigByCityAndVehicle
      merchantOpCityId
      (show BUS)
  schedules <- OTPRest.getBusTripSchedule integratedBPPConfig waybillNo tripNumber routeId
  return $ BusTripScheduleResp {schedules = map mkFleetBusTripSchedule schedules}
  where
    mkFleetBusTripSchedule :: BusScheduleDetail -> FleetBusTripSchedule
    mkFleetBusTripSchedule detail =
      FleetBusTripSchedule
        { eta = map mkFleetBusStopETA detail.eta,
          isActiveTrip = detail.is_active_trip,
          serviceTier = detail.service_tier,
          tripNumber = detail.trip_number,
          vehicleNo = detail.vehicle_no,
          waybillNo = detail.waybill_no
        }
    mkFleetBusStopETA :: BusStopETA -> FleetBusStopETA
    mkFleetBusStopETA e =
      FleetBusStopETA
        { arrivalTime = e.arrivalTime,
          arrivalTimeUnix = fromIntegral e.arrivalTimeUnix,
          etaSeconds = fromIntegral <$> e.etaSeconds,
          stopCode = e.stopCode,
          stopName = e.stopName
        }

frfsCurrentTripRedisKey :: Text -> Text -> Text
frfsCurrentTripRedisKey configId waybillNo = configId <> ":" <> waybillNo <> ":tripnumber"

-- | Get trip manifest - still proxied to rider-app (needs booking data)
getV2FrfsTripRouteManifest ::
  ( ( Maybe (Id Domain.Types.Person.Person),
      Id Domain.Types.Merchant.Merchant,
      Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Text ->
    Text ->
    Flow FRFSTripPassengerManifestResp
  )
getV2FrfsTripRouteManifest (mbPersonId, _merchantId, _merchantOpCityId) tripId routeId = do
  logInfo $ "FRFSFleetOperator: Getting trip manifest for tripId: " <> tripId <> ", routeId: " <> routeId
  -- Passenger names and phones: only a bus driver/conductor with a GIMS badge.
  void $ resolveEmployeeGimsAnchor mbPersonId >>= fromMaybeM AccessDenied
  fetchTripManifest tripId routeId

-- | Proxy to rider-app's internal manifest; callers must already have checked the caller is bus crew.
fetchTripManifest :: Text -> Text -> Flow FRFSTripPassengerManifestResp
fetchTripManifest tripId routeId = do
  bapInternal <- asks (.appBackendBapInternal)
  let riderAppUrl = bapInternal.url
      riderAppApiKey = bapInternal.apiKey
  getFrfsTripManifest riderAppApiKey riderAppUrl tripId routeId

-- | Mirrors rider-app's `makeTripIdFromWaybillNoAndTripNo` -- duplicated here since
-- provider-platform can't import across services.
makeTripIdFromWaybillNoAndTripNo :: Text -> Int -> Text
makeTripIdFromWaybillNoAndTripNo waybillNo tripNo = waybillNo <> "-" <> show tripNo

-- | Prefer the authenticated caller's own GIMS identity over whatever the request claims, so a
-- driver-initiated call can't act on GIMS as a different driver/conductor than the one it actually
-- authenticated as. Only kicks in when there's an authenticated Person with a GIMS badge token and a
-- bus driver/conductor role on file; dashboard calls (ops, not a driver) and anything else fall back
-- to whatever anchor the request itself supplied.
resolveEmployeeGimsAnchor :: Maybe (Id Domain.Types.Person.Person) -> Flow (Maybe GimsOperationAnchor)
resolveEmployeeGimsAnchor Nothing = pure Nothing
resolveEmployeeGimsAnchor (Just personId) = do
  mbPerson <- QPerson.findById personId
  pure $
    mbPerson >>= \person -> do
      token <- person.operatorBadgeToken
      case person.role of
        Domain.Types.Person.BUS_CONDUCTOR -> Just GimsOperationAnchor {gimsConductorId = Just token, gimsDriverId = Nothing, vehicleNumber = Nothing}
        Domain.Types.Person.BUS_DRIVER -> Just GimsOperationAnchor {gimsConductorId = Nothing, gimsDriverId = Just token, vehicleNumber = Nothing}
        _ -> Nothing

-- | Perform trip action (start, end, reset, rollback)
postFrfsFleetOperatorTripAction ::
  ( ( Maybe (Id Domain.Types.Person.Person),
      Id Domain.Types.Merchant.Merchant,
      Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    FleetOperatorTripActionReq ->
    Flow FleetOperatorTripActionResp
  )
postFrfsFleetOperatorTripAction ctx req = postFrfsFleetOperatorTripAction' ctx False req

-- | Dashboard-aware variant. `isDashboard = True` marks the call as originating from the operator
-- dashboard (already operator-authed by the dashboard layer), which skips the driver-only start/end
-- geofence + lead-time gates below -- a driver can never set this, so it can never bypass the gates.
postFrfsFleetOperatorTripAction' ::
  ( ( Maybe (Id Domain.Types.Person.Person),
      Id Domain.Types.Merchant.Merchant,
      Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Bool ->
    FleetOperatorTripActionReq ->
    Flow FleetOperatorTripActionResp
  )
postFrfsFleetOperatorTripAction' (mbPersonId, merchantId, merchantOpCityId) isDashboard req = do
  let FleetOperatorTripActionReq {action = act} = req
  integratedBPPConfig <-
    findFirstIbppConfigByCityAndVehicle
      merchantOpCityId
      (show BUS)
  baseUrl <- getGimsBaseUrl integratedBPPConfig
  mbDerivedAnchor <- if isDashboard then pure Nothing else resolveEmployeeGimsAnchor mbPersonId
  let gtfsId = DIBC.feedKey integratedBPPConfig
      anchor =
        fromMaybe
          GimsOperationAnchor
            { gimsConductorId = req.gimsConductorId,
              gimsDriverId = req.gimsDriverId,
              vehicleNumber = req.vehicleNumber
            }
          mbDerivedAnchor
  gimsOps <- NandiFlow.gimsCurrentOperation baseUrl gtfsId anchor
  let GimsCurrentOperationResp {waybill_no = wbNo, number_of_trips = numTrips, trip_numbers = mbTripNums} = gimsOps
      -- Real (non-dead / non-inactive) trip_numbers in order, e.g. [1,3,4,6,7]. GIMS already
      -- iterated & filtered these; we index into the list so dead trips are skipped. Fall back
      -- to a contiguous range on old GTFS builds that don't send trip_numbers.
      tripNums = fromMaybe [1 .. numTrips] mbTripNums
      configId = getId integratedBPPConfig.id
      redisKey = frfsCurrentTripRedisKey configId wbNo
  now <- getCurrentTime
  let epochNow = round (utcTimeToPOSIXSeconds now * 1000) :: Int64
  logInfo $ "FRFSFleetOperator: Trip action - " <> show act
  result <- case act of
    -- Only start/end use the per-city geofence/lead-time knobs, so the config is fetched inside those
    -- branches; reset/rollback stay fully independent of any transporter-config read. Non-fatal
    -- (Maybe) so the start/end checks fail open when it's absent.
    TripStart -> do
      mbTransporterConfig <- getTransporterConfig
      handleTripStart integratedBPPConfig mbTransporterConfig baseUrl gtfsId anchor tripNums redisKey epochNow wbNo
    TripEnd -> do
      mbTransporterConfig <- getTransporterConfig
      handleTripEnd integratedBPPConfig mbTransporterConfig baseUrl gtfsId anchor redisKey epochNow tripNums wbNo
    TripReset -> handleTripReset baseUrl gtfsId anchor redisKey tripNums wbNo
    TripRollback -> handleTripRollback baseUrl gtfsId anchor redisKey epochNow tripNums wbNo
  -- Ops-initiated change the driver's own app has no other way of hearing about; a driver's own
  -- action never sets isDashboard, so this can't notify a driver about their own tap.
  when isDashboard $ notifyDriverOfTripChange merchantId req gimsOps
  pure result
  where
    getTransporterConfig = getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
    handleTripStart integratedBPPConfig mbTransporterConfig baseUrl gtfsId anchor tripNums redisKey epochNow wbNo = do
      let lockKey = redisKey <> ":lock"
      lockAcquired <- Hedis.setNxExpire lockKey 30 ("1" :: Text)
      unless lockAcquired $ do
        logError $ "FRFSFleetOperator: Could not acquire lock for trip start - " <> redisKey
        throwError $ TripActionLockNotAcquired "start" wbNo req.vehicleNumber
      mbCurrentTrip <- Hedis.get redisKey
      let currentTrip = fromMaybe 0 (mbCurrentTrip :: Maybe Int)
      -- Next real trip_number strictly after the current one (dead trips are absent from tripNums).
      case listToMaybe (filter (> currentTrip) tripNums) of
        Nothing -> do
          void $ Hedis.del lockKey
          throwError $ NoMoreTripsAvailable wbNo req.vehicleNumber
        Just nextTrip -> do
          let GimsOperationAnchor {gimsConductorId = ct, gimsDriverId = dt, vehicleNumber = vn} = anchor
          flip finally (void $ Hedis.del lockKey) $ do
            -- Enforcement gates (geofence + 20-min lead time) before committing the start to GIMS.
            -- Fail-open: skipped + logged when config / route / location / schedule is unavailable.
            -- Skipped entirely for dashboard-operator calls (isDashboard), which are already operator-authed.
            withTripRouteChecks isDashboard mbTransporterConfig baseUrl gtfsId anchor "start" currentTrip nextTrip $ \tc routeId -> do
              validateStartLeadTime integratedBPPConfig wbNo req.vehicleNumber nextTrip routeId (fromMaybe (Minutes 20) tc.tripStartLeadTime)
              mbFirstStop <- boundaryStopPoint integratedBPPConfig routeId True
              validateWithinRadius "start" wbNo req.vehicleNumber req.location mbFirstStop (fromMaybe (Meters 500) tc.tripStartGeofenceRadius)
            void $
              NandiFlow.gimsTripAction
                baseUrl
                gtfsId
                GimsTripActionReq
                  { action = GimsTripActionStart,
                    tripNumber = Just nextTrip,
                    timestamp = Just epochNow,
                    gimsConductorId = ct,
                    gimsDriverId = dt,
                    vehicleNumber = vn
                  }
            Hedis.setExp redisKey nextTrip 172800
            logInfo $ "FRFSFleetOperator: Trip start successful - trip " <> show nextTrip
            -- Forked so a slow/failed rider-app call never blocks the conductor's start.
            fork "NotifyRiderFrfsTripStarted" $ do
              bapInternal <- asks (.appBackendBapInternal)
              void $ notifyFrfsTripStarted bapInternal.apiKey bapInternal.url (makeTripIdFromWaybillNoAndTripNo wbNo nextTrip)
            return $
              FleetOperatorTripActionResp
                { currentTripNumber = nextTrip,
                  hasUpcomingTrips = not (null (filter (> nextTrip) tripNums))
                }

    handleTripEnd integratedBPPConfig mbTransporterConfig baseUrl gtfsId anchor redisKey epochNow tripNums wbNo = do
      let lockKey = redisKey <> ":lock"
      lockAcquired <- Hedis.setNxExpire lockKey 30 ("1" :: Text)
      unless lockAcquired $ do
        logError $ "FRFSFleetOperator: Could not acquire lock for trip end - " <> redisKey
        throwError $ TripActionLockNotAcquired "end" wbNo req.vehicleNumber
      mbCurrentTrip <- Hedis.get redisKey
      let currentTrip = fromMaybe 0 (mbCurrentTrip :: Maybe Int)
      when (currentTrip == 0) $ do
        void $ Hedis.del lockKey
        throwError $ NoActiveTripToEnd wbNo req.vehicleNumber
      let GimsOperationAnchor {gimsConductorId = ct, gimsDriverId = dt, vehicleNumber = vn} = anchor
      flip finally (void $ Hedis.del lockKey) $ do
        -- Geofence gate (distance to last stop) before committing the end to GIMS. Fail-open:
        -- skipped + logged when config / route / location is unavailable. Skipped entirely for
        -- dashboard-operator calls (isDashboard), which are already operator-authed.
        withTripRouteChecks isDashboard mbTransporterConfig baseUrl gtfsId anchor "end" currentTrip currentTrip $ \tc routeId -> do
          mbLastStop <- boundaryStopPoint integratedBPPConfig routeId False
          validateWithinRadius "end" wbNo req.vehicleNumber req.location mbLastStop (fromMaybe (Meters 1000) tc.tripEndGeofenceRadius)
        void $
          NandiFlow.gimsTripAction
            baseUrl
            gtfsId
            GimsTripActionReq
              { action = GimsTripActionEnd,
                tripNumber = Just currentTrip,
                timestamp = Just epochNow,
                gimsConductorId = ct,
                gimsDriverId = dt,
                vehicleNumber = vn
              }
        logInfo $ "FRFSFleetOperator: Trip end successful - trip " <> show currentTrip
        fork "NotifyRiderFrfsTripEnded" $ do
          bapInternal <- asks (.appBackendBapInternal)
          void $ notifyFrfsTripEnded bapInternal.apiKey bapInternal.url (makeTripIdFromWaybillNoAndTripNo wbNo currentTrip)
        return $
          FleetOperatorTripActionResp
            { currentTripNumber = currentTrip,
              hasUpcomingTrips = not (null (filter (> currentTrip) tripNums))
            }

    handleTripReset baseUrl gtfsId anchor redisKey tripNums wbNo = do
      let lockKey = redisKey <> ":lock"
      lockAcquired <- Hedis.setNxExpire lockKey 30 ("1" :: Text)
      unless lockAcquired $ do
        logError $ "FRFSFleetOperator: Could not acquire lock for trip reset - " <> redisKey
        throwError $ TripActionLockNotAcquired "reset" wbNo req.vehicleNumber
      let GimsOperationAnchor {gimsConductorId = ct, gimsDriverId = dt, vehicleNumber = vn} = anchor
      flip finally (void $ Hedis.del lockKey) $ do
        void $
          NandiFlow.gimsTripAction
            baseUrl
            gtfsId
            GimsTripActionReq
              { action = GimsTripActionReset,
                tripNumber = Nothing,
                timestamp = Nothing,
                gimsConductorId = ct,
                gimsDriverId = dt,
                vehicleNumber = vn
              }
        void $ Hedis.del redisKey
        return $
          FleetOperatorTripActionResp
            { currentTripNumber = 0,
              hasUpcomingTrips = not (null tripNums)
            }

    handleTripRollback baseUrl gtfsId anchor redisKey epochNow tripNums wbNo = do
      let lockKey = redisKey <> ":lock"
      lockAcquired <- Hedis.setNxExpire lockKey 30 ("1" :: Text)
      unless lockAcquired $ do
        logError $ "FRFSFleetOperator: Could not acquire lock for trip rollback - " <> redisKey
        throwError $ TripActionLockNotAcquired "rollback" wbNo req.vehicleNumber
      mbCurrentTrip <- Hedis.get redisKey
      let currentTrip = fromMaybe 0 (mbCurrentTrip :: Maybe Int)
      -- Previous real trip_number strictly before the current one (largest tripNum < currentTrip).
      case listToMaybe (reverse (filter (< currentTrip) tripNums)) of
        Nothing -> do
          void $ Hedis.del lockKey
          throwError $ NoTripToRollback wbNo req.vehicleNumber
        Just rolledBackTrip -> do
          let GimsOperationAnchor {gimsConductorId = ct, gimsDriverId = dt, vehicleNumber = vn} = anchor
          flip finally (void $ Hedis.del lockKey) $ do
            void $
              NandiFlow.gimsTripAction
                baseUrl
                gtfsId
                GimsTripActionReq
                  { action = GimsTripActionStart,
                    tripNumber = Just rolledBackTrip,
                    timestamp = Just epochNow,
                    gimsConductorId = ct,
                    gimsDriverId = dt,
                    vehicleNumber = vn
                  }
            Hedis.setExp redisKey rolledBackTrip 172800
            logInfo $ "FRFSFleetOperator: Trip rollback successful - trip " <> show rolledBackTrip
            return $
              FleetOperatorTripActionResp
                { currentTripNumber = rolledBackTrip,
                  hasUpcomingTrips = not (null (filter (> rolledBackTrip) tripNums))
                }

-- | Best-effort notify: on a dashboard-initiated trip action, ping both the driver's and the
-- conductor's phones -- a bus can have both assigned at once, so this can't just pick one -- so
-- their apps can refresh immediately instead of waiting for the next poll. Resolves each via
-- whichever GIMS token is available -- the request's own, or GIMS's own resolved waybill row
-- (covers vehicle-only dashboard calls that never supplied a driver/conductor token). Fails open
-- per person: a missing token, an unmatched Person, or a send failure only logs -- it must never
-- break the trip action.
notifyDriverOfTripChange :: Id Domain.Types.Merchant.Merchant -> FleetOperatorTripActionReq -> GimsCurrentOperationResp -> Flow ()
notifyDriverOfTripChange merchantId req gimsOps =
  fork "NotifyDriverFrfsTripChanged" $ do
    notifyByToken (req.gimsDriverId <|> gimsOps.gimsDriverId)
    notifyByToken (req.gimsConductorId <|> gimsOps.gimsConductorId)
  where
    notifyByToken Nothing = pure ()
    notifyByToken mbToken = do
      mbDriver <- QPerson.findByOperatorBadgeTokenAndMerchantId mbToken merchantId
      case mbDriver of
        Nothing -> logWarning "FRFSFleetOperator: dashboard trip-action notify skipped - no matching driver/conductor for token"
        Just driver -> do
          content <- buildMerchantPNContentWithFallback driver.merchantOperatingCityId driver.language DriverPush_FrfsTrip_Updated [] ("Trip updated", "Your trip was updated. Tap to refresh.")
          notifyDriverOnEvents
            driver.merchantOperatingCityId
            driver.id
            driver.deviceToken
            (mkNotifReq driver.id.getId content)
            FCM.TRIP_UPDATED

-- | Get current operation details
postFrfsFleetOperatorCurrentOperation ::
  ( ( Maybe (Id Domain.Types.Person.Person),
      Id Domain.Types.Merchant.Merchant,
      Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    FleetOperatorCurrentOperationReq ->
    Flow FleetOperatorCurrentOperationResp
  )
postFrfsFleetOperatorCurrentOperation ctx req = postFrfsFleetOperatorCurrentOperation' ctx False req

-- | Dashboard-aware variant. `isDashboard = True` marks the call as originating
-- from the operator dashboard so future driver-only gates can be overridden.
postFrfsFleetOperatorCurrentOperation' ::
  ( ( Maybe (Id Domain.Types.Person.Person),
      Id Domain.Types.Merchant.Merchant,
      Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    Bool ->
    FleetOperatorCurrentOperationReq ->
    Flow FleetOperatorCurrentOperationResp
  )
postFrfsFleetOperatorCurrentOperation' (mbPersonId, _merchantId, merchantOpCityId) isDashboard req = do
  logInfo "FRFSFleetOperator: Current operation"
  integratedBPPConfig <-
    findFirstIbppConfigByCityAndVehicle
      merchantOpCityId
      (show BUS)
  baseUrl <- getGimsBaseUrl integratedBPPConfig
  mbDerivedAnchor <- if isDashboard then pure Nothing else resolveEmployeeGimsAnchor mbPersonId
  let gtfsId = DIBC.feedKey integratedBPPConfig
      anchor =
        fromMaybe
          GimsOperationAnchor
            { gimsConductorId = req.gimsConductorId,
              gimsDriverId = req.gimsDriverId,
              vehicleNumber = req.vehicleNumber
            }
          mbDerivedAnchor
  gimsOps <- NandiFlow.gimsCurrentOperation baseUrl gtfsId anchor
  let configId = getId integratedBPPConfig.id
      redisKey = frfsCurrentTripRedisKey configId gimsOps.waybill_no
  mbPrevTrip <- Hedis.get redisKey
  let prevTrip = fromMaybe 0 (mbPrevTrip :: Maybe Int)
  tripResp <-
    NandiFlow.gimsCurrentTripDetails
      baseUrl
      gtfsId
      GimsCurrentTripDetailsReq
        { previousTripNumber = prevTrip,
          gimsConductorId = anchor.gimsConductorId,
          gimsDriverId = anchor.gimsDriverId,
          vehicleNumber = anchor.vehicleNumber
        }
  let GimsCurrentTripDetailsResp {waybillNo = wNo, vehicleNumber = vNum, gimsConductorId = cToken, gimsDriverId = dToken, history = hist, current = curr, upcoming = upc} = tripResp
  return $
    FleetOperatorCurrentOperationResp
      { waybillNo = wNo,
        vehicleNumber = vNum,
        gtfsId = gtfsId,
        gimsConductorId = cToken,
        gimsDriverId = dToken,
        history = map transformTripInfo hist,
        current = transformTripInfo <$> curr,
        upcoming = map transformTripInfo upc
      }
  where
    transformTripInfo :: GimsTripInfo -> OperatorTripInfo
    transformTripInfo (GimsTripInfo {duty_date = dd, end_time = et, is_active_trip = iat, route_id = rid, route_name = rn, route_number = rnum, start_time = st, trip_number = tn}) =
      OperatorTripInfo
        { dutyDate = dd,
          endTime = et,
          isActiveTrip = iat,
          routeId = rid,
          routeName = rn,
          routeNumber = rnum,
          startTime = st,
          tripNumber = tn
        }

-- | Resolve the caller's own currently active trip and return its manifest in the same call -- no
-- client-supplied tripId needed to know what to poll, and no client-supplied GIMS identity either:
-- the driver calling this is always resolved server-side from the authenticated session, via
-- `resolveEmployeeGimsAnchor`; only bus drivers/conductors with a badge token get a manifest. Falls back
-- to the client's own last-known tripId/routeId whenever GIMS can't resolve the active trip, so a GIMS
-- blip degrades to stale-but-working rather than losing the passenger list.
postFrfsFleetOperatorActiveManifest ::
  ( ( Maybe (Id Domain.Types.Person.Person),
      Id Domain.Types.Merchant.Merchant,
      Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    FRFSActiveManifestReq ->
    Flow FRFSActiveManifestResp
  )
postFrfsFleetOperatorActiveManifest (mbPersonId, _merchantId, merchantOpCityId) req = do
  logInfo "FRFSFleetOperator: Active manifest"
  anchor <- resolveEmployeeGimsAnchor mbPersonId >>= fromMaybeM AccessDenied
  integratedBPPConfig <-
    findFirstIbppConfigByCityAndVehicle
      merchantOpCityId
      (show BUS)
  baseUrl <- getGimsBaseUrl integratedBPPConfig
  let gtfsId = DIBC.feedKey integratedBPPConfig
  mbActiveTrip <- NandiFlow.gimsActiveTrip baseUrl gtfsId anchor
  let (mbTripId, mbRouteId) = case mbActiveTrip of
        Just activeTrip ->
          ( makeTripIdFromWaybillNoAndTripNo activeTrip.waybill_no <$> activeTrip.active_trip_number,
            activeTrip.route_id
          )
        Nothing -> (req.tripId, req.routeId)
  mbManifest <- case (mbTripId, mbRouteId) of
    (Just tripId, Just routeId) -> Just <$> fetchTripManifest tripId routeId
    _ -> pure Nothing
  pure
    FRFSActiveManifestResp
      { tripId = mbTripId,
        routeId = mbRouteId,
        manifest = maybe [] (.manifest) mbManifest
      }

-- | Shared scaffold for the start/end enforcement gates: when the config is present and the trip's
-- route resolves, hand (config, routeId) to @runChecks@; otherwise fail open with a skip-log at the
-- first missing step. Polymorphic in the config so it needs no TransporterConfig import; the concrete
-- type is pinned by the @mbConfig@ argument at each call site.
withTripRouteChecks ::
  Bool ->
  Maybe cfg ->
  BaseUrl ->
  Text ->
  GimsOperationAnchor ->
  Text ->
  Int ->
  Int ->
  (cfg -> Text -> Flow ()) ->
  Flow ()
withTripRouteChecks bypassChecks mbConfig baseUrl gtfsId anchor label previousTripNumber targetTripNumber runChecks
  | bypassChecks = logInfo $ "FRFSFleetOperator: trip " <> label <> " checks bypassed - dashboard operator action"
  | otherwise =
    case mbConfig of
      Nothing -> logWarning $ "FRFSFleetOperator: trip " <> label <> " checks skipped - TransporterConfig not found"
      Just cfg -> do
        mbRouteId <- resolveTripRouteId baseUrl gtfsId anchor previousTripNumber targetTripNumber
        case mbRouteId of
          Nothing -> logWarning $ "FRFSFleetOperator: trip " <> label <> " checks skipped - could not resolve route for trip"
          Just routeId -> runChecks cfg routeId

-- | Resolve the route_id of a specific trip via currentTripDetails (which carries per-trip route_id,
-- unlike the cheaper currentOperation). Returns Nothing (caller fails open) when it can't be found.
resolveTripRouteId :: BaseUrl -> Text -> GimsOperationAnchor -> Int -> Int -> Flow (Maybe Text)
resolveTripRouteId baseUrl gtfsId anchor previousTripNumber targetTripNumber = do
  resp <-
    NandiFlow.gimsCurrentTripDetails baseUrl gtfsId $
      GimsCurrentTripDetailsReq
        { previousTripNumber = previousTripNumber,
          gimsConductorId = anchor.gimsConductorId,
          gimsDriverId = anchor.gimsDriverId,
          vehicleNumber = anchor.vehicleNumber
        }
  let allTrips = resp.upcoming <> maybe [] (: []) resp.current <> resp.history
  pure $ (.route_id) <$> find (\t -> t.trip_number == targetTripNumber) allTrips

-- | First (or last) stop point of a route, by stop sequence.
boundaryStopPoint :: DIBC.IntegratedBPPConfig -> Text -> Bool -> Flow (Maybe LatLong)
boundaryStopPoint integratedBPPConfig routeCode wantFirstStop = do
  stops <- OTPRest.getRouteStopMappingByRouteCode routeCode integratedBPPConfig
  let sorted = sortOn (.sequenceNum) stops
  pure $ (.stopPoint) <$> (if wantFirstStop then listToMaybe sorted else listToMaybe (reverse sorted))

-- | Geofence: throw when the driver is beyond @radius@ of the boundary stop. Fail-open (log) when
-- the driver location or the resolved stop point is unavailable.
validateWithinRadius :: Text -> Text -> Maybe Text -> Maybe LatLong -> Maybe LatLong -> Meters -> Flow ()
validateWithinRadius boundaryLabel waybillNo vehicleNumber mbLocation mbStopPoint radius =
  case (mbLocation, mbStopPoint) of
    (Just location, Just stopPoint) -> do
      let distance = highPrecMetersToMeters (distanceBetweenInMeters location stopPoint)
      when (distance > radius) $
        throwError $
          TripGeofenceViolation
            ("You are too far from the trip " <> boundaryLabel <> " stop (" <> show distance.getMeters <> "m away, allowed within " <> show radius.getMeters <> "m).")
            waybillNo
            vehicleNumber
    (Nothing, _) -> logWarning $ "FRFSFleetOperator: trip " <> boundaryLabel <> " geofence skipped - no driver location supplied"
    (_, Nothing) -> logWarning $ "FRFSFleetOperator: trip " <> boundaryLabel <> " geofence skipped - could not resolve " <> boundaryLabel <> " stop"

-- | Lead-time: allow a start only within @leadTime@ before the scheduled start. Scheduled start is
-- the first stop's ETA epoch from the bus schedule (an absolute instant, so no timezone parsing; we
-- read the raw unix field, not the pre-IST-shifted arrivalTime). Fail-open when schedule is missing.
validateStartLeadTime :: DIBC.IntegratedBPPConfig -> Text -> Maybe Text -> Int -> Text -> Minutes -> Flow ()
validateStartLeadTime integratedBPPConfig waybillNo vehicleNumber tripNumber routeId leadTime = do
  schedules <- OTPRest.getBusTripSchedule integratedBPPConfig waybillNo tripNumber routeId
  let mbScheduledStartEpoch = do
        detail <- listToMaybe schedules
        firstStop <- listToMaybe detail.eta
        pure firstStop.arrivalTimeUnix
  case mbScheduledStartEpoch of
    Nothing -> logWarning "FRFSFleetOperator: trip start lead-time check skipped - schedule unavailable"
    Just epochSecs -> do
      now <- getCurrentTime
      let scheduledStart = posixSecondsToUTCTime (fromIntegral epochSecs)
          leadWindow = fromIntegral (leadTime.getMinutes * 60) :: NominalDiffTime
      when (diffUTCTime scheduledStart now > leadWindow) $
        throwError $
          TripStartTooEarly
            ("This trip can only be started within " <> show leadTime.getMinutes <> " minutes of its scheduled start time.")
            waybillNo
            vehicleNumber

-- | bms is called before anything is persisted, so a bms failure leaves no local report
-- for an incident bms never received; the client retries with the same idempotencyKey.
postFrfsFleetOperatorReportIncident ::
  ( ( Maybe (Id Domain.Types.Person.Person),
      Id Domain.Types.Merchant.Merchant,
      Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    FleetOperatorIncidentReq ->
    Flow APISuccess
  )
postFrfsFleetOperatorReportIncident (mbPersonId, _merchantId, merchantOpCityId) req = do
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Authenticated person required to report an incident")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  unless (person.role `elem` [Domain.Types.Person.BUS_DRIVER, Domain.Types.Person.BUS_CONDUCTOR]) $
    throwError (InvalidRequest "Only bus crew can report an incident")
  reportId <- resolveReportId personId req.idempotencyKey
  lockToken <- generateGUID
  let messageId = Id reportId
      driverId = cast person.id
      lockKey = reportLockKey reportId
  lockAcquired <- Hedis.setNxExpire lockKey reportLockTtlSeconds lockToken
  unless lockAcquired $ throwError (InvalidRequest "A report with this idempotencyKey is already in progress")
  flip finally (releaseReportLock lockKey lockToken) $ do
    MRQuery.findByMessageIdAndDriverId messageId driverId >>= \case
      Just filed -> ensureSameIncident reportId req filed
      Nothing -> fileIncident person messageId req merchantOpCityId mbPersonId
  pure Success

resolveReportId :: Id Domain.Types.Person.Person -> Maybe Text -> Flow Text
resolveReportId _ Nothing = generateGUID
resolveReportId personId (Just key) = do
  unless (isJust $ UUID.fromText key) $ throwError (InvalidRequest "idempotencyKey must be a UUID")
  pure . UUID.toText . UUIDV5.generateNamed UUID.nil . BS.unpack . TE.encodeUtf8 $ personId.getId <> ":" <> key

-- | An expired lease may already belong to another request, so only clear our own.
releaseReportLock :: Text -> Text -> Flow ()
releaseReportLock lockKey lockToken = do
  mbOwner <- Hedis.get lockKey
  when (mbOwner == Just lockToken) $ void $ Hedis.del lockKey

ensureSameIncident :: Text -> FleetOperatorIncidentReq -> DMessageReport.MessageReport -> Flow ()
ensureSameIncident reportId req filed =
  if sameType && sameBus
    then logInfo $ "FRFSFleetOperator: incident " <> reportId <> " already filed, skipping"
    else throwError $ InvalidRequest "idempotencyKey was already used for a different incident"
  where
    stored field = M.lookup field filed.messageDynamicFields
    sameType = stored incidentTypeField == Just (toBmsAlertType req.incidentType)
    -- Only checkable when the client named the bus; GIMS resolution happens after this.
    sameBus = maybe True (\vehicleNumber -> stored busIdField == Just vehicleNumber) req.vehicleNumber

fileIncident ::
  Domain.Types.Person.Person ->
  Id DMessage.Message ->
  FleetOperatorIncidentReq ->
  Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity ->
  Maybe (Id Domain.Types.Person.Person) ->
  Flow ()
fileIncident person messageId req merchantOpCityId mbPersonId = do
  mbDerivedAnchor <- resolveEmployeeGimsAnchor mbPersonId
  let anchor =
        fromMaybe
          GimsOperationAnchor
            { gimsConductorId = req.gimsConductorId,
              gimsDriverId = req.gimsDriverId,
              vehicleNumber = req.vehicleNumber
            }
          mbDerivedAnchor
  -- Derived once from the reporter's own role, not assumed. integratedBPPConfig
  -- is resolved once here too -- both the GIMS vehicle lookup and gtfs_id read
  -- off this same value, so a GIMS failure never costs a second DB lookup.
  let mbVehicleCategory = case person.role of
        Domain.Types.Person.BUS_DRIVER -> Just BUS
        Domain.Types.Person.BUS_CONDUCTOR -> Just BUS
        _ -> Nothing
  mbIbppConfig <- case mbVehicleCategory of
    Just vehicleCategory -> findMaybeIntegratedBPPConfig Nothing merchantOpCityId (show vehicleCategory) MULTIMODAL
    Nothing -> do
      logWarning $ "fileIncident: unexpected role for a bus crew report: " <> show person.role
      pure Nothing
  mbGimsAnchor <- case mbIbppConfig of
    Just integratedBPPConfig -> resolveGimsReportAnchor integratedBPPConfig anchor
    Nothing -> pure Nothing
  busId <-
    ((mbGimsAnchor <&> (.vehicleNumber)) <|> req.vehicleNumber)
      & fromMaybeM (InvalidRequest "Could not determine which bus this report is for")
  let reporterName = T.unwords $ catMaybes [Just person.firstName, person.middleName, person.lastName]
  bmsCfg <- getBmsBackendConfig merchantOpCityId
  let mbGtfsId = DIBC.feedKey <$> mbIbppConfig
      mbRouteId = mbGimsAnchor >>= (.routeId)
  BmsFlow.reportEvent
    bmsCfg
    BmsTypes.ReportEventReq
      { idempotencyKey = messageId.getId,
        alertType = toBmsAlertType req.incidentType,
        busId = busId,
        -- GIMS exposes no depot for a driver, so bms falls back to its no-depot routing.
        depotId = Nothing,
        description = mkBmsDescription req,
        reportedByEmployeeToken = person.operatorBadgeToken,
        reportedByName = Just reporterName,
        gtfsId = mbGtfsId,
        routeId = mbRouteId
      }
  persistIncidentReport person messageId.getId req busId
  logInfo $ "FRFSFleetOperator: incident reported - " <> show req.incidentType <> " bus " <> busId

postFrfsFleetOperatorSubmitInspection ::
  ( ( Maybe (Id Domain.Types.Person.Person),
      Id Domain.Types.Merchant.Merchant,
      Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    SubmitVehicleInspectionReq ->
    Flow SubmitVehicleInspectionResp
  )
postFrfsFleetOperatorSubmitInspection (mbPersonId, _merchantId, merchantOpCityId) req = do
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Authenticated person required to submit an inspection")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  unless (person.role `elem` [Domain.Types.Person.BUS_DRIVER, Domain.Types.Person.BUS_CONDUCTOR]) $
    throwError (InvalidRequest "Only bus crew can submit an inspection")
  idempotencyKey <- req.idempotencyKey & fromMaybeM (InvalidRequest "idempotencyKey is required")
  unless (isJust $ UUID.fromText idempotencyKey) $ throwError (InvalidRequest "idempotencyKey must be a UUID")
  mbDerivedAnchor <- resolveEmployeeGimsAnchor mbPersonId
  let anchor =
        fromMaybe
          GimsOperationAnchor
            { gimsConductorId = req.gimsConductorId,
              gimsDriverId = req.gimsDriverId,
              vehicleNumber = req.vehicleNumber
            }
          mbDerivedAnchor
  -- Always BUS: the role check above already rejects anything but BUS_DRIVER/BUS_CONDUCTOR,
  -- so there is no third role for a vehicle-category lookup to fall through to here.
  mbIbppConfig <- findMaybeIntegratedBPPConfig Nothing merchantOpCityId (show BUS) MULTIMODAL
  mbGimsAnchor <- case mbIbppConfig of
    Just integratedBPPConfig -> resolveGimsReportAnchor integratedBPPConfig anchor
    Nothing -> pure Nothing
  busId <-
    ((mbGimsAnchor <&> (.vehicleNumber)) <|> req.vehicleNumber)
      & fromMaybeM (InvalidRequest "Could not determine which bus this inspection is for")
  let reporterName = T.unwords $ catMaybes [Just person.firstName, person.middleName, person.lastName]
      mbGtfsId = DIBC.feedKey <$> mbIbppConfig
      mbRouteId = mbGimsAnchor >>= (.routeId)
      tripNumber = mbGimsAnchor >>= (.tripNumber)
  bmsCfg <- getBmsBackendConfig merchantOpCityId
  resp <-
    BmsFlow.submitInspection
      bmsCfg
      BmsTypes.SubmitInspectionReq
        { idempotencyKey = idempotencyKey,
          busId = busId,
          gtfsId = mbGtfsId,
          routeId = mbRouteId,
          depotId = Nothing,
          checklistItems = req.checklistItems,
          overallNote = req.overallNote,
          reportedByEmployeeToken = person.operatorBadgeToken,
          reportedByName = Just reporterName,
          tripNumber = tripNumber
        }
  incrementGenericMetrics' "submitInspection"
  logInfo $ "FRFSFleetOperator: inspection submitted - bus " <> busId <> ", hasIssues=" <> show resp.hasIssues
  pure SubmitVehicleInspectionResp {id = resp.inspectionId, hasIssues = resp.hasIssues}

-- | Returns (dutyDate, busId) -- both read off the same gimsCurrentTripDetails
-- call this function already makes to check the waybill match; busId was
-- sitting unused on the response until attendance history needed to filter by it.
verifyWaybillAssignment :: DIBC.IntegratedBPPConfig -> GimsOperationAnchor -> Text -> Flow (Text, Text)
verifyWaybillAssignment integratedBPPConfig anchor claimedWaybillNo = do
  baseUrl <- getGimsBaseUrl integratedBPPConfig
  let gtfsId = DIBC.feedKey integratedBPPConfig
  currentOp <- NandiFlow.gimsCurrentOperation baseUrl gtfsId anchor
  unless (currentOp.waybill_no == claimedWaybillNo) $
    throwError (InvalidRequest "This token is not currently assigned to the given waybill")
  mbPrevTrip <- Hedis.get (frfsCurrentTripRedisKey (getId integratedBPPConfig.id) currentOp.waybill_no)
  tripResp <-
    NandiFlow.gimsCurrentTripDetails baseUrl gtfsId $
      GimsCurrentTripDetailsReq
        { previousTripNumber = fromMaybe 0 (mbPrevTrip :: Maybe Int),
          gimsConductorId = anchor.gimsConductorId,
          gimsDriverId = anchor.gimsDriverId,
          vehicleNumber = anchor.vehicleNumber
        }
  -- Attendance is marked before the first trip of the day starts, when there is no
  -- "current" trip yet -- only "upcoming" ones. Every trip on this waybill shares the
  -- same duty date, so falling back to upcoming (then history, for symmetry once the
  -- day's last trip has ended) is correct, not just a current-trip-only reading.
  dutyDate <-
    (tripResp.current >>= (.duty_date))
      <|> (listToMaybe tripResp.upcoming >>= (.duty_date))
      <|> (listToMaybe tripResp.history >>= (.duty_date))
      & fromMaybeM (InvalidRequest "Could not determine the duty date for this waybill")
  pure (dutyDate, tripResp.vehicleNumber)

postFrfsFleetOperatorMarkAttendance ::
  ( ( Maybe (Id Domain.Types.Person.Person),
      Id Domain.Types.Merchant.Merchant,
      Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    AttendanceMarkReq ->
    Flow AttendanceMarkResp
  )
postFrfsFleetOperatorMarkAttendance (mbPersonId, _merchantId, merchantOpCityId) req = do
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Authenticated person required to mark attendance")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  unless (person.role `elem` [Domain.Types.Person.BUS_DRIVER, Domain.Types.Person.BUS_CONDUCTOR]) $
    throwError (InvalidRequest "Only bus crew can mark attendance")
  idempotencyKey <- req.idempotencyKey & fromMaybeM (InvalidRequest "idempotencyKey is required")
  unless (isJust $ UUID.fromText idempotencyKey) $ throwError (InvalidRequest "idempotencyKey must be a UUID")
  mbDerivedAnchor <- resolveEmployeeGimsAnchor mbPersonId
  let anchor =
        fromMaybe
          GimsOperationAnchor
            { gimsConductorId = req.gimsConductorId,
              gimsDriverId = req.gimsDriverId,
              vehicleNumber = Nothing
            }
          mbDerivedAnchor
  integratedBPPConfig <-
    findMaybeIntegratedBPPConfig Nothing merchantOpCityId (show BUS) MULTIMODAL
      >>= fromMaybeM (InvalidRequest "Could not resolve this merchant's transit configuration")
  (dutyDate, busId) <- verifyWaybillAssignment integratedBPPConfig anchor req.waybillNo
  employeeToken <-
    (anchor.gimsDriverId <|> anchor.gimsConductorId)
      & fromMaybeM (InvalidRequest "Could not resolve this person's GIMS identity")
  let role = if isJust anchor.gimsDriverId then "driver" else "conductor"
      reporterName = T.unwords $ catMaybes [Just person.firstName, person.middleName, person.lastName]
  bmsCfg <- getBmsBackendConfig merchantOpCityId
  resp <-
    BmsFlow.markAttendance
      bmsCfg
      BmsTypes.MarkAttendanceReq
        { idempotencyKey = idempotencyKey,
          employeeToken = employeeToken,
          role = role,
          dutyDate = dutyDate,
          waybillNo = req.waybillNo,
          busId = busId,
          gtfsId = Just (DIBC.feedKey integratedBPPConfig),
          routeId = Nothing,
          depotId = Nothing,
          reportedByName = Just reporterName
        }
  incrementGenericMetrics' "markAttendance"
  logInfo $ "FRFSFleetOperator: attendance marked - waybill " <> req.waybillNo <> ", dutyDate=" <> resp.attendanceDutyDate
  pure AttendanceMarkResp {dutyDate = resp.attendanceDutyDate}

-- | Read-only, identity-scoped history for the mobile app's own Attendance screen -- unlike
-- markAttendance, there's no waybill to verify a claim against, so this skips GIMS's
-- current-operation/trip-details calls entirely and just lists what bms-backend already has
-- for this person. waybillNo rides along on each record because a day can have more than one
-- (a person can hold multiple waybills the same day); matching "already marked" against
-- dutyDate alone would wrongly treat a different waybill's mark as covering this one.
postFrfsFleetOperatorAttendanceHistory ::
  ( ( Maybe (Id Domain.Types.Person.Person),
      Id Domain.Types.Merchant.Merchant,
      Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    AttendanceHistoryReq ->
    Flow AttendanceHistoryResp
  )
postFrfsFleetOperatorAttendanceHistory (mbPersonId, _merchantId, merchantOpCityId) req = do
  personId <- mbPersonId & fromMaybeM (InvalidRequest "Authenticated person required to read attendance history")
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  unless (person.role `elem` [Domain.Types.Person.BUS_DRIVER, Domain.Types.Person.BUS_CONDUCTOR]) $
    throwError (InvalidRequest "Only bus crew can read attendance history")
  mbDerivedAnchor <- resolveEmployeeGimsAnchor mbPersonId
  employeeToken <-
    (mbDerivedAnchor >>= \anchor -> anchor.gimsDriverId <|> anchor.gimsConductorId)
      & fromMaybeM (InvalidRequest "Could not resolve this person's GIMS identity")
  -- A small buffer past one week: a short gap in marking shouldn't push a real recent record
  -- out of the window before the client's own date-filtering gets to it.
  let limit = min 50 $ fromMaybe 10 req.limit
  bmsCfg <- getBmsBackendConfig merchantOpCityId
  records <- BmsFlow.listAttendance bmsCfg employeeToken limit
  incrementGenericMetrics' "attendanceHistory"
  pure
    AttendanceHistoryResp
      { records =
          records <&> \r ->
            AttendanceHistoryItem
              { dutyDate = r.dutyDate,
                waybillNo = r.waybillNo,
                markedAt = r.markedAt
              }
      }

-- | Per-city, like every other external service; bms differs by deployment, not by build.
getBmsBackendConfig :: Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity -> Flow BmsTypes.BmsBackendConfig
getBmsBackendConfig merchantOpCityId = do
  merchantServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, merchantId = Nothing, serviceName = Just (DMSC.BmsService DMSC.DtcBms)}) Nothing
      >>= fromMaybeM (MerchantServiceConfigNotFound merchantOpCityId.getId "Bms" (show DMSC.DtcBms))
  case merchantServiceConfig.serviceConfig of
    DMSC.BmsServiceConfig cfg -> pure cfg
    _ -> throwError $ InternalError "Unknown Service Config"

reportLockKey :: Text -> Text
reportLockKey reportId = "frfsIncidentReport:" <> reportId

reportLockTtlSeconds :: Int
reportLockTtlSeconds = 60

-- | Fails open: a crashed bus is exactly when GIMS may be unreachable, and the report must
-- still go through on the client-supplied vehicleNumber. Takes the already-resolved config
-- rather than re-resolving it, so a GIMS failure here can't waste a prior lookup. Also resolves
-- routeId and the anchor's next trip number off this same GIMS call (inspection needs
-- tripNumber; incident reporting ignores it) rather than a second round-trip just for that.
data GimsReportAnchorInfo = GimsReportAnchorInfo
  { vehicleNumber :: Text,
    routeId :: Maybe Text,
    tripNumber :: Maybe Int
  }

resolveGimsReportAnchor :: DIBC.IntegratedBPPConfig -> GimsOperationAnchor -> Flow (Maybe GimsReportAnchorInfo)
resolveGimsReportAnchor integratedBPPConfig anchor = do
  result <- withTryCatch "FRFSFleetOperator:resolveGimsReportAnchor" $ do
    baseUrl <- getGimsBaseUrl integratedBPPConfig
    let gtfsId = DIBC.feedKey integratedBPPConfig
    gimsOps <- NandiFlow.gimsCurrentOperation baseUrl gtfsId anchor
    let redisKey = frfsCurrentTripRedisKey (getId integratedBPPConfig.id) gimsOps.waybill_no
    mbPrevTrip <- Hedis.get redisKey
    tripResp <-
      NandiFlow.gimsCurrentTripDetails baseUrl gtfsId $
        GimsCurrentTripDetailsReq
          { previousTripNumber = fromMaybe 0 (mbPrevTrip :: Maybe Int),
            gimsConductorId = anchor.gimsConductorId,
            gimsDriverId = anchor.gimsDriverId,
            vehicleNumber = anchor.vehicleNumber
          }
    pure
      GimsReportAnchorInfo
        { vehicleNumber = tripResp.vehicleNumber,
          routeId = (.route_id) <$> tripResp.current,
          -- The next trip about to start -- what "pre-trip" means -- falling back to
          -- whichever trip is currently active if GIMS has no upcoming trip queued.
          tripNumber = (listToMaybe tripResp.upcoming <|> tripResp.current) <&> (.trip_number)
        }
  case result of
    Right info -> pure (Just info)
    Left err -> do
      logWarning $ "FRFSFleetOperator: falling back to client-supplied vehicleNumber - " <> show err
      pure Nothing

-- | bms has no location field, so coordinates ride in the description rather than be lost.
mkBmsDescription :: FleetOperatorIncidentReq -> Maybe Text
mkBmsDescription req =
  case (req.description, req.location) of
    (Nothing, Nothing) -> Nothing
    (mbDesc, mbLoc) ->
      Just $
        T.intercalate
          " "
          ( catMaybes
              [ mbDesc,
                mbLoc <&> \loc -> "[lat=" <> show loc.lat <> ",lon=" <> show loc.lon <> "]"
              ]
          )

persistIncidentReport :: Domain.Types.Person.Person -> Text -> FleetOperatorIncidentReq -> Text -> Flow ()
persistIncidentReport person reportId req busId = do
  now <- getCurrentTime
  let messageId = Id reportId
      title = incidentReportTitle req.incidentType
      description = fromMaybe title req.description
  -- Idempotency is tracked on the report row, so a retry after a half-written report
  -- reuses this message instead of colliding on its primary key.
  whenNothingM_ (MQuery.findById messageId) $
    MQuery.create
      DMessage.Message
        { id = messageId,
          _type = DMessage.Read,
          category = Just DMessage.IncidentReport,
          title = title,
          description = description,
          shortDescription = title,
          label = Nothing,
          likeCount = 0,
          viewCount = 0,
          mediaFiles = [],
          messageTranslations = [],
          alwaysTriggerOnOnboarding = False,
          shareable = False,
          merchantId = person.merchantId,
          merchantOperatingCityId = person.merchantOperatingCityId,
          createdAt = now
        }
  MRQuery.create
    DMessageReport.MessageReport
      { driverId = cast person.id,
        messageId = messageId,
        -- Nothing is pushed for a self-filed report, so it must not show up unread.
        deliveryStatus = DMessageReport.Success,
        readStatus = True,
        likeStatus = False,
        reply = Nothing,
        messageDynamicFields = mkReportDynamicFields req busId,
        createdAt = now,
        updatedAt = now
      }

incidentTypeField :: Text
incidentTypeField = "incidentType"

busIdField :: Text
busIdField = "busId"

mkReportDynamicFields :: FleetOperatorIncidentReq -> Text -> M.Map Text Text
mkReportDynamicFields req busId =
  M.fromList $
    [ (busIdField, busId),
      (incidentTypeField, toBmsAlertType req.incidentType)
    ]
      <> maybe [] (\loc -> [("lat", show loc.lat), ("lon", show loc.lon)]) req.location

incidentReportTitle :: FleetOperatorIncidentType -> Text
incidentReportTitle = \case
  Accident -> "Accident reported"
  BreakDown -> "Breakdown reported"
  Others -> "Incident reported"

-- | Cash sales saved offline on a conductor's phone. The sale's conductor and driver are replaced
-- with the caller's own badge, so a phone can't upload sales as another conductor.
postFrfsFleetOperatorIssueOnboardTickets ::
  ( ( Maybe (Id Domain.Types.Person.Person),
      Id Domain.Types.Merchant.Merchant,
      Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    IssueOnboardTicketsReq ->
    Flow IssueOnboardTicketsResp
  )
postFrfsFleetOperatorIssueOnboardTickets (mbPersonId, _merchantId, merchantOpCityId) req = do
  target <- resolveOnboardConductor mbPersonId merchantOpCityId
  let driverName = T.unwords $ catMaybes [Just target.person.firstName, target.person.middleName, target.person.lastName]
      stamped = req.sales <&> \sale -> sale {conductorId = target.badge, driverName = Just driverName}
  CallBAPInternal.postFrfsOnboardIssueTickets target.apiKey target.bapUrl target.merchantShortId target.city (IssueOnboardTicketsReq {sales = stamped})

-- | Voids for sales this conductor issued. The conductor is stamped from the caller, and rider-app
-- refuses a void on a sale issued by someone else.
postFrfsFleetOperatorVoidOnboardTickets ::
  ( ( Maybe (Id Domain.Types.Person.Person),
      Id Domain.Types.Merchant.Merchant,
      Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    VoidOnboardTicketsReq ->
    Flow VoidOnboardTicketsResp
  )
postFrfsFleetOperatorVoidOnboardTickets (mbPersonId, _merchantId, merchantOpCityId) req = do
  target <- resolveOnboardConductor mbPersonId merchantOpCityId
  let stamped = req.voids <&> \v -> OnboardVoidReq {clientTxnId = v.clientTxnId, conductorId = target.badge, voidedAt = v.voidedAt, reason = v.reason}
  CallBAPInternal.postFrfsOnboardVoidTickets target.apiKey target.bapUrl target.merchantShortId target.city (VoidOnboardTicketsReq {voids = stamped})

-- | The duty pack for the caller's current trip. The trip is looked up in GIMS for the caller's own badge,
-- never taken from the phone, so rider-app only records a conductor as authorised for a trip GIMS gave them.
postFrfsFleetOperatorOnboardDutyPack ::
  ( ( Maybe (Id Domain.Types.Person.Person),
      Id Domain.Types.Merchant.Merchant,
      Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    OnboardDutyPackReq ->
    Flow OnboardDutyPackResp
  )
postFrfsFleetOperatorOnboardDutyPack (mbPersonId, _merchantId, merchantOpCityId) req = do
  target <- resolveOnboardConductor mbPersonId merchantOpCityId
  anchor <- resolveEmployeeGimsAnchor mbPersonId >>= fromMaybeM AccessDenied
  integratedBPPConfig <- findFirstIbppConfigByCityAndVehicle merchantOpCityId (show BUS)
  baseUrl <- getGimsBaseUrl integratedBPPConfig
  activeTrip <- NandiFlow.gimsActiveTrip baseUrl (DIBC.feedKey integratedBPPConfig) anchor >>= fromMaybeM (InvalidRequest "No active trip for this conductor")
  tripNumber <- activeTrip.active_trip_number & fromMaybeM (InvalidRequest "No active trip for this conductor")
  routeId <- activeTrip.route_id & fromMaybeM (InvalidRequest "Active trip has no route")
  CallBAPInternal.postFrfsOnboardDutyPack
    target.apiKey
    target.bapUrl
    target.merchantShortId
    target.city
    OnboardDutyPackBridgeReq
      { conductorId = target.badge,
        tripId = makeTripIdFromWaybillNoAndTripNo activeTrip.waybill_no tripNumber,
        routeId = routeId,
        vehicleNumber = req.vehicleNumber
      }

-- | A UPI sale, online only: the caller's badge is stamped as for cash, and rider-app charges its own fare.
postFrfsFleetOperatorCreateOnboardUpiSale ::
  ( ( Maybe (Id Domain.Types.Person.Person),
      Id Domain.Types.Merchant.Merchant,
      Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    OnboardSaleReq ->
    Flow UpiSaleResp
  )
postFrfsFleetOperatorCreateOnboardUpiSale (mbPersonId, _merchantId, merchantOpCityId) sale = do
  target <- resolveOnboardConductor mbPersonId merchantOpCityId
  let driverName = T.unwords $ catMaybes [Just target.person.firstName, target.person.middleName, target.person.lastName]
  CallBAPInternal.postFrfsOnboardCreateUpiSale target.apiKey target.bapUrl target.merchantShortId target.city sale {conductorId = target.badge, driverName = Just driverName}

postFrfsFleetOperatorOnboardUpiSaleStatus ::
  ( ( Maybe (Id Domain.Types.Person.Person),
      Id Domain.Types.Merchant.Merchant,
      Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
    ) ->
    OnboardUpiStatusReq ->
    Flow UpiSaleResp
  )
postFrfsFleetOperatorOnboardUpiSaleStatus (mbPersonId, _merchantId, merchantOpCityId) req = do
  target <- resolveOnboardConductor mbPersonId merchantOpCityId
  CallBAPInternal.postFrfsOnboardUpiSaleStatus target.apiKey target.bapUrl target.merchantShortId target.city UpiSaleStatusReq {clientTxnId = req.clientTxnId, conductorId = target.badge}

-- Who the caller is and which rider-app merchant and city their on-board calls go to.
data OnboardTarget = OnboardTarget
  { badge :: Text,
    person :: Domain.Types.Person.Person,
    merchantShortId :: Text,
    city :: Kernel.Types.Beckn.Context.City,
    apiKey :: Text,
    bapUrl :: BaseUrl
  }

resolveOnboardConductor :: Maybe (Id Domain.Types.Person.Person) -> Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity -> Flow OnboardTarget
resolveOnboardConductor mbPersonId merchantOpCityId = do
  anchor <- resolveEmployeeGimsAnchor mbPersonId >>= fromMaybeM AccessDenied
  badge <- anchor.gimsConductorId & fromMaybeM AccessDenied
  personId <- mbPersonId & fromMaybeM AccessDenied
  person <- QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  moc <- CQMOC.findById merchantOpCityId >>= fromMaybeM (MerchantOperatingCityNotFound merchantOpCityId.getId)
  transporterConfig <-
    getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing
      >>= fromMaybeM (InternalError $ "TransporterConfig not found for " <> merchantOpCityId.getId)
  merchantShortId <-
    transporterConfig.peerBapMerchantShortId
      & fromMaybeM (InvalidRequest $ "peerBapMerchantShortId not configured for city " <> merchantOpCityId.getId)
  bapInternal <- asks (.appBackendBapInternal)
  pure OnboardTarget {badge = badge, person = person, merchantShortId = merchantShortId, city = moc.city, apiKey = bapInternal.apiKey, bapUrl = bapInternal.url}
