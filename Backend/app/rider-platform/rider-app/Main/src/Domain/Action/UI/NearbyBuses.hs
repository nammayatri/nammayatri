module Domain.Action.UI.NearbyBuses (postNearbyBusBooking, getNextVehicleDetails, utcToIST, getTimetableStop, getSimpleNearbyBuses) where

import qualified API.Types.UI.NearbyBuses
import qualified BecknV2.FRFS.Enums as Spe
import qualified BecknV2.OnDemand.Enums
import qualified Data.HashMap.Strict as HashMap
import qualified Data.Map as M
import qualified Data.Set as Set
import Domain.Types.FRFSQuoteCategoryType
import qualified Domain.Types.FRFSVehicleServiceTier as Fields
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Merchant
import Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Domain.Types.RecentLocation
import qualified Domain.Types.RiderConfig as DomainRiderConfig
import Domain.Types.RouteStopTimeTable
import Domain.Utils (mapConcurrently)
import qualified Environment
import EulerHS.Prelude hiding (decodeUtf8, id)
import ExternalBPP.ExternalAPI.CallAPI as CallAPI
import qualified ExternalBPP.Flow as Flow
import qualified Kernel.External.Maps.Types as Maps
import qualified Kernel.Prelude
import qualified Kernel.Storage.Hedis as Hedis
import Kernel.Types.Error
import Kernel.Types.Id
import qualified Kernel.Types.Price
import Kernel.Types.Version (CloudType (..))
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import Lib.JourneyLeg.Common.FRFS (getNearbyBusesFRFS)
import Lib.JourneyModule.Utils as JourneyUtils
import qualified SharedLogic.FRFSUtils as Fields
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import qualified SharedLogic.SharedCab.WalkUp as SharedCab
import qualified Storage.CachedQueries.FRFSVehicleServiceTier as CQFRFSVehicleServiceTier
import Storage.CachedQueries.Merchant.MultiModalBus as CQMMB
import qualified Storage.CachedQueries.RouteStopTimeTable as GRSM
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.RecentLocation as QRecentLocation
import Tools.Error
import qualified Tools.Fields as Fields

postNearbyBusBooking ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    API.Types.UI.NearbyBuses.NearbyBusesRequest ->
    Environment.Flow API.Types.UI.NearbyBuses.NearbyBusesResponse
  )
postNearbyBusBooking (mbPersonId, _) req = do
  riderId <- fromMaybeM (PersonNotFound "No person found") mbPersonId
  person <- QP.findById riderId >>= fromMaybeM (PersonNotFound "No person found")
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = person.merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (RiderConfigDoesNotExist person.merchantOperatingCityId.getId)
  -- let radius :: Double = fromMaybe 0.5 riderConfig.nearbyDriverSearchRadius --TODO: To be moved to config.
  -- nearbyBuses <-
  --   if req.requireNearbyBuses
  --     then getNearbyBuses person.merchantOperatingCityId radius req
  --     else return []

  simpleNearbyBuses <-
    if req.requireNearbyBuses
      then do
        -- the cab feed sits on its own config, which the city's bus lookup never returns
        mbCabConfig <- if SharedCab.isSharedCabTier req.serviceTier then Just <$> (SharedCab.findSharedCabConfig (Just person.id) >>= fromMaybeM (InvalidRequest "Shared cab is not available in your city")) else pure Nothing
        getSimpleNearbyBuses person.merchantOperatingCityId riderConfig mbCabConfig req
      else return []

  recentRides <-
    if req.fetchAll == Just True
      then getAllRecentRides person
      else
        if req.requireRecentRide
          then catMaybes <$> getRecentRides person req
          else return []

  -- Return the complete response
  return $ API.Types.UI.NearbyBuses.NearbyBusesResponse simpleNearbyBuses recentRides

castToEntityType :: Spe.VehicleCategory -> Domain.Types.RecentLocation.EntityType
castToEntityType Spe.BUS = Domain.Types.RecentLocation.BUS
castToEntityType Spe.METRO = Domain.Types.RecentLocation.METRO
castToEntityType Spe.SUBWAY = Domain.Types.RecentLocation.SUBWAY

castToOnDemandVehicleCategory :: Spe.VehicleCategory -> BecknV2.OnDemand.Enums.VehicleCategory
castToOnDemandVehicleCategory Spe.BUS = BecknV2.OnDemand.Enums.BUS
castToOnDemandVehicleCategory Spe.METRO = BecknV2.OnDemand.Enums.METRO
castToOnDemandVehicleCategory Spe.SUBWAY = BecknV2.OnDemand.Enums.SUBWAY

-- | Vehicles near the rider on one feed: the given config, else the city's own for the vehicle type.
getSimpleNearbyBuses :: Id MerchantOperatingCity -> DomainRiderConfig.RiderConfig -> Maybe DIBC.IntegratedBPPConfig -> API.Types.UI.NearbyBuses.NearbyBusesRequest -> Environment.Flow [API.Types.UI.NearbyBuses.NearbyBus]
getSimpleNearbyBuses merchantOperatingCityId riderConfig mbFeedConfig req = do
  vehicleType <- fromMaybeM (InvalidRequest "vehicleType is required when requireNearbyBuses is true") req.vehicleType
  let vehicleCategory = castToOnDemandVehicleCategory vehicleType
  mbIntegratedBPPConfig <- maybe (SIBC.findMaybeIntegratedBPPConfig Nothing merchantOperatingCityId vehicleCategory req.platformType) (pure . Just) mbFeedConfig
  case mbIntegratedBPPConfig of
    Just integratedBPPConfig -> do
      buses <- getNearbyBusesFRFS (Maps.LatLong req.userLat req.userLon) riderConfig integratedBPPConfig
      logDebug $ "Nearby buses: " <> show buses
      let busesWithMostMatchingRouteStates = mapMaybe (\bus -> (bus,) <$> sortOnRouteMatchConfidence bus.routes_info) buses
      logDebug $ "Buses with most matching route states: " <> show busesWithMostMatchingRouteStates
      logDebug $ "Number of nearby buses: " <> show (length buses)

      integratedBPPConfigs <- maybe (SIBC.findAllIntegratedBPPConfig merchantOperatingCityId vehicleCategory req.platformType) (pure . pure) mbFeedConfig

      let vehicleNumbers = Set.toList $ Set.fromList $ mapMaybe (.vehicle_number) buses
      logDebug $ "Vehicle numbers: " <> show vehicleNumbers
      logDebug $ "Number of unique vehicle numbers: " <> show (length vehicleNumbers)

      busRouteMapping <-
        mapConcurrently
          ( \vehicleNumber -> do
              mbResult <- getVehicleMetadataFromInMem integratedBPPConfigs vehicleNumber
              pure $ (vehicleNumber,) . snd <$> mbResult
          )
          vehicleNumbers

      let successfulMappings = catMaybes busRouteMapping

      serviceTypeMap :: HashMap.HashMap Text (Spe.ServiceTierType, Maybe Text, Maybe [Spe.ServiceSubType]) <-
        HashMap.fromList
          <$> mapM
            ( \(vehicleNumber, m) -> do
                frfsServiceTier <- SIBC.fetchFirstIntegratedBPPConfigMaybeResult integratedBPPConfigs $ \config -> do
                  CQFRFSVehicleServiceTier.findByServiceTierAndMerchantOperatingCityIdAndIntegratedBPPConfigId m.serviceType riderConfig.merchantOperatingCityId config.id
                return (vehicleNumber, (m.serviceType, frfsServiceTier <&> (.shortName), m.serviceSubTypes))
            )
            successfulMappings

      pure $
        map
          ( \(bus, (route_id, routeInfo)) ->
              let maybeServiceType = bus.vehicle_number >>= (`HashMap.lookup` serviceTypeMap)
               in API.Types.UI.NearbyBuses.NearbyBus
                    { currentLocation = Maps.LatLong bus.latitude bus.longitude,
                      distance = Nothing,
                      routeCode = route_id,
                      routeState = Just routeInfo.route_state,
                      serviceType = (\(sType, _, _) -> sType) <$> maybeServiceType,
                      serviceTierName = maybeServiceType >>= (\(_, sName, _) -> sName),
                      serviceSubTypes = maybeServiceType >>= (\(_, _, sSubTypes) -> sSubTypes),
                      shortName = routeInfo.route_number,
                      vehicleNumber = bus.vehicle_number,
                      bearing = round <$> bus.bearing
                    }
          )
          busesWithMostMatchingRouteStates
    Nothing -> do
      logError $ "No integrated BPP config found for merchant operating city: " <> merchantOperatingCityId.getId <> " and vehicle category: " <> show vehicleCategory <> " and platform type: " <> show req.platformType
      return []
  where
    sortOnRouteMatchConfidence :: Maybe (M.Map CQMMB.BusRouteId CQMMB.BusRouteInfo) -> Maybe (CQMMB.BusRouteId, CQMMB.BusRouteInfo)
    sortOnRouteMatchConfidence mbRouteInfo = do
      let routeInfoList = M.toList (fromMaybe (M.empty) mbRouteInfo)
      Kernel.Prelude.listToMaybe $ sortOn (\(_, a) -> a.route_state) routeInfoList

getRecentRides :: Domain.Types.Person.Person -> API.Types.UI.NearbyBuses.NearbyBusesRequest -> Environment.Flow [Maybe API.Types.UI.NearbyBuses.RecentRide]
getRecentRides person req = do
  vehicleType <- fromMaybeM (InvalidRequest "vehicleType is required when requireRecentRide is true and fetchAll is not set") req.vehicleType
  let entityType = castToEntityType vehicleType
  recentLocations <- QRecentLocation.findRecentLocationsByEntityType entityType person.id person.merchantOperatingCityId
  forM recentLocations $ \recentLoc -> do
    case (recentLoc.fromStopCode, recentLoc.toStopCode, recentLoc.routeCode) of
      (Just fromStopCode, Just toStopCode, Just routeCode) -> do
        let vehicleCategory = castToOnDemandVehicleCategory vehicleType
        SIBC.findAllIntegratedBPPConfig person.merchantOperatingCityId vehicleCategory req.platformType
          >>= \case
            [] -> return Nothing
            integratedBPPConfigs@(_ : _) -> do
              mbFare <-
                Kernel.Prelude.listToMaybe
                  <$> ( SIBC.fetchFirstIntegratedBPPConfigResult integratedBPPConfigs $ \integratedBPPConfig -> do
                          let fareRoute = CallAPI.FareRoute {segments = pure CallAPI.BasicRouteDetail {routeCode, startStopCode = fromStopCode, endStopCode = toStopCode, color = Nothing}, mbProviderRouteId = Nothing}
                          snd <$> Flow.getFares person.id person.merchantId person.merchantOperatingCityId integratedBPPConfig fareRoute vehicleType Nothing Nothing Nothing [] [] False False
                      )
              return $
                (mbFare >>= (\fare -> find (\category -> category.category == ADULT) fare.categories)) <&> \fare ->
                  API.Types.UI.NearbyBuses.RecentRide
                    { fare = fare.price,
                      fromStopCode = fromStopCode,
                      routeCode = Just routeCode,
                      toStopCode = toStopCode,
                      vehicleType = vehicleType,
                      frequency = recentLoc.frequency,
                      updatedAt = recentLoc.updatedAt
                    }
      _ -> return Nothing

-- Maps a public-transport RecentLocation row back to the FRFS VehicleCategory it belongs to.
castEntityTypeToVehicleCategory :: Domain.Types.RecentLocation.EntityType -> Maybe Spe.VehicleCategory
castEntityTypeToVehicleCategory Domain.Types.RecentLocation.BUS = Just Spe.BUS
castEntityTypeToVehicleCategory Domain.Types.RecentLocation.METRO = Just Spe.METRO
castEntityTypeToVehicleCategory Domain.Types.RecentLocation.SUBWAY = Just Spe.SUBWAY
castEntityTypeToVehicleCategory _ = Nothing

-- Uncapped fetch for fetchAll = true, seeding the frontend's local cache; uses stored fare/frequency/updatedAt, no live fare lookups.
getAllRecentRides :: Domain.Types.Person.Person -> Environment.Flow [API.Types.UI.NearbyBuses.RecentRide]
getAllRecentRides person = do
  recentLocations <- QRecentLocation.findAllPublicTransportRecentLocations person.id person.merchantOperatingCityId
  let recentRides =
        mapMaybe
          ( \recentLoc -> do
              fromStopCode <- recentLoc.fromStopCode
              toStopCode <- recentLoc.toStopCode
              fare <- recentLoc.fare
              vehicleType <- castEntityTypeToVehicleCategory recentLoc.entityType
              pure
                API.Types.UI.NearbyBuses.RecentRide
                  { fromStopCode = fromStopCode,
                    toStopCode = toStopCode,
                    fare = Kernel.Types.Price.mkPrice Nothing fare,
                    routeCode = recentLoc.routeCode,
                    vehicleType = vehicleType,
                    frequency = recentLoc.frequency,
                    updatedAt = recentLoc.updatedAt
                  }
          )
          recentLocations
  pure $ sortOn (\r -> (Down r.frequency, Down r.updatedAt)) recentRides

getNextVehicleDetails ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Text ->
    Text ->
    Kernel.Prelude.Maybe Spe.VehicleCategory ->
    Environment.Flow JourneyUtils.UpcomingTripInfo
  )
getNextVehicleDetails (mbPersonId, mid) routeCode stopCode mbVehicleType = do
  riderId <- fromMaybeM (PersonNotFound "No person found") mbPersonId
  person <- QP.findById riderId >>= fromMaybeM (PersonNotFound riderId.getId)
  now <- getCurrentTime
  let vehicleType = maybe BecknV2.OnDemand.Enums.BUS castToOnDemandVehicleCategory mbVehicleType
  JourneyUtils.findUpcomingTrips routeCode stopCode Nothing now mid person.merchantOperatingCityId vehicleType

fetchPlatformCodesFromRedis :: [Text] -> Text -> Environment.Flow (HashMap.HashMap Text Text)
fetchPlatformCodesFromRedis tripIds stopCode = do
  if null tripIds
    then do
      logDebug $ "fetchPlatformCodesFromRedis: No tripIds provided, returning empty map"
      return HashMap.empty
    else do
      let platformHashKey = "platform-codes-hashmap"
      let redisKeys = map (\tripId -> tripId <> ":" <> stopCode) tripIds
      logDebug $ "fetchPlatformCodesFromRedis: Fetching platform codes for " <> show (length redisKeys) <> " tripId:stopCode keys for stopCode: " <> stopCode
      cloudType <- asks (.cloudType)
      platformCodes <- case cloudType of
        Just GCP -> Hedis.runInMasterLTSRedisCell $ Hedis.hmGet platformHashKey redisKeys
        _ -> Hedis.withLTSReplicaRedis $ Hedis.hmGet platformHashKey redisKeys
      let result = HashMap.fromList $ catMaybes $ zipWith (\tripId mbCode -> (tripId,) <$> mbCode) tripIds platformCodes
      logDebug $ "fetchPlatformCodesFromRedis: Retrieved " <> show (HashMap.size result) <> " platform codes"
      return result

fetchCancelledTrainsFromRedis :: Environment.Flow [Text]
fetchCancelledTrainsFromRedis = do
  cloudType <- asks (.cloudType)
  cancelledTrains <- case cloudType of
    Just GCP -> Hedis.runInMasterLTSRedisCell $ Hedis.get "trains:cancelled"
    _ -> Hedis.withLTSReplicaRedis $ Hedis.get "trains:cancelled"
  case cancelledTrains of
    Nothing -> do
      logDebug "fetchCancelledTrainsFromRedis: No cancelled trains data found in Redis"
      return []
    Just cancelledTrainsList -> do
      logDebug $ "fetchCancelledTrainsFromRedis: Retrieved " <> show (length cancelledTrainsList) <> " cancelled trains"
      return cancelledTrainsList

getTimetableStop ::
  ( ( Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Person.Person),
      Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
    ) ->
    Text ->
    Text ->
    Kernel.Prelude.Maybe Bool ->
    Kernel.Prelude.Maybe Text ->
    Kernel.Prelude.Maybe (Spe.VehicleCategory) ->
    Environment.Flow API.Types.UI.NearbyBuses.TimetableResponse
  )
getTimetableStop (mbPersonId, mid) routeCode fromStopCode mbFilterServiceTier mbToCode mbVehicleType = do
  riderId <- fromMaybeM (PersonNotFound "No person found") mbPersonId
  person <- QP.findById riderId >>= fromMaybeM (PersonNotFound riderId.getId)
  let vehicleType = maybe BecknV2.OnDemand.Enums.BUS castToOnDemandVehicleCategory mbVehicleType
  integratedBPPConfigs <- SIBC.findAllIntegratedBPPConfig person.merchantOperatingCityId vehicleType DIBC.MULTIMODAL
  currentTime <- getCurrentTime

  -- Fetch cancelled trains from Redis
  cancelledTrains <- fetchCancelledTrainsFromRedis
  let blacklistServiceTiers =
        if mbFilterServiceTier == Just False
          then []
          else [Spe.AC_EMU_FIRST_CLASS]
  routeStopTimeTables <-
    SIBC.fetchFirstIntegratedBPPConfigResult integratedBPPConfigs $ \integratedBPPConfig -> do
      routeCodes <-
        maybe
          (pure [routeCode])
          (\toCode -> JourneyUtils.getRouteCodesFromTo fromStopCode toCode integratedBPPConfig)
          mbToCode
      staticTimetable <- GRSM.findByRouteCodeAndStopCode integratedBPPConfig mid person.merchantOperatingCityId routeCodes fromStopCode False False
      liveSubWayTimings <- JourneyUtils.fetchLiveSubwayTimings routeCodes fromStopCode currentTime integratedBPPConfig mid person.merchantOperatingCityId
      let liveSubWayTrips = map (.tripId.getId) liveSubWayTimings
      let allTrips = liveSubWayTimings ++ filter (\trip -> trip.tripId.getId `notElem` liveSubWayTrips) staticTimetable
      -- Filter out cancelled trains
      let filteredTrips = filter (\trip -> trip.tripId.getId `notElem` cancelledTrains && trip.serviceTierType `notElem` blacklistServiceTiers) allTrips
      return filteredTrips

  let tripIds = map (.tripId.getId) routeStopTimeTables
  platformCodeMap <- fetchPlatformCodesFromRedis tripIds fromStopCode

  return $ API.Types.UI.NearbyBuses.TimetableResponse $ map (convertToTimetableEntry platformCodeMap) routeStopTimeTables
  where
    convertToTimetableEntry :: HashMap.HashMap Text Text -> RouteStopTimeTable -> API.Types.UI.NearbyBuses.TimetableEntry
    convertToTimetableEntry platformCodeMap routeStopTimeTable = do
      let tripId = routeStopTimeTable.tripId.getId
      let updatedPlatformCode = HashMap.lookup tripId platformCodeMap <|> routeStopTimeTable.platformCode
      API.Types.UI.NearbyBuses.TimetableEntry
        { timeOfArrival = routeStopTimeTable.timeOfArrival,
          timeOfDeparture = routeStopTimeTable.timeOfDeparture,
          serviceTierType = routeStopTimeTable.serviceTierType,
          platformCode = updatedPlatformCode,
          tripId = tripId,
          delay = routeStopTimeTable.delay,
          source = routeStopTimeTable.source
        }
