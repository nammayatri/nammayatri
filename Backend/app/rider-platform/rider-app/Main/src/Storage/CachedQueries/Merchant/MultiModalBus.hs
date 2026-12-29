module Storage.CachedQueries.Merchant.MultiModalBus
  ( BusStopETA (..),
    BusData (..),
    RouteWithBuses (..),
    FullBusData (..),
    RouteState (..),
    BusRouteInfo (..),
    BusRouteId,
    BusDataWithRoutesInfo (..),
    getRoutesBuses,
    getUpcomingRoutesBuses,
    getBusesForRoutes,
    hasLiveVehicles,
    StopArrival (..),
    isStopArrivalIndexReady,
    getStopArrivals,
    RouteTraffic (..),
    SegmentTraffic (..),
    getRouteTraffic,
    mkStopEtaKey,
    mkStopEtaReadyKey,
    mkRouteKey,
    mkUpcomingRouteKey,
    utcToIST,
  )
where

import Data.Aeson
import Data.Aeson.Types
import qualified Data.Map as M
import qualified Data.Text as T
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import Domain.Utils (mapConcurrently)
import qualified EulerHS.Language as L
import EulerHS.Prelude hiding (encodeUtf8, fromStrict, id, map)
import qualified EulerHS.Types as ET
import Kernel.Prelude hiding (encodeUtf8)
import qualified Kernel.Storage.Hedis as Hedis
import qualified Kernel.Storage.InMem as IM
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Error (ExternalAPICallError (..), GenericError (..))
import Kernel.Types.Version (CloudType (..))
import Kernel.Utils.Common
import Servant (Capture, Get, JSON, (:>))

-- Route state enum for bus routes
data RouteState = ConfirmedHigh | Alternate | All | Schedule | ConfirmedMed
  deriving stock (Show, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

instance Hashable RouteState

utcToIST :: UTCTime -> UTCTime
utcToIST = addUTCTime 19800

-- Type for bus stop ETA information
data BusStopETA = BusStopETA
  { stopCode :: Text,
    stopName :: Maybe Text,
    arrivalTime :: UTCTime,
    arrivalTimeUnix :: Integer,
    etaSeconds :: Maybe Integer
  }
  deriving (Generic, Show, Eq, ToSchema)

instance FromJSON BusStopETA where
  parseJSON = withObject "BusStopETA" $ \v -> do
    stopCode <- v .: "stop_id"
    arrivalTimeUnix <- v .: "arrival_time" :: Parser Integer
    etaSeconds <- v .:? "eta_seconds"
    stopName <- v .:? "stop_name"
    let arrivalTime = utcToIST $ posixSecondsToUTCTime $ realToFrac arrivalTimeUnix
    return $ BusStopETA {..}

instance ToJSON BusStopETA where
  toJSON BusStopETA {..} =
    object
      [ "stop_id" .= stopCode,
        "arrival_time"
          .= floor @Double @Integer
            (realToFrac $ utcTimeToPOSIXSeconds arrivalTime),
        "eta_seconds" .= etaSeconds,
        "stop_name" .= stopName,
        "arrival_time_unix" .= arrivalTimeUnix
      ]

-- Type for bus data including location and ETAs
data BusData = BusData
  { latitude :: Double,
    longitude :: Double,
    timestamp :: Int,
    eta_data :: Maybe [BusStopETA],
    route_id :: Text,
    route_state :: Maybe RouteState,
    route_number :: Maybe Text,
    is_upcoming_trip :: Maybe Bool,
    previous_route_id :: Maybe Text,
    current_trip_id :: Maybe Text,
    bearing :: Maybe Double
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

data BusRouteInfo = BusRouteInfo
  { route_number :: Maybe Text,
    route_state :: RouteState
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

type BusRouteId = Text

data BusDataWithRoutesInfo = BusDataWithRoutesInfo
  { latitude :: Double,
    longitude :: Double,
    timestamp :: Int,
    vehicle_number :: Maybe Text,
    routes_info :: Maybe (M.Map BusRouteId BusRouteInfo),
    bearing :: Maybe Double
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

data FullBusData = FullBusData
  { vehicleNumber :: Text,
    busData :: BusData
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

-- Route with multiple buses
data RouteWithBuses = RouteWithBuses
  { routeId :: Text,
    buses :: [FullBusData]
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON)

-- Create Redis key for a route
mkRouteKey :: Maybe Text -> Text -> Text
mkRouteKey mbRedisPrefix routeId = case mbRedisPrefix of
  Just prefix | prefix /= "" -> prefix <> ":route:" <> routeId
  _ -> "route:" <> routeId

mkUpcomingRouteKey :: Maybe Text -> Text -> Text
mkUpcomingRouteKey mbRedisPrefix routeId = case mbRedisPrefix of
  Just prefix | prefix /= "" -> prefix <> ":route:upcoming:" <> routeId
  _ -> "route:upcoming:" <> routeId

-- Get all buses for a single route
getRoutesBuses :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, Hedis.HedisLTSFlowEnv r) => Text -> DIBC.IntegratedBPPConfig -> m RouteWithBuses
getRoutesBuses routeId integratedBppConfig = do
  let redisPrefix = case integratedBppConfig.providerConfig of
        DIBC.ONDC config -> config.redisPrefix
        DIBC.DIRECT config -> config.redisPrefix
        _ -> Nothing
  let key = mkRouteKey redisPrefix routeId
  busDataPairs <- Hedis.runInMultiCloudLTSRedisForListFromReplica $ Hedis.hGetAll key
  let buses = map (uncurry FullBusData) busDataPairs
  return $ RouteWithBuses routeId buses

getUpcomingRoutesBuses :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, Hedis.HedisLTSFlowEnv r) => Text -> DIBC.IntegratedBPPConfig -> m RouteWithBuses
getUpcomingRoutesBuses routeId integratedBppConfig = do
  let redisPrefix = case integratedBppConfig.providerConfig of
        DIBC.ONDC config -> config.redisPrefix
        DIBC.DIRECT config -> config.redisPrefix
        _ -> Nothing
  let key = mkUpcomingRouteKey redisPrefix routeId
  busDataPairs <- Hedis.runInMultiCloudLTSRedisForListFromReplica $ Hedis.hGetAll key
  let buses = map (uncurry FullBusData) busDataPairs
  return $ RouteWithBuses routeId buses

getBusesForRoutes :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, Hedis.HedisLTSFlowEnv r) => [Text] -> DIBC.IntegratedBPPConfig -> m [RouteWithBuses]
getBusesForRoutes routeCodes integratedBppConfig = mapConcurrently (\routeCode -> getRoutesBuses routeCode integratedBppConfig) routeCodes

hasLiveVehicles :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r, Hedis.HedisLTSFlowEnv r) => Text -> DIBC.IntegratedBPPConfig -> m Bool
hasLiveVehicles routeId integratedBppConfig = do
  let redisPrefix = case integratedBppConfig.providerConfig of
        DIBC.ONDC config -> config.redisPrefix
        DIBC.DIRECT config -> config.redisPrefix
        _ -> Nothing
  let key = mkRouteKey redisPrefix routeId
  cloudType <- asks (.cloudType)
  res <- case cloudType of
    Just GCP -> Hedis.runInMasterLTSRedisCell $ Hedis.ttl key
    _ -> Hedis.withLTSReplicaRedis $ Hedis.ttl key
  return $ res >= -1

-- | One bus due at a stop, from the per-stop arrival index gps-processor writes next to
-- @route:{id}@ (its @stop_eta_index@): @{prefix}:stop_eta:{stopCode}@, field
-- @{vehicleNumber}|{routeId}@, value @{"stop_id","arrival_time","ts"}@. @stop_id@ and
-- @arrival_time@ have their @eta_data@ names, so the value decodes to the same 'BusStopETA'.
-- @ts@ is when the entry was last written.
data StopArrival = StopArrival
  { vehicleNumber :: Text,
    routeId :: Text,
    publishedAt :: Maybe Integer,
    eta :: BusStopETA
  }
  deriving (Generic, Show, Eq)

data StopArrivalRecord = StopArrivalRecord
  { publishedAt :: Maybe Integer,
    eta :: BusStopETA
  }

instance FromJSON StopArrivalRecord where
  parseJSON = withObject "StopArrivalRecord" $ \v ->
    StopArrivalRecord <$> v .:? "ts" <*> parseJSON (Object v)

-- | Field @{vehicleNumber}|{routeId}@ and its record; Nothing for a malformed field.
toStopArrival :: (Text, StopArrivalRecord) -> Maybe StopArrival
toStopArrival (hashField, record) =
  case T.breakOn "|" hashField of
    (vehicleNumber, rest)
      | vehicleNumber /= "",
        Just routeId <- T.stripPrefix "|" rest,
        routeId /= "" ->
        Just StopArrival {vehicleNumber, routeId, publishedAt = record.publishedAt, eta = record.eta}
    _ -> Nothing

mkStopEtaKey :: Maybe Text -> Text -> Text
mkStopEtaKey mbRedisPrefix stopCode = case mbRedisPrefix of
  Just prefix | prefix /= "" -> prefix <> ":stop_eta:" <> stopCode
  _ -> "stop_eta:" <> stopCode

mkStopEtaReadyKey :: Maybe Text -> Text
mkStopEtaReadyKey mbRedisPrefix = case mbRedisPrefix of
  Just prefix | prefix /= "" -> prefix <> ":stop_eta:ready"
  _ -> "stop_eta:ready"

busRedisPrefix :: DIBC.IntegratedBPPConfig -> Maybe Text
busRedisPrefix integratedBppConfig = case integratedBppConfig.providerConfig of
  DIBC.ONDC config -> config.redisPrefix
  DIBC.DIRECT config -> config.redisPrefix
  _ -> Nothing

-- | Index entries older than this belong to a bus gps-processor lost track of (a restart
-- before it removed them): a live bus is rewritten every few seconds.
stopArrivalMaxAgeSeconds :: Integer
stopArrivalMaxAgeSeconds = 900

-- | Whether gps-processor keeps this fleet's per-stop index complete. It keeps
-- @{prefix}:stop_eta:ready@ alive (2 min TTL) only while it writes the index on every pod, so
-- turning the index off sends readers back to the route hashes. Read from the local cloud
-- only (an absent key must not fan out to peer clouds) and cached in memory for 30 s; any
-- error counts as not ready.
isStopArrivalIndexReady :: (MonadFlow m, CacheFlow m r, Hedis.HedisLTSFlowEnv r) => DIBC.IntegratedBPPConfig -> m Bool
isStopArrivalIndexReady integratedBppConfig = do
  let key = mkStopEtaReadyKey (busRedisPrefix integratedBppConfig)
  IM.withInMemCache ["StopEtaIndexReady", key] 30 $ do
    res <- withTryCatch "isStopArrivalIndexReady" $ Hedis.withLTSReplicaRedis (Hedis.safeGet @Value key)
    pure $ either (const False) isJust res

-- | Buses due at any of @stopCodes@ (a station's platforms), from the per-stop index: one
-- small hash per stop instead of every route through it. Local cloud only, like the ready
-- check that gates it. Drops entries older than 'stopArrivalMaxAgeSeconds'.
getStopArrivals :: (MonadFlow m, CacheFlow m r, Hedis.HedisLTSFlowEnv r) => [Text] -> DIBC.IntegratedBPPConfig -> m [StopArrival]
getStopArrivals stopCodes integratedBppConfig = do
  let redisPrefix = busRedisPrefix integratedBppConfig
  now <- floor . utcTimeToPOSIXSeconds <$> getCurrentTime
  arrivals <-
    concat
      <$> mapConcurrently
        (\stopCode -> mapMaybe toStopArrival <$> Hedis.withLTSReplicaRedis (Hedis.hGetAll @StopArrivalRecord (mkStopEtaKey redisPrefix stopCode)))
        stopCodes
  pure $ filter (\a -> maybe True (\ts -> now - ts <= stopArrivalMaxAgeSeconds) a.publishedAt) arrivals

-- | Traffic between two consecutive stops, as gps-processor serves it. @level@ is @normal@,
-- @slow@, @very_slow@ or @unknown@ (no recent bus to judge by, which is not @normal@).
data SegmentTraffic = SegmentTraffic
  { from_stop_id :: Text,
    to_stop_id :: Text,
    level :: Text,
    travel_seconds :: Maybe Int,
    free_flow_seconds :: Maybe Int
  }
  deriving (Generic, Show, Eq, FromJSON, ToJSON, ToSchema)

newtype RouteTraffic = RouteTraffic {segments :: [SegmentTraffic]}
  deriving stock (Generic, Show, Eq)
  deriving anyclass (FromJSON, ToJSON, ToSchema)

type SegmentTrafficAPI =
  "api" :> "v1" :> Capture "gtfsId" Text :> "data" :> "routes" :> Capture "routeId" Text :> "segment-traffic" :> Get '[JSON] RouteTraffic

-- | Live traffic on a route. Empty unless the fleet's provider config has @gpsProcessorUrl@.
-- Throws when gps-processor fails or takes over 2 s, so a failure is never cached or shown as no traffic.
getRouteTraffic :: (CoreMetrics m, MonadFlow m, CacheFlow m r, HasRequestId r) => Text -> DIBC.IntegratedBPPConfig -> m RouteTraffic
getRouteTraffic routeId integratedBppConfig =
  case mbGpsProcessorUrl of
    Nothing -> pure $ RouteTraffic []
    Just url -> IM.withInMemCache ["RouteTraffic", integratedBppConfig.feedKey, routeId] 30 $ do
      traffic <-
        awaitableFork "getRouteTraffic" $
          callAPI url (ET.client segmentTrafficAPI integratedBppConfig.feedKey routeId) "getRouteTraffic" segmentTrafficAPI
            >>= fromEitherM (ExternalAPICallError (Just "UNABLE_TO_CALL_SEGMENT_TRAFFIC_API") url)
      L.await (Just $ ET.Microseconds 2000000) traffic
        >>= either (\err -> throwError . InternalError $ "Route traffic unavailable: " <> show err) pure
  where
    segmentTrafficAPI = Proxy @SegmentTrafficAPI
    mbGpsProcessorUrl = case integratedBppConfig.providerConfig of
      DIBC.ONDC config -> config.gpsProcessorUrl
      DIBC.DIRECT config -> config.gpsProcessorUrl
      _ -> Nothing
