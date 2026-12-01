{-# LANGUAGE DuplicateRecordFields #-}

module Lib.GtfsDataServer.Types where

import qualified BecknV2.FRFS.Enums
import Data.Aeson
import Data.Map.Strict (Map)
import Data.OpenApi ()
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (Day)
import Data.Time.Clock (addUTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Kernel.External.Maps (HasCoordinates (..))
import Kernel.External.Maps.Types (LatLong)
import Kernel.Prelude
import Kernel.Types.HideSecrets (HideSecrets (..))
import Kernel.Types.Time (Seconds)

sanitizeJsonQuotes :: Text -> Text
sanitizeJsonQuotes = T.replace "'" "\""

data Gate = Gate
  { gateName :: String,
    stopCode :: String,
    lat :: Double,
    lon :: Double
  }
  deriving (Generic, Show, ToJSON, FromJSON)

instance HasCoordinates Gate

data RouteStopMappingInMemoryServer = RouteStopMappingInMemoryServer
  { estimatedTravelTimeFromPreviousStop :: Maybe Seconds,
    providerCode :: Text,
    routeCode :: Text,
    sequenceNum :: Int,
    stopCode :: Text,
    stopName :: Text,
    stopPoint :: LatLong,
    vehicleType :: BecknV2.FRFS.Enums.VehicleCategory,
    hindiName :: Maybe Text,
    regionalName :: Maybe Text,
    parentStopCode :: Maybe Text,
    gates :: Maybe [Gate]
  }
  deriving (Generic, FromJSON, ToJSON, Show)

data StopInMemoryServer = StopInMemoryServer
  { stopCode :: Text,
    stopName :: Text,
    stopPoint :: LatLong
  }
  deriving (Generic, FromJSON, ToJSON, Show)

data RouteInfoNandi = RouteInfoNandi
  { id :: Text,
    shortName :: Maybe Text,
    longName :: Maybe Text,
    mode :: BecknV2.FRFS.Enums.VehicleCategory,
    agencyName :: Maybe Text,
    tripCount :: Maybe Int,
    startPoint :: LatLong,
    endPoint :: LatLong,
    stopCount :: Maybe Int,
    serviceTierType :: Maybe BecknV2.FRFS.Enums.ServiceTierType,
    encodedPolyline :: Maybe Text
  }
  deriving (Generic, FromJSON, ToJSON, Show)

-- | Per-stop ETA entry returned by GIMS' `bus-trip-schedule` endpoint. GIMS sends the arrival as a
-- Unix epoch under snake_case keys, so JSON is hand-written (mirrors the rider app's `BusStopETA`).
utcToIST :: UTCTime -> UTCTime
utcToIST = addUTCTime 19800

data BusStopETA = BusStopETA
  { stopCode :: Text,
    stopName :: Maybe Text,
    arrivalTime :: UTCTime,
    arrivalTimeUnix :: Integer,
    etaSeconds :: Maybe Integer
  }
  deriving (Generic, Show, Eq)

instance FromJSON BusStopETA where
  parseJSON = withObject "BusStopETA" $ \v -> do
    stopCode <- v .: "stop_id"
    arrivalTimeUnix <- v .: "arrival_time"
    etaSeconds <- v .:? "eta_seconds"
    stopName <- v .:? "stop_name"
    let arrivalTime = utcToIST $ posixSecondsToUTCTime $ realToFrac arrivalTimeUnix
    return $ BusStopETA {..}

instance ToJSON BusStopETA where
  toJSON BusStopETA {..} =
    object
      [ "stop_id" .= stopCode,
        "arrival_time" .= (floor (realToFrac (utcTimeToPOSIXSeconds arrivalTime) :: Double) :: Integer),
        "eta_seconds" .= etaSeconds,
        "stop_name" .= stopName,
        "arrival_time_unix" .= arrivalTimeUnix
      ]

data BusScheduleDetail = BusScheduleDetail
  { eta :: [BusStopETA],
    vehicle_no :: Text,
    service_tier :: BecknV2.FRFS.Enums.ServiceTierType,
    trip_number :: Maybe Int,
    waybill_no :: Maybe Text,
    is_active_trip :: Maybe Bool,
    is_completed :: Maybe Bool
  }
  deriving (Generic, FromJSON, ToJSON, Show)

type BusScheduleDetails = [BusScheduleDetail]

data ExtraInfo = ExtraInfo
  { fareStageNumber :: Maybe Text,
    providerStopCode :: Maybe Text,
    isStageStop :: Maybe Bool
  }
  deriving (Show, Generic, FromJSON, ToJSON)

data StopInfo = StopInfo
  { stopId :: Text,
    stopCode :: Text,
    stopName :: Text,
    sequenceNum :: Int,
    lat :: Double,
    lon :: Double
  }
  deriving (Show, Generic)

instance FromJSON StopInfo where
  parseJSON = withObject "StopInfo" $ \v ->
    StopInfo
      <$> v .: "stopId"
      <*> v .: "stopCode"
      <*> v .: "stopName"
      <*> v .: "sequence"
      <*> v .: "lat"
      <*> v .: "lon"

instance ToJSON StopInfo where
  toJSON (StopInfo sId sCode sName seqNum lat' lon') =
    object
      [ "stopId" .= sId,
        "stopCode" .= sCode,
        "stopName" .= sName,
        "sequence" .= seqNum,
        "lat" .= lat',
        "lon" .= lon'
      ]

data StopSchedule = StopSchedule
  { stopCode :: Text,
    arrivalTime :: Int,
    departureTime :: Int,
    sequenceNum :: Int
  }
  deriving (Show, Generic)

instance FromJSON StopSchedule where
  parseJSON = withObject "StopSchedule" $ \v ->
    StopSchedule
      <$> v .: "stopCode"
      <*> v .: "arrivalTime"
      <*> v .: "departureTime"
      <*> v .: "sequence"

instance ToJSON StopSchedule where
  toJSON (StopSchedule sCode arrTime depTime seqNum) =
    object
      [ "stopCode" .= sCode,
        "arrivalTime" .= arrTime,
        "departureTime" .= depTime,
        "sequence" .= seqNum
      ]

data TripStopDetail = TripStopDetail
  { stopId :: Text,
    stopCode :: Text,
    stopName :: Maybe Text,
    platformCode :: Maybe Text,
    lat :: Double,
    lon :: Double,
    scheduledArrival :: Int,
    scheduledDeparture :: Int,
    extraInfo :: Maybe ExtraInfo,
    stopPosition :: Int
  }
  deriving (Generic, Show)

instance FromJSON TripStopDetail where
  parseJSON = withObject "TripStopDetail" $ \obj -> do
    headsignParser <- do
      mHeadsignText <- obj .:? "headsign"
      case mHeadsignText of
        Nothing -> pure Nothing
        Just headsignText -> do
          let sanitized = sanitizeJsonQuotes headsignText
          case eitherDecodeStrict (TE.encodeUtf8 sanitized) of
            Right (Object headsignObj) -> do
              ei <- parseJSON (Object headsignObj)
              pure (Just ei)
            Right (String jsonString) -> do
              case eitherDecodeStrict (TE.encodeUtf8 (sanitizeJsonQuotes jsonString)) of
                Right (Object headsignObj) -> do
                  ei <- parseJSON (Object headsignObj)
                  pure (Just ei)
                _ -> pure (Just (ExtraInfo (Just headsignText) Nothing Nothing))
            _ -> pure (Just (ExtraInfo (Just headsignText) Nothing Nothing))
    TripStopDetail
      <$> obj .: "stopId"
      <*> obj .: "stopCode"
      <*> obj .:? "stopName"
      <*> obj .:? "platformCode"
      <*> obj .: "lat"
      <*> obj .: "lon"
      <*> obj .: "scheduledArrival"
      <*> obj .: "scheduledDeparture"
      <*> pure headsignParser
      <*> obj .: "stopPosition"

instance ToJSON TripStopDetail where
  toJSON (TripStopDetail sId sCode sName pCode lat' lon' schedArr schedDep ei stopPos) =
    object
      [ "stopId" .= sId,
        "stopCode" .= sCode,
        "stopName" .= sName,
        "platformCode" .= pCode,
        "lat" .= lat',
        "lon" .= lon',
        "scheduledArrival" .= schedArr,
        "scheduledDeparture" .= schedDep,
        "extraInfo" .= ei,
        "stopPosition" .= stopPos
      ]

data TripDetails = TripDetails
  { tripId :: Text,
    stops :: [TripStopDetail]
  }
  deriving (Generic, Show)

instance FromJSON TripDetails where
  parseJSON = withObject "TripDetails" $ \obj ->
    TripDetails
      <$> obj .: "tripId"
      <*> obj .: "stops"

instance ToJSON TripDetails where
  toJSON (TripDetails tid ss) =
    object ["tripId" .= tid, "stops" .= ss]

-- | Single stop-code lookup response (GIMS "stop-code" endpoint).
newtype StopCodeResponse = StopCodeResponse
  { stop_code :: Text
  }
  deriving (Generic, FromJSON, ToJSON, Show)

data GimsTripAction
  = GimsTripActionStart
  | GimsTripActionEnd
  | GimsTripActionReset
  deriving (Show, Read, Eq, Ord, Generic)

instance ToJSON GimsTripAction where
  toJSON GimsTripActionStart = toJSON ("start" :: Text)
  toJSON GimsTripActionEnd = toJSON ("end" :: Text)
  toJSON GimsTripActionReset = toJSON ("reset" :: Text)

instance FromJSON GimsTripAction where
  parseJSON = withText "GimsTripAction" $ \case
    "start" -> pure GimsTripActionStart
    "end" -> pure GimsTripActionEnd
    "reset" -> pure GimsTripActionReset
    v -> fail $ "Unknown GimsTripAction: " <> T.unpack v

data GimsTripActionReq = GimsTripActionReq
  { action :: GimsTripAction,
    tripNumber :: Maybe Int,
    timestamp :: Maybe Int64,
    gimsConductorId :: Maybe Text,
    gimsDriverId :: Maybe Text,
    vehicleNumber :: Maybe Text
  }
  deriving (Generic, Show)

instance FromJSON GimsTripActionReq where
  parseJSON = withObject "GimsTripActionReq" $ \o ->
    GimsTripActionReq
      <$> o .: "action"
      <*> o .:? "trip_number"
      <*> o .:? "timestamp"
      <*> o .:? "conductor_token"
      <*> o .:? "driver_token"
      <*> o .:? "vehicle_number"

instance ToJSON GimsTripActionReq where
  toJSON GimsTripActionReq {..} =
    object
      [ "action" .= action,
        "trip_number" .= tripNumber,
        "timestamp" .= timestamp,
        "conductor_token" .= gimsConductorId,
        "driver_token" .= gimsDriverId,
        "vehicle_number" .= vehicleNumber
      ]

data GimsCurrentOperationResp = GimsCurrentOperationResp
  { waybill_no :: Text,
    number_of_trips :: Int,
    trip_numbers :: Maybe [Int],
    gimsConductorId :: Maybe Text,
    gimsDriverId :: Maybe Text
  }
  deriving (Generic, Show)

instance FromJSON GimsCurrentOperationResp where
  parseJSON = withObject "GimsCurrentOperationResp" $ \o ->
    GimsCurrentOperationResp
      <$> o .: "waybill_no"
      <*> o .: "number_of_trips"
      <*> o .:? "trip_numbers"
      <*> o .:? "conductor_token"
      <*> o .:? "driver_token"

instance ToJSON GimsCurrentOperationResp where
  toJSON GimsCurrentOperationResp {..} =
    object
      [ "waybill_no" .= waybill_no,
        "number_of_trips" .= number_of_trips,
        "trip_numbers" .= trip_numbers,
        "conductor_token" .= gimsConductorId,
        "driver_token" .= gimsDriverId
      ]

data GimsActiveTripResp = GimsActiveTripResp
  { waybill_no :: Text,
    active_trip_number :: Maybe Int,
    route_id :: Maybe Text
  }
  deriving (Generic, FromJSON, ToJSON, Show)

data GimsCurrentTripDetailsReq = GimsCurrentTripDetailsReq
  { previousTripNumber :: Int,
    gimsConductorId :: Maybe Text,
    gimsDriverId :: Maybe Text,
    vehicleNumber :: Maybe Text
  }
  deriving (Generic, Show)

instance FromJSON GimsCurrentTripDetailsReq where
  parseJSON = withObject "GimsCurrentTripDetailsReq" $ \o ->
    GimsCurrentTripDetailsReq
      <$> o .: "previous_trip_number"
      <*> o .:? "conductor_token"
      <*> o .:? "driver_token"
      <*> o .:? "vehicle_number"

instance ToJSON GimsCurrentTripDetailsReq where
  toJSON GimsCurrentTripDetailsReq {..} =
    object
      [ "previous_trip_number" .= previousTripNumber,
        "conductor_token" .= gimsConductorId,
        "driver_token" .= gimsDriverId,
        "vehicle_number" .= vehicleNumber
      ]

data GimsTripInfo = GimsTripInfo
  { trip_number :: Int,
    route_id :: Text,
    route_number :: Text,
    route_name :: Text,
    is_active_trip :: Bool,
    duty_date :: Maybe Text,
    start_time :: Maybe Text,
    end_time :: Maybe Text
  }
  deriving stock (Generic, Show)
  deriving anyclass (ToJSON)

instance FromJSON GimsTripInfo where
  parseJSON = withObject "GimsTripInfo" $ \v -> do
    trip_number <- v .: "trip_number"
    route_id <- v .: "route_id"
    route_number <- fromMaybe route_id <$> (v .:? "route_number")
    route_name <- fromMaybe "" <$> (v .:? "route_name")
    is_active_trip <- v .: "is_active_trip"
    duty_date <- v .:? "duty_date"
    start_time <- v .:? "start_time"
    end_time <- v .:? "end_time"
    return GimsTripInfo {..}

data GimsCurrentTripDetailsResp = GimsCurrentTripDetailsResp
  { waybillNo :: Text,
    vehicleNumber :: Text,
    gimsConductorId :: Maybe Text,
    gimsDriverId :: Maybe Text,
    history :: [GimsTripInfo],
    current :: Maybe GimsTripInfo,
    upcoming :: [GimsTripInfo]
  }
  deriving (Generic, Show)

instance FromJSON GimsCurrentTripDetailsResp where
  parseJSON = withObject "GimsCurrentTripDetailsResp" $ \o ->
    GimsCurrentTripDetailsResp
      <$> o .: "waybill_no"
      <*> o .: "vehicle_number"
      <*> o .:? "conductor_token"
      <*> o .:? "driver_token"
      <*> o .: "history"
      <*> o .:? "current"
      <*> o .: "upcoming"

instance ToJSON GimsCurrentTripDetailsResp where
  toJSON GimsCurrentTripDetailsResp {..} =
    object
      [ "waybill_no" .= waybillNo,
        "vehicle_number" .= vehicleNumber,
        "conductor_token" .= gimsConductorId,
        "driver_token" .= gimsDriverId,
        "history" .= history,
        "current" .= current,
        "upcoming" .= upcoming
      ]

data GimsOperationAnchor = GimsOperationAnchor
  { gimsConductorId :: Maybe Text,
    gimsDriverId :: Maybe Text,
    vehicleNumber :: Maybe Text
  }
  deriving (Generic, Show)

instance FromJSON GimsOperationAnchor where
  parseJSON = withObject "GimsOperationAnchor" $ \o ->
    GimsOperationAnchor
      <$> o .:? "conductor_token"
      <*> o .:? "driver_token"
      <*> o .:? "vehicle_number"

instance ToJSON GimsOperationAnchor where
  toJSON GimsOperationAnchor {..} =
    object
      [ "conductor_token" .= gimsConductorId,
        "driver_token" .= gimsDriverId,
        "vehicle_number" .= vehicleNumber
      ]

instance HideSecrets GimsOperationAnchor where
  hideSecrets = identity

-- | Verify conductor badge token against device serial number (GIMS "verify" endpoint).
data GimsVerifyReq = GimsVerifyReq
  { operator_badge_token :: Text,
    device_serial_number :: Text
  }
  deriving (Generic, FromJSON, ToJSON, Show)

instance HideSecrets GimsVerifyReq where
  hideSecrets = identity

newtype GimsVerifyResp = GimsVerifyResp
  { verified :: Bool
  }
  deriving (Generic, FromJSON, ToJSON, Show)

-- | Employee login request for conductor GIMS auth (driver-app only).
-- `auth_type` selects which identifier is sent: "Email" -> email_hash (hashed,
-- PII), "EmployeeId" -> employee_id (plain; it is a username, not a secret).
-- Only the matching identifier is populated; omitNothingFields keeps the unused one
-- off the wire so the existing Email contract is unchanged. The password is always
-- pre-hashed: SHA256(hashSalt <> value).
data GimsEmployeeLoginReq = GimsEmployeeLoginReq
  { auth_type :: Maybe Text,
    email_hash :: Maybe Text,
    employee_id :: Maybe Text,
    password_hash :: Text
  }
  deriving (Generic, Show)

instance ToJSON GimsEmployeeLoginReq where
  toJSON = genericToJSON defaultOptions {omitNothingFields = True}

instance FromJSON GimsEmployeeLoginReq where
  parseJSON = genericParseJSON defaultOptions

instance HideSecrets GimsEmployeeLoginReq where
  hideSecrets GimsEmployeeLoginReq {..} =
    GimsEmployeeLoginReq
      { auth_type = auth_type,
        email_hash = "***" <$ email_hash,
        employee_id = employee_id,
        password_hash = "***"
      }

-- | Roles GIMS recognises for an employee. Wire form is lowercase
-- (\"driver\" / \"conductor\"); parser is case-insensitive. Unknown values
-- fail the whole login response — keep this in sync with the Rust enum.
data GimsEmployeeRole = GimsDriver | GimsConductor
  deriving (Generic, Show, Eq)

instance FromJSON GimsEmployeeRole where
  parseJSON = withText "GimsEmployeeRole" $ \t -> case T.toLower t of
    "driver" -> pure GimsDriver
    "conductor" -> pure GimsConductor
    other -> fail $ "Unknown GIMS employee role: " <> T.unpack other

instance ToJSON GimsEmployeeRole where
  toJSON GimsDriver = String "driver"
  toJSON GimsConductor = String "conductor"

-- | Response from the employee login endpoint (driver-app only).
data GimsEmployeeLoginResp = GimsEmployeeLoginResp
  { verified :: Bool,
    token :: Maybe Text,
    role :: Maybe GimsEmployeeRole
  }
  deriving (Generic, FromJSON, ToJSON, Show)

-- | v2 depot identity. @depot_id@ is the stable key we persist; @depot_code@ is a display short
-- code that is nullable and not unique across depots, so it is never used as a key.
data DepotInfo = DepotInfo
  { depot_id :: Text,
    depot_code :: Maybe Text,
    depot_name :: Text
  }
  deriving (Generic, FromJSON, ToJSON, ToSchema, Show)

data DepotVehicleInfo = DepotVehicleInfo
  { fleet_no :: Text,
    vehicle_no :: Maybe Text,
    status :: Maybe Text,
    service_type :: Maybe Text
  }
  deriving (Generic, FromJSON, ToJSON, ToSchema, Show)

-- | A fleet's current operating state. Only @depot_id@ is guaranteed: everything else is null when
-- the bus has no open waybill, which GIMS returns as a 200 since it is a normal state, not an error.
data FleetOperationInfo = FleetOperationInfo
  { depot_id :: Text,
    depot_name :: Maybe Text,
    waybill_no :: Maybe Text,
    schedule_no :: Maybe Text,
    conductor_code :: Maybe Text,
    driver_code :: Maybe Text,
    service_type :: Maybe Text
  }
  deriving (Generic, FromJSON, ToJSON, Show)

-- Dated source assignments; raw vehicle aliases and trip flags are not GPS evidence.
data MonitoringAssignmentTrip = MonitoringAssignmentTrip
  { tripId :: Text,
    routeId :: Maybe Text,
    routeNumber :: Maybe Text,
    routeName :: Maybe Text,
    direction :: Maybe Text,
    tripNumber :: Int,
    tripOrder :: Int,
    tripType :: Maybe Text,
    scheduledStart :: Maybe Text,
    scheduledEnd :: Maybe Text,
    recordedActive :: Bool,
    recordedCompleted :: Maybe Bool,
    actualStart :: Maybe Text,
    actualEnd :: Maybe Text,
    plannedKm :: Maybe Double
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data MonitoringAssignment = MonitoringAssignment
  { waybillId :: Text,
    waybillNo :: Maybe Text,
    depotId :: Text,
    serviceDate :: Day,
    vehicleIdentifier :: Maybe Text,
    driverToken :: Maybe Text,
    conductorToken :: Maybe Text,
    scheduleNo :: Maybe Text,
    status :: Maybe Text,
    isFlexi :: Bool,
    updatedAt :: Maybe UTCTime,
    trips :: [MonitoringAssignmentTrip]
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data MonitoringAssignments = MonitoringAssignments
  { depotId :: Text,
    serviceDate :: Day,
    source :: Text,
    observedAt :: UTCTime,
    rows :: [MonitoringAssignment],
    total :: Int,
    page :: Int,
    pageSize :: Int
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data MonitoringRoute = MonitoringRoute
  { routeId :: Text,
    routeNumber :: Maybe Text,
    routeName :: Maybe Text,
    direction :: Maybe Text,
    scheduledSchedules :: Int,
    allocatedWaybills :: Int,
    allocatedVehicles :: Int
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data MonitoringRoutes = MonitoringRoutes
  { depotId :: Text,
    serviceDate :: Day,
    source :: Text,
    observedAt :: UTCTime,
    rows :: [MonitoringRoute],
    total :: Int,
    page :: Int,
    pageSize :: Int
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

-- Roster assignment for the day, not attendance. No names or contacts.
data MonitoringCrew = MonitoringCrew
  { employeeId :: Text,
    token :: Maybe Text,
    designation :: Maybe Text,
    masterStatus :: Maybe Text,
    assignedWaybills :: Int,
    assignedRoles :: [Text]
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data MonitoringCrewPage = MonitoringCrewPage
  { depotId :: Text,
    serviceDate :: Day,
    source :: Text,
    observedAt :: UTCTime,
    rows :: [MonitoringCrew],
    total :: Int,
    page :: Int,
    pageSize :: Int
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data MonitoringOverview = MonitoringOverview
  { depotId :: Text,
    serviceDate :: Day,
    source :: Text,
    observedAt :: UTCTime,
    registeredVehicles :: Int,
    waybills :: Int,
    allocatedVehicleIdentifiers :: Int,
    matchedVehicles :: Int,
    otherDepotVehicles :: Int,
    unmatchedVehicleIdentifiers :: Int,
    rosteredCrew :: Int,
    assignedCrewTokens :: Int,
    unrosteredCrewTokens :: Int,
    waybillsByStatus :: Map Text Int,
    scheduledRoutes :: Int,
    allocatedRoutes :: Int,
    plannedTrips :: Int,
    startedTrips :: Int,
    completedTrips :: Int,
    activeTrips :: Int,
    overdueUnstartedTrips :: Maybe Int,
    tripsByHour :: [MonitoringTripHour]
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

-- Trips by planned start hour (IST); started/completed come from source-recorded times.
data MonitoringTripHour = MonitoringTripHour
  { hour :: Int,
    planned :: Int,
    started :: Int,
    completed :: Int
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

-- | GIMS forwards @POST /graphql@ to the OTP instance that serves @gtfs_id@ (GTFS GraphQL, @/otp/gtfs/v1@). Same
-- shape as GIMS' own GraphQLRequest; @city@ is the legacy instance selector and stays empty when a feed is given.
data GtfsGraphQLRequest = GtfsGraphQLRequest
  { query :: Text,
    variables :: Maybe Value,
    operation_name :: Maybe Text,
    city :: Maybe Text,
    gtfs_id :: Maybe Text
  }
  deriving (Generic, Show, ToJSON, FromJSON)

-- | One feed's timetable for one service day, as the shared-run materialiser reads it: every route of the feed, every
-- trip the calendar runs that day, every stop time. Ids are OTP ids ("<feed>:<gtfs id>"); 'gtfsLocalId' strips the feed.
data GtfsTimetableRoute = GtfsTimetableRoute
  { gtfsId :: Text,
    shortName :: Maybe Text,
    longName :: Maybe Text,
    patterns :: [GtfsTimetablePattern]
  }
  deriving (Generic, Show, FromJSON, ToJSON)

newtype GtfsTimetablePattern = GtfsTimetablePattern
  { tripsForDate :: [GtfsTimetableTrip]
  }
  deriving (Generic, Show, FromJSON, ToJSON)

data GtfsTimetableTrip = GtfsTimetableTrip
  { gtfsId :: Text,
    tripHeadsign :: Maybe Text,
    stoptimes :: [GtfsTimetableStopTime]
  }
  deriving (Generic, Show, FromJSON, ToJSON)

-- | Times are GTFS seconds after the service day's midnight (so 08:30 is 30600; past-midnight trips exceed 86400).
data GtfsTimetableStopTime = GtfsTimetableStopTime
  { scheduledArrival :: Int,
    scheduledDeparture :: Int,
    stopPosition :: Int,
    stop :: GtfsTimetableStop
  }
  deriving (Generic, Show, FromJSON, ToJSON)

data GtfsTimetableStop = GtfsTimetableStop
  { gtfsId :: Text,
    code :: Maybe Text,
    name :: Maybe Text,
    lat :: Double,
    lon :: Double
  }
  deriving (Generic, Show, FromJSON, ToJSON)

-- | The GTFS id without OTP's feed prefix: "corp_chennai:CORP-ACME-1" -> "CORP-ACME-1".
gtfsLocalId :: Text -> Text
gtfsLocalId = snd . T.breakOnEnd ":"

-- | The @data.routes@ of the timetable query, or the query's first GraphQL error.
newtype GtfsTimetableResp = GtfsTimetableResp {routes :: [GtfsTimetableRoute]}
  deriving (Generic, Show)

instance FromJSON GtfsTimetableResp where
  parseJSON = withObject "GtfsTimetableResp" $ \o -> do
    mbErrors <- o .:? "errors"
    case mbErrors of
      Just (err : _) -> do
        msg <- withObject "GraphQLError" (.: "message") err
        fail ("GTFS GraphQL error: " <> msg)
      _ -> do
        payload <- o .: "data"
        GtfsTimetableResp <$> payload .: "routes"
