module Domain.Action.UI.DriverRideRequestList (getDriverRideRequestsList) where

import qualified API.Types.UI.DriverRideRequestList as APIT
import Control.Applicative ((<|>))
import qualified Data.Aeson as A
import qualified Data.HashMap.Strict as HM
import Data.List (nub)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (nominalDay)
import qualified Domain.Types.Common as DI
import qualified Domain.Types.Location as DL
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Domain.Types.SearchRequestForDriver as DSRD
import qualified Domain.Types.Trip as DTC
import qualified Environment
import Kernel.Prelude
import qualified Kernel.Storage.ClickhouseV2 as CH
import Kernel.Types.Id
import Kernel.Utils.Common
import Kernel.Utils.IOLogging (LoggerEnv (..), updateLogLevelAndRawSql)
import qualified Lib.Types.SpecialLocation as SL
import Storage.Clickhouse.ColumnValues (ColumnValues, boolValue, numberValue, readValue, textListValue, textValue, timeValue)
import qualified Storage.Clickhouse.Location as CHLocation
import qualified Storage.Clickhouse.SearchRequestDetails as CHSearchRequest
import qualified Storage.Clickhouse.SearchRequestForDriver as CHSRFD
import Tools.Error

-- | The ride requests sent to the driver at or after `from` and before `to`, newest first. Read
-- from ClickHouse only: the page of requests, then their search requests, then the locations.
getDriverRideRequestsList ::
  ( Maybe (Id Domain.Types.Person.Person),
    Id Domain.Types.Merchant.Merchant,
    Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Maybe Int ->
  Maybe Int ->
  UTCTime ->
  UTCTime ->
  Environment.Flow APIT.DriverRideRequestListResp
getDriverRideRequestsList (mbPersonId, _merchantId, _merchantOpCityId) mbLimit mbOffset from to = do
  driverId <- mbPersonId & fromMaybeM (PersonNotFound "No person found in token")
  let limit = fromMaybe defaultLimit mbLimit
      offset = fromMaybe 0 mbOffset
  when (from >= to) $
    throwError $ InvalidRequest "from must be before to"
  when (diffUTCTime to from > fromIntegral maxWindowDays * nominalDay) $
    throwError $ InvalidRequest ("from and to must not be more than " <> show maxWindowDays <> " days apart")
  now <- getCurrentTime
  when (from < addUTCTime (negate $ fromIntegral maxAgeDays * nominalDay) now) $
    throwError $ InvalidRequest ("from must not be more than " <> show maxAgeDays <> " days old")
  when (limit < 1 || limit > maxLimit) $
    throwError $ InvalidRequest ("limit must be between 1 and " <> show maxLimit)
  when (offset < 0) $
    throwError $ InvalidRequest "offset must not be negative"
  let detailsSince = addUTCTime (negate $ fromIntegral maxBookedAheadDays * nominalDay) from
  withoutDebugLogs $ do
    requests <- CHSRFD.findRideRequestsPage driverId from to limit offset >>= orFail driverId
    let searchRequestIds = nub $ mapMaybe (\(_, _, values, _) -> Id <$> textValue "search_request_id" values) requests
    searchRequests <- CHSearchRequest.findValuesByIds detailsSince searchRequestIds >>= orFail driverId
    let locationIds = nub $ concatMap (\(_, values) -> mapMaybe (`locationIdOf` values) ["from_location_id", "to_location_id"]) searchRequests
    locations <- CHLocation.findValuesByIds detailsSince locationIds >>= orFail driverId
    let searchRequestsById = HM.fromList [(searchRequestId.getId, values) | (searchRequestId, values) <- searchRequests]
        locationsById = HM.fromList [(locationId.getId, values) | (locationId, values) <- locations]
    pure $ APIT.DriverRideRequestListResp {requests = mkRideRequest now searchRequestsById locationsById <$> requests}
  where
    orFail driverId =
      either
        ( \err -> do
            logError $ "Ride request list ClickHouse read failed for driver " <> driverId.getId <> ": " <> err
            throwError $ InternalError "Failed to fetch ride requests"
        )
        pure

-- | The ClickHouse library logs every result at debug level, and these hold addresses.
withoutDebugLogs :: Environment.Flow a -> Environment.Flow a
withoutDebugLogs =
  local $ \env -> env {Environment.loggerEnv = updateLogLevelAndRawSql (Just $ max INFO env.loggerEnv.level) env.loggerEnv}

locationIdOf :: Text -> ColumnValues -> Maybe (Id DL.Location)
locationIdOf column searchRequest = Id <$> textValue column searchRequest

mkRideRequest ::
  UTCTime ->
  HM.HashMap Text ColumnValues ->
  HM.HashMap Text ColumnValues ->
  (Id DSRD.SearchRequestForDriver, CH.DateTime, ColumnValues, Int) ->
  APIT.RideRequestEntity
mkRideRequest now searchRequestsById locationsById (requestId, CH.DateTime sentAt, request, pulledWhileHidden) =
  APIT.RideRequestEntity
    { id = requestId,
      searchRequestId = Id <$> textValue "search_request_id" request,
      searchTryId = Id <$> textValue "search_try_id" request,
      status,
      notShown = status == APIT.WITHDRAWN && pulledWhileHidden == 1,
      sentAt,
      shownAt = timeValue "rendered_at" request,
      respondedAt = timeValue "responded_at" request,
      validTill = timeValue "search_request_valid_till" request,
      rideStartTime = timeValue "start_time" request,
      tripDistance = wholeNumber <$> positive "trip_estimated_distance" request,
      tripDuration = wholeNumber <$> positive "trip_estimated_duration" request,
      distanceToPickup = wholeNumber <$> (positive "display_distance_to_pickup" request <|> numberValue "actual_distance_to_pickup" request),
      durationToPickup = wholeNumber <$> (positive "display_duration_to_pickup" request <|> numberValue "duration_to_pickup" request),
      distanceUnit = readValue "distance_unit" request,
      baseFare = fee "base_fare",
      driverMinExtraFee = fee "driver_min_extra_fee",
      driverMaxExtraFee = fee "driver_max_extra_fee",
      driverStepFee = fee "driver_step_fee",
      driverDefaultStepFee = fee "driver_default_step_fee",
      commissionCharges = realToFrac <$> numberValue "commission_charges" request,
      currency = readValue "currency" request,
      vehicleServiceTier,
      vehicleServiceTierName = textValue "vehicle_service_tier_name" request,
      vehicleCategory = readValue "vehicle_category" request,
      airConditioned = boolValue "air_conditioned" request,
      parcelType = jsonOrTextValue "parcel_type" request,
      parcelQuantity = wholeNumber <$> positive "parcel_quantity" request,
      middleStopCount = wholeNumber <$> numberValue "middle_stop_count" request,
      isFavourite = boolValue "is_favourite" request,
      isSafetyPlus = boolValue "is_safety_plus" request,
      isForwardRequest = boolValue "is_forward_request" request,
      isAutoAccepted = boolValue "is_auto_accepted" request,
      tollCharges = if paysToll then realToFrac <$> (numberValue "toll_charges" =<< mbSearch) else Nothing,
      tollNames = if paysToll then nonEmptyList . textListValue "toll_names" =<< mbSearch else Nothing,
      tripCategory,
      roundTrip = boolValue "round_trip" =<< mbSearch,
      returnTime = timeValue "return_time" =<< mbSearch,
      isScheduled = boolValue "is_scheduled" =<< mbSearch,
      numberOfLuggages = wholeNumber <$> (numberValue "number_of_luggages" =<< mbSearch),
      numberOfCheckInBags = wholeNumber <$> (numberValue "number_of_check_in_bags" =<< mbSearch),
      numberOfCabinBags = wholeNumber <$> (numberValue "number_of_cabin_bags" =<< mbSearch),
      paymentMode = readValue "payment_mode" =<< mbSearch,
      specialLocationTag = textValue "special_location_tag" =<< mbSearch,
      specialLocationName = textValue "special_location_name" =<< mbSearch,
      pickupArea = SL.areaToText <$> (pickupZone =<< mbZone),
      dropArea = SL.areaToText <$> (dropZone =<< mbZone),
      pickup = mkLocation status <$> location "from_location_id",
      drop = mkLocation status <$> location "to_location_id"
    }
  where
    mbSearch = flip HM.lookup searchRequestsById =<< textValue "search_request_id" request
    vehicleServiceTier = readValue "vehicle_service_tier" request
    status = mkStatus now sentAt (readValue "response" request)
    tripCategory = jsonOrTextValue "trip_category" =<< mbSearch
    -- The search request has the route's toll for any vehicle and trip; the popup shows it by this rule.
    paysToll = fromMaybe False $ DTC.isTollApplicableForTrip <$> vehicleServiceTier <*> tripCategory
    mbZone = jsonOrTextValue "area" =<< mbSearch
    nonEmptyList names = if null names then Nothing else Just names
    location column = mbSearch >>= locationIdOf column >>= \locationId -> HM.lookup locationId.getId locationsById
    -- <column>_amount is exact and <column> is rounded; some copies have 0 for an unset amount.
    fee column = realToFrac <$> (positive (column <> "_amount") request <|> numberValue column request)

-- | No answer yet counts as pending for pendingWindow, and as expired after that.
mkStatus :: UTCTime -> UTCTime -> Maybe DI.SearchRequestForDriverResponse -> APIT.RideRequestStatus
mkStatus now sentAt = \case
  Just DI.Accept -> APIT.ACCEPTED
  Just DI.Reject -> APIT.REJECTED
  Just DI.Pulled -> APIT.WITHDRAWN
  Nothing
    | diffUTCTime now sentAt <= pendingWindow -> APIT.PENDING
    | otherwise -> APIT.EXPIRED

-- | Only an accepted request has the exact address and coordinates: a driver shouldn't be able to
-- look up where customers they never took live. The others have the area and city.
mkLocation :: APIT.RideRequestStatus -> ColumnValues -> APIT.RideRequestLocation
mkLocation status values =
  APIT.RideRequestLocation
    { lat = ifAccepted $ numberValue "lat" values,
      lon = ifAccepted $ numberValue "lon" values,
      address = if null addressParts then Nothing else Just (T.intercalate ", " addressParts),
      door,
      building,
      street,
      area,
      areaCode,
      city,
      state
    }
  where
    ifAccepted :: Maybe a -> Maybe a
    ifAccepted value = if status == APIT.ACCEPTED then value else Nothing
    door = ifAccepted $ textValue "door" values
    building = ifAccepted $ textValue "building" values
    street = ifAccepted $ textValue "street" values
    area = textValue "area" values
    city = textValue "city" values
    state = ifAccepted $ textValue "state" values
    areaCode = ifAccepted $ textValue "area_code" values
    addressParts = catMaybes [door, building, street, area, city, state, areaCode]

-- | For columns where 0 means unset: some copies of a row have 0 instead of NULL.
positive :: Text -> ColumnValues -> Maybe Double
positive column values = find (> 0) (numberValue column values)

wholeNumber :: Num a => Double -> a
wholeNumber = fromInteger . round

-- | For types that are JSON in the rows streamed to ClickHouse and plain text in older ones.
jsonOrTextValue :: (FromJSON a, Read a) => Text -> ColumnValues -> Maybe a
jsonOrTextValue column values = (A.decodeStrict . TE.encodeUtf8 =<< textValue column values) <|> readValue column values

pickupZone :: SL.Area -> Maybe SL.Area
pickupZone = \case
  SL.Pickup zoneId gateId -> Just $ SL.Pickup zoneId gateId
  SL.PickupDrop zoneId _ gateId -> Just $ SL.Pickup zoneId gateId
  SL.Drop _ -> Nothing
  SL.Default -> Nothing

dropZone :: SL.Area -> Maybe SL.Area
dropZone = \case
  SL.Drop zoneId -> Just $ SL.Drop zoneId
  SL.PickupDrop _ zoneId _ -> Just $ SL.Drop zoneId
  SL.Pickup _ _ -> Nothing
  SL.Default -> Nothing

defaultLimit :: Int
defaultLimit = 20

maxLimit :: Int
maxLimit = 100

maxWindowDays :: Int
maxWindowDays = 30

maxAgeDays :: Int
maxAgeDays = 90

-- | The customer app books at most 5 days ahead. A ride booked longer ahead than this comes back
-- without its search request and locations.
maxBookedAheadDays :: Int
maxBookedAheadDays = 7

pendingWindow :: NominalDiffTime
pendingWindow = 10 * 60
