{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Corporate shuttle trips (Domain.Types.ShuttleTrip), stored as search requests: one employee's trip on one date and
-- session is one search request, made here and never sent to a BPP.
--
-- Where each part of the trip is kept:
--
--   * the employee: rider_id; the city and merchant: merchant_operating_city_id, merchant_id
--   * their stop and the office: the search's pickup and drop locations (location rows, linked by from_location_id /
--     to_location_id and location_mapping), stop to office in the morning and office to stop in the evening. A stop's
--     name is its location's title
--   * the stop codes: origin_stop_code / destination_stop_code, in the same order; the route: route_code
--   * when they board (their stop in the morning, the office in the evening): start_time; when they get off: valid_till
--   * date, session, status and trip id: the shuttle_service_date, shuttle_session, shuttle_status, shuttle_trip_id columns
--   * the HH:MM stop, office and slot times, the plan and the driver platform's ride: shuttle_details (JSON)
--
-- A trip with no route (cancelled, or not on a plan) has no stop codes and is read with no stop or office, as before;
-- its location rows stay as they were (a placeholder at 0,0 when it never had one) and are set again with its next leg.
module Storage.Queries.ShuttleTrip
  ( create,
    updateByPrimaryKey,
    findByPersonIdAndServiceDateAndSession,
    findAllByTripIdAndServiceDate,
    findAllByMerchantOperatingCityIdAndServiceDateAndSession,
  )
where

import Data.Containers.ListUtils (nubOrd)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Time (Day, addDays, addUTCTime)
import qualified Domain.Types.Location as DL
import Domain.Types.LocationAddress (LocationAddress (..))
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DPerson
import qualified Domain.Types.RiderPreferredOption as DRPO
import qualified Domain.Types.SearchRequest as DSR
import qualified Domain.Types.ShuttleTrip as DShuttleTrip
import Environment
import Kernel.Beam.Functions (updateOneWithKV)
import Kernel.Prelude
import Kernel.Types.Common (DistanceUnit (Meter), Seconds)
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, generateGUID, getCurrentTime, logError)
import qualified Sequelize as Se
import qualified SharedLogic.SharedCabPass as SharedCabPass
import qualified SharedLogic.SharedCabPassRules as Rules
import qualified Storage.Beam.SearchRequest as BeamSR
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.QueriesExtra.ShuttleTripSearch as QRow
import qualified Storage.Queries.SearchRequest as QSearchRequest

-- Reads -----------------------------------------------------------------------------------------------------------------

findByPersonIdAndServiceDateAndSession ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id DPerson.Person ->
  Day ->
  DShuttleTrip.ShuttleSession ->
  m (Maybe DShuttleTrip.ShuttleTrip)
findByPersonIdAndServiceDateAndSession personId serviceDate session =
  QRow.findRowByPersonIdAndServiceDateAndSession personId serviceDate session >>= \case
    Nothing -> pure Nothing
    Just row -> listToMaybe <$> withLocations [row]

-- | A trip's riders on one date: the employees a run of that trip carries.
findAllByTripIdAndServiceDate :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => Maybe Text -> Day -> m [DShuttleTrip.ShuttleTrip]
findAllByTripIdAndServiceDate tripId serviceDate = QRow.findRowsByTripIdAndServiceDate tripId serviceDate >>= withLocations

findAllByMerchantOperatingCityIdAndServiceDateAndSession ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  Day ->
  DShuttleTrip.ShuttleSession ->
  m [DShuttleTrip.ShuttleTrip]
findAllByMerchantOperatingCityIdAndServiceDateAndSession cityId serviceDate session =
  QRow.findRowsByMerchantOperatingCityIdAndServiceDateAndSession cityId serviceDate session >>= withLocations

-- | The rows as trips, their locations read in one query.
withLocations :: (EsqDBFlow m r, MonadFlow m, CacheFlow m r) => [QRow.ShuttleTripRow] -> m [DShuttleTrip.ShuttleTrip]
withLocations rows = do
  locations <- QRow.findLocations (nubOrd (concatMap (\row -> catMaybes [row.fromLocationId, row.toLocationId]) rows))
  let byId = Map.fromList [(location.id.getId, location) | location <- locations]
  pure (map (toTrip byId) rows)

toTrip :: Map.Map Text DL.Location -> QRow.ShuttleTripRow -> DShuttleTrip.ShuttleTrip
toTrip locations row =
  DShuttleTrip.ShuttleTrip
    { id = Id row.searchRequestId,
      personId = Id row.riderId,
      serviceDate = row.serviceDate,
      session = row.session,
      status = row.status,
      stopCode = stopCode,
      stopName = stopLocation >>= (.address.title),
      stopLat = fst <$> (stopLocation >>= coordinates),
      stopLon = snd <$> (stopLocation >>= coordinates),
      stopTime = details >>= (.stopTime),
      officeStopCode = officeStopCode,
      officeName = officeLocation >>= (.address.title),
      officeLat = fst <$> (officeLocation >>= coordinates),
      officeLon = snd <$> (officeLocation >>= coordinates),
      officeTime = details >>= (.officeTime),
      timeSlot = details >>= (.timeSlot),
      routeId = row.routeCode,
      tripId = row.tripId,
      chosenPlan = details >>= (.chosenPlan),
      bppRideId = details >>= (.bppRideId),
      merchantId = Id row.merchantId,
      merchantOperatingCityId = row.merchantOperatingCityId,
      createdAt = row.createdAt,
      updatedAt = fromMaybe row.createdAt (details >>= (.updatedAt))
    }
  where
    details = row.details
    (stopLocationId, officeLocationId, stopCode, officeStopCode) = case row.session of
      DShuttleTrip.MORNING -> (row.fromLocationId, row.toLocationId, row.originStopCode, row.destinationStopCode)
      DShuttleTrip.EVENING -> (row.toLocationId, row.fromLocationId, row.destinationStopCode, row.originStopCode)
    -- a stop or office is read only while the trip has its code (a trip with no route has neither)
    locationFor code locationId = code >> (locationId >>= (`Map.lookup` locations))
    stopLocation = locationFor stopCode stopLocationId
    officeLocation = locationFor officeStopCode officeLocationId

-- | A location's latitude and longitude, unless it is the 0,0 placeholder of a stop or office with no position.
coordinates :: DL.Location -> Maybe (Double, Double)
coordinates location = if location.lat == 0 && location.lon == 0 then Nothing else Just (location.lat, location.lon)

-- Writes ----------------------------------------------------------------------------------------------------------------

-- | A new trip: its search request with its pickup and drop locations (and their location_mapping rows).
create :: DShuttleTrip.ShuttleTrip -> Flow ()
create trip = do
  timeDiff <- SharedCabPass.cityTimeDiff trip.merchantOperatingCityId
  now <- getCurrentTime
  let (pickupPoint, dropPoint) = tripEnds trip
  pickup <- newLocation trip now pickupPoint
  dropOff <- newLocation trip now dropPoint
  let (startTime, endTime) = tripTimes timeDiff trip
      (originStopCode, destinationStopCode) = tripStopCodes trip
  QSearchRequest.createDSReq
    DSR.SearchRequest
      { id = cast trip.id,
        riderId = trip.personId,
        merchantId = trip.merchantId,
        merchantOperatingCityId = trip.merchantOperatingCityId,
        createdAt = trip.createdAt,
        startTime = startTime,
        validTill = endTime,
        fromLocation = pickup,
        toLocation = Just dropOff,
        stops = [],
        hasStops = Just False,
        routeCode = trip.routeId,
        originStopCode = originStopCode,
        destinationStopCode = destinationStopCode,
        shuttleSession = Just trip.session,
        shuttleServiceDate = Just trip.serviceDate,
        shuttleStatus = Just trip.status,
        shuttleTripId = trip.tripId,
        shuttleDetails = Just (toJSON (tripDetails trip now)),
        distanceUnit = Meter,
        riderPreferredOption = DRPO.OneWay,
        availablePaymentMethods = [],
        configInExperimentVersions = [],
        busLocationData = [],
        hasMultimodalSearch = Just False,
        allJourneysLoaded = Nothing,
        autoAssignEnabled = Nothing,
        autoAssignEnabledV2 = Nothing,
        backendAppVersion = Nothing,
        backendConfigVersion = Nothing,
        betterPointRideDistanceSaved = Nothing,
        betterPointWalkFromDrop = Nothing,
        betterPointWalkToPickup = Nothing,
        clientBundleVersion = Nothing,
        clientConfigVersion = Nothing,
        clientDevice = Nothing,
        clientId = Nothing,
        clientReactNativeVersion = Nothing,
        clientSdkVersion = Nothing,
        cloudType = Nothing,
        customerExtraFee = Nothing,
        device = Nothing,
        disabilityTag = Nothing,
        discoveredDropSpecialLocationId = Nothing,
        discoveredSpecialLocationId = Nothing,
        distance = Nothing,
        driverIdentifier = Nothing,
        estimatedRideDuration = Nothing,
        estimatedRideStaticDuration = Nothing,
        fromSpecialLocationId = Nothing,
        hasBetterPointSuggestion = Nothing,
        initiatedBy = Nothing,
        isAdvanceBookingEnabled = Nothing,
        isDashboardRequest = Nothing,
        isMeterRideSearch = Nothing,
        isMultimodalSearch = Nothing,
        isPetRide = Nothing,
        isSilentReallocationEnabled = Nothing,
        isWhatsappRequest = Nothing,
        language = Nothing,
        maxDistance = Nothing,
        multimodalSearchRequestId = Nothing,
        negativeFareAdjustment = Nothing,
        numberOfCabinBags = Nothing,
        numberOfCheckInBags = Nothing,
        numberOfPassengers = Nothing,
        offersFraudCheckFailureReason = Nothing,
        onSearchFailed = Nothing,
        parentSearchRequestId = Nothing,
        placeNameSource = Nothing,
        recentLocationId = Nothing,
        rescheduledFromBookingId = Nothing,
        returnTime = Nothing,
        roundTrip = Nothing,
        routeCacheUsed = Nothing,
        searchMode = Nothing,
        selectedPaymentInstrument = Nothing,
        selectedPaymentMethodId = Nothing,
        silentReallocationWindowSeconds = Nothing,
        syncSearch = Nothing,
        toSpecialLocationId = Nothing,
        totalRidesCount = Nothing,
        vehicleCategory = Nothing
      }

-- | The trip as it is now: its columns, and its stop and office locations when it has them (a trip with no route keeps
-- the locations it had).
updateByPrimaryKey :: DShuttleTrip.ShuttleTrip -> Flow ()
updateByPrimaryKey trip =
  QRow.findRowById trip.id.getId >>= \case
    Nothing -> logError $ "corporate shuttle: no search request for trip " <> trip.id.getId <> "; not updated"
    Just row -> do
      timeDiff <- SharedCabPass.cityTimeDiff trip.merchantOperatingCityId
      now <- getCurrentTime
      let (pickupPoint, dropPoint) = tripEnds trip
      whenJust row.fromLocationId $ \locationId -> refreshLocation now locationId pickupPoint
      whenJust row.toLocationId $ \locationId -> refreshLocation now locationId dropPoint
      let (startTime, endTime) = tripTimes timeDiff trip
          (originStopCode, destinationStopCode) = tripStopCodes trip
      updateOneWithKV
        [ Se.Set BeamSR.riderId trip.personId.getId,
          Se.Set BeamSR.merchantId trip.merchantId.getId,
          Se.Set BeamSR.merchantOperatingCityId (Just trip.merchantOperatingCityId.getId),
          Se.Set BeamSR.startTime startTime,
          Se.Set BeamSR.validTill endTime,
          Se.Set BeamSR.routeCode trip.routeId,
          Se.Set BeamSR.originStopCode originStopCode,
          Se.Set BeamSR.destinationStopCode destinationStopCode,
          Se.Set BeamSR.shuttleSession (Just trip.session),
          Se.Set BeamSR.shuttleServiceDate (Just trip.serviceDate),
          Se.Set BeamSR.shuttleStatus (Just trip.status),
          Se.Set BeamSR.shuttleTripId trip.tripId,
          Se.Set BeamSR.shuttleDetails (Just (toJSON (tripDetails trip now)))
        ]
        [Se.Is BeamSR.id $ Se.Eq trip.id.getId]

-- | A point the trip's search goes from or to: the employee's stop or the office, while the trip has its code (Nothing: the
-- trip has none, no route). Its position is kept as a location at 0,0 when the trip has none for it.
data TripPoint = TripPoint
  { pointLat :: Maybe Double,
    pointLon :: Maybe Double,
    pointName :: Maybe Text
  }

-- | The trip's pickup and drop: stop to office in the morning, office to stop in the evening.
tripEnds :: DShuttleTrip.ShuttleTrip -> (Maybe TripPoint, Maybe TripPoint)
tripEnds trip = case trip.session of
  DShuttleTrip.MORNING -> (stopPoint, officePoint)
  DShuttleTrip.EVENING -> (officePoint, stopPoint)
  where
    stopPoint = trip.stopCode >> Just (TripPoint trip.stopLat trip.stopLon trip.stopName)
    officePoint = trip.officeStopCode >> Just (TripPoint trip.officeLat trip.officeLon trip.officeName)

-- | The search's origin and destination stop codes, in the order of 'tripEnds'.
tripStopCodes :: DShuttleTrip.ShuttleTrip -> (Maybe Text, Maybe Text)
tripStopCodes trip = case trip.session of
  DShuttleTrip.MORNING -> (trip.stopCode, trip.officeStopCode)
  DShuttleTrip.EVENING -> (trip.officeStopCode, trip.stopCode)

tripDetails :: DShuttleTrip.ShuttleTrip -> UTCTime -> QRow.ShuttleTripDetails
tripDetails trip now =
  QRow.ShuttleTripDetails
    { stopTime = trip.stopTime,
      officeTime = trip.officeTime,
      timeSlot = trip.timeSlot,
      chosenPlan = trip.chosenPlan,
      bppRideId = trip.bppRideId,
      updatedAt = Just now
    }

-- | When the employee boards (their stop in the morning, the office in the evening) and gets off, by the trip's HH:MM times
-- on its date (a time earlier on the clock than the boarding is the next day). With no times: the whole service day.
tripTimes :: Seconds -> DShuttleTrip.ShuttleTrip -> (UTCTime, UTCTime)
tripTimes timeDiff trip =
  case boardAt of
    Nothing -> (dayStart, Rules.localMidnightUtc timeDiff (addDays 1 trip.serviceDate))
    Just board -> (clockAt board, maybe (clockAt board) (\alight -> clockAt (if alight < board then alight + 1440 else alight)) alightAt)
  where
    dayStart = Rules.localMidnightUtc timeDiff trip.serviceDate
    clockAt minutes = addUTCTime (fromIntegral (minutes * 60)) dayStart
    stopAt = trip.stopTime >>= hhmmMinutes
    officeAt = trip.officeTime >>= hhmmMinutes
    (boardAt, alightAt) = case trip.session of
      DShuttleTrip.MORNING -> (stopAt, officeAt)
      DShuttleTrip.EVENING -> (officeAt, stopAt)

-- | Minutes after midnight of an HH:MM time.
hhmmMinutes :: Text -> Maybe Int
hhmmMinutes clock = case T.splitOn ":" (T.strip clock) of
  [hh, mm] -> do
    hours <- readMaybe (toString hh)
    minutes <- readMaybe (toString mm)
    if hours >= 0 && minutes >= 0 && minutes < 60 then Just (hours * 60 + minutes) else Nothing
  _ -> Nothing

-- | A location row for one end of a new trip's search: the point, or a placeholder at 0,0 when the trip has none yet
-- (it is never read while the trip has no stop code, and is set when the trip gets its leg).
newLocation :: DShuttleTrip.ShuttleTrip -> UTCTime -> Maybe TripPoint -> Flow DL.Location
newLocation trip now point = do
  locationId <- generateGUID
  pure
    DL.Location
      { id = locationId,
        lat = fromMaybe 0 (point >>= (.pointLat)),
        lon = fromMaybe 0 (point >>= (.pointLon)),
        address = pointAddress (point >>= (.pointName)),
        createdAt = now,
        updatedAt = now,
        merchantId = Just trip.merchantId,
        merchantOperatingCityId = Just trip.merchantOperatingCityId
      }

-- | One end of a trip's search set to the trip's point, when it has one and the location says otherwise.
refreshLocation :: UTCTime -> Text -> Maybe TripPoint -> Flow ()
refreshLocation now locationId = \case
  Nothing -> pure ()
  Just point ->
    QL.findById (Id locationId) >>= \case
      Nothing -> logError $ "corporate shuttle: location " <> locationId <> " of a trip's search request is missing; not updated"
      Just location -> do
        let targetLat = fromMaybe 0 point.pointLat
            targetLon = fromMaybe 0 point.pointLon
        unless (location.lat == targetLat && location.lon == targetLon && location.address.title == point.pointName) $
          -- built whole rather than updated: Domain.Types.Location has another record with these field names
          QL.updateByPrimaryKey
            DL.Location
              { id = location.id,
                lat = targetLat,
                lon = targetLon,
                address = pointAddress point.pointName,
                createdAt = location.createdAt,
                updatedAt = now,
                merchantId = location.merchantId,
                merchantOperatingCityId = location.merchantOperatingCityId
              }

pointAddress :: Maybe Text -> LocationAddress
pointAddress name = LocationAddress {street = Nothing, door = Nothing, city = Nothing, state = Nothing, country = Nothing, building = Nothing, areaCode = Nothing, area = name, ward = Nothing, placeId = Nothing, instructions = Nothing, title = name, extras = Nothing}
