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
import qualified Storage.Clickhouse.Location as CHLocation
import qualified Storage.Clickhouse.SearchRequestDetails as CHSearchRequest
import qualified Storage.Clickhouse.SearchRequestForDriver as CHSRFD
import Tools.Error

-- | The ride requests sent to the driver at or after `from` and before `to`, newest first. Read
-- from ClickHouse only: the page of requests, their details, search requests, search tries and
-- locations.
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
  page <- CHSRFD.findRideRequestsPage driverId from to limit offset >>= orFail driverId
  details <- CHSRFD.findRideRequestDetails driverId from to [srfdId | (srfdId, _, _, _) <- page] >>= orFail driverId
  let detailsById = HM.fromList [(srfdId.getId, detail) | (srfdId, detail) <- details]
      searchRequestIds = nub $ mapMaybe ((.searchRequestId) . snd) details
  searchRequests <- CHSearchRequest.findSearchRequestsByIds detailsSince searchRequestIds >>= orFail driverId
  -- Only adds the offer's trip category: without it the search request's is used.
  searchTries <-
    CHSearchRequest.findTripCategoriesBySearchTryIds detailsSince (nub $ map ((.searchTryId) . snd) details)
      >>= either (\err -> [] <$ logError ("Ride request list search try read failed for driver " <> driverId.getId <> ": " <> err)) pure
  let locationIds = nub $ concatMap (\(_, searchRequest) -> catMaybes [searchRequest.fromLocationId, searchRequest.toLocationId]) searchRequests
  locations <- CHLocation.findAddressesByIds detailsSince locationIds >>= orFail driverId
  let searchRequestsById = HM.fromList [(searchRequestId.getId, searchRequest) | (searchRequestId, searchRequest) <- searchRequests]
      tripCategoriesByTryId = HM.fromList [(searchTryId.getId, tripCategory) | (searchTryId, Just tripCategory) <- searchTries]
      locationsById = HM.fromList [(locationId.getId, location) | (locationId, location) <- locations]
      mkRequest (srfdId, CH.DateTime sentAt, outcome, pulledWhileHidden) =
        let mbDetails = HM.lookup srfdId.getId detailsById
            mbSearch = flip HM.lookup searchRequestsById . (.getId) =<< (.searchRequestId) =<< mbDetails
            mbTryCategory = flip HM.lookup tripCategoriesByTryId . (.getId) . (.searchTryId) =<< mbDetails
         in mkRideRequest now locationsById srfdId sentAt outcome pulledWhileHidden mbDetails mbSearch mbTryCategory
  pure $ APIT.DriverRideRequestListResp {requests = map mkRequest page}
  where
    orFail driverId =
      either
        ( \err -> do
            logError $ "Ride request list ClickHouse read failed for driver " <> driverId.getId <> ": " <> err
            throwError $ InternalError "Failed to fetch ride requests"
        )
        pure

mkRideRequest ::
  UTCTime ->
  HM.HashMap Text CHLocation.LocationAddress ->
  Id DSRD.SearchRequestForDriver ->
  UTCTime ->
  Text ->
  Int ->
  Maybe CHSRFD.RideRequestDetails ->
  Maybe CHSearchRequest.SearchRequestDetails ->
  Maybe Text ->
  APIT.RideRequestEntity
mkRideRequest now locationsById requestId sentAt outcome pulledWhileHidden mbDetails mbSearch mbTryCategory =
  APIT.RideRequestEntity
    { id = requestId,
      status,
      notShown = status == APIT.WITHDRAWN && pulledWhileHidden == 1,
      sentAt,
      tripDistance = find (> 0) . (.tripDistance) =<< mbDetails,
      tripDuration = fmap Seconds . find (> 0) . (.tripDuration) =<< mbDetails,
      distanceToPickup = fmap Meters $ (find (> 0) . (.displayDistanceToPickup) =<< mbDetails) <|> ((.actualDistanceToPickup) =<< mbDetails),
      -- baseFareAmount is exact and baseFareRounded rounded; some copies have 0 for an unset amount.
      baseFare = fmap realToFrac $ (find (> 0) . (.baseFareAmount) =<< mbDetails) <|> ((.baseFareRounded) =<< mbDetails),
      currency = readMaybe . T.unpack =<< (.currency) =<< mbDetails,
      vehicleServiceTier,
      vehicleServiceTierName = nonBlank . (.vehicleServiceTierName) =<< mbDetails,
      middleStopCount = (.middleStopCount) =<< mbDetails,
      tollCharges = if paysToll then realToFrac <$> ((.tollCharges) =<< mbSearch) else Nothing,
      tollNames = if paysToll then nonEmptyList . tollNamesOf =<< (.tollNames) =<< mbSearch else Nothing,
      tripCategory,
      roundTrip = textBool =<< (.roundTrip) =<< mbSearch,
      returnTime = (.returnTime) =<< mbSearch,
      isScheduled = textBool =<< (.isScheduled) =<< mbSearch,
      specialLocationTag = nonBlank . (.specialLocationTag) =<< mbSearch,
      pickup = mkLocation status <$> location (.fromLocationId),
      drop = mkLocation status <$> location (.toLocationId)
    }
  where
    status = mkStatus now sentAt (readMaybe $ T.unpack outcome)
    vehicleServiceTier = readMaybe . T.unpack =<< (.serviceTier) =<< mbDetails
    -- The search try has the category of the offer the popup showed; the search request often has none.
    tripCategory = (jsonOrText =<< mbTryCategory) <|> (jsonOrText =<< (.tripCategory) =<< mbSearch)
    -- The search request has the route's toll for any vehicle and trip; the popup shows it by this rule.
    paysToll = fromMaybe False $ DTC.isTollApplicableForTrip <$> vehicleServiceTier <*> tripCategory
    nonEmptyList names = if null names then Nothing else Just names
    tollNamesOf names = catMaybes $ fromMaybe [] (A.decodeStrict @[Maybe Text] (TE.encodeUtf8 names))
    location field = mbSearch >>= field >>= \locationId -> HM.lookup locationId.getId locationsById

-- | No answer yet counts as pending for pendingWindow, and as expired after that.
mkStatus :: UTCTime -> UTCTime -> Maybe DI.SearchRequestForDriverResponse -> APIT.RideRequestStatus
mkStatus now sentAt = \case
  Just DI.Accept -> APIT.ACCEPTED
  Just DI.Reject -> APIT.REJECTED
  Just DI.Pulled -> APIT.WITHDRAWN
  Nothing
    | diffUTCTime now sentAt <= pendingWindow -> APIT.PENDING
    | otherwise -> APIT.EXPIRED

-- | Only an accepted request has the full address: a driver shouldn't be able to look up where
-- customers they never took live. The others have the area and city.
mkLocation :: APIT.RideRequestStatus -> CHLocation.LocationAddress -> APIT.RideRequestLocation
mkLocation status location =
  APIT.RideRequestLocation
    { address = if null addressParts then Nothing else Just (T.intercalate ", " addressParts),
      area,
      city
    }
  where
    area = nonBlank location.area
    city = nonBlank location.city
    addressParts =
      catMaybes $
        if status == APIT.ACCEPTED
          then map nonBlank [location.door, location.building, location.street] <> [area, city] <> map nonBlank [location.state, location.areaCode]
          else [area, city]

-- | Some rows have an empty text instead of NULL.
nonBlank :: Maybe Text -> Maybe Text
nonBlank value = value >>= \text -> if T.null (T.strip text) then Nothing else Just text

-- | ClickHouse has booleans as text: true, false, 1 or 0, in any case.
textBool :: Text -> Maybe Bool
textBool value = case T.toLower value of
  "true" -> Just True
  "1" -> Just True
  "false" -> Just False
  "0" -> Just False
  _ -> Nothing

-- | For types that are JSON in the rows streamed to ClickHouse and plain text in older ones.
jsonOrText :: (FromJSON a, Read a) => Text -> Maybe a
jsonOrText value = A.decodeStrict (TE.encodeUtf8 value) <|> readMaybe (T.unpack value)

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
