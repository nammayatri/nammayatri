{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Zone Live Bookings: what is happening at one pickup zone (special location) right now.
--
-- Lists read ClickHouse only: the city's bookings or searches for the time window (the zone's rows are
-- kept in Haskell from their area), then the page's rides, search tries, cancellation reasons, driver
-- names and pickup addresses. ClickHouse trails Postgres by a few seconds, so a booking just created,
-- assigned or cancelled shows so on the next poll. Lists carry no phone numbers (they would need
-- decrypting on every poll); the booking detail and the actions read Postgres.
module Domain.Action.Dashboard.Management.ZoneLiveBookings
  ( getZoneLiveBookingsMyZones,
    getZoneLiveBookingsBookings,
    getZoneLiveBookingsNeedsAction,
    getZoneLiveBookingsCancellations,
    getZoneLiveBookingsRequests,
    getZoneLiveBookingsInfo,
    getZoneLiveBookingsNearbyDrivers,
    postZoneLiveBookingsAssign,
    postZoneLiveBookingsUnassign,
    postZoneLiveBookingsStartOtpRide,
    checkZoneTransaction,
  )
where

import qualified API.Types.ProviderPlatform.Management.ScheduledBooking as SBCommon
import qualified API.Types.ProviderPlatform.Management.ZoneLiveBookings as Common
import Control.Applicative ((<|>))
import qualified Dashboard.Common as DCommon
import qualified Data.HashMap.Strict as HashMap
import Data.List (nub, sortOn)
import Data.Ord (Down (..))
import qualified Data.Text as T
import Data.Time (UTCTime (..), utctDay)
import qualified Domain.Action.Dashboard.Management.ScheduledBooking as DSB
import qualified Domain.Action.UI.Ride as DUIRide
import qualified Domain.Action.UI.Ride.Common as Fields
import qualified Domain.Action.UI.Ride.StartRide as RideStart
import qualified Domain.Types.Booking as SRB
import qualified Domain.Types.BookingCancellationReason as DBCReason
import Domain.Types.Common (ServiceTierType, TripCategory (..))
import qualified Domain.Types.DriverLocation as Fields
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.SearchTry as DST
import qualified Domain.Types.TransporterConfig as DTC
import Domain.Types.Trip (OneWayMode (..), isDynamicOfferTrip, isRentalTrip, isRideOtpTrip)
import Environment
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.APISuccess as APISuccess
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Queries.SpecialLocation as QSL
import qualified Lib.Types.GateInfoExtra as GIE
import qualified Lib.Types.SpecialLocation as SL
import qualified SharedLogic.Booking as SLB
import qualified SharedLogic.DriverPreferenceLocks as DPLocks
import qualified SharedLogic.External.LocationTrackingService.Flow as LF
import SharedLogic.Merchant (findMerchantByShortId)
import qualified SharedLogic.Ride as SRide
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.Clickhouse.SearchRequest as CHSearchRequest
import qualified Storage.Clickhouse.ZoneLiveBooking as CHZoneBooking
import qualified Storage.Clickhouse.ZoneLiveCancellationReason as CHCancellation
import qualified Storage.Clickhouse.ZoneLiveLocation as CHLocation
import qualified Storage.Clickhouse.ZoneLivePerson as CHPerson
import qualified Storage.Clickhouse.ZoneLiveRide as CHRide
import qualified Storage.Clickhouse.ZoneLiveSearchTry as CHSearchTry
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Person.GetNearestDrivers as GND
import qualified Storage.Queries.QueriesExtra.BookingLite as QBookingLite
import qualified Storage.Queries.QueriesExtra.SearchRequestLite as QSRLite
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.Vehicle as QVehicle
import Tools.Error
import qualified Tools.Fields as Fields

-- Limits ------------------------------------------------------------------

-- | Most zone rows one list keeps; a window holding more answers isPartial.
readCap :: Int
readCap = 500

-- | Most rows one ClickHouse read takes: the city's rows picked up at the zone (matched on area in
-- ClickHouse), before the gate and trip category filters; a window holding more answers isPartial.
cityReadCap :: Int
cityReadCap = 20000

cancellationReadCap :: Int
cancellationReadCap = 1000

cancellationReasonMarginSeconds :: Int
cancellationReasonMarginSeconds = 60 * 60

defaultPageLimit :: Int
defaultPageLimit = 20

maxPageLimit :: Int
maxPageLimit = 50

defaultWaitLimitMin :: Int
defaultWaitLimitMin = 3

defaultRequestWindowMin :: Int
defaultRequestWindowMin = 30

maxRequestWindowMin :: Int
maxRequestWindowMin = 180

-- | A scheduled booking with no driver needs action from this long before pickup...
scheduledActionLeadSeconds :: Int
scheduledActionLeadSeconds = 60 * 60

-- | ...until this long after pickup; past that it is history, not a live problem.
scheduledActionGraceSeconds :: Int
scheduledActionGraceSeconds = 60 * 60

-- | Non-scheduled bookings without a driver older than this are stale, not live.
needsActionLookbackSeconds :: Int
needsActionLookbackSeconds = 6 * 60 * 60

bookingsDefaultLookbackSeconds :: Int
bookingsDefaultLookbackSeconds = 24 * 60 * 60

bookingsDefaultLookaheadSeconds :: Int
bookingsDefaultLookaheadSeconds = 2 * 24 * 60 * 60

maxLookbackSeconds :: Int
maxLookbackSeconds = 7 * 24 * 60 * 60

-- | How long after its creation a booking can still be picked up or change: a scheduled booking is made
-- up to its lead time ahead of pickup, and is cancelled or reallocated by then at the latest. Bounds the
-- booking reads by created_at (window start minus this), so ClickHouse skips older partitions.
maxBookingAgeSeconds :: Int
maxBookingAgeSeconds = 30 * 24 * 60 * 60

searchTryReadCap :: Int
searchTryReadCap = 2000

-- | Wrong ride codes allowed on one booking, and by one agent, before tries are blocked...
otpMaxWrongTries :: Integer
otpMaxWrongTries = 5

-- | ...for this long from the first wrong one.
otpTriesWindowMinutes :: Int
otpTriesWindowMinutes = 15

-- | How far from the pickup the driver can be when an OTP ride starts, when the city sets no
-- otpRideStartRestrictionRadius (the radius the driver app's own OTP start uses).
defaultOtpStartRadius :: Meters
defaultOtpStartRadius = Meters 500

-- | The driver's last location must be this recent: it is where the ride starts.
otpStartMaxLocationAgeSeconds :: Int
otpStartMaxLocationAgeSeconds = 5 * 60

-- Zone context ------------------------------------------------------------

data ZoneCtx = ZoneCtx
  { merchantOpCity :: DMOC.MerchantOperatingCity,
    zone :: QSL.SpecialLocationFull,
    mbGateId :: Maybe Text
  }

resolveCity :: ShortId DM.Merchant -> Context.City -> Flow (DM.Merchant, DMOC.MerchantOperatingCity)
resolveCity merchantShortId opCity = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <-
    CQMOC.findByMerchantIdAndCity merchant.id opCity
      >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  pure (merchant, merchantOpCity)

-- | Every special location of the city, disabled ones included: a zone switched off today still has
-- today's bookings.
cityZones :: DMOC.MerchantOperatingCity -> Flow [QSL.SpecialLocationFull]
cityZones merchantOpCity = QSL.findFullSpecialLocationsByMerchantOperatingCityId merchantOpCity.id.getId

resolveZone :: ShortId DM.Merchant -> Context.City -> Maybe Text -> Maybe Text -> Flow ZoneCtx
resolveZone merchantShortId opCity mbSpecialLocationId mbGateId = do
  specialLocationId <- mbSpecialLocationId & fromMaybeM (InvalidRequest "specialLocationId is required")
  (_, merchantOpCity) <- resolveCity merchantShortId opCity
  zones <- cityZones merchantOpCity
  zone <- find ((== specialLocationId) . (.id.getId)) zones & fromMaybeM (InvalidRequest $ "Unknown specialLocationId: " <> specialLocationId)
  forM_ mbGateId $ \gateId ->
    when (isNothing $ findGate zone gateId) $
      throwError (InvalidRequest $ "Unknown gateId for this zone: " <> gateId)
  pure ZoneCtx {..}

findGate :: QSL.SpecialLocationFull -> Text -> Maybe GIE.GateInfoFull
findGate zone gateId = find (\(gate :: GIE.GateInfoFull) -> gate.id.getId == gateId) zone.gatesInfo

gateNameOf :: QSL.SpecialLocationFull -> Maybe Text -> Maybe Text
gateNameOf zone mbGateId = do
  gateId <- mbGateId
  (\(gate :: GIE.GateInfoFull) -> gate.name) <$> findGate zone gateId

bookingGateId :: QBookingLite.BookingLite -> Maybe Text
bookingGateId booking = SL.pickupGateIdFromArea =<< booking.area

-- | The search's pickup gate: its pickup_gate_id, else its queue gate (pickup_zone_gate_id, the same gate
-- when the zone queues; the BT ClickHouse has only this one), else the gate in its area. The area can
-- carry no gate (a zone that fetches every gate's fare product stores Pickup zone Nothing) while the
-- gate columns still hold it.
searchRequestGateId :: QSRLite.SearchRequestLite -> Maybe Text
searchRequestGateId sr =
  sr.pickupGateId <|> sr.pickupZoneGateId <|> (SL.pickupGateIdFromArea =<< (sr.pickupArea <|> sr.area))

atGate :: ZoneCtx -> Maybe Text -> Bool
atGate ctx rowGateId = all (\gateId -> rowGateId == Just gateId) ctx.mbGateId

-- | The trip category filter matches on the category's kind (OneWay, Rental, InterCity, ...).
tripCategoryKind :: TripCategory -> Text
tripCategoryKind = \case
  OneWay _ -> "OneWay"
  Rental _ -> "Rental"
  RideShare _ -> "RideShare"
  InterCity _ _ -> "InterCity"
  CrossCity _ _ -> "CrossCity"
  Ambulance _ -> "Ambulance"
  Delivery _ -> "Delivery"
  EasyBooking _ -> "EasyBooking"
  IntercityRental _ _ -> "IntercityRental"
  SharedRoute _ -> "SharedRoute"

-- | Every kind 'tripCategoryKind' answers: a new one is added to both.
tripCategoryKinds :: [Text]
tripCategoryKinds = ["OneWay", "Rental", "RideShare", "InterCity", "CrossCity", "Ambulance", "Delivery", "EasyBooking", "IntercityRental", "SharedRoute"]

-- | An unknown trip category filter is an error: it would otherwise match nothing and look like an empty zone.
validateTripCategory :: Maybe Text -> Flow ()
validateTripCategory mbKind =
  whenJust mbKind $ \kind ->
    unless (kind `elem` tripCategoryKinds) $
      throwError (InvalidRequest $ "Unknown tripCategory " <> kind <> ": use one of " <> T.intercalate ", " tripCategoryKinds)

matchesTripCategory :: Maybe Text -> TripCategory -> Bool
matchesTripCategory mbKind tripCategory = all (== tripCategoryKind tripCategory) mbKind

-- | A row whose trip category is not known yet matches only when no trip category is asked for.
matchesMaybeTripCategory :: Maybe Text -> Maybe TripCategory -> Bool
matchesMaybeTripCategory mbKind mbTripCategory = isNothing mbKind || any (matchesTripCategory mbKind) mbTripCategory

clampLimit :: Maybe Int -> Int
clampLimit = max 1 . min maxPageLimit . fromMaybe defaultPageLimit

addSeconds :: Int -> UTCTime -> UTCTime
addSeconds secs = addUTCTime (secondsToNominalDiffTime (Seconds secs))

-- | Start of today in the city's local time, as UTC.
localMidnight :: DMOC.MerchantOperatingCity -> UTCTime -> Flow UTCTime
localMidnight merchantOpCity now = do
  mbTC :: Maybe DTC.TransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing
  let offsetSeconds = maybe 0 (.getSeconds) ((.timeDiffFromUtc) <$> mbTC)
      localNow = addSeconds offsetSeconds now
  pure $ addSeconds (negate offsetSeconds) (UTCTime (utctDay localNow) 0)

-- ClickHouse reads ------------------------------------------------------

-- | Whether a pickup area is at the zone.
pickupAtZone :: ZoneCtx -> Maybe SL.Area -> Bool
pickupAtZone ctx mbArea = (SL.pickupSpecialZoneIdFromArea =<< mbArea) == Just ctx.zone.id.getId

-- | The zone's rows among the city's rows ClickHouse returned (newest first): at most @cap@ of them, and
-- whether a cap cut the list (the city read, as the read reports it, or the zone's own rows).
keepZoneRows :: Bool -> Int -> (a -> Bool) -> [a] -> ([a], Bool)
keepZoneRows cityReadCut cap atZone cityRows =
  let zoneRows = filter atZone cityRows
   in (take cap zoneRows, length zoneRows > cap || cityReadCut)

-- | Bookings picked up at the zone with pickup time in [from, to], newest pickup first.
zoneBookingsByStartTime :: ZoneCtx -> Maybe [SRB.BookingStatus] -> UTCTime -> UTCTime -> Int -> Flow ([QBookingLite.BookingLite], Bool)
zoneBookingsByStartTime ctx mbStatuses fromTime toTime cap = do
  (cityRows, cityReadCut) <- CHZoneBooking.findAllByCityAndStartTime (addSeconds (negate maxBookingAgeSeconds) fromTime) ctx.merchantOpCity.id ctx.zone.id.getId mbStatuses fromTime toTime cityReadCap
  let (bookings, isPartial) = keepZoneRows cityReadCut cap (pickupAtZone ctx . (.area)) cityRows
  pure (sortOn (Down . (.startTime)) bookings, isPartial)

-- | Bookings picked up at the zone, in these statuses, whose row last changed in [from, to], most recent first.
zoneBookingsByUpdatedAt :: ZoneCtx -> [SRB.BookingStatus] -> UTCTime -> UTCTime -> Int -> Flow ([QBookingLite.BookingLite], Bool)
zoneBookingsByUpdatedAt ctx statuses fromTime toTime cap = do
  (cityRows, cityReadCut) <- CHZoneBooking.findAllByCityStatusesAndUpdatedAt (addSeconds (negate maxBookingAgeSeconds) fromTime) ctx.merchantOpCity.id ctx.zone.id.getId statuses fromTime toTime cityReadCap
  let (bookings, isPartial) = keepZoneRows cityReadCut cap (pickupAtZone ctx . (.area)) cityRows
  pure (sortOn (Down . (.updatedAt)) bookings, isPartial)

-- | Searches picked up at the zone (pickup area, else area) created since @since@, newest first.
zoneSearchRequestsSince :: ZoneCtx -> UTCTime -> Int -> Flow ([QSRLite.SearchRequestLite], Bool)
zoneSearchRequestsSince ctx since cap = do
  (cityRows, cityReadCut) <- CHSearchRequest.findAllByCitySince ctx.merchantOpCity.id ctx.zone.id.getId since cityReadCap
  let (searchRequests, isPartial) =
        keepZoneRows cityReadCut cap (\(sr :: QSRLite.SearchRequestLite) -> pickupAtZone ctx (sr.pickupArea <|> sr.area)) cityRows
  pure (sortOn (Down . (.createdAt)) searchRequests, isPartial)

-- | The page's list context from ClickHouse: rides, cancellation reasons, pickup addresses (by the
-- booking's from_location_id), driver names, and how many bookings each transaction has (reallocation
-- count). The time bounds only prune old partitions: rides and reasons come with or after their booking;
-- a transaction's earlier bookings and the pickup (a replacement booking reuses the original's location)
-- can be older, so those go back the screen's whole booking age (bookings older than that are not shown).
buildZoneListPageContext :: [QBookingLite.BookingLite] -> Flow DSB.ListPageContext
buildZoneListPageContext [] = pure emptyListPageContext
buildZoneListPageContext pageRows = do
  let bookingIds = map (.id.getId) pageRows
      earliest = minimum $ map (.createdAt) pageRows
  txnBookings <- CHZoneBooking.findAllByTransactionIds (addSeconds (negate maxBookingAgeSeconds) earliest) (nub $ map (.transactionId) pageRows)
  rides <- CHRide.findAllByBookingIds earliest bookingIds
  cancellations <- CHCancellation.findAllByBookingIds earliest bookingIds
  locations <- CHLocation.findAllByIds (addSeconds (negate maxBookingAgeSeconds) earliest) (nub $ mapMaybe (.fromLocationId) pageRows)
  driverNames <- CHPerson.findNamesByIds (nub $ map (.rideDriverId) rides)
  let pickupByLocationId = HashMap.fromList [(loc.locationId, toLocationAPIEntity loc) | loc <- locations]
  pure
    DSB.ListPageContext
      { -- History also wants the cancelled ride, but a still-live ride on the same booking wins.
        ridesByBookingId =
          HashMap.fromListWith
            (\new old -> if old.status == DRide.CANCELLED then new else old)
            [(ride.rideBookingId, DSB.ListRide {driverId = ride.rideDriverId, status = ride.rideStatus}) | ride <- rides],
        pickupByBookingId =
          HashMap.fromList
            [ (b.id.getId, pickup)
              | b <- pageRows,
                Just locationId <- [b.fromLocationId],
                Just pickup <- [HashMap.lookup locationId pickupByLocationId]
            ],
        phoneByRiderId = HashMap.empty,
        driverByDriverId = HashMap.fromList [(personId.getId, (name, Nothing)) | (personId, name) <- driverNames],
        bookingCountByTxnId = HashMap.fromListWith (+) [(b.transactionId, 1 :: Int) | b <- txnBookings],
        cancellationByBookingId =
          HashMap.fromList
            [ ( c.cancelBookingId,
                DSB.ListCancellation {source = c.cancelSource, reasonCode = c.cancelReasonCode, additionalInfo = c.cancelAdditionalInfo}
              )
              | c <- cancellations
            ]
      }

emptyListPageContext :: DSB.ListPageContext
emptyListPageContext =
  DSB.ListPageContext
    { ridesByBookingId = HashMap.empty,
      pickupByBookingId = HashMap.empty,
      phoneByRiderId = HashMap.empty,
      driverByDriverId = HashMap.empty,
      bookingCountByTxnId = HashMap.empty,
      cancellationByBookingId = HashMap.empty
    }

toLocationAPIEntity :: CHLocation.ZoneLocation -> SBCommon.LocationAPIEntity
toLocationAPIEntity loc =
  SBCommon.LocationAPIEntity
    { lat = loc.locationLat,
      lon = loc.locationLon,
      street = loc.locationStreet,
      city = loc.locationCity,
      state = loc.locationState,
      country = loc.locationCountry,
      building = loc.locationBuilding,
      door = loc.locationDoor,
      areaCode = loc.locationAreaCode,
      area = loc.locationArea,
      fullAddress = Nothing
    }

-- My zones ----------------------------------------------------------------

getZoneLiveBookingsMyZones :: ShortId DM.Merchant -> Context.City -> Flow Common.ZoneListRes
getZoneLiveBookingsMyZones merchantShortId opCity = do
  (_, merchantOpCity) <- resolveCity merchantShortId opCity
  zones <- filter (.enabled) <$> cityZones merchantOpCity
  pure
    Common.ZoneListRes
      { zones =
          [ Common.ZoneItem
              { specialLocationId = zone.id.getId,
                name = zone.locationName,
                category = zone.category,
                gates = [Common.ZoneGateItem {gateId = gate.id.getId, name = gate.name} | gate <- zone.gatesInfo]
              }
            | zone <- sortOn (.locationName) zones
          ]
      }

-- Ride requests -----------------------------------------------------------

data RequestRow = RequestRow
  { searchRequest :: QSRLite.SearchRequestLite,
    state :: Common.ZoneRequestState,
    attempts :: Int,
    -- | The transaction's latest booking is still its live one (not reallocated or rescheduled), whether
    -- or not a booking read with a narrower window sees it.
    hasLiveBooking :: Bool,
    riderName :: Maybe Text,
    vehicleServiceTier :: Maybe ServiceTierType,
    vehicleServiceTierName :: Maybe Text,
    -- | The latest booking's, else the latest search try's; Nothing until either says.
    tripCategory :: Maybe TripCategory
  }

-- | One row per transaction searched at the zone in the window, newest first, and whether the read cap cut it.
-- A search the rider never selected on (no search try, no booking) is not a request for a driver and is left out.
-- With a trip category, only the transactions known to be of it.
zoneRequestRows :: ZoneCtx -> Maybe Text -> Int -> Flow ([RequestRow], Bool)
zoneRequestRows ctx mbTripCategory windowMin = do
  now <- getCurrentTime
  let since = addSeconds (negate $ windowMin * 60) now
  (searchRequests, isPartial) <- zoneSearchRequestsSince ctx since readCap
  let latestPerTxn = HashMap.elems $ HashMap.fromListWith (\new old -> if new.createdAt > old.createdAt then new else old) [(sr.transactionId, sr) | sr <- searchRequests]
      atZoneGate = sortOn (Down . (.createdAt)) $ filter (atGate ctx . searchRequestGateId) latestPerTxn
  (tries, triesCut) <- CHSearchTry.findRecentByRequestIds since (map (.id) atZoneGate) searchTryReadCap
  bookings <- CHZoneBooking.findAllByTransactionIds since (map (.transactionId) atZoneGate)
  let triesByRequestId = HashMap.fromListWith (<>) [(searchTry.tryRequestId.getId, [searchTry]) | searchTry <- tries]
      bookingsByTxn = HashMap.fromListWith (<>) [(b.transactionId, [b]) | b <- bookings]
      rows =
        flip mapMaybe atZoneGate $ \sr -> do
          let srTries = fromMaybe [] $ HashMap.lookup sr.id.getId triesByRequestId
              txnBookings = fromMaybe [] $ HashMap.lookup sr.transactionId bookingsByTxn
              mbLatestTry = listToMaybe $ sortOn (Down . (.tryCreatedAt)) srTries
              mbLatestBooking = listToMaybe $ sortOn (Down . (.createdAt)) txnBookings
          reqState <- requestState now mbLatestTry mbLatestBooking
          let rowTripCategory = ((.tripCategory) <$> mbLatestBooking) <|> ((.tryTripCategory) =<< mbLatestTry)
          guard $ matchesMaybeTripCategory mbTripCategory rowTripCategory
          pure
            RequestRow
              { searchRequest = sr,
                state = reqState,
                attempts = 1 + maximum (0 : map (.tryRepeatCounter) srTries),
                hasLiveBooking = any (\b -> b.status `notElem` SLB.replacedBookingStatuses) mbLatestBooking,
                riderName = sr.riderName <|> ((.riderName) =<< mbLatestBooking),
                vehicleServiceTier = ((.vehicleServiceTier) <$> mbLatestBooking) <|> ((.tryServiceTier) =<< mbLatestTry),
                vehicleServiceTierName = ((.vehicleServiceTierName) <$> mbLatestBooking) <|> ((.tryServiceTierName) =<< mbLatestTry),
                tripCategory = rowTripCategory
              }
  -- A cut try read can leave the oldest searches without their latest try (wrong state or attempts).
  pure (rows, isPartial || triesCut)

-- | Where a transaction stands. The booking decides once there is one; until then the latest search try.
-- A reallocated (or rescheduled) booking means the transaction is searching again: the search try made
-- after that booking decides, and until it shows up the transaction is looking for a driver (the try
-- from before the booking says COMPLETED, which is no longer true). A dynamic-offer booking reused by
-- BPP reallocation (enableBppReallocation) goes back to NEW and gets a new search try, made after the
-- booking: that try decides too. The first booking's try ends before the booking, so it stays DRIVER_FOUND.
requestState :: UTCTime -> Maybe CHSearchTry.ZoneSearchTry -> Maybe QBookingLite.BookingLite -> Maybe Common.ZoneRequestState
requestState now mbLatestTry = \case
  Just booking
    | booking.status `elem` SLB.replacedBookingStatuses ->
      Just . maybe Common.LOOKING_FOR_DRIVER tryState $ mfilter (\searchTry -> searchTry.tryCreatedAt > booking.createdAt) mbLatestTry
    | otherwise -> Just $ case booking.status of
      SRB.CANCELLED -> Common.CANCELLED
      -- A NEW booking has a driver only in the dynamic-offer flow (the driver's accepted quote made it).
      -- Scheduled, OTP and static-offer bookings stay NEW with no driver while the driver search runs.
      SRB.NEW
        | booking.isScheduled || not (driverKnownAtBooking booking.tripCategory) -> Common.LOOKING_FOR_DRIVER
        | Just retry <- mfilter (\t -> t.tryCreatedAt > booking.createdAt) mbLatestTry -> tryState retry
      _ -> Common.DRIVER_FOUND
  Nothing -> tryState <$> mbLatestTry
  where
    driverKnownAtBooking :: TripCategory -> Bool
    driverKnownAtBooking = \case
      Ambulance OneWayOnDemandDynamicOffer -> True
      tripCategory -> isDynamicOfferTrip tripCategory
    tryState :: CHSearchTry.ZoneSearchTry -> Common.ZoneRequestState
    tryState searchTry = case searchTry.tryStatus of
      DST.CANCELLED -> Common.CANCELLED
      DST.COMPLETED -> Common.DRIVER_FOUND
      DST.ACTIVE
        | searchTry.tryValidTill > now -> Common.LOOKING_FOR_DRIVER
        | otherwise -> Common.EXPIRED

getZoneLiveBookingsRequests ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Int ->
  Maybe Int ->
  Maybe Int ->
  Flow Common.ZoneRequestsRes
getZoneLiveBookingsRequests merchantShortId opCity mbSpecialLocationId mbGateId mbTripCategory mbWindowMin mbLimit mbOffset = do
  validateTripCategory mbTripCategory
  ctx <- resolveZone merchantShortId opCity mbSpecialLocationId mbGateId
  let windowMin = max 1 . min maxRequestWindowMin $ fromMaybe defaultRequestWindowMin mbWindowMin
      limit = clampLimit mbLimit
      offset = max 0 $ fromMaybe 0 mbOffset
  (rows, isPartial) <- zoneRequestRows ctx mbTripCategory windowMin
  let pageRows = take limit $ drop offset rows
      countState st = length $ filter ((== st) . (.state)) rows
  pure
    Common.ZoneRequestsRes
      { stateCounts =
          Common.ZoneRequestStateCounts
            { lookingForDriver = countState Common.LOOKING_FOR_DRIVER,
              driverFound = countState Common.DRIVER_FOUND,
              cancelled = countState Common.CANCELLED,
              expired = countState Common.EXPIRED
            },
        requests =
          [ Common.ZoneRequestItem
              { transactionId = row.searchRequest.transactionId,
                searchRequestId = row.searchRequest.id.getId,
                requestedAt = row.searchRequest.createdAt,
                riderName = row.riderName,
                riderPhoneNo = Nothing,
                gateName = gateNameOf ctx.zone (searchRequestGateId row.searchRequest),
                vehicleServiceTier = row.vehicleServiceTier,
                vehicleServiceTierName = row.vehicleServiceTierName,
                attempts = row.attempts,
                state = row.state
              }
            | row <- pageRows
          ],
        hasMore = length rows > offset + limit,
        isPartial
      }

-- Bookings & rides --------------------------------------------------------

getZoneLiveBookingsBookings ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe SBCommon.AssignmentStatus ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe Int ->
  Maybe Int ->
  Flow Common.ZoneBookingsRes
getZoneLiveBookingsBookings merchantShortId opCity mbSpecialLocationId mbGateId mbTripCategory mbAssignmentStatus mbFrom mbTo mbLimit mbOffset = do
  validateTripCategory mbTripCategory
  ctx <- resolveZone merchantShortId opCity mbSpecialLocationId mbGateId
  now <- getCurrentTime
  let fromTime = fromMaybe (addSeconds (negate bookingsDefaultLookbackSeconds) now) mbFrom
      toTime = fromMaybe (addSeconds bookingsDefaultLookaheadSeconds now) mbTo
      limit = clampLimit mbLimit
      offset = max 0 $ fromMaybe 0 mbOffset
      mbStatuses = case mbAssignmentStatus of
        Just SBCommon.ASSIGNED -> Just [SRB.TRIP_ASSIGNED]
        Just SBCommon.UNASSIGNED -> Just [SRB.NEW]
        Nothing -> Nothing
      keep b = atGate ctx (bookingGateId b) && matchesTripCategory mbTripCategory b.tripCategory
  when (fromTime > toTime) $ throwError (InvalidRequest "from must not be after to")
  when (fromTime < addSeconds (negate maxLookbackSeconds) now) $
    throwError (InvalidRequest $ "from cannot be older than " <> show (maxLookbackSeconds `div` (24 * 60 * 60)) <> " days")
  -- The zone's bookings in the window (up to the cap), then gate / trip category, count and page in memory.
  (zoneRows, isPartial) <- zoneBookingsByStartTime ctx mbStatuses fromTime toTime readCap
  -- One row per transaction, its latest booking: reallocation keeps the transactionId but makes a new
  -- booking, and the row's reallocationCount already tells how many came before (as Scheduled Bookings).
  let latestRows = DSB.latestBookingPerTransaction zoneRows (nub $ map (.transactionId) zoneRows)
      rows = sortOn (Down . (.startTime)) $ filter keep latestRows
      pageRows = take limit $ drop offset rows
      hasMore = length rows > offset + limit
      totalCount = length rows
  listCtx <- buildZoneListPageContext pageRows
  pure
    Common.ZoneBookingsRes
      { bookings =
          [ Common.ZoneBookingItem
              { booking = DSB.buildListItem listCtx b,
                isScheduled = b.isScheduled,
                isOtpBooking = isRideOtpTrip b.tripCategory,
                gateName = gateNameOf ctx.zone (bookingGateId b),
                bookedAt = b.createdAt
              }
            | b <- pageRows
          ],
        hasMore,
        totalCount,
        isPartial
      }

-- Needs action ------------------------------------------------------------

-- | Everything stuck at the zone, longest waiting first, and whether a read cap cut it.
zoneNeedsActionItems :: ZoneCtx -> Maybe Text -> Int -> Flow ([Common.ZoneNeedsActionItem], Bool)
zoneNeedsActionItems ctx mbTripCategory waitLimitMin = do
  now <- getCurrentTime
  let waitedLongEnough since = since <= addSeconds (negate $ waitLimitMin * 60) now
  (newBookings, bookingsPartial) <-
    zoneBookingsByStartTime
      ctx
      (Just [SRB.NEW])
      (addSeconds (negate needsActionLookbackSeconds) now)
      (addSeconds scheduledActionLeadSeconds now)
      readCap
  let bookingRows =
        flip mapMaybe newBookings $ \b -> do
          guard $ atGate ctx (bookingGateId b) && matchesTripCategory mbTripCategory b.tripCategory
          (label, waitingSince, cannotAssignReason) <-
            if b.isScheduled
              then do
                guard $ b.startTime >= addSeconds (negate scheduledActionGraceSeconds) now
                Just (Common.SCHEDULED_NO_DRIVER, max b.createdAt (addSeconds (negate scheduledActionLeadSeconds) b.startTime), Nothing)
              else do
                guard $ waitedLongEnough b.createdAt
                Just $
                  if isRideOtpTrip b.tripCategory
                    then (Common.OTP_NO_DRIVER, b.createdAt, Nothing)
                    else (Common.OTHER_NO_DRIVER, b.createdAt, Just Common.NOT_A_SCHEDULED_BOOKING)
          pure (b, label, waitingSince, cannotAssignReason)
  (requestRows, requestsPartial) <- zoneRequestRows ctx mbTripCategory (max defaultRequestWindowMin (waitLimitMin * 2))
  let waitingRequests = filter (\row -> row.state == Common.LOOKING_FOR_DRIVER && waitedLongEnough row.searchRequest.createdAt) requestRows
      -- A transaction with a live booking is listed only as that booking (when it is stuck), never as a
      -- bare request: the booking read's pickup window can leave its booking out (a scheduled pickup
      -- beyond the lead time, an OTP booking younger than the wait limit), and the request is not
      -- waiting for a booking it already has.
      requestOnlyRows = filter (not . (.hasLiveBooking)) waitingRequests
  let fromBooking (b, label, waitingSince, cannotAssignReason) =
        Common.ZoneNeedsActionItem
          { label,
            waitingSince,
            pickupAt = b.startTime,
            transactionId = b.transactionId,
            bookingId = Just b.id.getId,
            riderName = b.riderName,
            riderPhoneNo = Nothing,
            gateName = gateNameOf ctx.zone (bookingGateId b),
            tripCategory = Just b.tripCategory,
            vehicleServiceTier = Just b.vehicleServiceTier,
            vehicleServiceTierName = Just b.vehicleServiceTierName,
            canAssign = isNothing cannotAssignReason,
            cannotAssignReason
          }
      fromRequest row =
        Common.ZoneNeedsActionItem
          { label = Common.WAITING_FOR_DRIVER,
            waitingSince = row.searchRequest.createdAt,
            pickupAt = row.searchRequest.startTime,
            transactionId = row.searchRequest.transactionId,
            bookingId = Nothing,
            riderName = row.riderName,
            riderPhoneNo = Nothing,
            gateName = gateNameOf ctx.zone (searchRequestGateId row.searchRequest),
            tripCategory = row.tripCategory,
            vehicleServiceTier = row.vehicleServiceTier,
            vehicleServiceTierName = row.vehicleServiceTierName,
            canAssign = False,
            cannotAssignReason = Just Common.NO_BOOKING_YET
          }
      items = sortOn (.waitingSince) $ map fromBooking bookingRows <> map fromRequest requestOnlyRows
  pure (items, bookingsPartial || requestsPartial)

getZoneLiveBookingsNeedsAction ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Int ->
  Flow Common.ZoneNeedsActionRes
getZoneLiveBookingsNeedsAction merchantShortId opCity mbSpecialLocationId mbGateId mbTripCategory mbWaitLimitMin = do
  validateTripCategory mbTripCategory
  ctx <- resolveZone merchantShortId opCity mbSpecialLocationId mbGateId
  let waitLimitMin = max 1 . min 120 $ fromMaybe defaultWaitLimitMin mbWaitLimitMin
  (items, isPartial) <- zoneNeedsActionItems ctx mbTripCategory waitLimitMin
  pure Common.ZoneNeedsActionRes {items, waitLimitMin, isPartial}

-- Cancellations -----------------------------------------------------------

data CancellationRow = CancellationRow
  { booking :: QBookingLite.BookingLite,
    mbReason :: Maybe CHCancellation.ZoneCancellation,
    cancelledAt :: UTCTime,
    cancelledBy :: Common.CancelledBy
  }

-- | Cancelled and reallocated bookings at the zone in the window, newest first, and whether the read cap cut it.
-- A rider who cancels before any driver accepts cancels the search, which writes no booking: those
-- are not here (they show on the Ride Requests tab as CANCELLED).
zoneCancellationRows :: ZoneCtx -> Maybe Text -> UTCTime -> UTCTime -> Flow ([CancellationRow], Bool)
zoneCancellationRows ctx mbTripCategory fromTime toTime = do
  (zoneRows, isPartial) <- zoneBookingsByUpdatedAt ctx [SRB.CANCELLED, SRB.REALLOCATED] fromTime toTime cancellationReadCap
  let bookings = filter (\b -> atGate ctx (bookingGateId b) && matchesTripCategory mbTripCategory b.tripCategory) zoneRows
  -- A reason is written when its booking is cancelled, i.e. within the window; the margin covers a
  -- booking row written a moment after its reason.
  reasons <- CHCancellation.findAllByBookingIds (addSeconds (negate cancellationReasonMarginSeconds) fromTime) (map (.id.getId) bookings)
  let reasonByBookingId = HashMap.fromList [(r.cancelBookingId, r) | r <- reasons]
      rows =
        [ CancellationRow
            { booking = b,
              mbReason,
              -- The BT ClickHouse reasons carry no created_at; cancelling sets the booking's updated_at.
              cancelledAt = b.updatedAt,
              cancelledBy = maybe Common.SYSTEM (castCancelledBy . (.cancelSource)) mbReason
            }
          | b <- bookings,
            let mbReason = HashMap.lookup b.id.getId reasonByBookingId
        ]
  pure (sortOn (Down . (.cancelledAt)) rows, isPartial)

castCancelledBy :: DBCReason.CancellationSource -> Common.CancelledBy
castCancelledBy = \case
  DBCReason.ByUser -> Common.RIDER
  DBCReason.ByDriver -> Common.DRIVER
  DBCReason.ByMerchant -> Common.OPS
  DBCReason.ByFleetOwner -> Common.OPS
  DBCReason.ByAllocator -> Common.SYSTEM
  DBCReason.ByApplication -> Common.SYSTEM

getZoneLiveBookingsCancellations ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe Int ->
  Maybe Int ->
  Flow Common.ZoneCancellationsRes
getZoneLiveBookingsCancellations merchantShortId opCity mbSpecialLocationId mbGateId mbTripCategory mbFrom mbTo mbLimit mbOffset = do
  validateTripCategory mbTripCategory
  ctx <- resolveZone merchantShortId opCity mbSpecialLocationId mbGateId
  now <- getCurrentTime
  todayStart <- localMidnight ctx.merchantOpCity now
  let fromTime = fromMaybe todayStart mbFrom
      toTime = fromMaybe now mbTo
      limit = clampLimit mbLimit
      offset = max 0 $ fromMaybe 0 mbOffset
  when (fromTime > toTime) $ throwError (InvalidRequest "from must not be after to")
  when (fromTime < addSeconds (negate maxLookbackSeconds) now) $
    throwError (InvalidRequest $ "from cannot be older than " <> show (maxLookbackSeconds `div` (24 * 60 * 60)) <> " days")
  (rows, isPartial) <- zoneCancellationRows ctx mbTripCategory fromTime toTime
  let pageRows = take limit $ drop offset rows
      countBy who = length $ filter ((== who) . (.cancelledBy)) rows
  txnBookings <- CHZoneBooking.findAllByTransactionIds (addSeconds (negate maxBookingAgeSeconds) fromTime) (nub $ map (.booking.transactionId) pageRows)
  driverNames <- CHPerson.findNamesByIds (nub $ mapMaybe (\row -> (.cancelDriverId) =<< row.mbReason) pageRows)
  let driverNameById = HashMap.fromList [(personId.getId, name) | (personId, name) <- driverNames]
  let rebookedAfter b = b.status == SRB.REALLOCATED || any (\other -> other.transactionId == b.transactionId && other.createdAt > b.createdAt) txnBookings
      item row =
        let b = row.booking
            mbDriverName = flip HashMap.lookup driverNameById . (.getId) =<< ((.cancelDriverId) =<< row.mbReason)
         in Common.ZoneCancellationItem
              { transactionId = b.transactionId,
                bookingId = b.id.getId,
                cancelledAt = row.cancelledAt,
                riderName = b.riderName,
                riderPhoneNo = Nothing,
                driverName = mbDriverName,
                driverPhoneNo = Nothing,
                cancelledBy = row.cancelledBy,
                reasonCode = (.cancelReasonCode) =<< row.mbReason,
                additionalInfo = (.cancelAdditionalInfo) =<< row.mbReason,
                secondsAfterBooking = max 0 . round $ diffUTCTime row.cancelledAt b.createdAt,
                driverDistToPickup = (.cancelDriverDistToPickup) =<< row.mbReason,
                rebooked = rebookedAfter b,
                gateName = gateNameOf ctx.zone (bookingGateId b),
                vehicleServiceTierName = b.vehicleServiceTierName
              }
  pure
    Common.ZoneCancellationsRes
      { items = map item pageRows,
        counts =
          Common.ZoneCancellationCounts
            { rider = countBy Common.RIDER,
              driver = countBy Common.DRIVER,
              ops = countBy Common.OPS,
              system = countBy Common.SYSTEM
            },
        hasMore = length rows > offset + limit,
        isPartial
      }

-- Booking detail and actions ---------------------------------------------

-- | The latest booking of a transaction picked up at a zone of this city, and that zone.
-- Anything else (another city, no pickup zone) is BookingNotFound.
checkZoneTransaction :: ShortId DM.Merchant -> Context.City -> Text -> Flow (SRB.Booking, [SRB.Booking], QSL.SpecialLocationFull)
checkZoneTransaction merchantShortId opCity transactionId = do
  (merchant, merchantOpCity) <- resolveCity merchantShortId opCity
  txnBookings <- QBooking.findAllByTransactionId transactionId
  booking <- listToMaybe (sortOn (Down . (.createdAt)) txnBookings) & fromMaybeM (BookingNotFound transactionId)
  zones <- cityZones merchantOpCity
  let mbZone = do
        specialLocationId <- SL.pickupSpecialZoneIdFromArea =<< booking.area
        find ((== specialLocationId) . (.id.getId)) zones
  case mbZone of
    Just zone | booking.providerId == merchant.id && booking.merchantOperatingCityId == merchantOpCity.id -> pure (booking, txnBookings, zone)
    _ -> throwError (BookingNotFound transactionId)

-- | The booking nearbyDrivers is for, and whether it is scheduled. Phase 1 lists nearby drivers for a
-- scheduled booking (assign dialog) and an OTP booking (FOS picks a driver, then starts the ride with
-- the rider's code); any other booking is rejected. A search still waiting for a driver has no booking
-- yet, so checkZoneTransaction already rejects it (pushing it to a driver is Phase 2).
zoneNearbyDriversBooking :: ShortId DM.Merchant -> Context.City -> Text -> Flow (SRB.Booking, Bool)
zoneNearbyDriversBooking merchantShortId opCity transactionId = do
  (booking, txnBookings, _) <- checkZoneTransaction merchantShortId opCity transactionId
  let scheduled = any (.isScheduled) txnBookings
  unless (scheduled || isRideOtpTrip booking.tripCategory) $
    throwError (InvalidRequest "Nearby drivers are only available for scheduled and OTP bookings")
  pure (booking, scheduled)

getZoneLiveBookingsInfo :: ShortId DM.Merchant -> Context.City -> Text -> Flow Common.ZoneBookingInfoRes
getZoneLiveBookingsInfo merchantShortId opCity transactionId = do
  (booking, txnBookings, zone) <- checkZoneTransaction merchantShortId opCity transactionId
  info <- DSB.buildBookingInfo booking
  pure
    Common.ZoneBookingInfoRes
      { info,
        isScheduled = any (.isScheduled) txnBookings,
        isOtpBooking = isRideOtpTrip booking.tripCategory,
        gateName = gateNameOf zone (SL.pickupGateIdFromArea =<< booking.area)
      }

-- | Free drivers around the pickup of a scheduled or OTP booking at a zone of this city; a scheduled
-- booking keeps the scheduled tier rule. Query order follows the spec (radiusKm first); Scheduled
-- Bookings takes them alphabetically.
getZoneLiveBookingsNearbyDrivers ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Maybe Double ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Maybe Bool ->
  Maybe Double ->
  Maybe Int ->
  Maybe Int ->
  Maybe SBCommon.NearbyDriverSortBy ->
  Flow SBCommon.NearbyDriversRes
getZoneLiveBookingsNearbyDrivers merchantShortId opCity transactionId mbRadiusKm mbLimit mbOffset mbTags mbOnlyFavourites mbMinRating mbMaxCancellationRatePercent mbMinCompletedRides mbSortBy = do
  (booking, scheduled) <- zoneNearbyDriversBooking merchantShortId opCity transactionId
  DSB.nearbyDriversForBooking scheduled booking mbLimit mbMaxCancellationRatePercent mbMinCompletedRides mbMinRating mbOffset mbOnlyFavourites mbRadiusKm mbSortBy mbTags

-- | A scheduled booking picked up at a zone of this city: the only kind Zone Live Bookings assigns or
-- unassigns (an OTP booking is started with the rider's code instead; an on-demand search has no booking).
requireZoneScheduledTransaction :: ShortId DM.Merchant -> Context.City -> Text -> Flow ()
requireZoneScheduledTransaction merchantShortId opCity transactionId = do
  (_, txnBookings, _) <- checkZoneTransaction merchantShortId opCity transactionId
  unless (any (.isScheduled) txnBookings) $
    throwError (InvalidRequest "Only scheduled bookings can be assigned or unassigned")

-- | Same rules as Scheduled Bookings' assign (driver's tier must serve the booking, the booking must still
-- be waiting for a driver), once the zone check passes.
postZoneLiveBookingsAssign :: ShortId DM.Merchant -> Context.City -> Text -> Text -> SBCommon.AssignDriverReq -> Flow APISuccess.APISuccess
postZoneLiveBookingsAssign merchantShortId opCity transactionId requestorId req = do
  requireZoneScheduledTransaction merchantShortId opCity transactionId
  DSB.postScheduledBookingAssign merchantShortId opCity transactionId (Just requestorId) req

-- | Same as Scheduled Bookings' unassign (cancels the ride as an ops cancellation, the booking goes back to
-- looking for a driver), once the zone check passes.
postZoneLiveBookingsUnassign :: ShortId DM.Merchant -> Context.City -> Text -> Text -> Flow APISuccess.APISuccess
postZoneLiveBookingsUnassign merchantShortId opCity transactionId requestorId = do
  requireZoneScheduledTransaction merchantShortId opCity transactionId
  DSB.postScheduledBookingUnassign merchantShortId opCity transactionId (Just requestorId)

-- OTP ride start ----------------------------------------------------------

-- | Puts a nearby driver on an OTP booking at a zone of this city and starts the ride, once the
-- code the rider reads out matches the booking's. The ride starts where the driver is (their last
-- location, no older than 'otpStartMaxLocationAgeSeconds', within the city's OTP start radius of the
-- pickup), as when the driver enters the code in the app. Wrong codes count against the booking and the
-- agent; 'otpMaxWrongTries' of either block tries for 'otpTriesWindowMinutes'.
postZoneLiveBookingsStartOtpRide :: ShortId DM.Merchant -> Context.City -> Text -> Text -> Common.StartOtpRideReq -> Flow APISuccess.APISuccess
postZoneLiveBookingsStartOtpRide merchantShortId opCity transactionId requestorId req = do
  (booking, _, _) <- checkZoneTransaction merchantShortId opCity transactionId
  unless (isRideOtpTrip booking.tripCategory) $
    throwError (InvalidRequest "Only OTP bookings can be started with the rider's code")
  when (isRentalTrip booking.tripCategory) $
    throwError (InvalidRequest "Rental rides cannot be started from the dashboard")
  unless (booking.status == SRB.NEW) $
    throwError (BookingInvalidStatus ("Booking " <> booking.id.getId <> " is " <> show booking.status))
  rideOtp <- booking.specialZoneOtpCode & fromMaybeM (InvalidRequest "This booking has no ride code")
  ensureOtpTriesOpen booking.id requestorId
  unless (T.strip req.rideOtp == rideOtp) $ do
    triesLeft <- recordWrongOtp booking.id requestorId
    logInfo $ "Zone OTP start: wrong code for booking " <> booking.id.getId <> " by " <> requestorId <> ", tries left " <> show triesLeft
    throwError $ if triesLeft <= 0 then ZoneRideOtpTriesBlocked otpTriesWindowMinutes else ZoneRideOtpIncorrect triesLeft
  Redis.del (otpTriesBookingKey booking.id)
  transporterConfig <-
    getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
      >>= fromMaybeM (TransporterConfigNotFound booking.merchantOperatingCityId.getId)
  now <- getCurrentTime
  -- A scheduled OTP booking starts no earlier than an assigned scheduled ride may be activated (as in the driver app).
  when booking.isScheduled $
    whenJust transporterConfig.scheduledRideConfig.driverActivationWindow $ \activationWindow -> do
      let earliestStartTime = addUTCTime (negate $ secondsToNominalDiffTime activationWindow) booking.startTime
      when (now < earliestStartTime) $ throwError $ ScheduledRideActivationTooEarly earliestStartTime
  withZoneOtpStartLocks req.driverId booking.id $ do
    mbExistingRide <- QRide.findActiveByRBId booking.id
    whenJust mbExistingRide $ \_ -> throwError (InvalidRequest "A driver is already on this booking")
    driver <- zoneOtpDriver booking req.driverId
    point <- driverStartPoint transporterConfig booking driver now
    ride <- DUIRide.otpRideCreate driver rideOtp booking Nothing
    let driverReq = RideStart.DriverStartRideReq {rideOtp, point, requestor = driver, odometer = Nothing, noShowBookingIds = Nothing}
    shandle <- RideStart.buildStartRideHandle driver.merchantId booking.merchantOperatingCityId (Just ride.id)
    void $ RideStart.driverStartRide shandle ride.id driverReq
    logInfo $ "Zone OTP start: booking " <> booking.id.getId <> " started with driver " <> driver.id.getId <> " by " <> requestorId
  pure APISuccess.Success

-- | Runs a zone OTP start holding the driver and the booking, so two agents cannot start one driver on two
-- bookings, or one booking twice. A held lock is an error, never a wait.
withZoneOtpStartLocks :: Id DCommon.Driver -> Id SRB.Booking -> Flow () -> Flow ()
withZoneOtpStartLocks driverId bookingId action = do
  driverResult <- Redis.whenWithLockRedisAndReturnValue ("ZoneLiveBookings:OtpStart:Driver:" <> driverId.getId) 60 $ do
    bookingResult <- Redis.whenWithLockRedisAndReturnValue bookingLockKey 60 action
    either (const $ throwError (InvalidRequest "This ride is already being started")) pure bookingResult
  either (const $ throwError (InvalidRequest "Another ride is already being started for this driver")) pure driverResult
  where
    -- The driver app's OTP start (otpRideCreateAndStart in API.UI.Ride) locks this same key: keep them equal,
    -- or the app and an agent can each create a ride for the booking.
    bookingLockKey = "OtpRideCreate:BookingId:" <> bookingId.getId

-- | The driver FOS picked: an online driver of the booking's city whose vehicle serves the booking's tier
-- and who is not on a ride (a stale on-ride flag is cleared, as the Volunteer OTP start does). Call it
-- holding the start locks, so no other zone OTP start can take the driver after the check.
zoneOtpDriver :: SRB.Booking -> Id DCommon.Driver -> Flow DP.Person
zoneOtpDriver booking driverId = do
  let driverPersonId = cast driverId :: Id DP.Person
  driver <- QPerson.findById driverPersonId >>= fromMaybeM (PersonNotFound driverPersonId.getId)
  unless (driver.role == DP.DRIVER && driver.merchantOperatingCityId == booking.merchantOperatingCityId) $
    throwError (PersonNotFound driverPersonId.getId)
  vehicle <- QVehicle.findById driverPersonId >>= fromMaybeM (VehicleNotFound driverPersonId.getId)
  driverInfo <- QDI.findById (cast driverPersonId) >>= fromMaybeM (PersonNotFound driverPersonId.getId)
  servesTier <- DPLocks.hasTierSelected (Just driver) (Just driverInfo) vehicle booking.vehicleServiceTier
  unless servesTier $
    throwError (InvalidRequest "Booking's service tier is not in driver's selected service tiers")
  unless (GND.isDriverModeEligibleHelper driverInfo.mode driverInfo.active) $
    throwError (InvalidRequest "The driver is offline: ask the driver to go online in the app")
  when driverInfo.onRide $ do
    notOnRide <- QRide.notOnRide driverPersonId
    if notOnRide
      then SRide.updateOnRideStatusWithAdvancedRideCheck driverPersonId Nothing
      else throwError DriverOnRide
  pure driver

-- | Where the ride starts: the driver's last location, recent enough and within the city's OTP start
-- radius of the pickup ('defaultOtpStartRadius' when the city sets none).
driverStartPoint :: DTC.TransporterConfig -> SRB.Booking -> DP.Person -> UTCTime -> Flow LatLong
driverStartPoint transporterConfig booking driver now = do
  locations <- LF.driversLocationByCloudType [driver.id] driver.cloudType
  location <- listToMaybe locations & fromMaybeM (InvalidRequest "The driver's location is not known: ask the driver to open the app")
  when (location.coordinatesCalculatedAt < addSeconds (negate otpStartMaxLocationAgeSeconds) now) $
    throwError (InvalidRequest "The driver's location is out of date: ask the driver to open the app")
  let point = LatLong {lat = location.lat, lon = location.lon}
      radius = fromMaybe defaultOtpStartRadius transporterConfig.otpRideStartRestrictionRadius
      distanceToPickup = distanceBetweenInMeters point (LatLong {lat = booking.fromLocation.lat, lon = booking.fromLocation.lon})
  when (Meters (round distanceToPickup) > radius) $ throwError DriverLocationOutOfRestictionBounds
  SRide.validateRideLocation point
  pure point

otpTriesBookingKey :: Id SRB.Booking -> Text
otpTriesBookingKey bookingId = "ZoneLiveBookings:OtpWrongTries:Booking:" <> bookingId.getId

otpTriesAgentKey :: Text -> Text
otpTriesAgentKey requestorId = "ZoneLiveBookings:OtpWrongTries:Agent:" <> requestorId

ensureOtpTriesOpen :: Id SRB.Booking -> Text -> Flow ()
ensureOtpTriesOpen bookingId requestorId = do
  bookingTries :: Integer <- fromMaybe 0 <$> Redis.get (otpTriesBookingKey bookingId)
  agentTries :: Integer <- fromMaybe 0 <$> Redis.get (otpTriesAgentKey requestorId)
  when (max bookingTries agentTries >= otpMaxWrongTries) $
    throwError (ZoneRideOtpTriesBlocked otpTriesWindowMinutes)

-- | Counts a wrong code against the booking and the agent (each window starts at its first wrong code)
-- and answers how many tries are left before one of them is blocked.
recordWrongOtp :: Id SRB.Booking -> Text -> Flow Int
recordWrongOtp bookingId requestorId = do
  bookingTries <- countTry (otpTriesBookingKey bookingId)
  agentTries <- countTry (otpTriesAgentKey requestorId)
  pure . fromIntegral . max 0 $ otpMaxWrongTries - max bookingTries agentTries
  where
    windowSeconds = otpTriesWindowMinutes * 60
    -- The counter is created together with its expiry (incr keeps it), so a failed call cannot leave a
    -- counter that never expires and blocks the booking or the agent for good. The expire only covers a
    -- window that ended between the two calls, where incr made a new counter.
    countTry key = do
      void $ Redis.setNxExpire key windowSeconds (0 :: Integer)
      tries <- Redis.incr Redis.ApproxCounter key
      when (tries == 1) $ Redis.expire key windowSeconds
      pure tries
