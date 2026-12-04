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
-- Every function takes the caller's 'ZoneScope', resolved from the session by the DashboardAuth
-- handler; nothing here reads the session. A zone or booking outside the scope answers exactly as
-- an unknown one does.
--
-- Zone membership is the derived pickup_special_location_id column on booking and search_request
-- (written from the pickup Area), so every list is one indexed read of the replica plus batched
-- lookups for the rows on the page.
module Domain.Action.Dashboard.Management.ZoneLiveBookings
  ( ZoneScope,
    getZoneLiveBookingsMyZones,
    getZoneLiveBookingsSummary,
    getZoneLiveBookingsBookings,
    getZoneLiveBookingsNeedsAction,
    getZoneLiveBookingsCancellations,
    getZoneLiveBookingsRequests,
    getZoneLiveBookingsInfo,
    getZoneLiveBookingsDriverDistance,
    checkZoneTransaction,
  )
where

import qualified API.Types.ProviderPlatform.Management.ScheduledBooking as SBCommon
import qualified API.Types.ProviderPlatform.Management.ZoneLiveBookings as Common
import qualified Data.HashMap.Strict as HashMap
import Data.List (nub, sortOn)
import Data.Ord (Down (..))
import Data.Time (UTCTime (..), utctDay)
import qualified Domain.Action.Dashboard.Management.ScheduledBooking as DSB
import qualified Domain.Types.Booking as SRB
import qualified Domain.Types.BookingCancellationReason as DBCReason
import Domain.Types.Common (ServiceTierType, TripCategory (..))
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.SearchTry as DST
import Domain.Types.Trip (isRideOtpTrip)
import Environment
import Kernel.External.Encryption (decrypt)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Queries.SpecialLocation as QSL
import qualified Lib.Types.SpecialLocation as SL
import SharedLogic.Merchant (findMerchantByShortId)
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.BookingCancellationReason as QBCReason
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.QueriesExtra.BookingLite as QBookingLite
import qualified Storage.Queries.QueriesExtra.SearchRequestLite as QSRLite
import qualified Storage.Queries.RiderDetails as QRiderDetails
import qualified Storage.Queries.SearchTry as QSearchTry
import Tools.Error

-- | Special locations the caller may see in this city: Nothing is every zone, otherwise these ids.
type ZoneScope = Maybe [Text]

-- Limits ------------------------------------------------------------------

-- | Most rows one list read takes from the replica; a window holding more answers isPartial.
readCap :: Int
readCap = 500

cancellationReadCap :: Int
cancellationReadCap = 1000

defaultPageLimit :: Int
defaultPageLimit = 20

maxPageLimit :: Int
maxPageLimit = 50

defaultWaitLimitMin :: Int
defaultWaitLimitMin = 5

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

ongoingLookbackSeconds :: Int
ongoingLookbackSeconds = 24 * 60 * 60

summaryCacheSeconds :: Int
summaryCacheSeconds = 10

searchTryReadCap :: Int
searchTryReadCap = 2000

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

inScope :: ZoneScope -> Text -> Bool
inScope scope specialLocationId = maybe True (specialLocationId `elem`) scope

-- | Every special location of the city the caller may see, disabled ones included: a zone switched
-- off today still has today's bookings.
zonesInScope :: ZoneScope -> DMOC.MerchantOperatingCity -> Flow [QSL.SpecialLocationFull]
zonesInScope scope merchantOpCity =
  filter (inScope scope . (.id.getId)) <$> QSL.findFullSpecialLocationsByMerchantOperatingCityId merchantOpCity.id.getId

resolveZone :: ShortId DM.Merchant -> Context.City -> ZoneScope -> Maybe Text -> Maybe Text -> Flow ZoneCtx
resolveZone merchantShortId opCity scope mbSpecialLocationId mbGateId = do
  specialLocationId <- mbSpecialLocationId & fromMaybeM (InvalidRequest "specialLocationId is required")
  (_, merchantOpCity) <- resolveCity merchantShortId opCity
  zones <- zonesInScope scope merchantOpCity
  zone <- find ((== specialLocationId) . (.id.getId)) zones & fromMaybeM (InvalidRequest $ "Unknown specialLocationId: " <> specialLocationId)
  forM_ mbGateId $ \gateId ->
    unless (any ((== gateId) . (.id.getId)) zone.gatesInfo) $
      throwError (InvalidRequest $ "Unknown gateId for this zone: " <> gateId)
  pure ZoneCtx {..}

gateNameOf :: QSL.SpecialLocationFull -> Maybe Text -> Maybe Text
gateNameOf zone mbGateId = do
  gateId <- mbGateId
  (.name) <$> find ((== gateId) . (.id.getId)) zone.gatesInfo

bookingGateId :: QBookingLite.BookingLite -> Maybe Text
bookingGateId booking = SL.pickupGateIdFromArea =<< booking.area

searchRequestGateId :: QSRLite.SearchRequestLite -> Maybe Text
searchRequestGateId sr =
  sr.pickupGateId <|> (SL.pickupGateIdFromArea =<< (sr.pickupArea <|> sr.area))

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

matchesTripCategory :: Maybe Text -> TripCategory -> Bool
matchesTripCategory mbKind tripCategory = all (== tripCategoryKind tripCategory) mbKind

clampLimit :: Maybe Int -> Int
clampLimit = max 1 . min maxPageLimit . fromMaybe defaultPageLimit

addSeconds :: Int -> UTCTime -> UTCTime
addSeconds secs = addUTCTime (secondsToNominalDiffTime (Seconds secs))

-- | Start of today in the city's local time, as UTC.
localMidnight :: DMOC.MerchantOperatingCity -> UTCTime -> Flow UTCTime
localMidnight merchantOpCity now = do
  mbTC <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCity.id.getId}) Nothing
  let offsetSeconds = maybe 0 (.getSeconds) ((.timeDiffFromUtc) <$> mbTC)
      localNow = addSeconds offsetSeconds now
  pure $ addSeconds (negate offsetSeconds) (UTCTime (utctDay localNow) 0)

riderPhonesById :: [Text] -> Flow (HashMap.HashMap Text Text)
riderPhonesById riderIds = do
  riderDetails <- QRiderDetails.findAllByIds (Id <$> nub riderIds)
  HashMap.fromList <$> forM riderDetails (\rd -> (rd.id.getId,) <$> decrypt rd.mobileNumber)

-- My zones ----------------------------------------------------------------

getZoneLiveBookingsMyZones :: ShortId DM.Merchant -> Context.City -> ZoneScope -> Flow Common.ZoneListRes
getZoneLiveBookingsMyZones merchantShortId opCity scope = do
  (_, merchantOpCity) <- resolveCity merchantShortId opCity
  zones <- filter (.enabled) <$> zonesInScope scope merchantOpCity
  pure
    Common.ZoneListRes
      { allZones = isNothing scope,
        zones =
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
    riderName :: Maybe Text,
    riderId :: Maybe Text,
    vehicleServiceTier :: Maybe ServiceTierType,
    vehicleServiceTierName :: Maybe Text
  }

-- | One row per transaction searched at the zone in the window, newest first, and whether the read cap cut it.
-- A search the rider never selected on (no search try, no booking) is not a request for a driver and is left out.
zoneRequestRows :: ZoneCtx -> Int -> Flow ([RequestRow], Bool)
zoneRequestRows ctx windowMin = do
  now <- getCurrentTime
  searchRequests <- QSRLite.findZoneSearchRequestsSinceLite ctx.merchantOpCity.id ctx.zone.id.getId (addSeconds (negate $ windowMin * 60) now) readCap
  let latestPerTxn = HashMap.elems $ HashMap.fromListWith (\new old -> if new.createdAt > old.createdAt then new else old) [(sr.transactionId, sr) | sr <- searchRequests]
      atZoneGate = sortOn (Down . (.createdAt)) $ filter (atGate ctx . searchRequestGateId) latestPerTxn
  tries <- QSearchTry.findRecentByRequestIds (map (.id) atZoneGate) searchTryReadCap
  bookings <- QBookingLite.findAllByTransactionIdsLite (map (.transactionId) atZoneGate)
  let triesByRequestId = HashMap.fromListWith (<>) [(searchTry.requestId.getId, [searchTry]) | searchTry <- tries]
      bookingsByTxn = HashMap.fromListWith (<>) [(b.transactionId, [b]) | b <- bookings]
      rows =
        flip mapMaybe atZoneGate $ \sr -> do
          let srTries = fromMaybe [] $ HashMap.lookup sr.id.getId triesByRequestId
              txnBookings = fromMaybe [] $ HashMap.lookup sr.transactionId bookingsByTxn
              mbLatestTry = listToMaybe $ sortOn (Down . (.createdAt)) srTries
              mbLatestBooking = listToMaybe $ sortOn (Down . (.createdAt)) txnBookings
          reqState <- requestState now mbLatestTry mbLatestBooking
          pure
            RequestRow
              { searchRequest = sr,
                state = reqState,
                attempts = 1 + maximum (0 : map (.searchRepeatCounter) srTries),
                riderName = sr.riderName <|> ((.riderName) =<< mbLatestBooking),
                riderId = sr.riderId <|> ((.getId) <$> ((.riderId) =<< mbLatestBooking)),
                vehicleServiceTier = ((.vehicleServiceTier) <$> mbLatestBooking) <|> ((.vehicleServiceTier) <$> mbLatestTry),
                vehicleServiceTierName = ((.vehicleServiceTierName) <$> mbLatestBooking) <|> ((.vehicleServiceTierName) <$> mbLatestTry)
              }
  pure (rows, length searchRequests >= readCap)

-- | Where a transaction stands. The booking decides once there is one; until then the latest search try.
requestState :: UTCTime -> Maybe DST.SearchTry -> Maybe QBookingLite.BookingLite -> Maybe Common.ZoneRequestState
requestState now mbLatestTry = \case
  Just booking -> Just $ case booking.status of
    SRB.CANCELLED -> Common.CANCELLED
    SRB.NEW | booking.isScheduled || isRideOtpTrip booking.tripCategory -> Common.LOOKING_FOR_DRIVER
    _ -> Common.DRIVER_FOUND
  Nothing -> case mbLatestTry of
    Nothing -> Nothing
    Just searchTry -> Just $ case searchTry.status of
      DST.CANCELLED -> Common.CANCELLED
      DST.COMPLETED -> Common.DRIVER_FOUND
      DST.ACTIVE
        | searchTry.validTill > now -> Common.LOOKING_FOR_DRIVER
        | otherwise -> Common.EXPIRED

getZoneLiveBookingsRequests ::
  ShortId DM.Merchant ->
  Context.City ->
  ZoneScope ->
  Maybe Text ->
  Maybe Text ->
  Maybe Int ->
  Maybe Int ->
  Maybe Int ->
  Flow Common.ZoneRequestsRes
getZoneLiveBookingsRequests merchantShortId opCity scope mbSpecialLocationId mbGateId mbWindowMin mbLimit mbOffset = do
  ctx <- resolveZone merchantShortId opCity scope mbSpecialLocationId mbGateId
  let windowMin = max 1 . min maxRequestWindowMin $ fromMaybe defaultRequestWindowMin mbWindowMin
      limit = clampLimit mbLimit
      offset = max 0 $ fromMaybe 0 mbOffset
  (rows, isPartial) <- zoneRequestRows ctx windowMin
  let pageRows = take limit $ drop offset rows
  phones <- riderPhonesById (mapMaybe (.riderId) pageRows)
  pure
    Common.ZoneRequestsRes
      { requests =
          [ Common.ZoneRequestItem
              { transactionId = row.searchRequest.transactionId,
                searchRequestId = row.searchRequest.id.getId,
                requestedAt = row.searchRequest.createdAt,
                riderName = row.riderName,
                riderPhoneNo = flip HashMap.lookup phones =<< row.riderId,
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
  ZoneScope ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe SBCommon.AssignmentStatus ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe Int ->
  Maybe Int ->
  Flow Common.ZoneBookingsRes
getZoneLiveBookingsBookings merchantShortId opCity scope mbSpecialLocationId mbGateId mbTripCategory mbAssignmentStatus mbFrom mbTo mbLimit mbOffset = do
  ctx <- resolveZone merchantShortId opCity scope mbSpecialLocationId mbGateId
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
  -- Gate and trip category are not columns of the index: with either set, read up to the cap and page in memory.
  (pageRows, hasMore) <-
    if isNothing mbGateId && isNothing mbTripCategory
      then do
        rows <- QBookingLite.findZoneBookingsByStartTimeLite ctx.merchantOpCity.id ctx.zone.id.getId mbStatuses fromTime toTime (limit + 1) offset
        pure (take limit rows, length rows > limit)
      else do
        rows <- filter keep <$> QBookingLite.findZoneBookingsByStartTimeLite ctx.merchantOpCity.id ctx.zone.id.getId mbStatuses fromTime toTime readCap 0
        pure (take limit $ drop offset rows, length rows > offset + limit)
  txnBookings <- QBookingLite.findAllByTransactionIdsLite (nub $ map (.transactionId) pageRows)
  listCtx <- DSB.buildListPageContext True txnBookings pageRows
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
        hasMore
      }

-- Needs action ------------------------------------------------------------

-- | Everything stuck at the zone, longest waiting first, and whether a read cap cut it.
zoneNeedsActionItems :: ZoneCtx -> Maybe Text -> Int -> Flow ([Common.ZoneNeedsActionItem], Bool)
zoneNeedsActionItems ctx mbTripCategory waitLimitMin = do
  now <- getCurrentTime
  let waitedLongEnough since = since <= addSeconds (negate $ waitLimitMin * 60) now
  newBookings <-
    QBookingLite.findZoneBookingsByStartTimeLite
      ctx.merchantOpCity.id
      ctx.zone.id.getId
      (Just [SRB.NEW])
      (addSeconds (negate needsActionLookbackSeconds) now)
      (addSeconds scheduledActionLeadSeconds now)
      readCap
      0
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
                    then (Common.OTP_NO_DRIVER, b.createdAt, Just Common.OTP_START_NOT_AVAILABLE)
                    else (Common.OTHER_NO_DRIVER, b.createdAt, Just Common.NOT_A_SCHEDULED_BOOKING)
          pure (b, label, waitingSince, cannotAssignReason)
  (requestRows, requestsPartial) <-
    -- A search carries no trip category until there is a booking; with that filter set only bookings match.
    if isJust mbTripCategory
      then pure ([], False)
      else zoneRequestRows ctx (max defaultRequestWindowMin (waitLimitMin * 2))
  let waitingRequests = filter (\row -> row.state == Common.LOOKING_FOR_DRIVER && waitedLongEnough row.searchRequest.createdAt) requestRows
      -- A transaction with a stuck booking is listed once, as the booking.
      bookingTxnIds = map (\(b, _, _, _) -> b.transactionId) bookingRows
      requestOnlyRows = filter (\row -> row.searchRequest.transactionId `notElem` bookingTxnIds) waitingRequests
  phones <- riderPhonesById (mapMaybe (\(b, _, _, _) -> (.getId) <$> b.riderId) bookingRows <> mapMaybe (.riderId) requestOnlyRows)
  let fromBooking (b, label, waitingSince, cannotAssignReason) =
        Common.ZoneNeedsActionItem
          { label,
            waitingSince,
            pickupAt = b.startTime,
            transactionId = b.transactionId,
            bookingId = Just b.id.getId,
            riderName = b.riderName,
            riderPhoneNo = flip HashMap.lookup phones . (.getId) =<< b.riderId,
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
            riderPhoneNo = flip HashMap.lookup phones =<< row.riderId,
            gateName = gateNameOf ctx.zone (searchRequestGateId row.searchRequest),
            tripCategory = Nothing,
            vehicleServiceTier = row.vehicleServiceTier,
            vehicleServiceTierName = row.vehicleServiceTierName,
            canAssign = False,
            cannotAssignReason = Just Common.NO_BOOKING_YET
          }
      items = sortOn (.waitingSince) $ map fromBooking bookingRows <> map fromRequest requestOnlyRows
  pure (items, length newBookings >= readCap || requestsPartial)

getZoneLiveBookingsNeedsAction ::
  ShortId DM.Merchant ->
  Context.City ->
  ZoneScope ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Int ->
  Flow Common.ZoneNeedsActionRes
getZoneLiveBookingsNeedsAction merchantShortId opCity scope mbSpecialLocationId mbGateId mbTripCategory mbWaitLimitMin = do
  ctx <- resolveZone merchantShortId opCity scope mbSpecialLocationId mbGateId
  let waitLimitMin = max 1 . min 120 $ fromMaybe defaultWaitLimitMin mbWaitLimitMin
  (items, isPartial) <- zoneNeedsActionItems ctx mbTripCategory waitLimitMin
  pure Common.ZoneNeedsActionRes {items, waitLimitMin, isPartial}

-- Cancellations -----------------------------------------------------------

data CancellationRow = CancellationRow
  { booking :: QBookingLite.BookingLite,
    mbReason :: Maybe DBCReason.BookingCancellationReason,
    cancelledAt :: UTCTime,
    cancelledBy :: Common.CancelledBy
  }

-- | Cancelled and reallocated bookings at the zone in the window, newest first, and whether the read cap cut it.
-- A rider who cancels before any driver accepts cancels the search, which writes no booking: those
-- are not here (they show on the Ride Requests tab as CANCELLED).
zoneCancellationRows :: ZoneCtx -> UTCTime -> UTCTime -> Flow ([CancellationRow], Bool)
zoneCancellationRows ctx fromTime toTime = do
  bookings <-
    filter (atGate ctx . bookingGateId)
      <$> QBookingLite.findZoneBookingsByUpdatedAtLite ctx.merchantOpCity.id ctx.zone.id.getId [SRB.CANCELLED, SRB.REALLOCATED] fromTime toTime cancellationReadCap
  reasons <- QBCReason.findAllByBookingIds (map (.id) bookings)
  let reasonByBookingId = HashMap.fromList [(r.bookingId.getId, r) | r <- reasons]
      rows =
        [ CancellationRow
            { booking = b,
              mbReason,
              cancelledAt = fromMaybe b.updatedAt ((.createdAt) =<< mbReason),
              cancelledBy = maybe Common.SYSTEM (castCancelledBy . (.source)) mbReason
            }
          | b <- bookings,
            let mbReason = HashMap.lookup b.id.getId reasonByBookingId
        ]
  pure (sortOn (Down . (.cancelledAt)) rows, length bookings >= cancellationReadCap)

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
  ZoneScope ->
  Maybe Text ->
  Maybe Text ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe Int ->
  Maybe Int ->
  Flow Common.ZoneCancellationsRes
getZoneLiveBookingsCancellations merchantShortId opCity scope mbSpecialLocationId mbGateId mbFrom mbTo mbLimit mbOffset = do
  ctx <- resolveZone merchantShortId opCity scope mbSpecialLocationId mbGateId
  now <- getCurrentTime
  todayStart <- localMidnight ctx.merchantOpCity now
  let fromTime = fromMaybe todayStart mbFrom
      toTime = fromMaybe now mbTo
      limit = clampLimit mbLimit
      offset = max 0 $ fromMaybe 0 mbOffset
  when (fromTime > toTime) $ throwError (InvalidRequest "from must not be after to")
  when (fromTime < addSeconds (negate maxLookbackSeconds) now) $
    throwError (InvalidRequest $ "from cannot be older than " <> show (maxLookbackSeconds `div` (24 * 60 * 60)) <> " days")
  (rows, isPartial) <- zoneCancellationRows ctx fromTime toTime
  let pageRows = take limit $ drop offset rows
      countBy who = length $ filter ((== who) . (.cancelledBy)) rows
  txnBookings <- QBookingLite.findAllByTransactionIdsLite (nub $ map (.booking.transactionId) pageRows)
  phones <- riderPhonesById (mapMaybe (\row -> (.getId) <$> row.booking.riderId) pageRows)
  drivers <- QPerson.findAllByPersonIds (nub $ mapMaybe (\row -> (.getId) <$> ((.driverId) =<< row.mbReason)) pageRows)
  driverById <- HashMap.fromList <$> forM drivers (\p -> (p.id.getId,) . (DSB.personName p,) <$> mapM decrypt p.mobileNumber)
  let rebookedAfter b = b.status == SRB.REALLOCATED || any (\other -> other.transactionId == b.transactionId && other.createdAt > b.createdAt) txnBookings
      item row =
        let b = row.booking
            mbDriver = flip HashMap.lookup driverById . (.getId) =<< ((.driverId) =<< row.mbReason)
         in Common.ZoneCancellationItem
              { transactionId = b.transactionId,
                bookingId = b.id.getId,
                cancelledAt = row.cancelledAt,
                riderName = b.riderName,
                riderPhoneNo = flip HashMap.lookup phones . (.getId) =<< b.riderId,
                driverName = fst <$> mbDriver,
                driverPhoneNo = snd =<< mbDriver,
                cancelledBy = row.cancelledBy,
                reasonCode = DSB.cancellationReasonCodeText =<< row.mbReason,
                additionalInfo = (.additionalInfo) =<< row.mbReason,
                secondsAfterBooking = max 0 . round $ diffUTCTime row.cancelledAt b.createdAt,
                driverDistToPickup = (.driverDistToPickup) =<< row.mbReason,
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

-- Summary -----------------------------------------------------------------

-- | The four tiles. Cached for a few seconds per zone and gate: every open screen polls it.
getZoneLiveBookingsSummary :: ShortId DM.Merchant -> Context.City -> ZoneScope -> Maybe Text -> Maybe Text -> Flow Common.ZoneSummaryRes
getZoneLiveBookingsSummary merchantShortId opCity scope mbSpecialLocationId mbGateId = do
  ctx <- resolveZone merchantShortId opCity scope mbSpecialLocationId mbGateId
  let cacheKey = "ZoneLiveBookings:Summary:" <> ctx.merchantOpCity.id.getId <> ":" <> ctx.zone.id.getId <> ":" <> fromMaybe "*" mbGateId
  Redis.safeGet cacheKey >>= \case
    Just summary -> pure summary
    Nothing -> do
      summary <- computeSummary ctx
      Redis.setExp cacheKey summary summaryCacheSeconds
      pure summary

computeSummary :: ZoneCtx -> Flow Common.ZoneSummaryRes
computeSummary ctx = do
  now <- getCurrentTime
  (requestRows, _) <- zoneRequestRows ctx defaultRequestWindowMin
  (needsAction, _) <- zoneNeedsActionItems ctx Nothing defaultWaitLimitMin
  ongoing <-
    filter (atGate ctx . bookingGateId)
      <$> QBookingLite.findZoneBookingsByStartTimeLite
        ctx.merchantOpCity.id
        ctx.zone.id.getId
        (Just [SRB.TRIP_ASSIGNED])
        (addSeconds (negate ongoingLookbackSeconds) now)
        (addSeconds scheduledActionLeadSeconds now)
        readCap
        0
  todayStart <- localMidnight ctx.merchantOpCity now
  (cancelledToday, _) <- zoneCancellationRows ctx todayStart now
  pure
    Common.ZoneSummaryRes
      { lookingForDriver = length $ filter ((== Common.LOOKING_FOR_DRIVER) . (.state)) requestRows,
        needsAction = length needsAction,
        ongoingRides = length ongoing,
        cancelledToday = length cancelledToday,
        computedAt = now
      }

-- Booking detail and actions ---------------------------------------------

-- | The latest booking of a transaction picked up at a zone the caller may see, and that zone.
-- Anything else (another city, no pickup zone, a zone out of scope) is BookingNotFound.
checkZoneTransaction :: ShortId DM.Merchant -> Context.City -> ZoneScope -> Text -> Flow (SRB.Booking, [SRB.Booking], QSL.SpecialLocationFull)
checkZoneTransaction merchantShortId opCity scope transactionId = do
  (merchant, merchantOpCity) <- resolveCity merchantShortId opCity
  txnBookings <- QBooking.findAllByTransactionId transactionId
  booking <- listToMaybe (sortOn (Down . (.createdAt)) txnBookings) & fromMaybeM (BookingNotFound transactionId)
  zones <- zonesInScope scope merchantOpCity
  let mbZone = do
        specialLocationId <- SL.pickupSpecialZoneIdFromArea =<< booking.area
        find ((== specialLocationId) . (.id.getId)) zones
  case mbZone of
    Just zone | booking.providerId == merchant.id && booking.merchantOperatingCityId == merchantOpCity.id -> pure (booking, txnBookings, zone)
    _ -> throwError (BookingNotFound transactionId)

getZoneLiveBookingsInfo :: ShortId DM.Merchant -> Context.City -> ZoneScope -> Text -> Flow Common.ZoneBookingInfoRes
getZoneLiveBookingsInfo merchantShortId opCity scope transactionId = do
  (booking, txnBookings, zone) <- checkZoneTransaction merchantShortId opCity scope transactionId
  info <- DSB.buildBookingInfo booking
  pure
    Common.ZoneBookingInfoRes
      { info,
        isScheduled = any (.isScheduled) txnBookings,
        isOtpBooking = isRideOtpTrip booking.tripCategory,
        gateName = gateNameOf zone (SL.pickupGateIdFromArea =<< booking.area)
      }

getZoneLiveBookingsDriverDistance :: ShortId DM.Merchant -> Context.City -> ZoneScope -> Text -> Flow SBCommon.DriverDistanceRes
getZoneLiveBookingsDriverDistance merchantShortId opCity scope transactionId = do
  (booking, _, _) <- checkZoneTransaction merchantShortId opCity scope transactionId
  DSB.buildDriverDistance booking
