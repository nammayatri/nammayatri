{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.Dashboard.Management.ScheduledBooking
  ( getScheduledBookingList,
    getScheduledBookingCityWiseCount,
    getScheduledBookingInfo,
    getScheduledBookingDriverDistance,
    getScheduledBookingNearbyDrivers,
    postScheduledBookingAssign,
    postScheduledBookingUnassign,
    postScheduledBookingOpsNote,
    -- Shared with Zone Live Bookings, which lists and opens the same booking rows by pickup zone.
    ListPageContext (..),
    ListRide (..),
    ListCancellation (..),
    buildListPageContext,
    buildListItem,
    buildBookingInfo,
    nearbyDriversForBooking,
    latestBookingPerTransaction,
    pickupAreaOf,
    cancellationReasonCodeText,
    personName,
  )
where

import qualified "this" API.Types.ProviderPlatform.Management.ScheduledBooking as Common
import qualified API.UI.Issue as AUI
import qualified Data.HashMap.Strict as HashMap
import Data.List (nub, nubBy, sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import qualified Data.Text as T
import Data.Time (UTCTime (..), utctDay)
import qualified Domain.Action.Dashboard.Common as DCommon
import qualified Domain.Action.UI.Driver as UIDriver
import Domain.Action.UI.Ride.CancelRide.Internal (cancelRideImpl)
import qualified Domain.Types.Booking as SRB
import qualified Domain.Types.BookingCancellationReason as DBCReason
import qualified Domain.Types.CancellationReason as DCR
import qualified Domain.Types.Common as DTC
import qualified Domain.Types.DriverLocation as DDL
import qualified Domain.Types.DriverStats as DDS
import qualified Domain.Types.Location as DLoc
import qualified Domain.Types.LocationMapping as Fields
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRideStatus
import qualified Domain.Types.RiderDetails as DRD
import qualified Domain.Types.RiderDriverCorrelation as Fields
import Domain.Types.TranslationKey (textAsReceived)
import qualified Domain.Types.VehicleServiceTier as Fields
import Environment
import qualified IssueManagement.Common as Issue
import qualified IssueManagement.Common.UI.Issue as IssueUI
import qualified IssueManagement.Domain.Action.UI.Issue as IssueAction
import qualified IssueManagement.Domain.Types.Issue.Comment as DComment
import qualified IssueManagement.Domain.Types.Issue.IssueCategory as DIssueCategory
import qualified IssueManagement.Domain.Types.Issue.IssueReport as DIssueReport
import qualified IssueManagement.Storage.Queries.Issue.Comment as QComment
import qualified IssueManagement.Storage.Queries.Issue.IssueReport as QIssueReport
import Kernel.Beam.Functions (runInDashboardDb)
import Kernel.External.Encryption (decrypt, getDbHash)
import Kernel.External.Maps (getCoordinates)
import qualified Kernel.External.Maps.Types as KEMT
import Kernel.External.Types (Language (ENGLISH))
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Types.APISuccess as APISuccess
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Types.SpecialLocation as SL
import qualified Lib.Yudhishthira.Tools.Utils as LYTU
import qualified Lib.Yudhishthira.Types as LYT
import qualified SharedLogic.Booking as SLB
import qualified SharedLogic.DriverPool as DP
import qualified SharedLogic.DriverPool.DriverPoolData as DPD
import qualified SharedLogic.DriverPool.DriverPoolDataBuilder as DPDBuilder
import qualified SharedLogic.DriverPreferenceLocks as DPLocks
import qualified SharedLogic.External.LocationTrackingService.Flow as LF
import SharedLogic.FarePolicy (getScheduledRideMinWalletBalance)
import SharedLogic.Merchant (findMerchantByShortId)
import qualified SharedLogic.PassengerLuggage as SPL
import Storage.Beam.IssueManagement ()
import "lib-dashboard" Storage.Beam.SchemaInstances ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.BookingCancellationReason as QBCReason
import qualified Storage.Queries.DriverStats as QDriverStats
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.LocationMapping as QLM
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Person.GetNearestDrivers as GND
import qualified Storage.Queries.QueriesExtra.BookingLite as QBookingLite
import qualified Storage.Queries.QueriesExtra.RideLite as QRideLite
import qualified Storage.Queries.Quote as QQuote
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RiderDetails as QRiderDetails
import qualified Storage.Queries.RiderDriverCorrelation as QRDC
import qualified Storage.Queries.Vehicle as QVehicle
import qualified "lib-dashboard" Tools.Auth.Scope as DashboardScope
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Maps as Maps

-- | Live list keeps a started booking until it completes or is cancelled, at most a day past its start time.
liveLookbackSeconds :: Int
liveLookbackSeconds = 24 * 60 * 60

-- | Statuses the live view shows: NEW is unassigned, TRIP_ASSIGNED is assigned (started rides included).
liveStatuses :: [SRB.BookingStatus]
liveStatuses = [SRB.NEW, SRB.TRIP_ASSIGNED]

scheduledBookingIssuePersonId :: Id DP.Person
scheduledBookingIssuePersonId = Id "00000000-0000-0000-0000-000000000000"

scheduledBookingIssueDriverId :: Id Issue.Person
scheduledBookingIssueDriverId = Id "driver-0000000-0000-1"

scheduledBookingIssueCategoryId :: Id DIssueCategory.IssueCategory
scheduledBookingIssueCategoryId = Id "Schedule_Booking_Issue"

maxOpsNoteLength :: Int
maxOpsNoteLength = 255

-- | Upper bound used when the caller does not pass a `to` filter.
defaultLookaheadSeconds :: Int
defaultLookaheadSeconds = 2 * 24 * 60 * 60

defaultHistoryLookbackSeconds :: Int
defaultHistoryLookbackSeconds = 24 * 60 * 60

maxLookbackSeconds :: Int
maxLookbackSeconds = 7 * 24 * 60 * 60

-- | Widest from→to interval the city-wise count will enumerate per-day Redis hashes over. Bounds the
-- per-day/per-city `hLen` fan-out; chosen so the widest allowed window (earliest `from` to the default
-- `to`) stays valid: maxLookbackSeconds (7d back) + defaultLookaheadSeconds (2d ahead).
maxWindowSeconds :: Int
maxWindowSeconds = maxLookbackSeconds + defaultLookaheadSeconds

-- does not pass one.
defaultNearbyRadiusKm :: Double
defaultNearbyRadiusKm = 5.0

-- | Nearby-driver page size; also the cap on a caller's limit.
maxNearbyLimit :: Int
maxNearbyLimit = 100

maxLimit :: Int
maxLimit = 20

defaultLimit :: Int
defaultLimit = 10

getScheduledBookingList ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe Common.AssignmentStatus ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe UTCTime ->
  Maybe Bool ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Maybe UTCTime ->
  Flow Common.ScheduledBookingListRes
getScheduledBookingList merchantShortId opCity mbAssignmentStatus mbCustomerPhoneNo mbDriverCountryCode mbDriverPhoneNo mbDropCategory mbFrom mbIsHistory mbLimit mbOffset mbPickupArea mbTo = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <-
    CQMOC.findByMerchantIdAndCity merchant.id opCity
      >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  now <- getCurrentTime
  let isHistory = fromMaybe False mbIsHistory
      defaultFrom =
        if isHistory
          then addUTCTime (secondsToNominalDiffTime . Seconds $ negate defaultHistoryLookbackSeconds) now
          else addUTCTime (secondsToNominalDiffTime . Seconds $ negate liveLookbackSeconds) now
      defaultTo = if isHistory then now else addUTCTime (secondsToNominalDiffTime $ Seconds defaultLookaheadSeconds) now
      fromTime = fromMaybe defaultFrom mbFrom
      toTime = fromMaybe defaultTo mbTo
      earliestAllowedFrom = addUTCTime (secondsToNominalDiffTime . Seconds $ negate maxLookbackSeconds) now
      limit = min maxLimit $ fromMaybe defaultLimit mbLimit
      offset = fromMaybe 0 mbOffset
  when (fromTime > toTime) $ throwError (InvalidRequest "from must not be after to")
  when (fromTime < earliestAllowedFrom) $
    throwError (InvalidRequest $ "from cannot be older than " <> show (maxLookbackSeconds `div` (24 * 60 * 60)) <> " days")
  when (isHistory && isJust mbPickupArea) $
    throwError (InvalidRequest "pickupArea filters the live view only")
  when (isHistory && any isJust [mbCustomerPhoneNo, mbDriverPhoneNo, mbDropCategory]) $
    throwError (InvalidRequest "customerPhoneNo, driverPhoneNo and dropCategory filter the live view only")
  mbPickupFilter <- forM mbPickupArea $ \pickupArea -> case readMaybe (T.unpack pickupArea) of
    Just filterArea@(SL.Pickup _ _) -> pure filterArea
    _ -> throwError (InvalidRequest $ "pickupArea must be Pickup_<specialLocationId>[_Gate_<gateId>], got: " <> pickupArea)
  let statuses = case (isHistory, mbAssignmentStatus) of
        (_, Just Common.ASSIGNED) -> [SRB.TRIP_ASSIGNED]
        (_, Just Common.UNASSIGNED) -> [SRB.NEW]
        (True, Nothing) -> [SRB.NEW, SRB.TRIP_ASSIGNED, SRB.COMPLETED, SRB.CANCELLED] <> SLB.replacedBookingStatuses
        (False, Nothing) -> liveStatuses
  -- Both views page by transaction: history includes superseded attempts, and the live booking of a
  -- scheduled transaction may itself be unscheduled (see the live branch).
  (rows, hasMorePages, txnBookings, mbSummary) <-
    if isHistory
      then do
        txnIds <- QBookingLite.findScheduledTransactionIdsLite merchantOpCity.id statuses fromTime toTime (limit + 1) offset
        let pageTxnIds = take limit txnIds
        pageTxnBookings <- QBookingLite.findAllByTransactionIdsLite pageTxnIds
        pure (latestBookingPerTransaction pageTxnBookings pageTxnIds, length txnIds > limit, pageTxnBookings, Nothing)
      else do
        liveFilters <- resolveLiveFilters merchant.id mbCustomerPhoneNo mbDriverCountryCode mbDriverPhoneNo mbDropCategory
        let windowStatuses = if isJust mbPickupFilter then liveStatuses else statuses
            atSpecialLocation b = all (\filterArea -> (SL.stripGateId <$> pickupAreaOf b) == Just (SL.stripGateId filterArea)) mbPickupFilter
            atPickupArea b = all (\filterArea -> not (SL.hasGateId filterArea) || pickupAreaOf b == Just filterArea) mbPickupFilter
        scheduledBookings <-
          if liveFilters.matchesNothing
            then pure []
            else
              filter (\b -> atSpecialLocation b && liveFilters.byTransaction b)
                <$> QBookingLite.findScheduledBookingsInWindowLite merchantOpCity.id (windowStatuses <> (SRB.CANCELLED : SLB.replacedBookingStatuses)) fromTime toTime
        let scheduledTxnIds = nub $ map (.transactionId) scheduledBookings
        allTxnBookings <- QBookingLite.findAllByTransactionIdsLite scheduledTxnIds
        let latestRows = latestBookingPerTransaction allTxnBookings scheduledTxnIds
            liveRows =
              sortOn (\b -> (b.startTime, b.id.getId))
                . filter (\b -> b.status `elem` statuses && atPickupArea b && liveFilters.byLatestBooking b)
                $ latestRows
            pageRows = take limit $ drop offset liveRows
        pure (pageRows, length liveRows > offset + limit, allTxnBookings, mkSpecialLocationSummary latestRows <$ mbPickupFilter)
  ctx <- buildListPageContext isHistory txnBookings rows
  let bookings = map (buildListItem ctx) rows
  pure
    Common.ScheduledBookingListRes
      { totalItems = offset + length rows + (if hasMorePages then 1 else 0),
        bookings,
        specialLocationSummary = mbSummary
      }

-- | Per-city scheduled-booking counts for the ops landing page. The path city only gates base
-- access (the generated wrapper's enforceMerchantCityAccessForUser); the counts span every city the
-- requestor can access under this merchant, resolved from the same merchant_access set the profile
-- city-map uses (resolveMerchantAccess). One GROUP BY per the accessible operating-city ids.
getScheduledBookingCityWiseCount ::
  ShortId DM.Merchant ->
  Context.City ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe Text ->
  Flow Common.ScheduledBookingCityWiseCountRes
getScheduledBookingCityWiseCount merchantShortId _opCity mbFrom mbTo mbRequestorId = do
  requestorId <- fromMaybeM (InvalidRequest "requestorId is required") mbRequestorId
  merchant <- findMerchantByShortId merchantShortId
  now <- getCurrentTime
  let defaultFrom = addUTCTime (secondsToNominalDiffTime . Seconds $ negate liveLookbackSeconds) now
      defaultTo = addUTCTime (secondsToNominalDiffTime $ Seconds defaultLookaheadSeconds) now
      fromTime = fromMaybe defaultFrom mbFrom
      toTime = fromMaybe defaultTo mbTo
      earliestAllowedFrom = addUTCTime (secondsToNominalDiffTime . Seconds $ negate maxLookbackSeconds) now
      latestAllowedTo = addUTCTime (secondsToNominalDiffTime . Seconds $ maxWindowSeconds) fromTime
  when (fromTime > toTime) $ throwError (InvalidRequest "from must not be after to")
  when (fromTime < earliestAllowedFrom) $
    throwError (InvalidRequest $ "from cannot be older than " <> show (maxLookbackSeconds `div` (24 * 60 * 60)) <> " days")
  when (toTime > latestAllowedTo) $
    throwError (InvalidRequest $ "from→to window cannot exceed " <> show (maxWindowSeconds `div` (24 * 60 * 60)) <> " days")
  -- The requestor's accessible cities for this merchant (cached merchant_access rows).
  accessPairs <- runInDashboardDb $ DashboardScope.resolveMerchantAccess (Id requestorId)
  let accessibleCities = [city | (mSid, city) <- accessPairs, mSid == merchantShortId.getShortId]
  allMocs <- CQMOC.findAllByMerchantId merchant.id
  let accessibleMocs = filter (\moc -> moc.city `elem` accessibleCities) allMocs
  -- unassigned = sum of HLEN over the per-city/local-day hashes (ScheduledBookings:{cityId}:{localDate}) that SharedLogic.Booking.addScheduledBookingInRedis keeps (member only while scheduled & NEW); day-granular, and 0 for cities with the driver board disabled (disableListScheduledBookingAPI).
  cities <- forM accessibleMocs $ \moc -> do
    mbTC <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = moc.id.getId}) Nothing
    let timeDiff = maybe 0 (secondsToNominalDiffTime . (.timeDiffFromUtc)) mbTC
        localFrom = addUTCTime timeDiff fromTime
        localTo = addUTCTime timeDiff toTime
        dayKeys = [SLB.createRedisKeyForHset (UTCTime d 0) moc.id | d <- [utctDay localFrom .. utctDay localTo]]
    pending <- fromIntegral . sum <$> mapM Redis.hLen dayKeys
    pure
      Common.ScheduledBookingCityCount
        { city = moc.city,
          cityName = T.pack (show moc.city),
          unassigned = pending
        }
  pure Common.ScheduledBookingCityWiseCountRes {cities = cities}

data LiveFilters = LiveFilters
  { byTransaction :: QBookingLite.BookingLite -> Bool,
    byLatestBooking :: QBookingLite.BookingLite -> Bool,
    matchesNothing :: Bool
  }

resolveLiveFilters :: Id DM.Merchant -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Flow LiveFilters
resolveLiveFilters merchantId mbCustomerPhoneNo mbDriverCountryCode mbDriverPhoneNo mbDropCategory = do
  mbRiderIds <- forM mbCustomerPhoneNo $ \phoneNo -> do
    phoneHash <- getDbHash phoneNo
    map (.id) <$> QRiderDetails.findAllByMobileNumberHashesAndMerchant [phoneHash] merchantId
  mbDriverBookingIds <- forM mbDriverPhoneNo $ \phoneNo -> do
    let countryCode = fromMaybe "+91" (DCommon.appendPlusInMobileCountryCode mbDriverCountryCode)
    mbDriver <- QPerson.findByRoleAndMobileNumberAndMerchantId DP.DRIVER countryCode phoneNo merchantId
    maybe (pure []) (fmap (map (.bookingId)) . QRideLite.findAllActiveByDriverIdLite . (.id)) mbDriver
  pure
    LiveFilters
      { byTransaction = \b ->
          all (\riderIds -> maybe False (`elem` riderIds) b.riderId) mbRiderIds
            && all (`hasDropCategory` b) mbDropCategory,
        byLatestBooking = \b -> all (b.id `elem`) mbDriverBookingIds,
        matchesNothing = mbRiderIds == Just [] || mbDriverBookingIds == Just []
      }

hasDropCategory :: Text -> QBookingLite.BookingLite -> Bool
hasDropCategory category booking = maybe False (("_" <> category <> "_Priority") `T.isInfixOf`) booking.specialLocationTag

pickupAreaOf :: QBookingLite.BookingLite -> Maybe SL.Area
pickupAreaOf booking = do
  bookingArea <- booking.area
  slId <- SL.pickupSpecialZoneIdFromArea bookingArea
  pure $ SL.Pickup (Id slId) (SL.pickupGateIdFromArea bookingArea)

dropAreaOf :: QBookingLite.BookingLite -> Maybe SL.Area
dropAreaOf booking = SL.Drop . Id <$> (SL.dropSpecialZoneIdFromArea =<< booking.area)

-- | Assigned and unassigned counts over a special location's live transactions, overall and per pickup area (gate).
mkSpecialLocationSummary :: [QBookingLite.BookingLite] -> Common.ScheduledBookingSpecialLocationSummary
mkSpecialLocationSummary latestRows =
  let live = filter ((`elem` liveStatuses) . (.status)) latestRows
      (nAssigned, nUnassigned) = countAssignment live
      byPickupArea = Map.fromListWith (<>) [(gateArea, [b]) | b <- live, Just gateArea <- [pickupAreaOf b]]
   in Common.ScheduledBookingSpecialLocationSummary
        { total = nAssigned + nUnassigned,
          assigned = nAssigned,
          unassigned = nUnassigned,
          gates =
            [ Common.ScheduledBookingGateSummary
                { pickupArea = SL.areaToText gateArea,
                  total = gAssigned + gUnassigned,
                  assigned = gAssigned,
                  unassigned = gUnassigned
                }
              | (gateArea, gateRows) <- Map.toList byPickupArea,
                let (gAssigned, gUnassigned) = countAssignment gateRows
            ]
        }
  where
    countAssignment bs = (countStatus SRB.TRIP_ASSIGNED bs, countStatus SRB.NEW bs)
    countStatus st = length . filter ((== st) . (.status))

-- | Each transaction's latest booking, in the given order: reallocation keeps the transactionId but mints a new bookingId.
latestBookingPerTransaction :: [QBookingLite.BookingLite] -> [Text] -> [QBookingLite.BookingLite]
latestBookingPerTransaction txnBookings = mapMaybe (`HashMap.lookup` latestByTxnId)
  where
    latestByTxnId =
      HashMap.fromListWith
        (\new old -> if new.createdAt > old.createdAt then new else old)
        [(b.transactionId, b) | b <- txnBookings]

-- | Per-page lookups for the list, batched into one read per entity type instead of one per row,
-- so the response cost is a fixed number of round trips regardless of page size. It holds only what a
-- list row shows, so another source (Zone Live Bookings reads ClickHouse) can fill it too.
data ListPageContext = ListPageContext
  { ridesByBookingId :: HashMap.HashMap Text ListRide,
    pickupByBookingId :: HashMap.HashMap Text Common.LocationAPIEntity,
    phoneByRiderId :: HashMap.HashMap Text Text,
    driverByDriverId :: HashMap.HashMap Text (Text, Maybe Text),
    bookingCountByTxnId :: HashMap.HashMap Text Int,
    cancellationByBookingId :: HashMap.HashMap Text ListCancellation
  }

-- | What a list row shows of a booking's ride.
data ListRide = ListRide
  { driverId :: Id DP.Person,
    status :: DRide.RideStatus
  }

-- | What a list row shows of a booking's cancellation.
data ListCancellation = ListCancellation
  { source :: DBCReason.CancellationSource,
    reasonCode :: Maybe Text,
    additionalInfo :: Maybe Text
  }

buildListPageContext :: Bool -> [QBookingLite.BookingLite] -> [QBookingLite.BookingLite] -> Flow ListPageContext
buildListPageContext includeCancelledRides txnBookings pageRows = do
  let bookingIds = map (.id) pageRows
      riderIds = nub $ mapMaybe (.riderId) pageRows

  -- History also wants the cancelled ride, but a still-live ride on the same booking wins.
  rides <-
    if includeCancelledRides
      then QRideLite.findAllByRBIdsLite bookingIds
      else QRideLite.findAllActiveByRBIdsLite bookingIds
  let ridesByBookingId =
        HashMap.fromListWith
          (\new old -> if old.status == DRide.CANCELLED then new else old)
          [(ride.bookingId.getId, ListRide {driverId = ride.driverId, status = ride.status}) | ride <- rides]

  -- Only history rows can be cancelled; the live view's statuses exclude them.
  cancellationReasons <- if includeCancelledRides then QBCReason.findAllByBookingIds bookingIds else pure []
  let cancellationByBookingId =
        HashMap.fromList
          [ (bcr.bookingId.getId, ListCancellation {source = bcr.source, reasonCode = cancellationReasonCodeText bcr, additionalInfo = bcr.additionalInfo})
            | bcr <- cancellationReasons
          ]

  mappings <- QLM.getLatestStartByEntityIds (map (.getId) bookingIds)
  locations <- QL.getBookingLocs (map (.locationId) mappings)
  let locationById = HashMap.fromList [(loc.id.getId, loc) | loc <- locations]
      pickupByBookingId =
        HashMap.fromList
          [ (mapping.entityId, mkLocationAPIEntity loc)
            | mapping <- mappings,
              Just loc <- [HashMap.lookup mapping.locationId.getId locationById]
          ]

  riderDetails <- QRiderDetails.findAllByIds riderIds
  phoneByRiderId <-
    HashMap.fromList
      <$> forM riderDetails (\rd -> (rd.id.getId,) <$> decrypt rd.mobileNumber)

  drivers <- QPerson.findAllByPersonIds (map (.getId) . nub $ map (.driverId) rides)
  driverByDriverId <-
    HashMap.fromList
      <$> forM drivers (\p -> (p.id.getId,) . (personName p,) <$> mapM decrypt p.mobileNumber)

  let bookingCountByTxnId = HashMap.fromListWith (+) [(b.transactionId, 1 :: Int) | b <- txnBookings]

  pure ListPageContext {..}

buildListItem :: ListPageContext -> QBookingLite.BookingLite -> Common.ScheduledBookingListItem
buildListItem ctx booking =
  -- a shared-route run's cancelled ride on its booking still live is the driver taken off it (the run is re-offered on the
  -- same booking): the row shows the run awaiting a driver, not that ride or its driver; other bookings as they were
  let mbRide = mfilter (\r -> not (DTC.isSharedRouteTrip booking.tripCategory) || r.status /= DRide.CANCELLED || booking.status == SRB.CANCELLED) $ HashMap.lookup booking.id.getId ctx.ridesByBookingId
      mbPickup = HashMap.lookup booking.id.getId ctx.pickupByBookingId
      mbRiderPhoneNo = flip HashMap.lookup ctx.phoneByRiderId . (.getId) =<< booking.riderId
      mbDriver = flip HashMap.lookup ctx.driverByDriverId . (.getId) . (.driverId) =<< mbRide
      txnBookingCount = fromMaybe 1 $ HashMap.lookup booking.transactionId ctx.bookingCountByTxnId
      mbCancellation = if booking.status == SRB.CANCELLED then HashMap.lookup booking.id.getId ctx.cancellationByBookingId else Nothing
   in Common.ScheduledBookingListItem
        { transactionId = booking.transactionId,
          bookingId = booking.id.getId,
          tripCategory = booking.tripCategory,
          scheduledAt = booking.startTime,
          fromLocation = fromMaybe emptyLocationAPIEntity mbPickup,
          toLocation = Nothing, -- list shows pickup only; the detail endpoint resolves the drop
          riderName = booking.riderName,
          riderPhoneNo = mbRiderPhoneNo,
          driverName = fst <$> mbDriver,
          driverPhoneNo = snd =<< mbDriver,
          driverId = (\r -> r.driverId.getId) <$> mbRide,
          bookingStatus = castBookingStatus booking.status,
          rideStatus = castRideStatus . (.status) <$> mbRide,
          reallocationCount = max 0 (txnBookingCount - 1),
          estimatedFare = booking.estimatedFare,
          currency = booking.currency,
          vehicleServiceTier = booking.vehicleServiceTier,
          vehicleServiceTierName = booking.vehicleServiceTierName,
          cancellationSource = castCancellationSource . (.source) <$> mbCancellation,
          cancellationReasonCode = (.reasonCode) =<< mbCancellation,
          cancellationAdditionalInfo = textAsReceived <$> ((.additionalInfo) =<< mbCancellation),
          pickupArea = SL.areaToText <$> pickupAreaOf booking,
          dropArea = SL.areaToText <$> dropAreaOf booking,
          numberOfPassengers = booking.numberOfPassengers,
          numberOfCheckInBags = booking.numberOfCheckInBags,
          numberOfCabinBags = booking.numberOfCabinBags
        }

-- | Latest booking of a scheduled transaction. Once any booking of a transaction is scheduled, all of
-- them are: reallocating near pickup creates the next booking with isScheduled = False
-- (SharedLogic.Cancel), and ops must still be able to open and act on it. Same rule as the list queries.
findScheduledTransactionBooking :: DM.Merchant -> DMOC.MerchantOperatingCity -> Text -> Flow SRB.Booking
findScheduledTransactionBooking merchant merchantOpCity transactionId = do
  txnBookings <- QBooking.findAllByTransactionId transactionId
  booking <- listToMaybe (sortOn (Down . (.createdAt)) txnBookings) & fromMaybeM (BookingNotFound transactionId)
  unless (merchant.id == booking.providerId && merchantOpCity.id == booking.merchantOperatingCityId && any (.isScheduled) txnBookings) $
    throwError (BookingNotFound transactionId)
  pure booking

getScheduledBookingInfo ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Flow Common.ScheduledBookingInfoRes
getScheduledBookingInfo merchantShortId opCity transactionId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <-
    CQMOC.findByMerchantIdAndCity merchant.id opCity
      >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  booking <- findScheduledTransactionBooking merchant merchantOpCity transactionId
  buildBookingInfo booking

-- | The detail view of a booking, whatever its type: the scheduled check is the caller's.
buildBookingInfo :: SRB.Booking -> Flow Common.ScheduledBookingInfoRes
buildBookingInfo booking = do
  mbRide <- QRide.findActiveByRBId booking.id
  mbRiderPhoneNo <- fetchRiderPhone booking.riderId
  (mbDriverName, mbDriverPhoneNo) <- fetchDriverNameAndPhone (mbRide <&> (.driverId))
  (mbDistanceToPickup, mbEtaDuration, mbDriverLocation) <- maybe (pure (Nothing, Nothing, Nothing)) (getDriverProximityToPickup booking) mbRide
  reallocationHistory <- buildReallocationHistory booking.transactionId
  opsNotes <- getScheduledBookingOpsNotes booking.merchantOperatingCityId booking.transactionId
  transporterConfig <-
    getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
      >>= fromMaybeM (TransporterConfigNotFound booking.merchantOperatingCityId.getId)
  mbQuote <- QQuote.findById (Id booking.quoteId)
  minWalletBalance <- maybe (pure Nothing) (`getScheduledRideMinWalletBalance` transporterConfig) mbQuote
  pure
    Common.ScheduledBookingInfoRes
      { transactionId = booking.transactionId,
        bookingId = booking.id.getId,
        tripCategory = booking.tripCategory,
        scheduledAt = booking.startTime,
        roundTrip = booking.roundTrip,
        returnTime = booking.returnTime,
        fromLocation = mkLocationAPIEntity booking.fromLocation,
        -- the stops between pickup and drop, in order (a shared-route run has one per rider stop)
        stops = map mkLocationAPIEntity booking.stops,
        toLocation = mkLocationAPIEntity <$> booking.toLocation,
        riderName = booking.riderName,
        riderPhoneNo = mbRiderPhoneNo,
        driverName = mbDriverName,
        driverPhoneNo = mbDriverPhoneNo,
        driverId = (\r -> r.driverId.getId) <$> mbRide,
        bookingStatus = castBookingStatus booking.status,
        rideStatus = castRideStatus . (.status) <$> mbRide,
        driverCurrentLocation = (\loc -> KEMT.LatLong {lat = loc.lat, lon = loc.lon}) <$> mbDriverLocation,
        driverDistanceToPickup = mbDistanceToPickup,
        driverEtaToPickupSeconds = (.getSeconds) <$> mbEtaDuration,
        -- rental package (estimated distance/duration of the booked package; also present for other trips)
        estimatedDistance = booking.estimatedDistance,
        estimatedDurationSeconds = (.getSeconds) <$> booking.estimatedDuration,
        estimatedFare = booking.estimatedFare,
        currency = booking.currency,
        vehicleServiceTier = booking.vehicleServiceTier,
        vehicleServiceTierName = booking.vehicleServiceTierName,
        reallocationHistory,
        opsNotes,
        minWalletBalance,
        numberOfPassengers = booking.numberOfPassengers,
        numberOfCheckInBags = booking.numberOfCheckInBags,
        numberOfCabinBags = booking.numberOfCabinBags,
        luggageCharge = mfilter (> 0) booking.fareParams.luggageCharge
      }

-- | Reconstruct the reallocation timeline: every booking that has ever shared this
-- transactionId (bookingId changes on reallocation, transactionId stays), oldest first,
-- joined with its ride and cancellation reason.
buildReallocationHistory :: Text -> Flow [Common.ReallocationEventItem]
buildReallocationHistory transactionId = do
  txnBookings <- QBooking.findAllByTransactionId transactionId
  forM txnBookings $ \b -> do
    mbRide <- QRide.findOneByBookingId b.id
    (mbDriverName, mbDriverPhoneNo) <- fetchDriverNameAndPhone (mbRide <&> (.driverId))
    mbBCReason <- QBCReason.findByBookingId b.id
    pure
      Common.ReallocationEventItem
        { bookingId = b.id.getId,
          driverName = mbDriverName,
          driverPhoneNo = mbDriverPhoneNo,
          driverId = (\r -> r.driverId.getId) <$> mbRide,
          rideStatus = castRideStatus . (.status) <$> mbRide,
          bookingStatus = castBookingStatus b.status,
          becameCurrentAt = b.createdAt,
          cancelledAt = if b.status == SRB.CANCELLED then Just b.updatedAt else Nothing,
          cancellationSource = castCancellationSource <$> maybe (mbBCReason <&> (.source)) Just (mbRide >>= (.cancelledBy) >>= (readMaybe . T.unpack)),
          cancellationReasonCode = cancellationReasonCodeText =<< mbBCReason,
          cancellationAdditionalInfo = textAsReceived <$> ((.additionalInfo) =<< mbBCReason),
          driverDistToPickupAtCancel = mbBCReason >>= (.driverDistToPickup)
        }

getScheduledBookingDriverDistance ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Flow Common.DriverDistanceRes
getScheduledBookingDriverDistance merchantShortId opCity transactionId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <-
    CQMOC.findByMerchantIdAndCity merchant.id opCity
      >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  booking <- findScheduledTransactionBooking merchant merchantOpCity transactionId
  now <- getCurrentTime
  mbRide <- QRide.findActiveByRBId booking.id
  case mbRide of
    Nothing ->
      pure
        Common.DriverDistanceRes
          { assigned = False,
            driverId = Nothing,
            driverCurrentLocation = Nothing,
            distanceToPickupMeters = Nothing,
            etaToPickupSeconds = Nothing,
            computedAt = now
          }
    Just ride -> do
      (mbDist, mbDur, mbLoc) <- getDriverProximityToPickup booking ride
      pure
        Common.DriverDistanceRes
          { assigned = True,
            driverId = Just ride.driverId.getId,
            driverCurrentLocation = (\loc -> KEMT.LatLong {lat = loc.lat, lon = loc.lon}) <$> mbLoc,
            distanceToPickupMeters = mbDist,
            etaToPickupSeconds = (.getSeconds) <$> mbDur,
            computedAt = now
          }

getScheduledBookingNearbyDrivers ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Maybe Int ->
  Maybe Int ->
  Maybe Int ->
  Maybe Double ->
  Maybe Int ->
  Maybe Bool ->
  Maybe Double ->
  Maybe Common.NearbyDriverSortBy ->
  Maybe Text ->
  Flow Common.NearbyDriversRes
getScheduledBookingNearbyDrivers merchantShortId opCity transactionId mbLimit mbMaxCancellationRatePercent mbMinCompletedRides mbMinRating mbOffset mbOnlyFavourites mbRadiusKm mbSortBy mbTags = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <-
    CQMOC.findByMerchantIdAndCity merchant.id opCity
      >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  booking <- findScheduledTransactionBooking merchant merchantOpCity transactionId
  nearbyDriversForBooking True booking mbLimit mbMaxCancellationRatePercent mbMinCompletedRides mbMinRating mbOffset mbOnlyFavourites mbRadiusKm mbSortBy mbTags

-- | Free drivers around a booking's pickup, whatever finds the booking (Zone Live Bookings also calls
-- it, for scheduled and OTP bookings). A scheduled booking applies the scheduled tier rule (only some
-- drivers until it opens to all near pickup); any other booking only needs a driver who selected its tier.
nearbyDriversForBooking ::
  Bool ->
  SRB.Booking ->
  Maybe Int ->
  Maybe Int ->
  Maybe Int ->
  Maybe Double ->
  Maybe Int ->
  Maybe Bool ->
  Maybe Double ->
  Maybe Common.NearbyDriverSortBy ->
  Maybe Text ->
  Flow Common.NearbyDriversRes
nearbyDriversForBooking isScheduledBooking booking mbLimit mbMaxCancellationRatePercent mbMinCompletedRides mbMinRating mbOffset mbOnlyFavourites mbRadiusKm mbSortBy mbTags = do
  now <- getCurrentTime
  transporterConfig <-
    getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
      >>= fromMaybeM (TransporterConfigNotFound booking.merchantOperatingCityId.getId)
  cityServiceTiers <- CQVST.findAllByMerchantOpCityId booking.merchantOperatingCityId Nothing
  let cityServiceTiersHashMap = HashMap.fromList $ (\vst -> (vst.serviceTierType, vst)) <$> cityServiceTiers
      scheduledOpenToAll = DP.isScheduledOpenToAll transporterConfig.scheduledRideOpenToAllThresholdMinutes booking.startTime now
      radiusKm = max 0 $ fromMaybe defaultNearbyRadiusKm mbRadiusKm
      radiusMeters = round (radiusKm * 1000) :: Int
      pickupLatLong = KEMT.LatLong {lat = booking.fromLocation.lat, lon = booking.fromLocation.lon}
      limit = min maxNearbyLimit . max 1 $ fromMaybe maxNearbyLimit mbLimit
      offset = max 0 $ fromMaybe 0 mbOffset
      requiredTags = filter (not . T.null) . map T.strip $ maybe [] (T.splitOn ",") mbTags
      emptyRes = Common.NearbyDriversRes {radiusKm, searchedAt = now, totalCount = 0, drivers = []}
  driverLocations <- nubBy (\x y -> x.driverId == y.driverId) <$> LF.nearBy booking.fromLocation.lat booking.fromLocation.lon (Just False) Nothing radiusMeters booking.providerId Nothing Nothing Nothing
  let driverIds = (.driverId) <$> driverLocations
  if null driverIds
    then pure emptyRes
    else do
      -- One batched mGet over LTS redis (primary + secondary) for the whole pool.
      provider <- CQM.findById booking.providerId >>= fromMaybeM (MerchantNotFound booking.providerId.getId)
      driverPool <-
        DPD.getDriverPoolDataBatch (cast <$> driverIds)
          >>= DPDBuilder.refreshPreferenceLocks provider.onlinePayment (fromMaybe False provider.prepaidSubscriptionAndWalletEnabled)
      let poolByDriver = Map.fromList [(pd.driverId, pd) | pd <- driverPool]

          driverTagTexts pd =
            LYT.getTagNameValue . LYTU.removeTagExpiry <$> LYTU.filterExpiredTags' now (fromMaybe [] pd.driverTag)
          tierEligible tags =
            not isScheduledBooking
              || GND.scheduledTierEligibleForDriver True scheduledOpenToAll tags cityServiceTiersHashMap booking.vehicleServiceTier
          isEligible pd tags =
            pd.enabled
              && not pd.blocked
              && not pd.onRide
              && booking.vehicleServiceTier `elem` pd.selectedServiceTiers
              && tierEligible tags
              && all (`elem` tags) requiredTags
          eligible =
            [ (locn, pd)
              | locn <- driverLocations,
                Just pd <- [Map.lookup (cast locn.driverId) poolByDriver],
                isEligible pd (driverTagTexts pd)
            ]

      -- Favourites are per rider; a booking without a rider has none.
      favouriteDriverIds <- case booking.riderId of
        Just riderId | not (null eligible) -> map (.driverId) <$> QRDC.findFavDriversForRider riderId True
        _ -> pure []
      driverStats <- QDriverStats.findAllByDriverIdList ((.driverId) . fst <$> eligible)
      let statsByDriver = Map.fromList [(ds.driverId, ds) | ds <- driverStats]
          mkCandidate (locn', pd') =
            let mbStats = Map.lookup locn'.driverId statsByDriver
             in NearbyCandidate
                  { location = locn',
                    poolData = pd',
                    driverRating = realToFrac <$> (mbStats >>= (.rating)),
                    completedRides = maybe 0 (.totalRides) mbStats,
                    cancellationRate = mbStats >>= lifetimeCancellationRatePercent,
                    favourite = locn'.driverId `elem` favouriteDriverIds,
                    distance =
                      highPrecMetersToMeters $
                        distanceBetweenInMeters (KEMT.LatLong {lat = locn'.lat, lon = locn'.lon}) pickupLatLong
                  }
          -- Drivers without the history a filter needs (unrated, or never assigned a ride) are dropped by that filter.
          passesFilters c =
            maybe True (\minR -> maybe False (>= minR) c.driverRating) mbMinRating
              && maybe True (\maxC -> maybe False (<= maxC) c.cancellationRate) mbMaxCancellationRatePercent
              && maybe True (c.completedRides >=) mbMinCompletedRides
              && (mbOnlyFavourites /= Just True || c.favourite)
          candidates = filter passesFilters $ mkCandidate <$> eligible
          -- Distance is the default and the tie-break; unrated drivers sort last under RATING.
          sorted = case fromMaybe Common.DISTANCE mbSortBy of
            Common.DISTANCE -> sortOn (.distance) candidates
            Common.RATING -> sortOn (\c -> (Down (fromMaybe (-1) c.driverRating), c.distance)) candidates
          page = take limit $ drop offset sorted

      -- Names and phone numbers only for the page, not the whole pool.
      persons <- QPerson.getDriversByIdIn ((.location.driverId) <$> page)
      let personByDriver = Map.fromList [(p.id, p) | p <- persons]
          -- "firstName lastName", collapsing to just firstName when lastName is absent.
          mkName p = p.firstName <> maybe "" (" " <>) p.lastName
      drivers <- forM page $ \c -> do
        let mbPerson = Map.lookup c.location.driverId personByDriver
        mbPhone <- maybe (pure Nothing) (\p -> mapM decrypt p.mobileNumber) mbPerson
        pure
          Common.NearbyDriverItem
            { driverId = c.location.driverId.getId,
              driverName = maybe "" mkName mbPerson,
              driverPhoneNo = mbPhone,
              serviceTiers = c.poolData.selectedServiceTiers,
              straightLineDistanceMeters = c.distance,
              rating = realToFrac <$> c.driverRating,
              totalRides = c.completedRides,
              cancellationRatePercent = c.cancellationRate,
              isFavourite = c.favourite,
              fitsGroup = SPL.fitsStoredPassengerLuggage c.poolData.luggageCapacity (HashMap.lookup booking.vehicleServiceTier cityServiceTiersHashMap) booking.numberOfPassengers booking.numberOfCheckInBags booking.numberOfCabinBags
            }
      pure Common.NearbyDriversRes {radiusKm, searchedAt = now, totalCount = length sorted, drivers}

data NearbyCandidate = NearbyCandidate
  { location :: DDL.DriverLocation,
    poolData :: DPD.DriverPoolData,
    driverRating :: Maybe Double,
    completedRides :: Int,
    cancellationRate :: Maybe Int,
    favourite :: Bool,
    distance :: Meters
  }

-- | Same lifetime formula as driver scoring; Nothing for a driver never assigned a ride.
lifetimeCancellationRatePercent :: DDS.DriverStats -> Maybe Int
lifetimeCancellationRatePercent ds = case ds.totalRidesAssigned of
  Just assigned | assigned > 0 -> Just $ (fromMaybe 0 ds.ridesCancelled * 100) `div` assigned
  _ -> Nothing

postScheduledBookingAssign ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Maybe Text ->
  Common.AssignDriverReq ->
  Flow APISuccess.APISuccess
postScheduledBookingAssign merchantShortId opCity transactionId _mbRequestorId req = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <-
    CQMOC.findByMerchantIdAndCity merchant.id opCity
      >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  booking <- findScheduledTransactionBooking merchant merchantOpCity transactionId
  -- a cancelled run (an earlier assignment's failure undid it, ops dropped it) says so, before anything else
  when (booking.status == SRB.CANCELLED) $ throwError (BookingInvalidStatus ("Booking " <> booking.id.getId <> " is cancelled"))
  -- a shared-route run is assigned once the rider platform has confirmed a seat on it: the assignment is told to the
  -- seats, and a run no seat knows cannot be (the rider platform sends the seats when it finalises the session)
  when (DTC.isSharedRouteTrip booking.tripCategory && fromMaybe 0 booking.numberOfPassengers == 0) $
    throwError (InvalidRequest "No rider has a confirmed seat on this run yet: assign a driver once the rider platform has sent its seats")
  let driverPersonId = cast req.driverId :: Id DP.Person
  -- driver's vehicle must be able to serve the booking's service tier (same check the fleet-assign uses)
  vehicle <- QVehicle.findById driverPersonId >>= fromMaybeM (VehicleNotFound driverPersonId.getId)
  servesTier <- DPLocks.hasTierSelected Nothing Nothing vehicle booking.vehicleServiceTier
  unless servesTier $
    throwError (InvalidRequest "Booking's service tier is not in driver's selected service tiers")
  void $ UIDriver.acceptScheduledBooking (driverPersonId, merchant.id, merchantOpCity.id) req.clientId booking.id (Just DRide.AssignedByOps)
  pure APISuccess.Success

postScheduledBookingUnassign ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Maybe Text ->
  Flow APISuccess.APISuccess
postScheduledBookingUnassign merchantShortId opCity transactionId _mbRequestorId = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <-
    CQMOC.findByMerchantIdAndCity merchant.id opCity
      >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  booking <- findScheduledTransactionBooking merchant merchantOpCity transactionId
  ride <- QRide.findActiveByRBId booking.id >>= fromMaybeM (InvalidRequest "No driver assigned to this booking")
  now <- getCurrentTime
  let bookingCReason =
        DBCReason.BookingCancellationReason
          { driverId = Just ride.driverId,
            bookingId = booking.id,
            rideId = Just ride.id,
            merchantId = Just merchant.id,
            source = DBCReason.ByMerchant,
            reasonCode = Nothing,
            additionalInfo = Nothing,
            driverCancellationLocation = Nothing,
            driverDistToPickup = Nothing,
            ondcCancellationReasonId = Nothing,
            distanceUnit = booking.distanceUnit,
            merchantOperatingCityId = Just booking.merchantOperatingCityId,
            createdAt = Just now,
            updatedAt = Just now
          }
  cancelRideImpl ride.id DRide.Dashboard bookingCReason True Nothing False
  pure APISuccess.Success

postScheduledBookingOpsNote ::
  ShortId DM.Merchant ->
  Context.City ->
  Text ->
  Maybe Text ->
  Common.OpsNoteReq ->
  Flow APISuccess.APISuccess
postScheduledBookingOpsNote merchantShortId opCity transactionId mbRequestorId req = do
  requestorId <- mbRequestorId & fromMaybeM (InvalidRequest "requestorId is required")
  note <- validateOpsNote req.content
  merchant <- findMerchantByShortId merchantShortId
  merchantOpCity <-
    CQMOC.findByMerchantIdAndCity merchant.id opCity
      >>= fromMaybeM (MerchantOperatingCityNotFound $ "merchantShortId: " <> merchantShortId.getShortId <> " ,city: " <> show opCity)
  booking <- findScheduledTransactionBooking merchant merchantOpCity transactionId
  Redis.withWaitAndLockRedisWithTimeout (opsNoteLockKey merchantOpCity.id transactionId) 10 10 50000 $ do
    issueReportId <- getOrCreateScheduledBookingIssueReport booking
    commentId <- generateGUID
    now <- getCurrentTime
    QComment.create
      DComment.Comment
        { id = commentId,
          issueReportId,
          authorId = Id requestorId,
          comment = note,
          createdAt = now,
          merchantId = Just $ cast booking.providerId
        }
  pure APISuccess.Success

getScheduledBookingOpsNotes :: Id DMOC.MerchantOperatingCity -> Text -> Flow [Common.OpsNote]
getScheduledBookingOpsNotes merchantOperatingCityId transactionId = do
  mbIssueReport <- QIssueReport.findByScheduledBookingTransactionId (cast merchantOperatingCityId) transactionId
  maybe (pure []) (fmap (map toOpsNote) . QComment.findAllByIssueReportId . (.id)) mbIssueReport
  where
    toOpsNote comment =
      Common.OpsNote
        { id = comment.id.getId,
          authorId = comment.authorId.getId,
          authorName = Nothing,
          content = textAsReceived comment.comment,
          createdAt = comment.createdAt
        }

getOrCreateScheduledBookingIssueReport :: SRB.Booking -> Flow (Id DIssueReport.IssueReport)
getOrCreateScheduledBookingIssueReport booking =
  QIssueReport.findByScheduledBookingTransactionId (cast booking.merchantOperatingCityId) booking.transactionId >>= \case
    Just issueReport -> pure issueReport.id
    Nothing -> do
      response <-
        IssueAction.createIssueReportWithContext
          ( Just
              IssueAction.IssueReportCreationContext
                { person = scheduledBookingIssuePerson booking,
                  driverId = Just scheduledBookingIssueDriverId,
                  merchantOperatingCityId = cast booking.merchantOperatingCityId,
                  scheduledBookingTransactionId = Just booking.transactionId
                }
          )
          (cast scheduledBookingIssuePersonId, cast booking.providerId)
          (Just ENGLISH)
          IssueUI.IssueReportReq
            { rideId = Nothing,
              mediaFiles = [],
              optionId = Nothing,
              categoryId = Just scheduledBookingIssueCategoryId,
              description = "Scheduled booking operations notes",
              chats = Nothing,
              createTicket = Just False,
              isFeedback = Nothing,
              ticketBookingId = Nothing,
              categoryName = Nothing,
              subCategoryName = Nothing,
              botLabel = Nothing,
              triggerNotification = Nothing,
              bookingId = Nothing
            }
          AUI.driverIssueHandle
          Issue.DRIVER
          Nothing
          Nothing
      pure response.issueReportId

scheduledBookingIssuePerson :: SRB.Booking -> Issue.Person
scheduledBookingIssuePerson booking =
  Issue.Person
    { id = cast scheduledBookingIssuePersonId,
      language = Nothing,
      firstName = Just "Scheduled Booking Operations",
      middleName = Nothing,
      lastName = Nothing,
      mobileNumber = Nothing,
      merchantOperatingCityId = cast booking.merchantOperatingCityId,
      merchantId = cast booking.providerId,
      blocked = Nothing
    }

validateOpsNote :: Text -> Flow Text
validateOpsNote rawNote = do
  let note = T.strip rawNote
  when (T.null note) $ throwError ScheduledBookingOpsNoteEmpty
  when (T.length note > maxOpsNoteLength) $ throwError (ScheduledBookingOpsNoteTooLong maxOpsNoteLength)
  pure note

opsNoteLockKey :: Id DMOC.MerchantOperatingCity -> Text -> Text
opsNoteLockKey merchantOperatingCityId transactionId =
  "ScheduledBookingOpsNote:" <> merchantOperatingCityId.getId <> ":" <> transactionId

-- Live driver proximity to pickup via OSRM (Maps.getDistance -> .getDistances config): one LTS
-- location fetch + one distance call that returns both distance and duration.
getDriverProximityToPickup :: SRB.Booking -> DRide.Ride -> Flow (Maybe Meters, Maybe Seconds, Maybe DDL.DriverLocation)
getDriverProximityToPickup booking ride = do
  mbDriver <- QPerson.findById ride.driverId
  driverLocations <- LF.driversLocationByCloudType [ride.driverId] (mbDriver >>= (.cloudType))
  case listToMaybe driverLocations of
    Nothing -> pure (Nothing, Nothing, Nothing)
    Just loc -> do
      distRes <-
        Maps.getDistance booking.providerId booking.merchantOperatingCityId (Just booking.id.getId) $
          Maps.GetDistanceReq
            { origin = getCoordinates loc,
              destination = getCoordinates booking.fromLocation,
              travelMode = Just Maps.CAR,
              distanceUnit = booking.distanceUnit,
              sourceDestinationMapping = Nothing
            }
      pure (Just distRes.distance, Just distRes.duration, Just loc)

-- Helpers -----------------------------------------------------------------

fetchRiderPhone :: Maybe (Id DRD.RiderDetails) -> Flow (Maybe Text)
fetchRiderPhone Nothing = pure Nothing
fetchRiderPhone (Just riderId) = do
  mbRiderDetails <- QRiderDetails.findById riderId
  case mbRiderDetails of
    Nothing -> pure Nothing
    Just riderDetails -> Just <$> decrypt riderDetails.mobileNumber

fetchDriverNameAndPhone :: Maybe (Id DP.Person) -> Flow (Maybe Text, Maybe Text)
fetchDriverNameAndPhone Nothing = pure (Nothing, Nothing)
fetchDriverNameAndPhone (Just driverId) = do
  mbPerson <- QPerson.findById driverId
  case mbPerson of
    Nothing -> pure (Nothing, Nothing)
    Just person -> do
      phone <- mapM decrypt person.mobileNumber
      pure (Just (personName person), phone)

-- Placeholder used only if a booking's pickup mapping is somehow missing (should not happen
-- for a valid booking); keeps the list resilient instead of failing the whole request.
emptyLocationAPIEntity :: Common.LocationAPIEntity
emptyLocationAPIEntity =
  Common.LocationAPIEntity
    { lat = 0,
      lon = 0,
      street = Nothing,
      city = Nothing,
      state = Nothing,
      country = Nothing,
      building = Nothing,
      door = Nothing,
      areaCode = Nothing,
      area = Nothing,
      fullAddress = Nothing
    }

personName :: DP.Person -> Text
personName person = person.firstName <> maybe "" (" " <>) person.lastName

mkLocationAPIEntity :: DLoc.Location -> Common.LocationAPIEntity
mkLocationAPIEntity loc =
  let DLoc.LocationAddress {..} = loc.address
   in Common.LocationAPIEntity
        { lat = loc.lat,
          lon = loc.lon,
          street = street,
          city = city,
          state = state,
          country = country,
          building = building,
          door = door,
          areaCode = areaCode,
          area = area,
          fullAddress = fullAddress
        }

castBookingStatus :: SRB.BookingStatus -> Common.BookingStatus
castBookingStatus = \case
  SRB.NEW -> Common.NEW
  SRB.TRIP_ASSIGNED -> Common.TRIP_ASSIGNED
  SRB.COMPLETED -> Common.COMPLETED
  SRB.CANCELLED -> Common.CANCELLED
  SRB.REALLOCATED -> Common.REALLOCATED
  -- Replaced by a booking at another time; the dashboard API has no separate value for it.
  SRB.RESCHEDULED -> Common.REALLOCATED

-- driver-app keeps its own Domain.Types.Ride.RideStatus; the API contract uses the shared
-- beckn-spec Domain.Types.RideStatus. Same constructors, so this is a pure boundary cast.
castRideStatus :: DRide.RideStatus -> DRideStatus.RideStatus
castRideStatus = \case
  DRide.UPCOMING -> DRideStatus.UPCOMING
  DRide.NEW -> DRideStatus.NEW
  DRide.INPROGRESS -> DRideStatus.INPROGRESS
  DRide.COMPLETED -> DRideStatus.COMPLETED
  DRide.CANCELLED -> DRideStatus.CANCELLED

castCancellationSource :: DBCReason.CancellationSource -> Common.CancellationSource
castCancellationSource = \case
  DBCReason.ByUser -> Common.ByUser
  DBCReason.ByDriver -> Common.ByDriver
  DBCReason.ByMerchant -> Common.ByMerchant
  DBCReason.ByAllocator -> Common.ByAllocator
  DBCReason.ByApplication -> Common.ByApplication
  DBCReason.ByFleetOwner -> Common.ByFleetOwner

cancellationReasonCodeText :: DBCReason.BookingCancellationReason -> Maybe Text
cancellationReasonCodeText bcr = (\(DCR.CancellationReasonCode code) -> code) <$> bcr.reasonCode
