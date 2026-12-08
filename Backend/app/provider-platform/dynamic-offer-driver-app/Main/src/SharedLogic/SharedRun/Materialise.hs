{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The shared-run materialiser: turns the corporate shuttle's confirmed trips into scheduled runs and starts each new
-- run's driver search (SharedLogic.SharedRun.Search).
--
-- A session's trips are not in GIMS: once its cancellation window closes the rider platform plans it (FR or DR, from the
-- GIMS base) and, when the plan is confirmed, sends each trip with its stops and times (shuttle_trip: the riders' stops in
-- stop_time order and the office at office_time) here ('materialisePlannedRuns'). The daily MaterialiseSharedRuns pass
-- creates nothing: it looks after the day's runs ('materialiseRuns').
--
-- A run is a Booking with trip category SharedRoute, built the way a Beckn init would build one but from a trip:
-- the trip's stops are its pickup, stops and drop, its first departure is the start time, the city's SharedRoute
-- fare_product prices it (the run's real fare is the sum of its tickets at run end). One SearchRequest and one Quote
-- stand behind it, because the scheduled-ride accept path reads the quote. The booking goes on the scheduled board and
-- its scheduled search is queued once: the allocator's batches hand it silently to an NYOwned-tagged driver when one
-- is in the pool (best stop score first), offer it to the other drivers as a popup, and cancel it when no try time
-- is left.
--
-- Idempotent: a run is keyed by feed, trip and service day in its transaction id, and a day that already has the run
-- is left alone, except a still-NEW future run with no live search, whose search is queued again (a safety net for a
-- search that failed to start). Polymorphic in its monad so the allocator's MaterialiseSharedRuns job runs it
-- in-process once a day per city.
module SharedLogic.SharedRun.Materialise
  ( MaterialiseFlow,
    MaterialiseReq (..),
    MaterialiseResp (..),
    DayResult (..),
    MaterialiseRunLog (..),
    materialiseRuns,
    PlannedStop (..),
    PlannedTrip (..),
    PlannedRunsReq (..),
    PlannedRunsRes (..),
    materialisePlannedRuns,
    DropRunsReq (..),
    DropRunsRes (..),
    dropPlannedRuns,
    recordMaterialiseRun,
    readMaterialiseRunLog,
    runTransactionId,
    sharedRunBapId,
  )
where

import qualified Data.ByteString as BS
import Data.List (nub, sortOn)
import qualified Data.List.NonEmpty as NE
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (Day, UTCTime (..), addDays)
import qualified Data.UUID as UUID
import qualified Data.UUID.V5 as UUIDV5
import qualified Domain.Action.Beckn.Init as DInit
import qualified Domain.Types as DTrip
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.Exophone as DExophone
import qualified Domain.Types.FarePolicy as DFP
import qualified Domain.Types.FareProduct as DFareProduct
import qualified Domain.Types.FleetDriverAssociation as DFDA
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Location as DLoc
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Quote as DQuote
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RiderPreferredOption as DRPO
import qualified Domain.Types.SearchRequest as DSR
import qualified Domain.Types.SearchTry as DST
import Domain.Types.SharedRoute (ScheduleMode (..), SharedSupplyKnobs (..))
import qualified Domain.Types.TransporterConfig as DTC
import qualified Domain.Types.VehicleServiceTier as Fields
import Kernel.External.Encryption (getDbHash)
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.GtfsDataServer.Types (GtfsTimetableRoute (..), GtfsTimetableStop (..), GtfsTimetableStopTime (..), GtfsTimetableTrip (..), gtfsLocalId)
import qualified Lib.Types.SpecialLocation as SL
import SharedLogic.Allocator.Jobs.SendSearchRequestToDrivers (SendSearchRequestJobFlow)
import qualified SharedLogic.Booking as SBooking
import qualified SharedLogic.FareCalculator as FC
import qualified SharedLogic.FarePolicy as SFP
import qualified SharedLogic.Ride as SRide
import qualified SharedLogic.SharedRun.Assign as SharedRunAssign
import qualified SharedLogic.SharedRun.Corporate as CorporateRun
import qualified SharedLogic.SharedRun.Knobs as Knobs
import qualified SharedLogic.SharedRun.Search as Search
import qualified SharedLogic.Type as SLT
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.FareProduct as QFareProduct
import qualified Storage.Queries.FleetDriverAssociationExtra as QFDA
import qualified Storage.Queries.IntegratedBPPConfig as QIBC
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Quote as QQuote
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.SearchRequest as QSR
import qualified Storage.Queries.SearchTry as QST
import Tools.Error (DriverError (DriverNotFound))

-- | What the materialiser asks of its environment: what queueing a driver search asks. The allocator has it.
type MaterialiseFlow m r c = SendSearchRequestJobFlow m r c

data MaterialiseReq = MaterialiseReq
  { merchantId :: Id DM.Merchant,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    -- | one service day; Nothing: today and the next 'lookaheadDays' days (local to the city)
    serviceDate :: Maybe Day,
    lookaheadDays :: Maybe Int
  }
  deriving (Generic, Show)

newtype MaterialiseResp = MaterialiseResp {days :: [DayResult]}
  deriving (Generic, Show)

data DayResult = DayResult
  { serviceDate :: Day,
    feeds :: Int,
    trips :: Int,
    created :: Int,
    existing :: Int,
    -- | new runs whose driver search was queued
    searching :: Int,
    -- | existing NEW runs with no live search, queued again
    redispatched :: Int,
    -- | one line per feed or trip that could not be materialised; the others went through
    failures :: [Text]
  }
  deriving (Generic, Show, ToJSON, FromJSON)

-- | One pass of a city's MaterialiseSharedRuns job, kept in Redis (newest first, the last 'runLogSize') for the
-- control centre's jobs view.
data MaterialiseRunLog = MaterialiseRunLog
  { ranAt :: UTCTime,
    nextRunAt :: UTCTime,
    -- | the pass failed as a whole (the city's config, say); the days' own failures are in 'days'
    passError :: Maybe Text,
    days :: [DayResult]
  }
  deriving (Generic, Show, ToJSON, FromJSON)

runLogSize :: Integer
runLogSize = 30

runLogKey :: Id DMOC.MerchantOperatingCity -> Text
runLogKey cityId = "sharedRun:materialiseLog:" <> cityId.getId

recordMaterialiseRun :: (Redis.HedisFlow m r, MonadFlow m) => Id DMOC.MerchantOperatingCity -> MaterialiseRunLog -> m ()
recordMaterialiseRun cityId entry = do
  Redis.lPush (runLogKey cityId) (entry NE.:| [])
  Redis.lTrim (runLogKey cityId) 0 (runLogSize - 1)
  Redis.expire (runLogKey cityId) (60 * 86400)

readMaterialiseRunLog :: (Redis.HedisFlow m r, MonadFlow m) => Id DMOC.MerchantOperatingCity -> m [MaterialiseRunLog]
readMaterialiseRunLog cityId = Redis.lRange (runLogKey cityId) 0 (runLogSize - 1)

-- | The run's own "BAP": there is none, so the id says so wherever a booking's BAP is read.
sharedRunBapId :: Text
sharedRunBapId = CorporateRun.corporateRunBapId

-- | The idempotency key of one run: the feed's config, the GTFS trip and the service day.
-- Hashed into a name-based UUID (v5): the same three always give the same id, and it fits the 36-character
-- transaction_id of booking (character(36)) and search_request (character varying(36)). The readable key
-- "sharedRun:<config>:<trip>:<day>" is 58+ characters and Postgres rejects it (SQLSTATE 22001). Nothing parses
-- the id: callers rebuild it from the same inputs to look a run up, and the trip, route and start time are
-- stored in their own booking columns.
runTransactionId :: Id DIBC.IntegratedBPPConfig -> Text -> Day -> Text
runTransactionId integratedBppConfigId tripId day =
  UUID.toText . UUIDV5.generateNamed UUID.nil . BS.unpack . TE.encodeUtf8 $
    "sharedRun:" <> integratedBppConfigId.getId <> ":" <> tripId <> ":" <> show day

materialiseRuns :: MaterialiseFlow m r c => DM.Merchant -> MaterialiseReq -> m MaterialiseResp
materialiseRuns merchant req = do
  moc <- CQMOC.findById req.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound req.merchantOperatingCityId.getId)
  unless (moc.merchantId == merchant.id) $ throwError (InvalidRequest "the city does not belong to the merchant")
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = moc.id.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound moc.id.getId)
  knobs <- Knobs.requireSupplyKnobs transporterConfig
  when (knobs.schedule /= TIMETABLED) $ Knobs.notImplemented ("materialising " <> show knobs.schedule <> " runs: only TIMETABLED feeds are read (module R)")
  localNow <- getLocalCurrentTime transporterConfig.timeDiffFromUtc
  let today = utctDay localNow
      days = case req.serviceDate of
        Just day -> [day]
        Nothing -> [addDays (toInteger d) today | d <- [0 .. max 0 (fromMaybe 1 req.lookaheadDays)]]
  MaterialiseResp <$> forM days (materialiseDay merchant moc transporterConfig knobs)

-- | The city's run fare product: the one enabled SharedRoute row, which names the service tier of a run and the fare
-- policy whose commission config PER_TICKET applies at run end.
runFareProduct :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> m DFareProduct.FareProduct
runFareProduct cityId = do
  products <- QFareProduct.findAllFareProductByMerchantOpCityId cityId True
  find (DTrip.isSharedRouteTrip . (.tripCategory)) products
    & fromMaybeM (InvalidRequest $ "No enabled SharedRoute fare_product in city " <> cityId.getId <> "; it names the service tier and fare policy of a run")

-- | One stop of a confirmed trip, in the trip's order: a rider's stop, or the office. @time@ is the local HH:MM the shuttle
-- is there (shuttle_trip's stop_time or office_time).
data PlannedStop = PlannedStop
  { code :: Text,
    name :: Maybe Text,
    lat :: Double,
    lon :: Double,
    time :: Text
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

-- | One confirmed trip of a session: its plan's trip id (e.g. CORP-NY-1-0830-D20261204-DR), the base route code whose
-- vehicle drives it, the riders' office slot, and its stops in order.
data PlannedTrip = PlannedTrip
  { tripId :: Text,
    routeCode :: Text,
    session :: Text,
    timeSlot :: Maybe Text,
    stops :: [PlannedStop],
    -- | the seats the run needs (its confirmed riders): only a vehicle with as many seats gets it. Kept on the run's
    -- search request and booking as numberOfPassengers, which the driver pool's seat check reads
    seats :: Maybe Int,
    -- | manual mode (control centre): the driver ops chose for the run, by mobile number. The run is handed to them
    -- (as an NYOwned run is) and never searched for
    driverMobileNumber :: Maybe Text,
    driverMobileCountryCode :: Maybe Text
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data PlannedRunsReq = PlannedRunsReq
  { serviceDate :: Day,
    trips :: [PlannedTrip]
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data PlannedRunsRes = PlannedRunsRes
  { created :: Int,
    existing :: Int,
    failures :: [Text]
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

-- | A confirmed session's trips become runs. Idempotent (a run is keyed by its trip and day): sending a session again
-- creates only what is missing and looks after the rest as the daily pass does.
materialisePlannedRuns :: (MaterialiseFlow m r c, SRide.InitializeRideFlow m r c) => DM.Merchant -> DMOC.MerchantOperatingCity -> PlannedRunsReq -> m PlannedRunsRes
materialisePlannedRuns merchant moc req = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = moc.id.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound moc.id.getId)
  knobs <- Knobs.requireSupplyKnobs transporterConfig
  fareProduct <- runFareProduct moc.id
  -- the run names the city's corporate feed (its base is in GIMS); its trip id is the plan's
  feedKey <- listToMaybe knobs.feeds & fromMaybeM (InvalidRequest $ "sharedRunConfig.feeds is empty in city " <> moc.id.getId)
  integratedBppConfig <- QIBC.findAllByFeedKeyAndCity feedKey moc.id >>= fromMaybeM (InvalidRequest $ "feed " <> feedKey <> " has no integrated bpp config in city " <> moc.id.getId) . listToMaybe
  outcomes <- forM req.trips $ \planned -> do
    res <- withTryCatch "sharedRun:plannedTrip" $ do
      clocks <- forM planned.stops $ \st -> clockSeconds st.time & fromMaybeM (InvalidRequest $ "stop " <> st.code <> " of trip " <> planned.tripId <> ": time " <> st.time <> " is not HH:MM")
      -- the stops come in the order the shuttle reaches them, on HH:MM clocks: one earlier than the stop before is
      -- after midnight, so on the next day (GTFS-style seconds past 86400 from the service day's midnight)
      let onDay = drop 1 $ scanl (\prev c -> until (>= prev) (+ 86400) c) 0 clocks
      stoptimes <- forM (zip3 [0 ..] planned.stops onDay) $ \(position, st, secs) -> do
        pure
          GtfsTimetableStopTime
            { scheduledArrival = secs,
              scheduledDeparture = secs,
              stopPosition = position,
              stop = GtfsTimetableStop {gtfsId = st.code, code = Just st.code, name = st.name, lat = st.lat, lon = st.lon}
            }
      let route = GtfsTimetableRoute {gtfsId = planned.routeCode, shortName = Just planned.routeCode, longName = Nothing, patterns = []}
          trip = GtfsTimetableTrip {gtfsId = planned.tripId, tripHeadsign = planned.timeSlot, stoptimes}
      mbDriver <- forM planned.driverMobileNumber $ manualDriver merchant (fromMaybe "+91" planned.driverMobileCountryCode)
      materialiseTrip merchant moc transporterConfig fareProduct integratedBppConfig req.serviceDate route trip planned.seats mbDriver
    pure $ either (\err -> Left ("trip " <> planned.tripId <> ": " <> show err)) Right res
  let result =
        PlannedRunsRes
          { created = length [() | Right (Created _) <- outcomes],
            existing = length [() | Right (Existing _) <- outcomes],
            failures = [msg | Left msg <- outcomes] <> [why | Right (Created (Just why)) <- outcomes]
          }
  logInfo $ "corporate runs for " <> show req.serviceDate <> " in city " <> moc.id.getId <> ": " <> show (length req.trips) <> " confirmed trips, " <> show result
  pure result
  where
    clockSeconds t = case T.splitOn ":" t of
      [h, m] -> do
        hours <- readMaybe (T.unpack h)
        minutes <- readMaybe (T.unpack m)
        guard (hours >= 0 && minutes >= 0 && minutes < 60)
        pure (hours * 3600 + minutes * 60)
      _ -> Nothing

data DropRunsReq = DropRunsReq
  { serviceDate :: Day,
    tripIds :: [Text]
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

data DropRunsRes = DropRunsRes
  { dropped :: Int,
    failures :: [Text]
  }
  deriving (Generic, Show, FromJSON, ToJSON, ToSchema)

-- | A session reset (control centre, test mode): the day's runs of these trips go. Each is cancelled first (its
-- search stops, a driver on it is freed), then its booking and search request are removed, so the plan sent next for
-- the day makes its runs afresh (a run is keyed by trip and day, so a kept one would read as already there).
dropPlannedRuns :: MaterialiseFlow m r c => DM.Merchant -> DMOC.MerchantOperatingCity -> DropRunsReq -> m DropRunsRes
dropPlannedRuns merchant moc req = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = moc.id.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound moc.id.getId)
  knobs <- Knobs.requireSupplyKnobs transporterConfig
  feedKey <- listToMaybe knobs.feeds & fromMaybeM (InvalidRequest $ "sharedRunConfig.feeds is empty in city " <> moc.id.getId)
  integratedBppConfig <- QIBC.findAllByFeedKeyAndCity feedKey moc.id >>= fromMaybeM (InvalidRequest $ "feed " <> feedKey <> " has no integrated bpp config in city " <> moc.id.getId) . listToMaybe
  outcomes <- forM (nub req.tripIds) $ \tripId -> do
    res <-
      withTryCatch "sharedRun:dropTrip" $
        QRB.findByTransactionId (runTransactionId integratedBppConfig.id tripId req.serviceDate) >>= \case
          Nothing -> pure False
          Just booking -> True <$ removeRun merchant booking
    pure $ either (\err -> Left ("trip " <> tripId <> ": " <> show err)) Right res
  let result = DropRunsRes {dropped = length [() | Right True <- outcomes], failures = [msg | Left msg <- outcomes]}
  logInfo $ "corporate runs dropped for " <> show req.serviceDate <> " in city " <> moc.id.getId <> ": " <> show (length req.tripIds) <> " trips asked, " <> show result
  pure result

-- | A run gone from the driver platform: its search stopped, the booking cancelled (its driver released) and deleted with
-- its search request, so its trip can be made a run again.
removeRun :: MaterialiseFlow m r c => DM.Merchant -> DRB.Booking -> m ()
removeRun merchant booking = do
  mbQuote <- QQuote.findById (Id booking.quoteId)
  whenJust mbQuote $ \quote -> do
    mbLastTry <- QST.findLastByRequestId quote.searchRequestId
    whenJust (mfilter ((== DST.ACTIVE) . (.status)) mbLastTry) $ \lastTry -> QST.updateStatus DST.CANCELLED lastTry.id
  when (booking.status `notElem` [DRB.CANCELLED, DRB.COMPLETED]) $ do
    -- an assigned run has a ride: the cancel needs its driver, else it throws PersonNotFound after cancelling and the
    -- booking below is never deleted (the trip then reads as already there and is never made a run again)
    mbDriver <- QRide.findActiveByRBId booking.id >>= maybe (pure Nothing) (QPerson.findById . (.driverId))
    SBooking.cancelBooking booking mbDriver merchant
  whenJust mbQuote $ \quote -> QSR.deleteSharedRunSearchRequest quote.searchRequestId
  QRB.deleteSharedRunBooking booking.id

-- | A run of the day: already there (and whether its search was queued again), or created (and whether its search
-- was queued, or why not).
data Outcome = Existing Bool | Created (Maybe Text)

materialiseDay :: MaterialiseFlow m r c => DM.Merchant -> DMOC.MerchantOperatingCity -> DTC.TransporterConfig -> SharedSupplyKnobs -> Day -> m DayResult
materialiseDay merchant moc transporterConfig knobs day = do
  -- runs are created from confirmed trips (materialisePlannedRuns); the day's pass keeps each one's search alive and
  -- cancels the ones still unassigned at their departure
  let dayStart = addUTCTime (negate (secondsToNominalDiffTime transporterConfig.timeDiffFromUtc)) (UTCTime day 0)
  runs <- QRB.findAllByBapIdAndStartTimeWindow moc.id sharedRunBapId dayStart (addUTCTime 86399 dayStart)
  outcomes <- forM runs $ \booking -> do
    res <- withTryCatch "sharedRun:lookAfterRun" $ redispatchIfSearchLost merchant booking
    pure $ either (\err -> Left ("run " <> booking.id.getId <> " (trip " <> fromMaybe "-" booking.tripId <> "): " <> show err)) Right res
  let result =
        DayResult
          { serviceDate = day,
            feeds = length knobs.feeds,
            trips = length outcomes,
            created = 0,
            existing = length [() | Right _ <- outcomes],
            searching = 0,
            redispatched = length [() | Right True <- outcomes],
            failures = [msg | Left msg <- outcomes]
          }
  logInfo $ "shared runs for " <> show day <> " in city " <> moc.id.getId <> ": " <> show result
  pure result

materialiseTrip :: (MaterialiseFlow m r c, SRide.InitializeRideFlow m r c) => DM.Merchant -> DMOC.MerchantOperatingCity -> DTC.TransporterConfig -> DFareProduct.FareProduct -> DIBC.IntegratedBPPConfig -> Day -> GtfsTimetableRoute -> GtfsTimetableTrip -> Maybe Int -> Maybe DP.Person -> m Outcome
materialiseTrip merchant moc transporterConfig fareProduct integratedBppConfig day route trip seats mbDriver = do
  let tripId = gtfsLocalId trip.gtfsId
      routeCode = gtfsLocalId route.gtfsId
      transactionId = runTransactionId integratedBppConfig.id tripId day
  stopTimes <- NE.nonEmpty (sortOn (.stopPosition) trip.stoptimes) & fromMaybeM (InternalError $ "trip " <> tripId <> " has no stop times")
  now <- getCurrentTime
  QRB.findByTransactionId transactionId >>= \case
    Just booking | booking.status /= DRB.CANCELLED || booking.startTime <= now -> do
      updateSeats booking
      case mbDriver of
        Nothing -> Existing <$> redispatchIfSearchLost merchant booking
        Just driver -> Existing False <$ assignManualDriver merchant transporterConfig booking driver
    mbCancelled -> do
      -- a run cancelled before its start (unassigned in Driver Assignment, or its search ran out) is made again when
      -- its trip is sent again (manual send, or the session's runs sent again)
      whenJust mbCancelled (removeRun merchant)
      -- GTFS times count from the service day's local midnight
      let dayStart = addUTCTime (negate (secondsToNominalDiffTime transporterConfig.timeDiffFromUtc)) (UTCTime day 0)
          firstStop = NE.head stopTimes
          lastStop = NE.last stopTimes
          startTime = addUTCTime (fromIntegral firstStop.scheduledDeparture) dayStart
          endTime = addUTCTime (fromIntegral lastStop.scheduledArrival) dayStart
          duration = Seconds (max 60 (lastStop.scheduledArrival - firstStop.scheduledDeparture))
          tripCategory = fareProduct.tripCategory
      locations <- forM stopTimes (stopLocation merchant moc now)
      when (length locations < 2) $ throwError (InternalError $ "trip " <> tripId <> " has fewer than two stops")
      let fromLocation = NE.head locations
          toLocation = NE.last locations
          between = drop 1 (NE.init locations)
      let distance = Meters . roundToIntegral . sum $ zipWith (\a b -> distanceBetweenInMeters (LatLong a.lat a.lon) (LatLong b.lat b.lon)) (NE.toList locations) (NE.tail locations)
          fromPoint = LatLong fromLocation.lat fromLocation.lon
          toPoint = LatLong toLocation.lat toLocation.lon
      -- priced like a static-offer quote off the run fare product; the fare at run end is the sum of the tickets
      fullFarePolicy <- SFP.getFarePolicy Nothing (Just fromPoint) (Just toPoint) Nothing Nothing (Just distance) (Just duration) moc.id False tripCategory fareProduct.vehicleServiceTier Nothing (Just startTime) Nothing Nothing [] Nothing
      fareParams <- SFP.calculateFareParametersForFarePolicy fullFarePolicy (Just distance) (Just duration) moc.id
      let estimatedFare = FC.fareSum fareParams Nothing
      mbTier <- CQVST.findByServiceTierTypeAndCityId fareProduct.vehicleServiceTier moc.id Nothing
      let tierName = maybe (show fareProduct.vehicleServiceTier) (.name) mbTier
      searchRequestId <- generateGUID
      quoteId <- generateGUID
      bookingId <- generateGUID
      nwAddress <- asks (.nwAddress)
      let searchRequest =
            DSR.SearchRequest
              { id = searchRequestId,
                transactionId,
                messageId = Nothing,
                providerId = merchant.id,
                merchantOperatingCityId = moc.id,
                bapId = sharedRunBapId,
                bapUri = nwAddress,
                bapCity = Just moc.city,
                bapCountry = Just moc.country,
                area = Just SL.Default,
                pickupArea = Nothing,
                dropArea = Nothing,
                autoAssignEnabled = Nothing,
                fromLocation,
                toLocation = Just toLocation,
                stops = between,
                hasStops = Just (not (null between)),
                fromLocGeohash = Nothing,
                toLocGeohash = Nothing,
                estimatedDistance = Just distance,
                estimatedDuration = Just duration,
                estimatedStaticDuration = Just duration,
                startTime,
                validTill = endTime,
                returnTime = Nothing,
                roundTrip = Nothing,
                isScheduled = True,
                isAdvanceBookingEnabled = False,
                isReallocationEnabled = Just False,
                isSilentReallocationEnabled = Nothing,
                silentReallocationWindowSeconds = Nothing,
                isReserveRide = Nothing,
                isDashboardRequest = False,
                isPetRide = False,
                preferSafetyPlus = False,
                isBlockedRoute = Nothing,
                isCustomerPrefferedSearchRoute = Nothing,
                riderId = Nothing,
                riderName = Nothing,
                riderPreferredOption = DRPO.OneWay,
                tripCategory = Just tripCategory,
                customerLanguage = Nothing,
                customerNammaTags = Nothing,
                customerCancellationDues = Nothing,
                customerCancellationDuesTaxBreakup = Nothing,
                customerCancellationDuesCommission = Nothing,
                customerCancellationDuesCommissionTaxBreakup = Nothing,
                device = Nothing,
                cloudType = Nothing,
                disabilityTag = Nothing,
                driverDefaultExtraFee = Nothing,
                driverIdForSearch = Nothing,
                rescheduledFromBookingId = Nothing,
                dynamicPricingLogicVersion = Nothing,
                poolingLogicVersion = Nothing,
                poolingConfigVersion = Nothing,
                configInExperimentVersions = [],
                searchTags = Nothing,
                specialLocationName = Nothing,
                specialLocationTag = Nothing,
                pickupGateId = Nothing,
                pickupZoneGateId = Nothing,
                tollCharges = Nothing,
                tollIds = Nothing,
                tollNames = Nothing,
                parcelType = Nothing,
                parcelQuantity = Nothing,
                paymentMode = Nothing,
                numberOfLuggages = Nothing,
                numberOfCheckInBags = Nothing,
                numberOfCabinBags = Nothing,
                numberOfPassengers = seats,
                userBackendAppVersion = Nothing,
                userBundleVersion = Nothing,
                userClientDevice = Nothing,
                userSdkVersion = Nothing,
                currency = moc.currency,
                distanceUnit = moc.distanceUnit,
                createdAt = now
              }
      exophone <- DInit.findRandomExophone moc.id searchRequest DExophone.CALL_RIDE
      let quote =
            DQuote.Quote
              { id = quoteId,
                searchRequestId,
                providerId = merchant.id,
                vehicleServiceTier = fareProduct.vehicleServiceTier,
                vehicleServiceTierName = Just tierName,
                estimatedFinishTime = Just endTime,
                tripCategory,
                validTill = endTime,
                estimatedFare,
                currency = moc.currency,
                distance = Just distance,
                distanceUnit = moc.distanceUnit,
                specialLocationTag = Nothing,
                fareParams,
                farePolicy = Just (DFP.fullFarePolicyToFarePolicy fullFarePolicy),
                isScheduled = True,
                isCustomerPrefferedSearchRoute = Nothing,
                isBlockedRoute = Nothing,
                tollNames = Nothing,
                area = Nothing,
                navigationInstruction = Nothing,
                createdAt = now,
                updatedAt = now,
                merchantOperatingCityId = Just moc.id,
                addOnData = [],
                isDerived = False
              }
          booking =
            DRB.Booking
              { id = bookingId,
                transactionId,
                quoteId = quoteId.getId,
                status = DRB.NEW,
                tripCategory,
                tripId = Just tripId,
                routeCode = Just routeCode,
                integratedBppConfigId = Just integratedBppConfig.id.getId,
                providerId = merchant.id,
                merchantOperatingCityId = moc.id,
                primaryExophone = exophone.primaryPhone,
                bapId = sharedRunBapId,
                bapUri = showBaseUrl nwAddress,
                bapCity = Just moc.city,
                bapCountry = Just moc.country,
                billingCategory = SLT.PERSONAL,
                startTime,
                returnTime = Nothing,
                roundTrip = Nothing,
                isScheduled = True,
                fromLocation,
                toLocation = Just toLocation,
                stops = between,
                hasStops = Just (not (null between)),
                stopLocationId = Just toLocation.id,
                fromLocGeohash = Nothing,
                toLocGeohash = Nothing,
                vehicleServiceTier = fareProduct.vehicleServiceTier,
                vehicleServiceTierName = tierName,
                vehicleServiceTierSeatingCapacity = mbTier >>= (.seatingCapacity),
                vehicleServiceTierAirConditioned = mbTier >>= (.airConditionedThreshold),
                isAirConditioned = mbTier >>= (.isAirConditioned),
                estimatedDistance = Just distance,
                maxEstimatedDistance = Nothing,
                estimatedDuration = Just duration,
                estimatedStaticDuration = Just duration,
                estimatedFare,
                estimatedCongestionCharge = Nothing,
                fareParams,
                currency = moc.currency,
                distanceUnit = moc.distanceUnit,
                area = Just SL.Default,
                riderId = Nothing,
                riderName = Nothing,
                riderCallIdentity = Nothing,
                numberShareConsent = Nothing,
                customerLanguage = Nothing,
                disabilityTag = Nothing,
                specialLocationTag = Nothing,
                specialLocationName = Nothing,
                specialZoneOtpCode = Nothing,
                pickupGateId = Nothing,
                fareSettlementType = Nothing,
                bookingDeposit = Nothing,
                dynamicPricingLogicVersion = Nothing,
                configInExperimentVersions = [],
                isDashboardRequest = False,
                isPetRide = False,
                isInsured = False,
                insuredAmount = Nothing,
                isSafetyPlus = False,
                isReferredRide = Nothing,
                isSpotRide = Nothing,
                isAutoAccepted = Nothing,
                isPickupOrDestinationEdited = Just False,
                preferenceMatchScore = Nothing,
                coinsRewardedOnGoldTierRide = Nothing,
                commission = Nothing,
                cancellationDuesCommission = Nothing,
                cancellationDuesCommissionTaxBreakup = Nothing,
                discountAmount = Nothing,
                fixedPriceIncludedCharges = Nothing,
                fixedPriceRedemptionMethod = Nothing,
                taxRates = Nothing,
                paymentMethodId = Nothing,
                paymentInstrument = Nothing,
                paymentMode = Nothing,
                paymentUrl = Nothing,
                paymentId = Nothing,
                paymentCharge = Nothing,
                paymentStatus = Nothing,
                paymentChargeBearer = Nothing,
                paymentChargeDetails = Nothing,
                tollCharges = Nothing,
                tollNames = Nothing,
                tollIds = Nothing,
                estimateId = Nothing,
                searchTryId = Nothing,
                distanceToPickup = Nothing,
                dqDurationToPickup = Nothing,
                displayBookingId = Nothing,
                emailDomain = Nothing,
                businessEmailDomain = Nothing,
                initiatedAs = Nothing,
                senderDetails = Nothing,
                receiverDetails = Nothing,
                parcelType = Nothing,
                parcelQuantity = Nothing,
                numberOfLuggages = Nothing,
                numberOfCheckInBags = Nothing,
                numberOfCabinBags = Nothing,
                numberOfPassengers = seats,
                addOnData = [],
                exotelDeclinedCallStatusReceivingTime = Nothing,
                reconciliationStatus = Nothing,
                ledgerWriteMode = Nothing,
                financeInvoiceId = Nothing,
                createdAt = now,
                updatedAt = now
              }
      QSR.createDSReq searchRequest
      QQuote.create quote
      -- the accept path and run end read the policy (commission config) by quote id, as for any scheduled ride
      SFP.cacheFarePolicyByScheduledEstOrQuoteId quoteId.getId startTime Nothing fullFarePolicy
      QRB.createBooking booking
      SBooking.addScheduledBookingInRedis booking
      logInfo $ "shared run created: booking " <> bookingId.getId <> " for trip " <> tripId <> " of " <> routeCode <> " at " <> show startTime
      case mbDriver of
        Nothing -> do
          searchRes <- withTryCatch "sharedRun:startRunSearch" $ Search.startRunSearch merchant searchRequest quote booking False
          pure . Created $ either (\err -> Just ("search not queued: run " <> bookingId.getId <> ": " <> show err)) (const Nothing) searchRes
        Just driver -> do
          assignRes <- withTryCatch "sharedRun:manualAssign" $ assignManualDriver merchant transporterConfig booking driver
          pure . Created $ either (\err -> Just ("driver not assigned: run " <> bookingId.getId <> ": " <> show err)) (const Nothing) assignRes
  where
    -- the rider app sent the trip again with a different rider count: the run's search request and booking get it
    updateSeats booking = whenJust seats $ \n -> when (booking.numberOfPassengers /= Just n) $ do
      quote <- QQuote.findById (Id booking.quoteId) >>= fromMaybeM (QuoteNotFound booking.quoteId)
      QSR.updatePassengerLuggage quote.searchRequestId True (Just n) Nothing Nothing
      QRB.updateNumberOfPassengers booking.id (Just n)
      logInfo $ "shared run " <> booking.id.getId <> ": seats " <> show booking.numberOfPassengers <> " -> " <> show n

-- | Manual mode: the driver ops typed in, by mobile number.
manualDriver :: (EncFlow m r, EsqDBFlow m r, CacheFlow m r) => DM.Merchant -> Text -> Text -> m DP.Person
manualDriver merchant countryCode mobileNumber = do
  numberHash <- getDbHash mobileNumber
  QPerson.findByMobileNumberAndMerchantAndRole countryCode numberHash merchant.id DP.DRIVER >>= fromMaybeM (DriverNotFound mobileNumber)

-- | Manual mode: the run is handed to ops' driver, as an NYOwned run is (SharedRun.Assign.assignRun); a live search of
-- it is closed by the hand-over. A run already with that driver is left as it is; one with another driver is not
-- taken from them (ops unassign it in Driver Assignment first).
assignManualDriver :: (MaterialiseFlow m r c, SRide.InitializeRideFlow m r c) => DM.Merchant -> DTC.TransporterConfig -> DRB.Booking -> DP.Person -> m ()
assignManualDriver merchant transporterConfig booking driver
  | booking.status == DRB.NEW = do
    quote <- QQuote.findById (Id booking.quoteId) >>= fromMaybeM (QuoteNotFound booking.quoteId)
    mbLiveTry <- mfilter ((== DST.ACTIVE) . (.status)) <$> QST.findLastByRequestId quote.searchRequestId
    mbFleetOwnerId <- fmap (Id . (.fleetOwnerId)) <$> QFDA.findByDriverId driver.id True
    void $ SharedRunAssign.assignRun merchant transporterConfig booking driver mbFleetOwnerId mbLiveTry DRide.AssignedByOps
    logInfo $ "shared run " <> booking.id.getId <> " handed to ops' driver " <> driver.id.getId
  | otherwise = do
    mbRide <- QRide.findActiveByRBId booking.id
    unless (((.driverId) <$> mbRide) == Just driver.id) $
      throwError (InvalidRequest $ "run " <> booking.id.getId <> " is " <> show booking.status <> maybe "" (\r -> " with driver " <> r.driverId.getId) mbRide <> "; unassign it in Driver Assignment first")

-- | The safety net: a future run still NEW whose last search try is not ACTIVE (or that has none) has no search
-- that could assign it, so its search is queued again. A run whose search ran out of try times is CANCELLED, not NEW.
-- A run still NEW after its departure is cancelled here, so one whose search was lost never stays NEW.
redispatchIfSearchLost :: MaterialiseFlow m r c => DM.Merchant -> DRB.Booking -> m Bool
redispatchIfSearchLost merchant booking = do
  now <- getCurrentTime
  if booking.status /= DRB.NEW
    then pure False
    else do
      quote <- QQuote.findById (Id booking.quoteId) >>= fromMaybeM (QuoteNotFound booking.quoteId)
      mbLastTry <- QST.findLastByRequestId quote.searchRequestId
      if booking.startTime <= now
        then do
          logError $ "UNASSIGNED_SHUTTLE_RUN: shared run " <> booking.id.getId <> " (route " <> fromMaybe "-" booking.routeCode <> ", starts " <> show booking.startTime <> ") is still NEW after its departure; cancelling"
          whenJust (mfilter ((== DST.ACTIVE) . (.status)) mbLastTry) $ \lastTry -> QST.updateStatus DST.CANCELLED lastTry.id
          SBooking.cancelBooking booking Nothing merchant
          pure False
        else -- a manual run (control centre: trip MANUAL-...) waits for the driver ops name, it is never searched for

          if maybe False ((== DST.ACTIVE) . (.status)) mbLastTry || maybe False ("MANUAL-" `T.isPrefixOf`) booking.tripId
            then pure False
            else do
              searchReq <- QSR.findById quote.searchRequestId >>= fromMaybeM (SearchRequestNotFound quote.searchRequestId.getId)
              logError $ "shared run " <> booking.id.getId <> " is NEW with no live search (last try: " <> show ((.status) <$> mbLastTry) <> "); queueing it again"
              void $ Search.startRunSearch merchant searchReq quote booking False
              pure True

-- | A GTFS stop as a Location row of the run. The address carries the stop's name and, in @extras@, its code.
stopLocation :: MonadFlow m => DM.Merchant -> DMOC.MerchantOperatingCity -> UTCTime -> GtfsTimetableStopTime -> m DLoc.Location
stopLocation merchant moc now stopTime = do
  locationId <- generateGUID
  let stop = stopTime.stop
      stopCode = fromMaybe (gtfsLocalId stop.gtfsId) stop.code
  pure
    DLoc.Location
      { id = locationId,
        lat = stop.lat,
        lon = stop.lon,
        address =
          DLoc.LocationAddress
            { street = Nothing,
              door = Nothing,
              city = Just (show moc.city),
              state = Nothing,
              country = Just (show moc.country),
              building = Nothing,
              areaCode = Nothing,
              area = stop.name,
              fullAddress = stop.name,
              instructions = Nothing,
              extras = Just stopCode
            },
        merchantId = Just merchant.id,
        merchantOperatingCityId = Just moc.id,
        createdAt = now,
        updatedAt = now
      }
