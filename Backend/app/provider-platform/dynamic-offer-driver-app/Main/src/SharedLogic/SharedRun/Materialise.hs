{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The shared-run materialiser: the one place a run's rows are made.
--
-- A run is a Booking with trip category SharedRoute, built the way a Beckn init would build one but from a trip: the
-- trip's stops are its pickup, stops and drop, its first departure is the start time, the city's SharedRoute
-- fare_product prices it (the run's real fare is the sum of its seats' fares at run end). One SearchRequest and one
-- Quote stand behind it, because the scheduled-ride accept path reads the quote. The quote, the booking and the
-- transaction all carry the run's key ('sharedRunKey': route, trip, service day), which the rider platform computes too:
-- every seat it books on the run names that key as its item, so the run is made once, by the first seat's init
-- ('ensureRunFromInit'), and every later seat binds to it.
--
-- Two makers share 'ensureRun': the rider platform's init (corporate shuttle, the run then has a real BAP and every
-- Beckn callback reaches it) and the daily GIMS pass ('materialiseRuns', a timetabled feed with no rider-platform
-- bookings behind it, kept for the shared cab). Assignment is the scheduled accept's own steps
-- (SharedLogic.Ride.initializeRide): a vehicle bound to the route takes the run at once, else it waits on the
-- scheduled board for its search.
module SharedLogic.SharedRun.Materialise
  ( MaterialiseFlow,
    MaterialiseReq (..),
    MaterialiseResp (..),
    DayResult (..),
    RunOrigin (..),
    Assignment (..),
    materialiseRuns,
    ensureRunFromInit,
    runFareProduct,
    assignBoundVehicle,
    assignManualDriver,
    manualDriverOf,
    sharedRunBapId,
  )
where

import qualified Data.HashMap.Strict as HM
import Data.List (sortOn)
import qualified Data.List.NonEmpty as NE
import qualified Data.Text as T
import Data.Time (Day, UTCTime (..), addDays)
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
import Domain.Types.SharedRoute (ScheduleMode (..), SharedRunSpec (..), SharedRunStop (..), SharedSupplyKnobs (..), sharedRunKey)
import qualified Domain.Types.TransporterConfig as DTC
import qualified Domain.Types.Vehicle as Fields
import qualified Domain.Types.VehicleRouteMapping as Fields
import qualified Domain.Types.VehicleServiceTier as Fields
import Kernel.External.Encryption (decrypt, getDbHash)
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude
import qualified Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.GtfsDataServer.Flow as Gtfs
import Lib.GtfsDataServer.Types (GtfsTimetablePattern (..), GtfsTimetableRoute (..), GtfsTimetableStop (..), GtfsTimetableStopTime (..), GtfsTimetableTrip (..), gtfsLocalId)
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import qualified Lib.Types.SpecialLocation as SL
import SharedLogic.Allocator (AllocatorJobType (..), ScheduledRideAssignedOnUpdateJobData (..))
import qualified SharedLogic.Booking as SBooking
import qualified SharedLogic.FareCalculator as FC
import qualified SharedLogic.FarePolicy as SFP
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import qualified SharedLogic.Ride as SRide
import qualified SharedLogic.ScheduledBooking.OverlapCheck as SBOC
import qualified SharedLogic.SearchTryLocker as CS
import qualified SharedLogic.SharedRun.Knobs as Knobs
import qualified SharedLogic.Type as SLT
import Storage.Beam.SchedulerJob ()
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
import qualified Storage.Queries.SearchRequestForDriver as QSRD
import qualified Storage.Queries.SearchTry as QST
import qualified Storage.Queries.Transformers.Booking as TBooking
import qualified Storage.Queries.Vehicle as QVehicle
import qualified Storage.Queries.VehicleRouteMapping as QVRM
import Tools.Error

-- | What the materialiser asks of its environment: what creating a ride asks (the assignment), plus the fare policy's
-- ClickHouse read and the timetable's and own-address lookups. The driver app's Flow and the allocator's both have it.
type MaterialiseFlow m r c =
  ( HasField "enableAPILatencyLogging" r Bool,
    HasField "enableAPIPrometheusMetricLogging" r Bool,
    SRide.InitializeRideFlow m r c,
    CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["nwAddress" ::: BaseUrl]
  )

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
    assigned :: Int,
    unassigned :: Int,
    -- | one line per feed or trip that could not be materialised; the others went through
    failures :: [Text]
  }
  deriving (Generic, Show)

-- | Who the run answers to. A run made from a rider platform's init has that platform (its callbacks go there, as for
-- any booking); a run the daily GIMS pass makes has none, and its id says so wherever a booking's BAP is read.
data RunOrigin = RunOrigin
  { bapId :: Text,
    bapUri :: BaseUrl,
    -- | the feed the run belongs to, when it is one of a timetabled feed's
    integratedBppConfigId :: Maybe (Id DIBC.IntegratedBPPConfig)
  }

-- | The daily pass's "BAP": there is none.
sharedRunBapId :: Text
sharedRunBapId = "shared-run"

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
  fareProduct <- runFareProduct moc.id
  MaterialiseResp <$> forM days (materialiseDay merchant moc transporterConfig knobs fareProduct)

-- | The city's run fare product: the one enabled SharedRoute row, which names the service tier of a run and the fare
-- policy whose commission config PER_TICKET applies at run end.
runFareProduct :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> m DFareProduct.FareProduct
runFareProduct cityId = do
  products <- QFareProduct.findAllFareProductByMerchantOpCityId cityId True
  find (DTrip.isSharedRouteTrip . (.tripCategory)) products
    & fromMaybeM (InvalidRequest $ "No enabled SharedRoute fare_product in city " <> cityId.getId <> "; it names the service tier and fare policy of a run")

data Outcome = Existing | Created Assignment

data Assignment = Assigned Text | Unassigned Text

materialiseDay :: MaterialiseFlow m r c => DM.Merchant -> DMOC.MerchantOperatingCity -> DTC.TransporterConfig -> SharedSupplyKnobs -> DFareProduct.FareProduct -> Day -> m DayResult
materialiseDay merchant moc transporterConfig knobs fareProduct day = do
  perFeed <- forM knobs.feeds $ \feedKey -> do
    configs <- QIBC.findAllByFeedKeyAndCity feedKey moc.id
    case listToMaybe configs of
      Nothing -> pure (Left ("feed " <> feedKey <> " has no integrated bpp config in city " <> moc.id.getId), [])
      Just integratedBppConfig -> do
        timetable <- withTryCatch "sharedRun:timetable" $ do
          baseUrl <- SIBC.getGimsBaseUrl integratedBppConfig
          Gtfs.getFeedTimetableForDate baseUrl integratedBppConfig.feedKey day
        case timetable of
          Left err -> pure (Left ("feed " <> feedKey <> ": timetable for " <> show day <> " could not be read: " <> show err), [])
          Right routes -> do
            outcomes <- forM [(route, trip) | route <- routes, pat <- route.patterns, trip <- pat.tripsForDate] $ \(route, trip) -> do
              res <- withTryCatch "sharedRun:materialiseTrip" $ materialiseTrip merchant moc transporterConfig fareProduct integratedBppConfig day route trip
              pure $ either (\err -> Left ("trip " <> gtfsLocalId trip.gtfsId <> " of " <> gtfsLocalId route.gtfsId <> ": " <> show err)) Right res
            pure (Right (), outcomes)
  let feedFailures = [msg | (Left msg, _) <- perFeed]
      outcomes = concatMap snd perFeed
      result =
        DayResult
          { serviceDate = day,
            feeds = length knobs.feeds,
            trips = length outcomes,
            created = length [() | Right (Created _) <- outcomes],
            existing = length [() | Right Existing <- outcomes],
            assigned = length [() | Right (Created (Assigned _)) <- outcomes],
            unassigned = length [() | Right (Created (Unassigned _)) <- outcomes],
            failures = feedFailures <> [msg | Left msg <- outcomes] <> ["unassigned: " <> why | Right (Created (Unassigned why)) <- outcomes]
          }
  logInfo $ "shared runs for " <> show day <> " in city " <> moc.id.getId <> ": " <> show result
  pure result

-- | One GTFS trip of the day as a run: its stops and times become the run's spec, the feed's config its origin. A run
-- the day already has is left alone; a new one goes on the scheduled board and to the vehicle bound to its route.
materialiseTrip :: MaterialiseFlow m r c => DM.Merchant -> DMOC.MerchantOperatingCity -> DTC.TransporterConfig -> DFareProduct.FareProduct -> DIBC.IntegratedBPPConfig -> Day -> GtfsTimetableRoute -> GtfsTimetableTrip -> m Outcome
materialiseTrip merchant moc transporterConfig fareProduct integratedBppConfig day route trip = do
  let tripId = gtfsLocalId trip.gtfsId
      routeCode = gtfsLocalId route.gtfsId
      -- GTFS times count from the service day's local midnight
      dayStart = addUTCTime (negate (secondsToNominalDiffTime transporterConfig.timeDiffFromUtc)) (UTCTime day 0)
      stops =
        [ SharedRunStop {code = fromMaybe (gtfsLocalId st.stop.gtfsId) st.stop.code, name = st.stop.name, lat = st.stop.lat, lon = st.stop.lon, time = addUTCTime (fromIntegral st.scheduledDeparture) dayStart}
          | st <- sortOn (.stopPosition) trip.stoptimes
        ]
      spec = SharedRunSpec {routeCode, tripId, serviceDate = day, stops, driverMobileNumber = Nothing, driverMobileCountryCode = Nothing}
  nwAddress <- asks (.nwAddress)
  let origin = RunOrigin {bapId = sharedRunBapId, bapUri = nwAddress, integratedBppConfigId = Just integratedBppConfig.id}
  (booking, madeNow) <- ensureRun merchant moc transporterConfig fareProduct origin spec
  if not madeNow
    then pure Existing
    else do
      SBooking.addScheduledBookingInRedis booking
      Created <$> assignBoundVehicle merchant transporterConfig booking routeCode

-- | The run a seat's init names: made now from the init's spec when the city has none yet, else the one it has. The
-- rider platform's confirm of the seat puts it on the scheduled board (Domain.Action.Beckn.Confirm); an init alone
-- never does, as for any booking.
ensureRunFromInit :: MaterialiseFlow m r c => DM.Merchant -> DMOC.MerchantOperatingCity -> RunOrigin -> SharedRunSpec -> m DRB.Booking
ensureRunFromInit merchant moc origin spec = do
  transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = moc.id.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound moc.id.getId)
  fareProduct <- runFareProduct moc.id
  (booking, _) <- ensureRun merchant moc transporterConfig fareProduct origin spec
  -- manual mode: the driver ops chose is handed the run when its first seat confirms (Domain.Action.Beckn.Confirm)
  whenJust spec.driverMobileNumber $ \mobileNumber ->
    Redis.setExp (manualDriverKey booking.id) (fromMaybe "+91" spec.driverMobileCountryCode, mobileNumber) (3 * 86400)
  pure booking

-- | The driver ops named for the run in manual mode (country code, number), if any.
manualDriverOf :: (Redis.HedisFlow m r) => Id DRB.Booking -> m (Maybe (Text, Text))
manualDriverOf bookingId = Redis.safeGet (manualDriverKey bookingId)

manualDriverKey :: Id DRB.Booking -> Text
manualDriverKey bookingId = "sharedRun:manualDriver:" <> bookingId.getId

-- | The run's rows from its spec, unless the run exists (its key is its booking id): the booking, and whether it was
-- made by this call.
ensureRun :: MaterialiseFlow m r c => DM.Merchant -> DMOC.MerchantOperatingCity -> DTC.TransporterConfig -> DFareProduct.FareProduct -> RunOrigin -> SharedRunSpec -> m (DRB.Booking, Bool)
ensureRun merchant moc transporterConfig fareProduct origin spec = do
  let key = sharedRunKey spec.routeCode spec.tripId spec.serviceDate
  QRB.findById (Id key) >>= \case
    Just booking -> pure (booking, False)
    Nothing -> (,True) <$> createRun merchant moc transporterConfig fareProduct origin spec key

createRun :: MaterialiseFlow m r c => DM.Merchant -> DMOC.MerchantOperatingCity -> DTC.TransporterConfig -> DFareProduct.FareProduct -> RunOrigin -> SharedRunSpec -> Text -> m DRB.Booking
createRun merchant moc _transporterConfig fareProduct origin spec key = do
  stops <- NE.nonEmpty (sortOn (.time) spec.stops) & fromMaybeM (InvalidRequest $ "run " <> spec.tripId <> " of " <> spec.routeCode <> " has no stops")
  when (length stops < 2) $ throwError (InvalidRequest $ "run " <> spec.tripId <> " of " <> spec.routeCode <> " has fewer than two stops")
  now <- getCurrentTime
  let firstStop = NE.head stops
      lastStop = NE.last stops
      startTime = firstStop.time
      endTime = lastStop.time
      duration = Seconds (max 60 (roundToIntegral (diffUTCTime endTime startTime)))
      tripCategory = fareProduct.tripCategory
  locations <- forM stops (stopLocation merchant moc now)
  let fromLocation = NE.head locations
      toLocation = NE.last locations
      between = drop 1 (NE.init locations)
  let distance = Meters . roundToIntegral . sum $ zipWith (\a b -> distanceBetweenInMeters (LatLong a.lat a.lon) (LatLong b.lat b.lon)) (NE.toList locations) (NE.tail locations)
      fromPoint = LatLong fromLocation.lat fromLocation.lon
      toPoint = LatLong toLocation.lat toLocation.lon
  -- priced like a static-offer quote off the run fare product; the fare at run end is the sum of its seats
  fullFarePolicy <- SFP.getFarePolicy Nothing (Just fromPoint) (Just toPoint) Nothing Nothing (Just distance) (Just duration) moc.id False tripCategory fareProduct.vehicleServiceTier Nothing (Just startTime) Nothing Nothing [] Nothing
  fareParams <- SFP.calculateFareParametersForFarePolicy fullFarePolicy (Just distance) (Just duration) moc.id
  let estimatedFare = FC.fareSum fareParams Nothing
  mbTier <- CQVST.findByServiceTierTypeAndCityId fareProduct.vehicleServiceTier moc.id Nothing
  let tierName = maybe (show fareProduct.vehicleServiceTier) (.name) mbTier
  searchRequestId <- generateGUID
  -- the run's key is its quote, its booking and its transaction: the rider platform's seats name it as their item
  let quoteId = Id key
      bookingId = Id key
      transactionId = key
  let searchRequest =
        DSR.SearchRequest
          { id = searchRequestId,
            transactionId,
            messageId = Nothing,
            providerId = merchant.id,
            merchantOperatingCityId = moc.id,
            bapId = origin.bapId,
            bapUri = origin.bapUri,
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
            riderPreferredOption = DRPO.SharedRoute,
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
            numberOfPassengers = Nothing,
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
            bookingType = TBooking.getBookingTypeFromTripCategory tripCategory,
            tripCategory,
            tripId = Just spec.tripId,
            routeCode = Just spec.routeCode,
            integratedBppConfigId = (.getId) <$> origin.integratedBppConfigId,
            providerId = merchant.id,
            merchantOperatingCityId = moc.id,
            primaryExophone = exophone.primaryPhone,
            bapId = origin.bapId,
            bapUri = showBaseUrl origin.bapUri,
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
            numberOfPassengers = Nothing,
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
  logInfo $ "shared run created: booking " <> bookingId.getId <> " for trip " <> spec.tripId <> " of " <> spec.routeCode <> " at " <> show startTime <> " for " <> origin.bapId
  pure booking

-- | A stop of the run as a Location row. The address carries the stop's name and, in @extras@, its code: the rider
-- platform matches its seats' stops by that code.
stopLocation :: MonadFlow m => DM.Merchant -> DMOC.MerchantOperatingCity -> UTCTime -> SharedRunStop -> m DLoc.Location
stopLocation merchant moc now stop = do
  locationId <- generateGUID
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
              extras = Just stop.code
            },
        merchantId = Just merchant.id,
        merchantOperatingCityId = Just moc.id,
        createdAt = now,
        updatedAt = now
      }

-- | The run goes to the driver of the first vehicle bound to the route, through the scheduled accept's own steps
-- ('assignRun'). A failed assignment leaves the run on the scheduled board for the next driver or its search, and
-- says why.
assignBoundVehicle :: MaterialiseFlow m r c => DM.Merchant -> DTC.TransporterConfig -> DRB.Booking -> Text -> m Assignment
assignBoundVehicle merchant transporterConfig booking routeCode = do
  mappings <- filter ((== booking.merchantOperatingCityId) . (.merchantOperatingCityId)) <$> QVRM.findAllByRouteCode routeCode
  if null mappings
    then pure (Unassigned $ "no vehicle is bound to route " <> routeCode <> "; the run is on the scheduled board")
    else tryEach mappings []
  where
    tryEach [] errors = pure (Unassigned (T.intercalate "; " (reverse errors)))
    tryEach (mapping : rest) errors = do
      res <- withTryCatch "sharedRun:assignBoundVehicle" $ do
        plate <- decrypt mapping.vehicleNumber
        vehicle <- QVehicle.findByRegistrationNo plate >>= fromMaybeM (InvalidRequest $ "vehicle " <> plate <> " bound to route " <> routeCode <> " is not registered")
        driver <- QPerson.findById vehicle.driverId >>= fromMaybeM (PersonNotFound vehicle.driverId.getId)
        void $ assignRun merchant transporterConfig booking driver (Just mapping.fleetOwnerId) DRide.AssignedByFleetOwner
        pure plate
      case res of
        Right plate -> do
          logInfo $ "shared run " <> booking.id.getId <> " handed to the driver of " <> plate
          pure (Assigned plate)
        Left err -> tryEach rest (show err : errors)

-- | Manual mode (control centre): the run is handed to the driver ops named by mobile number, as a bound vehicle's
-- driver is. A run already with that driver is left as it is; one with another driver is not taken from them (ops
-- unassign it in Driver Assignment first).
assignManualDriver :: MaterialiseFlow m r c => DM.Merchant -> DTC.TransporterConfig -> DRB.Booking -> Text -> Text -> m ()
assignManualDriver merchant transporterConfig booking countryCode mobileNumber = do
  numberHash <- getDbHash mobileNumber
  driver <- QPerson.findByMobileNumberAndMerchantAndRole countryCode numberHash merchant.id DP.DRIVER >>= fromMaybeM (DriverNotFound mobileNumber)
  mbRide <- QRide.findActiveByRBId booking.id
  case mbRide of
    Just ride
      | ride.driverId == driver.id -> logInfo $ "shared run " <> booking.id.getId <> " is already with ops' driver " <> driver.id.getId
      | otherwise -> throwError (InvalidRequest $ "run " <> booking.id.getId <> " is with driver " <> ride.driverId.getId <> "; unassign it in Driver Assignment first")
    Nothing -> do
      mbFleetOwnerId <- fmap (Id . DFDA.fleetOwnerId) <$> QFDA.findByDriverId driver.id True
      void $ assignRun merchant transporterConfig booking driver mbFleetOwnerId DRide.AssignedByOps
      logInfo $ "shared run " <> booking.id.getId <> " handed to ops' driver " <> driver.id.getId

-- | The scheduled accept as a fleet owner's dashboard assignment runs it, step for step with the scheduled branch of
-- Domain.Action.UI.Driver.acceptStaticOfferDriverRequest (the two must move together): the overlap guard, off the
-- scheduled board, the assignment claim, a live search of the run closed, ride creation and the driver's gate under
-- the driver's hold lock, then the pre-ride job. The checks on a driver choosing a ride for themselves (wallet floor,
-- reachability, prepaid credits) do not apply: the run is handed to the driver, never offered.
assignRun :: MaterialiseFlow m r c => DM.Merchant -> DTC.TransporterConfig -> DRB.Booking -> DP.Person -> Maybe (Id DP.Person) -> DRide.ScheduledAcceptanceMode -> m DRide.Ride
assignRun merchant transporterConfig booking driver mbFleetOwnerId acceptanceMode = do
  unless (booking.status == DRB.NEW) $ throwError RideRequestAlreadyAccepted
  SBOC.ensureNoScheduledOverlap merchant.id driver.id transporterConfig booking
  SBooking.removeBookingFromRedis booking
  claimed <- CS.tryMarkBookingAssignmentInprogress booking.id
  unless claimed $ do
    SBooking.addScheduledBookingInRedis booking
    throwError RideRequestAlreadyAccepted
  (ride, _, _) <-
    CS.withDriverScheduledHoldLock driver.id $ do
      -- authoritative re-check under the lock; on a lost race, put the run back on the board before rejecting
      recheck <- withTryCatch "sharedRun:assignOverlapLocked" $ SBOC.ensureNoScheduledOverlap merchant.id driver.id transporterConfig booking
      case recheck of
        Right _ -> pure ()
        Left exc -> do
          CS.markBookingAssignmentCompleted booking.id
          SBooking.addScheduledBookingInRedis booking
          throwM exc
      closeLiveSearch booking
      res <- SRide.initializeRide merchant driver booking Nothing Nothing Nothing Nothing mbFleetOwnerId False False (Just acceptanceMode)
      SBOC.updateLatestScheduledAsMin driver.id booking
      pure res
  now <- getCurrentTime
  let jobScheduledTime = max 2 (diffUTCTime booking.startTime now - transporterConfig.scheduleRideBufferTime)
  createJobIn @_ @'ScheduledRideAssignedOnUpdate (Just merchant.id) (Just booking.merchantOperatingCityId) jobScheduledTime $
    ScheduledRideAssignedOnUpdateJobData {driverId = driver.id, bookingId = booking.id, rideId = ride.id}
  CS.markBookingCancellationCompleted booking.id
  CS.markBookingAssignmentCompleted booking.id
  pure ride

-- | A live driver search of the run (its scheduled search, started by the seats' confirm) ends when the run is handed
-- to a driver: earlier batches' popups must not stay acceptable.
closeLiveSearch :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DRB.Booking -> m ()
closeLiveSearch booking = do
  mbQuote <- QQuote.findById (Id booking.quoteId)
  whenJust mbQuote $ \quote -> do
    mbLastTry <- QST.findLastByRequestId quote.searchRequestId
    whenJust (mfilter ((== DST.ACTIVE) . (.status)) mbLastTry) $ \searchTry -> do
      QST.updateStatus DST.COMPLETED searchTry.id
      QSRD.setInactiveBySTId Nothing searchTry.id.getId
