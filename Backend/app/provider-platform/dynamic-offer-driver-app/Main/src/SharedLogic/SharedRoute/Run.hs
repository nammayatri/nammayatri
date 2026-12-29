{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The shared-route run on the driver platform: the one place a run's rows are made.
--
-- A run is a Booking with trip category SharedRoute, built the way a Beckn init would build one but from the spec the
-- rider platform sends in a seat's init (tag group SHARED_RUN_INFO): the trip's stops are its pickup, stops and drop,
-- its first departure is the start time, the city's SharedRoute fare_product prices it (the driver's fare; each seat
-- has a fare of its own, 'priceSeat'). One SearchRequest and one Quote stand behind it, because the scheduled-ride
-- accept path reads the quote. The transaction carries the run's key ('sharedRunKey': route, trip, service day), which
-- the rider platform computes too: every seat it books on the run names that key as its fulfillment, so the run is made
-- once, by the first seat's init ('ensureRunFromInit'), and every later seat binds to it. The booking and the quote have
-- an id of their own: a run the rider platform drops (a tier change, a plan reset) is cancelled and keeps its rows, and
-- the run is then made again under the same key; the seats learn the booking's id from on_init, as for any booking.
-- The first seat's confirm hands the run to its driver (Domain.Action.Beckn.Confirm): the search's dedicated
-- driver when ops named one, else a driver of a vehicle bound to the route ('boundVehicleDrivers').
module SharedLogic.SharedRoute.Run
  ( RunFlow,
    RunOrigin (..),
    ensureRunFromInit,
    joinFromInit,
    leaveRun,
    replanRun,
    cancelSeat,
    boundVehicleDrivers,
    runFareProduct,
    removeEmptyStops,
    tellFleetEngineStopsChanged,
  )
where

import qualified Data.HashMap.Strict as HM
import Data.List (partition, sortOn)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as M
import qualified Domain.Action.Beckn.Init as DInit
import qualified Domain.Action.Beckn.Search as DSearch
import qualified Domain.Types as DTrip
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.FareProduct as DFareProduct
import qualified Domain.Types.Location as DLoc
import qualified Domain.Types.LocationMapping as DLM
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Quote as DQuote
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RiderPreferredOption as DRPO
import qualified Domain.Types.SearchRequest as DSR
import qualified Domain.Types.ServiceTierType as DVST
import Domain.Types.SharedRoute (SharedRunSpec (..), SharedRunStop (..), sharedRunKey)
import qualified Domain.Types.StopInformation as DSI
import qualified Domain.Types.Vehicle as Fields
import qualified Domain.Types.VehicleRouteMapping as DVRM
import Environment
import qualified Kernel.Beam.Functions as B
import Kernel.External.Encryption (decrypt, getDbHash)
import qualified Kernel.External.Maps as Maps
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Prelude
import qualified Kernel.Storage.ClickhouseV2 as CH
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Common
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import qualified Lib.Scheduler.JobStorageType.SchedulerType as QAllJ
import qualified Lib.Types.SpecialLocation as SL
import SharedLogic.Allocator (AllocatorJobType (..), DispatchSharedRunJobData (..))
import qualified SharedLogic.Booking as SBooking
import qualified SharedLogic.CallBAP as BP
import qualified SharedLogic.FarePolicy as SFP
import qualified SharedLogic.FleetEngine as FleetEngine
import qualified SharedLogic.LocationMapping as SLM
import qualified SharedLogic.Ride as SRide
import qualified SharedLogic.SharedRoute.Plan as Plan
import qualified SharedLogic.Type as SLT
import qualified Storage.CachedQueries.VehicleServiceTier as CQVST
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.FareProduct as QFareProduct
import qualified Storage.Queries.Location as QL
import qualified Storage.Queries.LocationMapping as QLM
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Quote as QQuote
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.SearchRequest as QSR
import qualified Storage.Queries.StopInformation as QSI
import qualified Storage.Queries.Vehicle as QVehicle
import qualified Storage.Queries.VehicleRouteMapping as QVRM
import Tools.Error
import qualified Tools.Maps as TMaps
import qualified Tools.Notifications as Notify

-- | What making a run asks of its environment: what creating a ride asks, plus the fare policy's ClickHouse read and
-- the own-address lookup.
type RunFlow m r c =
  ( HasField "enableAPILatencyLogging" r Bool,
    HasField "enableAPIPrometheusMetricLogging" r Bool,
    HasField "searchRequestExpirationSeconds" r NominalDiffTime,
    HasField "searchRequestExpirationSecondsForMultimodal" r NominalDiffTime,
    SRide.InitializeRideFlow m r c,
    CH.HasClickhouseEnv CH.APP_SERVICE_CLICKHOUSE m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    MonadMask m
  )

-- | Who the run answers to: the rider platform whose seat's init made it (its callbacks go there, as for any booking).
data RunOrigin = RunOrigin
  { bapId :: Text,
    bapUri :: BaseUrl
  }

-- | The city's run fare product for the vehicle the route runs with: the enabled SharedRoute row of that service tier,
-- which names the fare policy that prices the run and its seats (Domain.Types.FarePolicy.FPSharedRouteDetails). One
-- row per vehicle a route may run with (an auto, a sedan, an SUV); a spec naming no vehicle (an older rider platform)
-- takes the city's one SharedRoute row.
runFareProduct :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> Maybe DVST.ServiceTierType -> m DFareProduct.FareProduct
runFareProduct cityId mbTier = do
  products <- filter (DTrip.isSharedRouteTrip . (.tripCategory)) <$> QFareProduct.findAllFareProductByMerchantOpCityId cityId True
  case mbTier of
    Just tier ->
      find ((== tier) . (.vehicleServiceTier)) products
        & fromMaybeM (InvalidRequest $ "No enabled SharedRoute fare_product for " <> show tier <> " in city " <> cityId.getId <> "; it names the fare policy of a run of that vehicle")
    Nothing ->
      listToMaybe products
        & fromMaybeM (InvalidRequest $ "No enabled SharedRoute fare_product in city " <> cityId.getId <> "; it names the service tier and fare policy of a run")

-- | A leg's road distance from the maps, as any ride's; the crow's flight when the maps cannot say, so a run is still made.
legDistance :: RunFlow m r c => Id DM.Merchant -> DMOC.MerchantOperatingCity -> Text -> LatLong -> LatLong -> m Meters
legDistance merchantId moc entityId from to =
  withTryCatch "sharedRun:legDistance" (TMaps.getDistance merchantId moc.id (Just entityId) Maps.GetDistanceReq {origin = from, destination = to, travelMode = Just Maps.CAR, distanceUnit = moc.distanceUnit, sourceDestinationMapping = Nothing}) >>= \case
    Right resp -> pure resp.distance
    Left err -> do
      logWarning $ "shared run " <> entityId <> ": maps distance failed, using the straight line: " <> show err
      pure (Meters . roundToIntegral $ distanceBetweenInMeters from to)

-- | The run a seat's init names: made now from the init's spec when the city has none yet, else the one it has. The
-- rider platform's confirm of the seat puts it on the scheduled board (Domain.Action.Beckn.Confirm); an init alone
-- never does, as for any booking.
ensureRunFromInit :: RunFlow m r c => DM.Merchant -> DMOC.MerchantOperatingCity -> RunOrigin -> SharedRunSpec -> m DRB.Booking
ensureRunFromInit merchant moc origin spec = do
  fareProduct <- runFareProduct moc.id spec.vehicleServiceTier
  -- manual mode: the driver ops named is the run's dedicated driver, on its search as a referred ride's is
  -- (driverIdForSearch); the first seat's confirm hands them the run (Domain.Action.Beckn.Confirm)
  mbManualDriver <- forM spec.driverMobileNumber $ \mobileNumber -> do
    numberHash <- getDbHash mobileNumber
    QPerson.findByMobileNumberAndMerchantAndRole (fromMaybe "+91" spec.driverMobileCountryCode) numberHash merchant.id DP.DRIVER >>= fromMaybeM (DriverNotFound mobileNumber)
  fst <$> ensureRun merchant moc fareProduct origin spec ((.id) <$> mbManualDriver)

-- | The run's rows from its spec, unless the run is live (the booking of its key, the transaction, that has not ended;
-- a dropped run's cancelled booking stays, and the run is made again beside it): the booking, and whether it was made
-- by this call.
ensureRun :: RunFlow m r c => DM.Merchant -> DMOC.MerchantOperatingCity -> DFareProduct.FareProduct -> RunOrigin -> SharedRunSpec -> Maybe (Id DP.Person) -> m (DRB.Booking, Bool)
ensureRun merchant moc fareProduct origin spec mbDedicatedDriver = do
  let key = sharedRunKey spec.routeCode spec.tripId spec.serviceDate
  -- every seat's init on the run arrives at once: without this lock several see no run and each makes it, each adding a
  -- set of the run's stops to its booking (the driver's card then lists every stop as many times)
  Redis.withWaitAndLockRedis ("SharedRun:Ensure:" <> key) 60 50000 $
    (find (not . runEnded . (.status)) . reverse <$> QRB.findAllByTransactionId key) >>= \case
      Just booking -> do
        -- a run is made with one vehicle: a seat naming another cannot join it (the rider platform drops and resends the run)
        whenJust spec.vehicleServiceTier $ \tier ->
          unless (booking.vehicleServiceTier == tier) $
            throwError (InvalidRequest $ "run " <> key <> " of " <> spec.routeCode <> " was made with " <> show booking.vehicleServiceTier <> "; a seat of " <> show tier <> " cannot join it")
        addMissingStops merchant moc booking spec
        pure (booking, False)
      Nothing -> (,True) <$> createRun merchant moc fareProduct origin spec mbDedicatedDriver key
  where
    runEnded status = status `elem` [DRB.CANCELLED, DRB.COMPLETED, DRB.REALLOCATED]

-- | A seat joins the run at a stop it does not have (or no longer has): the run takes the spec's stops, numbered afresh
-- on its booking and its ride as the rider platform numbers them (its saveRunStops). Not once the run is on its way: its
-- stops are known by their numbers then.
addMissingStops :: RunFlow m r c => DM.Merchant -> DMOC.MerchantOperatingCity -> DRB.Booking -> SharedRunSpec -> m ()
addMissingStops merchant moc booking spec = do
  let current = booking.fromLocation : booking.stops <> maybeToList booking.toLocation
      existing :: SharedRunStop -> Maybe DLoc.Location
      existing stop = find (\location -> location.address.extras == Just stop.code) current
  when (any (isNothing . existing) spec.stops) $ do
    mbRide <- QRide.findActiveByRBId booking.id
    when (maybe False (\ride -> isJust ride.driverArrivalTime || ride.status `notElem` [DRide.UPCOMING, DRide.NEW]) mbRide) $
      throwError (InvalidRequest $ "run " <> booking.id.getId <> " is on its way: no stop can be added to it")
    now <- getCurrentTime
    stopIds <- forM (sortOn (.time) spec.stops) $ \stop -> case existing stop of
      Just location -> pure location.id
      Nothing -> do
        location <- stopLocation merchant moc now stop
        QL.create location
        pure location.id
    case (stopIds, reverse stopIds) of
      (pickupId : _ : _, dropId : _) ->
        forM_ ((booking.id.getId, DLM.BOOKING) : [(ride.id.getId, DLM.RIDE) | ride <- maybeToList mbRide]) $ \(entityId, tag) -> do
          unless (pickupId == booking.fromLocation.id) $
            SLM.buildPickUpLocationMapping pickupId entityId tag (Just booking.providerId) (Just booking.merchantOperatingCityId) >>= QLM.create
          SLM.syncStopMappings' entityId tag (Just booking.providerId) (Just booking.merchantOperatingCityId) (drop 1 (take (length stopIds - 1) stopIds)) dropId
      _ -> pure ()
    logInfo $ "shared run " <> booking.id.getId <> ": stops are now " <> show (map (.code) (sortOn (.time) spec.stops))

createRun :: RunFlow m r c => DM.Merchant -> DMOC.MerchantOperatingCity -> DFareProduct.FareProduct -> RunOrigin -> SharedRunSpec -> Maybe (Id DP.Person) -> Text -> m DRB.Booking
createRun merchant moc fareProduct origin spec mbDedicatedDriver key = do
  stops <- NE.nonEmpty (sortOn (.time) spec.stops) & fromMaybeM (InvalidRequest $ "run " <> spec.tripId <> " of " <> spec.routeCode <> " has no stops")
  when (length stops < 2) $ throwError (InvalidRequest $ "run " <> spec.tripId <> " of " <> spec.routeCode <> " has fewer than two stops")
  now <- getCurrentTime
  let firstStop = NE.head stops
      lastStop = NE.last stops
      -- a run made after its time (the session was finalised late) starts now: with its own times it would be expired, and
      -- cancelled for having no driver, as soon as it is made
      startTime = max now firstStop.time
      endTime = addUTCTime (diffUTCTime lastStop.time firstStop.time) startTime
      duration = Seconds (max 60 (roundToIntegral (diffUTCTime endTime startTime)))
      tripCategory = fareProduct.tripCategory
  locations <- forM stops (stopLocation merchant moc now)
  let fromLocation = NE.head locations
      toLocation = NE.last locations
      between = drop 1 (NE.init locations)
      point location = LatLong location.lat location.lon
      fromPoint = point fromLocation
      toPoint = point toLocation
  -- the run's road distance: its legs from stop to stop, as the maps give them
  distance <- sum <$> zipWithM (legDistance merchant.id moc key) (map point (NE.toList locations)) (map point (NE.tail locations))
  -- the run's rows are the rows a Beckn search, its static quote and its init make, built by their builders; the
  -- transaction is the run's key (the rider platform's seats name it), the quote and the booking share an id of their
  -- own, and the run's quote is priced off the run fare product: this is the driver's fare, settled at run end as any
  -- static-offer ride's; each seat has a fare of its own (priceSeat)
  runId <- generateGUID
  fullFarePolicy <- SFP.getFarePolicy Nothing (Just fromPoint) (Just toPoint) Nothing Nothing (Just distance) (Just duration) moc.id False tripCategory fareProduct.vehicleServiceTier Nothing (Just startTime) Nothing Nothing [] Nothing
  vehicleServiceTierItem <- CQVST.findByServiceTierTypeAndCityId fareProduct.vehicleServiceTier moc.id Nothing >>= fromMaybeM (VehicleServiceTierNotFound (show fareProduct.vehicleServiceTier))
  searchRequest0 <- DSearch.buildSearchRequest (runSearchReq fromPoint toPoint distance duration startTime) moc.city Nothing Nothing Nothing startTime True merchant.id moc.id Nothing fromLocation (Just toLocation) (Just distance) (Just duration) (Just duration) Nothing Nothing SL.Default Nothing Nothing Nothing Nothing Nothing Nothing Nothing moc.currency moc.distanceUnit Nothing Nothing Nothing between mbDedicatedDriver []
  let searchRequest = searchRequest0 {DSR.validTill = endTime, DSR.tripCategory = Just tripCategory}
  quote0 <- DSearch.buildQuote moc.id searchRequest merchant.id startTime True Nothing False (Just distance) (Just duration) Nothing Nothing Nothing Nothing M.empty False vehicleServiceTierItem fullFarePolicy
  let quote = quote0 {DQuote.id = Id runId, DQuote.validTill = endTime, DQuote.estimatedFinishTime = Just endTime}
  -- the init below, the accept path and run end read the policy by the quote id, as for any scheduled ride
  SFP.cacheFarePolicyByScheduledEstOrQuoteId runId startTime Nothing fullFarePolicy
  booking0 <- DInit.buildBooking (runBookingReq origin moc merchant.id runId) searchRequest quote SLT.PERSONAL runId tripCategory now Nothing Nothing Nothing Nothing [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing []
  -- a dedicated driver makes a referred ride of a Beckn booking; a run is not one
  let booking = booking0 {DRB.id = Id runId, DRB.tripId = Just spec.tripId, DRB.routeCode = Just spec.routeCode, DRB.isReferredRide = Nothing}
  QSR.createDSReq searchRequest
  QQuote.create quote
  QRB.createBooking booking
  logInfo $ "shared run created: booking " <> runId <> " (run " <> key <> ") for trip " <> spec.tripId <> " of " <> spec.routeCode <> " at " <> show startTime <> " for " <> origin.bapId
  pure booking
  where
    -- the search a rider platform would send for the run: its first stop to its last at its departure, scheduled
    runSearchReq fromPoint toPoint distance duration startTime =
      DSearch.DSearchReq
        { messageId = "",
          transactionId = key,
          bapId = origin.bapId,
          bapUri = origin.bapUri,
          bapCountry = moc.country,
          customerPhoneNum = Nothing,
          returnTime = Nothing,
          roundTrip = False,
          pickupLocation = fromPoint,
          pickupTime = startTime,
          pickupAddress = Nothing,
          device = Nothing,
          stops = [],
          customerLanguage = Nothing,
          customerNammaTags = Nothing,
          isReallocationEnabled = Just False,
          isSilentReallocationEnabled = Nothing,
          silentReallocationWindowSeconds = Nothing,
          isMeterRideSearch = Nothing,
          sharedRideRequested = Nothing,
          disabilityTag = Nothing,
          dropLocation = Just toPoint,
          dropAddrress = Nothing,
          routeDistance = Just distance,
          routeDuration = Just duration,
          routePoints = Nothing,
          isDashboardRequest = False,
          multipleRoutes = Nothing,
          driverIdentifier = Nothing,
          rescheduledFromBookingId = Nothing,
          isMultimodalSearch = Nothing,
          isReserveRide = Nothing,
          mbAdditonalChargeCategories = Nothing,
          reserveRideEstimate = Nothing,
          numberOfLuggages = Nothing,
          paymentMode = Nothing,
          fromSpecialLocationId = Nothing,
          toSpecialLocationId = Nothing,
          userClientDevice = Nothing,
          userBundleVersion = Nothing,
          userSdkVersion = Nothing,
          userBackendAppVersion = Nothing,
          riderPreferredOption = DRPO.SharedRoute,
          isSchedule = Just True,
          emailDomain = Nothing,
          businessEmailDomain = Nothing,
          isShadowSearch = False,
          parentTransactionId = Nothing
        }

-- the init a rider platform would send for the run: nothing a seat's init carries is the run's
runBookingReq :: RunOrigin -> DMOC.MerchantOperatingCity -> Id DM.Merchant -> Text -> DInit.BuildBookingReq
runBookingReq origin moc merchantId runId =
  DInit.BuildBookingReq
    { merchantId,
      bapId = origin.bapId,
      bapCity = Just moc.city,
      bapCountry = Just moc.country,
      maxEstimatedDistance = Nothing,
      estimateId = runId,
      isInsured = Nothing,
      insuredAmount = Nothing,
      displayBookingId = Nothing,
      discountAmount = Nothing,
      fixedPriceIncludedCharges = Nothing,
      fixedPriceRedemptionMethod = Nothing,
      paymentChargeDetails = Nothing,
      paymentStatus = Nothing,
      initialStatus = DRB.NEW,
      riderId = Nothing,
      riderName = Nothing
    }

joinFromInit :: RunFlow m r c => Plan.Settings -> DM.Merchant -> DMOC.MerchantOperatingCity -> RunOrigin -> DQuote.Quote -> DSR.SearchRequest -> Text -> m DRB.Booking
joinFromInit settings merchant moc origin riderQuote riderSearch seatKey =
  Redis.withWaitAndLockRedis ("SharedRun:Join:" <> seatKey) 60 50000 $ do
    riderDrop <- riderSearch.toLocation & fromMaybeM (InvalidRequest $ "shared ride search " <> riderSearch.id.getId <> " has no drop")
    seatRun <- Plan.findSeatRun seatKey >>= maybe (pure Nothing) liveSeatRun
    case seatRun of
      Just run -> pure run
      Nothing -> do
        now <- getCurrentTime
        let pickupPoint = LatLong riderSearch.fromLocation.lat riderSearch.fromLocation.lon
            dropPoint = LatLong riderDrop.lat riderDrop.lon
            pickupBy = addUTCTime (fromIntegral settings.maxWaitSec) now
            seatRequest directSec =
              Plan.SeatRequest
                { requestSeatKey = seatKey,
                  pickupPoint,
                  dropPoint,
                  pickupLocationId = riderSearch.fromLocation.id.getId,
                  dropLocationId = riderDrop.id.getId,
                  requestPickupBy = pickupBy,
                  requestDirectSec = directSec
                }
            joinRun whenRunChanged =
              withTryCatch "sharedRun:match" (Plan.findJoin settings moc.id riderQuote.vehicleServiceTier origin.bapId seatKey riderSearch.id.getId pickupPoint dropPoint pickupBy) >>= \case
                Right Nothing -> pure Nothing
                Right (Just token) -> Plan.commitJoin settings (seatRequest token.directSec) token >>= maybe whenRunChanged (pure . Just)
                Left err -> do
                  logWarning $ "shared ride seat " <> seatKey <> ": matching failed, opening a run: " <> show err
                  pure Nothing
            ownDirectSec = maybe (Plan.straightSec pickupPoint dropPoint) (.getSeconds) riderSearch.estimatedDuration
        run <-
          joinRun (joinRun (pure Nothing))
            >>= maybe (openRun settings merchant moc origin riderQuote riderSearch riderDrop (seatRequest ownDirectSec)) pure
        fork "sharedRun:reindexPool" $ Plan.reindexPool settings run.id.getId
        pure run
  where
    liveSeatRun runId = do
      now <- getCurrentTime
      mbPlan <- Plan.getPlan runId
      unless (all ((== origin.bapId) . (.bapId)) mbPlan) $ throwError AccessDenied
      let held = any (Plan.holdsLiveSeat now seatKey moc.id riderQuote.vehicleServiceTier) mbPlan
      if held then mfilter ((== DRB.NEW) . (.status)) <$> QRB.findById (Id runId) else pure Nothing

leaveRun :: DRB.Booking -> Text -> Flow Bool
leaveRun booking seatKey = do
  settings <- Plan.citySettings booking.merchantOperatingCityId
  Plan.releaseSeat settings booking.id.getId seatKey >>= \case
    Plan.SeatReleased plan -> do
      now <- getCurrentTime
      let stays = Plan.heldSeats now plan > 0
      when stays $
        if plan.runState == Plan.Open
          then fork "sharedRun:reindexPool" $ Plan.reindexPool settings plan.runId
          else fork "sharedRun:replan" $ replanRun booking plan
      logInfo $ "shared ride run " <> booking.id.getId <> ": seat " <> seatKey <> " left, " <> show (Plan.heldSeats now plan) <> " seats held"
      pure stays
    Plan.SeatGone -> pure True
    Plan.RunGone ->
      Plan.withRunLock booking.id.getId $ do
        run <- QRB.findById booking.id >>= fromMaybeM (BookingNotFound booking.id.getId)
        let riders = fromMaybe 0 run.numberOfPassengers
        logWarning $ "shared ride run " <> booking.id.getId <> " has no plan; seat " <> seatKey <> " leaves " <> show riders <> " riders by count"
        if riders > 1
          then QRB.updateNumberOfPassengers (Just (riders - 1)) run.id >> pure True
          else pure False

replanRun :: DRB.Booking -> Plan.RunPlan -> Flow ()
replanRun booking plan =
  Plan.withRunLock booking.id.getId . B.runInMasterRedis $ do
    current <- Plan.getPlan booking.id.getId
    mbRide <- QRide.findActiveByRBId booking.id
    when (fmap (.version) current == Just plan.version && all ((== DRide.NEW) . (.status)) mbRide) $ do
      run <- QRB.findById booking.id >>= fromMaybeM (BookingNotFound booking.id.getId)
      settled <- Plan.settleRun run plan
      whenJust mbRide $ \ride -> do
        BP.sendRunStopsToBAP settled ride plan.version
        fork "FleetEngine:runStopsChanged" $ tellFleetEngineStopsChanged run settled ride
        driver <- QPerson.findById ride.driverId >>= fromMaybeM (PersonNotFound ride.driverId.getId)
        Notify.notifyStopModification ride.status driver Notify.StopReq {bookingId = settled.id, stop = Nothing, isEdit = True} settled.tripCategory

tellFleetEngineStopsChanged :: DRB.Booking -> DRB.Booking -> DRide.Ride -> Flow ()
tellFleetEngineStopsChanged before changed ride = do
  unless (point changed.fromLocation == point before.fromLocation) $ FleetEngine.notifyPickupChanged ride.merchantOperatingCityId ride.id (point changed.fromLocation)
  FleetEngine.notifyStopsChanged ride.merchantOperatingCityId ride.id (map point changed.stops)
  whenJust changed.toLocation $ FleetEngine.notifyDropoffChanged ride.merchantOperatingCityId ride.id . point
  where
    point :: DLoc.Location -> LatLong
    point location = LatLong location.lat location.lon

cancelSeat :: Maybe Text -> DRB.Booking -> Maybe DP.Person -> DM.Merchant -> Flow ()
cancelSeat mbSeatKey booking mbDriver merchant = do
  stays <- case mbSeatKey of
    Just seatKey | Plan.isOnDemandRun booking -> leaveRun booking seatKey
    _ -> pure False
  unless stays $ SBooking.cancelBooking booking mbDriver merchant

openRun :: RunFlow m r c => Plan.Settings -> DM.Merchant -> DMOC.MerchantOperatingCity -> RunOrigin -> DQuote.Quote -> DSR.SearchRequest -> DLoc.Location -> Plan.SeatRequest -> m DRB.Booking
openRun settings merchant moc origin riderQuote riderSearch riderDrop seatRequest = do
  now <- getCurrentTime
  runId <- generateGUID
  searchRequestId <- generateGUID
  fromLocation <- Plan.copyLocation now riderSearch.fromLocation
  toLocation <- Plan.copyLocation now riderDrop
  let tripCategory = riderQuote.tripCategory
      runTier = riderQuote.vehicleServiceTier
      validTill = addUTCTime (fromIntegral settings.runLifetimeSec) now
      duration = Seconds seatRequest.requestDirectSec
      fromPoint = LatLong fromLocation.lat fromLocation.lon
      toPoint = LatLong toLocation.lat toLocation.lon
  distance <- maybe (legDistance merchant.id moc runId fromPoint toPoint) pure riderSearch.estimatedDistance
  fullFarePolicy <- SFP.asSharedRidePolicy <$> SFP.getFarePolicy Nothing (Just fromPoint) (Just toPoint) Nothing Nothing (Just distance) (Just duration) moc.id False (DTrip.OneWay DTrip.OneWayOnDemandStaticOffer) runTier Nothing (Just now) Nothing Nothing [] Nothing
  vehicleServiceTierItem <- CQVST.findByServiceTierTypeAndCityId runTier moc.id Nothing >>= fromMaybeM (VehicleServiceTierNotFound (show runTier))
  let searchRequest =
        riderSearch
          { DSR.id = Id searchRequestId,
            DSR.transactionId = runId,
            DSR.messageId = Nothing,
            DSR.fromLocation = fromLocation,
            DSR.toLocation = Just toLocation,
            DSR.stops = [],
            DSR.hasStops = Nothing,
            DSR.estimatedDistance = Just distance,
            DSR.estimatedDuration = Just duration,
            DSR.estimatedStaticDuration = Just duration,
            DSR.riderId = Nothing,
            DSR.riderName = Nothing,
            DSR.customerCancellationDues = Nothing,
            DSR.customerCancellationDuesTaxBreakup = Nothing,
            DSR.customerCancellationDuesCommission = Nothing,
            DSR.customerCancellationDuesCommissionTaxBreakup = Nothing,
            DSR.rescheduledFromBookingId = Nothing,
            DSR.numberOfPassengers = Nothing,
            DSR.tripCategory = Just tripCategory,
            DSR.isScheduled = False,
            DSR.startTime = now,
            DSR.validTill = validTill,
            DSR.createdAt = now
          }
  quote0 <- DSearch.buildQuote moc.id searchRequest merchant.id now False Nothing False (Just distance) (Just duration) Nothing Nothing Nothing Nothing M.empty False vehicleServiceTierItem fullFarePolicy
  let quote = quote0 {DQuote.id = Id runId, DQuote.validTill = validTill}
  SFP.cacheFarePolicyByScheduledEstOrQuoteId runId validTill Nothing fullFarePolicy
  booking0 <- DInit.buildBooking (runBookingReq origin moc merchant.id runId) searchRequest quote SLT.PERSONAL runId tripCategory now Nothing Nothing Nothing Nothing [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing []
  let booking = booking0 {DRB.id = Id runId, DRB.isReferredRide = Nothing}
      capacity = Plan.runCapacity settings booking.vehicleServiceTierSeatingCapacity
      plan = Plan.newPlan settings runId moc.id runTier origin.bapId capacity now seatRequest
  QAllJ.createJobByTime @_ @'DispatchSharedRun (Just merchant.id) (Just moc.id) plan.windowClosesAt (DispatchSharedRunJobData {runId = Id runId, attemptCount = Nothing})
  QSR.createDSReq searchRequest
  QQuote.create quote
  QRB.createBooking booking
  Plan.putPlan settings plan
  Plan.saveSeatRun settings seatRequest.requestSeatKey runId
  logInfo $ "shared ride run opened: booking " <> runId <> " for seat " <> seatRequest.requestSeatKey <> " of " <> show runTier <> ", " <> show capacity <> " seats, window closes at " <> show plan.windowClosesAt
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

-- | Takes the stops nobody uses any more (their codes) off the run's booking and its ride: a middle stop goes, the first
-- one hands the pickup to the next, the last one the drop to the one before. The stops left keep their order numbers, by
-- which the rider platform knows them. A stop the driver has already reached stays.
removeEmptyStops :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => DRB.Booking -> Maybe DRide.Ride -> [Text] -> m ()
removeEmptyStops booking mbRide stopCodes = unless (null stopCodes) $ do
  reached <- maybe (pure []) (\ride -> map DSI.stopLocId <$> QSI.findAllByRideId ride.id) mbRide
  let isEmpty :: DLoc.Location -> Bool
      isEmpty stop = maybe False (`elem` stopCodes) stop.address.extras && stop.id `notElem` reached
      emptyIds = map (.id) (filter isEmpty (booking.stops <> maybeToList booking.toLocation))
      atPickup = maybe False (\ride -> isJust ride.driverArrivalTime || ride.status `notElem` [DRide.UPCOMING, DRide.NEW]) mbRide
      pickupEmpty = isEmpty booking.fromLocation && not atPickup
  forM_ ((booking.id.getId, DLM.BOOKING) : [(ride.id.getId, DLM.RIDE) | ride <- maybeToList mbRide]) $ \(entityId, tag) -> do
    (empties, kept) <- partition ((`elem` emptyIds) . (.locationId)) <$> QLM.getLatestStopsByEntityId' entityId
    let retire mapping = QLM.updatePastMappingVersions entityId mapping.order
    -- the run always keeps a drop
    unless (null kept) $ mapM_ retire empties
    case kept of
      next : _ : _ | pickupEmpty -> do
        SLM.buildPickUpLocationMapping next.locationId entityId tag (Just booking.providerId) (Just booking.merchantOperatingCityId) >>= QLM.create
        retire next
      _ -> pure ()

-- | The drivers of the vehicles bound to the route in the run's city (vehicle_route_mapping), in binding order: the run
-- is handed to the first who can take it (Domain.Action.Beckn.Confirm).
boundVehicleDrivers :: RunFlow m r c => DRB.Booking -> Text -> m [DP.Person]
boundVehicleDrivers booking routeCode = do
  mappings <- filter ((== booking.merchantOperatingCityId) . (.merchantOperatingCityId)) <$> QVRM.findAllByRouteCode routeCode
  fmap catMaybes . forM mappings $ \mapping -> do
    plate <- decrypt (DVRM.vehicleNumber mapping)
    mbVehicle <- QVehicle.findByRegistrationNo plate
    maybe (pure Nothing) (QPerson.findById . (.driverId)) mbVehicle
