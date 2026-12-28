module SharedLogic.FRFSReschedule where

import qualified API.Types.UI.FRFSTicketService as FRFSTicketService
import qualified Data.Time as Time
import qualified Domain.Types.FRFSConfig as Fields
import qualified Domain.Types.FRFSQuote as DFRFSQuote
import qualified Domain.Types.FRFSQuoteCategory as DFRFSQuoteCategory
import qualified Domain.Types.FRFSRecon as DFRFSRecon
import qualified Domain.Types.FRFSSearch as DFRFSSearch
import qualified Domain.Types.FRFSTicketBooking as DFRFSTicketBooking
import qualified Domain.Types.FRFSTicketBookingPayment as DFRFSTicketBookingPayment
import qualified Domain.Types.FRFSTicketBookingPaymentCategory as DTBPC
import qualified Domain.Types.FRFSTicketBookingStatus as DFRFSTicketBookingStatus
import qualified Domain.Types.FRFSTicketStatus as DFRFSTicketStatus
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Journey as DJourney
import qualified Domain.Types.JourneyLeg as DJourneyLeg
import qualified Domain.Types.PurchasedPassPayment as Fields
import qualified Domain.Types.RouteDetails as DRouteDetails
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.External.MultiModal.Interface.Types (MultiModalStopDetails (..))
import Kernel.External.Types (ServiceFlow)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified Lib.JourneyModule.Utils as JourneyUtils
import qualified SharedLogic.External.Nandi.Types as Fields
import qualified SharedLogic.FRFSLiveTrip as FRFSLiveTrip
import qualified SharedLogic.FRFSPassOverride as FRFSPassOverride
import qualified SharedLogic.FRFSPassTicketStatistics as FRFSPassTicketStatistics
import qualified SharedLogic.FRFSSeatBooking as SeatBooking
import qualified SharedLogic.FRFSUtils as FRFSUtils
import qualified Storage.CachedQueries.FRFSConfig as CQFRFS
import Storage.CachedQueries.FRFSVehicleServiceTier as QFRFSVehicleServiceTier
import qualified Storage.CachedQueries.JourneyLeg as CQJourneyLeg
import qualified Storage.CachedQueries.Merchant.MultiModalBus as Fields
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import qualified Storage.CachedQueries.Person as CQP
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.FRFSQuote as QFRFSQuote
import qualified Storage.Queries.FRFSQuoteCategory as QFRFSQuoteCategory
import qualified Storage.Queries.FRFSRecon as QFRFSRecon
import qualified Storage.Queries.FRFSSearch as QFRFSSearch
import qualified Storage.Queries.FRFSTicket as QTicket
import qualified Storage.Queries.FRFSTicketBooking as QFRFSTicketBooking
import qualified Storage.Queries.FRFSTicketBookingPayment as QFRFSTicketBookingPayment
import qualified Storage.Queries.FRFSTicketBookingPaymentCategory as QFRFSTicketBookingPaymentCategory
import qualified Storage.Queries.Journey as QJourney
import qualified Storage.Queries.JourneyLeg as QJourneyLeg
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.PurchasedPassPayment as QPurchasedPassPayment
import qualified Storage.Queries.RouteDetails as QRouteDetails
import Tools.Error
import qualified Tools.Fields as Fields
import Tools.Metrics.BAPMetrics (HasBAPMetrics)
import qualified Tools.Notifications as Notify

validateRescheduleEligibility ::
  (ServiceFlow m r, HasShortDurationRetryCfg r c) =>
  DFRFSTicketBooking.FRFSTicketBooking ->
  Text ->
  Text -> -- new boarding stop code (defaults upstream to the old one)
  Text -> -- new destination stop code (defaults upstream to the old one)
  Text -> -- new route code (defaults upstream to the old one)
  DIBC.IntegratedBPPConfig ->
  -- | Live-trip eligibility, resolved by the handler. Nothing leaves the schedule-only checks in charge.
  Maybe FRFSLiveTrip.LiveTripDecision ->
  Bool ->
  m ()
validateRescheduleEligibility oldBooking newTripId newFromCode newToCode newRouteCode integratedBppConfig mbLiveDecision isDashboard = do
  unless (oldBooking.status == DFRFSTicketBookingStatus.CONFIRMED) $
    throwError $ InvalidRequest "Booking is not confirmed, cannot be rescheduled"
  frfsConfig <-
    CQFRFS.findByMerchantOperatingCityId oldBooking.merchantOperatingCityId (Just [])
      >>= fromMaybeM (InternalError $ "FRFS config not found for merchant operating city Id " <> oldBooking.merchantOperatingCityId.getId)
  unless (fromMaybe False frfsConfig.isRescheduleAllowed) $
    throwError $ InvalidRequest "Reschedule is not enabled for this city"
  serviceTierType <-
    FRFSUtils.getServiceTierTypeFromRouteStationsJson oldBooking.routeStationsJson
      & fromMaybeM (InvalidRequest "Cannot determine service tier for this booking, reschedule not supported")
  vst <-
    QFRFSVehicleServiceTier.findByServiceTierAndMerchantOperatingCityIdAndIntegratedBPPConfigId serviceTierType oldBooking.merchantOperatingCityId integratedBppConfig.id
      >>= fromMaybeM (InvalidRequest "Reschedule is not enabled for this route/vehicle/service tier")
  unless (fromMaybe False vst.isRescheduleAllowed) $
    throwError $ InvalidRequest "Reschedule is not enabled for this service tier"
  isOpsGraceOverride <-
    if isDashboard
      then checkWithinOpsGraceWindow oldBooking vst.dashboardRescheduleGraceDays
      else pure False
  when (fromMaybe 0 oldBooking.rescheduleCount >= fromMaybe 1 vst.maxRescheduleCount) $
    throwError $ InvalidRequest "Maximum number of reschedules exceeded for this booking"
  unless isOpsGraceOverride $
    case mbLiveDecision of
      Just decision ->
        unless decision.canReschedule $
          throwError $ InvalidRequest (fromMaybe "Reschedule is not available for this trip" decision.rescheduleDenyReason)
      Nothing -> do
        pastWindow <- isPastRescheduleWindow oldBooking (fromMaybe (Seconds 1800) vst.maxRescheduleTimeAfterStart)
        when pastWindow $ throwError $ InvalidRequest "Reschedule window has passed for this booking"
        when (oldBooking.finalBoardedVehicleNumberSource == Just DJourneyLeg.UserActivated) $
          throwError $ InvalidRequest "Cannot reschedule a trip you have already boarded"
  -- When the rider moves to a different boarding/alighting stop, it must stay within the same cluster as the
  -- original (nearby-equivalent stop). Same-stop reschedules (trip-only) skip this. Fare is enforced separately.
  let stopsChanged = newFromCode /= oldBooking.fromStationCode || newToCode /= oldBooking.toStationCode
  when stopsChanged $ do
    oldFromStation <- OTPRest.getStationByGtfsIdAndStopCode oldBooking.fromStationCode integratedBppConfig >>= fromMaybeM (InvalidRequest $ "Invalid original from station: " <> oldBooking.fromStationCode)
    newFromStation <- OTPRest.getStationByGtfsIdAndStopCode newFromCode integratedBppConfig >>= fromMaybeM (InvalidRequest $ "Invalid from station: " <> newFromCode)
    oldToStation <- OTPRest.getStationByGtfsIdAndStopCode oldBooking.toStationCode integratedBppConfig >>= fromMaybeM (InvalidRequest $ "Invalid original to station: " <> oldBooking.toStationCode)
    newToStation <- OTPRest.getStationByGtfsIdAndStopCode newToCode integratedBppConfig >>= fromMaybeM (InvalidRequest $ "Invalid to station: " <> newToCode)
    unless (isJust newFromStation.clusterId && newFromStation.clusterId == oldFromStation.clusterId) $
      throwError $ InvalidRequest "New boarding stop must be in the same cluster as the original boarding stop"
    unless (isJust newToStation.clusterId && newToStation.clusterId == oldToStation.clusterId) $
      throwError $ InvalidRequest "New destination stop must be in the same cluster as the original destination stop"
  newTripStart <- getNewTripStartTime newTripId newRouteCode newFromCode newToCode integratedBppConfig
  now <- getCurrentTime
  riderConfig <-
    getConfig (RiderConfigDimensions {merchantOperatingCityId = oldBooking.merchantOperatingCityId.getId}) Nothing
      >>= fromMaybeM (RiderConfigNotFound oldBooking.merchantOperatingCityId.getId)
  let tzDiff = secondsToNominalDiffTime riderConfig.timeDiffFromUtc
      todayLocal = Time.utctDay (Time.addUTCTime tzDiff now)
      oldTripDayLocal = maybe todayLocal (Time.utctDay . Time.addUTCTime tzDiff) oldBooking.startTime
      daysAhead
        | isOpsGraceOverride = fromMaybe 0 vst.dashboardRescheduleGraceDays
        | otherwise = fromMaybe 0 vst.maxRescheduleDaysAhead
      lastAllowedDayLocal = Time.addDays (fromIntegral daysAhead) oldTripDayLocal
      windowEndUtc = Time.addUTCTime (negate tzDiff) (Time.UTCTime (Time.addDays 1 lastAllowedDayLocal) 0)
  when (newTripStart >= windowEndUtc) $
    throwError $ InvalidRequest "Selected trip is outside the allowed reschedule window"
  validatePassTermCoversTrip oldBooking (Time.utctDay (Time.addUTCTime tzDiff newTripStart))

validatePassTermCoversTrip ::
  (ServiceFlow m r) =>
  DFRFSTicketBooking.FRFSTicketBooking ->
  Time.Day ->
  m ()
validatePassTermCoversTrip booking newTripDayLocal =
  when (booking.overrideType == Just DFRFSTicketBooking.PassOverride) $
    whenJust booking.overrideAppliedEntityId $ \paymentId -> do
      payment <-
        QPurchasedPassPayment.findByPrimaryKey (Id paymentId)
          >>= fromMaybeM (InvalidRequest $ "Pass term not found for booking override: " <> paymentId)
      unless (payment.startDate <= newTripDayLocal && payment.endDate >= newTripDayLocal) $
        throwError $
          PassNotActiveForTripDate paymentId $
            "Your pass is not active for the selected reschedule time. It is valid from "
              <> show payment.startDate
              <> " to "
              <> show payment.endDate
              <> "."

getNewTripStartTime ::
  (ServiceFlow m r, HasShortDurationRetryCfg r c) =>
  Text ->
  Text ->
  Text ->
  Text ->
  DIBC.IntegratedBPPConfig ->
  m UTCTime
getNewTripStartTime tripId routeCode boardingStopCode alightingStopCode integratedBppConfig =
  fst <$> getNewTripStopEtas tripId routeCode boardingStopCode alightingStopCode integratedBppConfig

-- | (boardingUtc, alightingUtc) for the new trip's from/to stops, from the live GIMS bus-trip-schedule.
-- Also enforces travel order (alighting must come after boarding). Used both for the window validation and
-- for the post-swap data migration (refreshJourneyLegDataOnReschedule).
getNewTripStopEtas ::
  (ServiceFlow m r, HasShortDurationRetryCfg r c) =>
  Text ->
  Text ->
  Text ->
  Text ->
  DIBC.IntegratedBPPConfig ->
  m (UTCTime, UTCTime)
getNewTripStopEtas tripId routeCode boardingStopCode alightingStopCode integratedBppConfig = do
  let (waybillNo, tripNo) = JourneyUtils.getWaybillNoAndTripNoFromTripId tripId
  eSchedule <- withTryCatch "FRFSReschedule:getNewTripStopEtas" (OTPRest.getBusTripSchedule waybillNo tripNo routeCode integratedBppConfig)
  schedule <- case eSchedule of
    Left err -> do
      logError $ "FRFSReschedule:getNewTripStopEtas failed to fetch bus trip schedule for tripId=" <> tripId <> ": " <> show err
      throwError $ InvalidRequest "Could not verify the selected trip schedule, please try again"
    Right s -> pure s
  let allEtas = concatMap (.eta) schedule
  -- The schedule is keyed by the platform the bus calls at, so a station code is matched through
  -- the platform codes under it. Resolved once per stop, outside the lookups.
  boardingStopCodes <- OTPRest.getEquivalentStopCodes boardingStopCode integratedBppConfig
  alightingStopCodes <- OTPRest.getEquivalentStopCodes alightingStopCode integratedBppConfig
  boardingEta <-
    find (\e -> e.stopCode `elem` boardingStopCodes) allEtas
      & fromMaybeM (InvalidRequest "Selected trip does not stop at the boarding station")
  alightingEta <-
    find (\e -> e.stopCode `elem` alightingStopCodes) allEtas
      & fromMaybeM (InvalidRequest "Selected trip does not stop at the destination station")
  when (alightingEta.arrivalTimeUnix <= boardingEta.arrivalTimeUnix) $
    throwError $ InvalidRequest "Selected trip does not serve the boarding and destination stations in travel order"
  pure (FRFSUtils.unixToUTC boardingEta.arrivalTimeUnix, FRFSUtils.unixToUTC alightingEta.arrivalTimeUnix)

-- | Post-swap data migration: after the staging booking confirms, the leg/route/journey rows still hold the
-- OLD trip's search id, timing, stops, vehicle and tracking. This repoints them to the new trip so
-- booking-info / listV2 reflect it. Called on the CONFIRMED (success) path. All-or-nothing: the three writes
-- are snapshotted first and restored on a mid-sequence failure, then the error is rethrown so the caller can
-- roll back the staging booking and keep the rider on the (still-coherent) original booking.
refreshJourneyLegDataOnReschedule ::
  (ServiceFlow m r, HasShortDurationRetryCfg r c, HasBAPMetrics m r, EncFlow m r) =>
  DJourneyLeg.JourneyLeg ->
  Id DFRFSSearch.FRFSSearch ->
  DFRFSTicketBooking.FRFSTicketBooking ->
  Text ->
  Text ->
  Text ->
  Text ->
  DIBC.IntegratedBPPConfig ->
  m ()
refreshJourneyLegDataOnReschedule oldLeg newSearchId stagingBooking tripId newRouteCode newFromCode newToCode integratedBppConfig = do
  (boardingT, alightingT) <- getNewTripStopEtas tripId newRouteCode newFromCode newToCode integratedBppConfig
  now <- getCurrentTime
  let legDuration = Just . Seconds . round $ diffUTCTime alightingT boardingT
  let mbRouteStations :: Maybe [FRFSTicketService.FRFSRouteStationsAPI] = decodeFromText =<< stagingBooking.routeStationsJson
      mbRouteStation = listToMaybe =<< mbRouteStations
  routeLiveInfo <-
    case (mbRouteStation, stagingBooking.vehicleNumber) of
      (Just routeStation, Just vehicleNumber) -> JourneyUtils.getLiveRouteInfo integratedBppConfig vehicleNumber routeStation.code
      _ -> return Nothing
  mbTrip <-
    case mbRouteStation of
      Just routeStation -> OTPRest.getExampleTrip integratedBppConfig routeStation.code
      Nothing -> return Nothing
  -- A trip's stops are platforms, so a station code matches through the platforms under it.
  newFromCodes <- OTPRest.getEquivalentStopCodes newFromCode integratedBppConfig
  newToCodes <- OTPRest.getEquivalentStopCodes newToCode integratedBppConfig
  let fromStopPlatformCode = mbTrip >>= \trip -> OTPRest.findTripStopByStopCode trip newFromCodes >>= (.platformCode)
      toStopPlatformCode = mbTrip >>= \trip -> OTPRest.findTripStopByStopCode trip newToCodes >>= (.platformCode)
      fromStopDetail =
        MultiModalStopDetails
          { stopCode = Just newFromCode,
            platformCode = fromStopPlatformCode,
            name = stagingBooking.fromStationName,
            gtfsId = Just newFromCode
          }
      toStopDetail =
        MultiModalStopDetails
          { stopCode = Just newToCode,
            platformCode = toStopPlatformCode,
            name = stagingBooking.toStationName,
            gtfsId = Just newToCode
          }
  -- Snapshot the pre-refresh rows FIRST. The three writes below (journey_leg, route_details, journey) are not
  -- one transaction, so a mid-sequence DB failure could leave the leg repointed to the new search while
  -- route_details still hold the old trip. Since the caller keeps the OLD booking on failure, that half-applied
  -- state would corrupt the retained booking -- so on any write failure we restore all three to these snapshots.
  -- (All GIMS/compute failures happen above, before any write, so they can never produce a partial state.)
  oldRouteDetails <- QRouteDetails.findAllByJourneyLegId Nothing Nothing oldLeg.id.getId
  mbOldJourney <- QJourney.findByPrimaryKey oldLeg.journeyId
  -- The journey's expiry is the latest ticket validity (frfs_ticket.valid_till, the QR validity; the booking's valid_till
  -- is only the confirm deadline) across the new booking and the journey's other FRFS legs. Set directly, since
  -- updateLongestJourneyExpiryTimeWithTickets never moves it earlier (a trip moved earlier would keep the old one).
  otherLegs <- filter (\leg -> leg.id /= oldLeg.id) <$> QJourneyLeg.getJourneyLegs oldLeg.journeyId
  otherLegBookings <- catMaybes <$> mapM (QFRFSTicketBooking.findBySearchId . Id) (mapMaybe (.legSearchId) otherLegs)
  journeyTickets <- QTicket.findAllByTicketBookingIds (stagingBooking.id : map (.id) otherLegBookings)
  let hasNewTickets = any (\ticket -> ticket.frfsTicketBookingId == stagingBooking.id) journeyTickets
      mbNewExpiry = if hasNewTickets then Just (maximum (map (.validTill) journeyTickets)) else Nothing
  mbRiderConfig <- if now < boardingT then getConfig (RiderConfigDimensions {merchantOperatingCityId = stagingBooking.merchantOperatingCityId.getId}) Nothing else pure Nothing
  when (isNothing mbOldJourney) $
    logWarning $ "FRFSReschedule:refreshJourneyLegDataOnReschedule journey not found journeyId=" <> oldLeg.journeyId.getId
  let -- (1) journey_leg columns: repoint search + new-trip timing + the NEW trip's boarded-vehicle/tracking + stops.
      newLeg =
        oldLeg
          { DJourneyLeg.legSearchId = Just newSearchId.getId,
            DJourneyLeg.multimodalSearchRequestId = Just newSearchId.getId,
            DJourneyLeg.legPricingId = Just stagingBooking.quoteId.getId,
            DJourneyLeg.duration = legDuration,
            DJourneyLeg.fromArrivalTime = Just boardingT,
            DJourneyLeg.fromDepartureTime = Just boardingT,
            DJourneyLeg.toArrivalTime = Just alightingT,
            DJourneyLeg.toDepartureTime = Just alightingT,
            DJourneyLeg.fromStopDetails = Just fromStopDetail,
            DJourneyLeg.toStopDetails = Just toStopDetail,
            DJourneyLeg.finalBoardedBusNumber = stagingBooking.vehicleNumber,
            DJourneyLeg.finalBoardedBusNumberSource = routeLiveInfo <&> \_ -> DJourneyLeg.UserSpotBooked,
            DJourneyLeg.finalBoardedDepotNo = routeLiveInfo >>= (.depot),
            DJourneyLeg.finalBoardedScheduleNo = routeLiveInfo >>= (.scheduleNo),
            DJourneyLeg.finalBoardedWaybillId = routeLiveInfo >>= (.waybillId),
            DJourneyLeg.finalBoardedBusServiceTierType = routeLiveInfo <&> (.serviceType),
            DJourneyLeg.userBookedBusServiceTierType = mbRouteStation >>= (.vehicleServiceTier) <&> (._type),
            DJourneyLeg.busConductorId = routeLiveInfo >>= (.busConductorId),
            DJourneyLeg.busDriverId = routeLiveInfo >>= (.busDriverId),
            DJourneyLeg.busTagNumber = routeLiveInfo >>= (.busTagNumber),
            DJourneyLeg.busVehicleVariant = routeLiveInfo >>= (.busVehicleVariant),
            DJourneyLeg.busLocationData = stagingBooking.busLocationData,
            DJourneyLeg.changedBusesInSequence = Nothing,
            DJourneyLeg.updatedAt = now
          }
      -- (2) route_details: in-place refresh -- timing + tracking always; route/stop identity to the NEW trip.
      -- These feed getLegRouteInfo -> LegRouteInfo (legStartTime/legEndTime, stop ETAs, tracking).
      mkNewRouteDetail rd =
        rd
          { DRouteDetails.routeCode = Just newRouteCode,
            DRouteDetails.routeGtfsId = mbRouteStation <&> (.code),
            DRouteDetails.routeShortName = mbRouteStation <&> (.shortName),
            DRouteDetails.routeLongName = mbRouteStation <&> (.longName),
            DRouteDetails.routeColorCode = mbRouteStation >>= (.color),
            DRouteDetails.routeColorName = mbRouteStation >>= (.color),
            DRouteDetails.agencyName = Just integratedBppConfig.agencyKey,
            DRouteDetails.agencyGtfsId = Just integratedBppConfig.feedKey,
            DRouteDetails.fromStopCode = Just newFromCode,
            DRouteDetails.toStopCode = Just newToCode,
            DRouteDetails.fromStopGtfsId = Just newFromCode,
            DRouteDetails.toStopGtfsId = Just newToCode,
            DRouteDetails.fromStopName = stagingBooking.fromStationName,
            DRouteDetails.toStopName = stagingBooking.toStationName,
            DRouteDetails.fromStopPlatformCode = fromStopPlatformCode,
            DRouteDetails.toStopPlatformCode = toStopPlatformCode,
            DRouteDetails.startLocationLat = maybe rd.startLocationLat (.lat) stagingBooking.fromStationPoint,
            DRouteDetails.startLocationLon = maybe rd.startLocationLon (.lon) stagingBooking.fromStationPoint,
            DRouteDetails.endLocationLat = maybe rd.endLocationLat (.lat) stagingBooking.toStationPoint,
            DRouteDetails.endLocationLon = maybe rd.endLocationLon (.lon) stagingBooking.toStationPoint,
            DRouteDetails.fromArrivalTime = Just boardingT,
            DRouteDetails.fromDepartureTime = Just boardingT,
            DRouteDetails.toArrivalTime = Just alightingT,
            DRouteDetails.toDepartureTime = Just alightingT,
            DRouteDetails.legStartTime = Just boardingT,
            DRouteDetails.legEndTime = Just alightingT,
            DRouteDetails.trackingStatus = Nothing,
            DRouteDetails.trackingStatusLastUpdatedAt = Just now,
            DRouteDetails.updatedAt = now
          }
      -- (3) journey row: start/end/duration and expiry reflect the new trip; a rescheduled trip is not over, so its status follows the new departure
      rescheduledStatus journey
        | journey.status `elem` [DJourney.CANCELLED, DJourney.FAILED, DJourney.EXPIRED] = journey.status
        | (mbRiderConfig >>= (.frfsKeepJourneyConfirmedUntilDeparture)) == Just True = DJourney.CONFIRMED
        | otherwise = DJourney.INPROGRESS
      writeNewJourney journey = do
        QJourney.updateTripTimesAndStatus (rescheduledStatus journey) (Just boardingT) (Just alightingT) (Just . Seconds . round $ diffUTCTime alightingT boardingT) journey.id
        whenJust mbNewExpiry (QJourney.updateJourneyExpiryTime journey.id)
      restoreJourney journey =
        QJourney.updateTripTimesAndStatus journey.status journey.startTime journey.endTime journey.estimatedDuration journey.id
  eWrite <-
    withTryCatch "FRFSReschedule:refreshJourneyLegDataOnReschedule:writes" $ do
      QJourneyLeg.updateByPrimaryKey newLeg
      forM_ oldRouteDetails (QRouteDetails.updateByPrimaryKey . mkNewRouteDetail)
      whenJust mbOldJourney writeNewJourney
  -- (4) invalidate the legSearchId -> journeyId cache for both the old and the new search (either outcome)
  let clearCaches = whenJust oldLeg.legSearchId CQJourneyLeg.clearCache >> CQJourneyLeg.clearCache newSearchId.getId
  case eWrite of
    Right () -> do
      clearCaches
      logInfo $ "FRFSReschedule:refreshJourneyLegDataOnReschedule done journeyLegId=" <> oldLeg.id.getId <> " newSearchId=" <> newSearchId.getId
    Left err -> do
      logError $ "FRFSReschedule:refreshJourneyLegDataOnReschedule write failed, restoring old leg/route/journey journeyLegId=" <> oldLeg.id.getId <> ": " <> show err
      -- Best-effort restore to the exact pre-refresh rows so the retained old booking stays coherent.
      void $
        withTryCatch "FRFSReschedule:refreshJourneyLegDataOnReschedule:restore" $ do
          QJourneyLeg.updateByPrimaryKey oldLeg
          forM_ oldRouteDetails QRouteDetails.updateByPrimaryKey
          whenJust mbOldJourney restoreJourney
      clearCaches
      throwError $ InternalError $ "refreshJourneyLegDataOnReschedule failed and old leg data was restored: " <> show err

isPastRescheduleWindow ::
  MonadFlow m =>
  DFRFSTicketBooking.FRFSTicketBooking ->
  Seconds ->
  m Bool
isPastRescheduleWindow booking maxRescheduleTimeAfterStart =
  case booking.startTime of
    Just startTime -> do
      now <- getCurrentTime
      pure $ now > addUTCTime (fromIntegral (getSeconds maxRescheduleTimeAfterStart)) startTime
    Nothing -> pure False

checkWithinOpsGraceWindow ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  DFRFSTicketBooking.FRFSTicketBooking ->
  Maybe Int ->
  m Bool
checkWithinOpsGraceWindow _ Nothing = pure False
checkWithinOpsGraceWindow booking (Just graceDays) = do
  now <- getCurrentTime
  riderConfig <-
    getConfig (RiderConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
      >>= fromMaybeM (RiderConfigNotFound booking.merchantOperatingCityId.getId)
  let tzDiff = secondsToNominalDiffTime riderConfig.timeDiffFromUtc
      travelDayLocal = Time.utctDay (Time.addUTCTime tzDiff (fromMaybe booking.validTill booking.startTime))
      lastAllowedDayLocal = Time.addDays (fromIntegral graceDays) travelDayLocal
      windowEndUtc = Time.addUTCTime (negate tzDiff) (Time.UTCTime (Time.addDays 1 lastAllowedDayLocal) 0)
  pure $ now < windowEndUtc

rescheduleLockKey :: Id DFRFSTicketBooking.FRFSTicketBooking -> Text
rescheduleLockKey bookingId = "FRFS:RESCHEDULE:LOCK:" <> bookingId.getId

withRescheduleLock :: (Redis.HedisFlow m r, MonadIO m, MonadMask m) => Id DFRFSTicketBooking.FRFSTicketBooking -> m a -> m a
withRescheduleLock bookingId action =
  Redis.withWaitAndLockRedis (rescheduleLockKey bookingId) 60 50000 action

-- | Mint a fresh internal search + fresh quote/quote-categories for the staging booking (copied from the
-- old ones with the new trip's searchId/validTill/vehicleNumber). The OLD quote/categories are left
-- untouched so the still-live old booking stays correct. Returns the fresh searchId, quote, and categories.
mkFreshSearchAndFreshQuote ::
  (ServiceFlow m r, HasShortDurationRetryCfg r c) =>
  DFRFSTicketBooking.FRFSTicketBooking ->
  DFRFSQuote.FRFSQuote ->
  Text ->
  DIBC.IntegratedBPPConfig ->
  Maybe Int ->
  m (Id DFRFSSearch.FRFSSearch, DFRFSQuote.FRFSQuote, [DFRFSQuoteCategory.FRFSQuoteCategory])
mkFreshSearchAndFreshQuote oldBooking oldQuote newTripId integratedBppConfig mbSearchTtlSec = do
  now <- getCurrentTime
  freshSearchId <- generateGUID
  freshQuoteId <- generateGUID
  oldQuoteCategories <- QFRFSQuoteCategory.findAllByQuoteId oldQuote.id
  let totalQty = sum (map (.selectedQuantity) oldQuoteCategories)
      validTill' = addUTCTime (maybe 30 intToNominalDiffTime mbSearchTtlSec) now
  let (waybillNo, _tripNo) = JourneyUtils.getWaybillNoAndTripNoFromTripId newTripId
  eMeta <- withTryCatch "FRFSReschedule:getWaybillMetadata" (OTPRest.getWaybillMetadata waybillNo integratedBppConfig)
  newVehicleNo <- case eMeta of
    Left err -> do
      logError $ "FRFSReschedule:mkFreshSearchAndFreshQuote failed to fetch waybill metadata for tripId=" <> newTripId <> ": " <> show err
      throwError $ InvalidRequest "Could not determine the vehicle for the selected trip, please try again"
    Right meta -> pure meta.vehicle_no
  let freshSearch =
        DFRFSSearch.FRFSSearch
          { busLocationData = [],
            clientBundleVersion = Nothing,
            clientSdkVersion = Nothing,
            cloudType = oldBooking.cloudType,
            fromStationAddress = oldBooking.fromStationAddress,
            fromStationCode = oldBooking.fromStationCode,
            fromStationName = oldBooking.fromStationName,
            fromStationPoint = oldBooking.fromStationPoint,
            hasApplicablePass = Nothing,
            enforceFRFSPass = Nothing,
            id = freshSearchId,
            integratedBppConfigId = oldBooking.integratedBppConfigId,
            isOnSearchReceived = Nothing,
            isSingleMode = oldBooking.isSingleMode,
            merchantId = oldBooking.merchantId,
            merchantOperatingCityId = oldBooking.merchantOperatingCityId,
            multimodalSearchRequestId = Nothing,
            onSearchFailed = Nothing,
            partnerOrgId = oldBooking.partnerOrgId,
            partnerOrgTransactionId = oldBooking.partnerOrgTransactionId,
            quantity = totalQty,
            recentLocationId = oldBooking.recentLocationId,
            riderId = oldBooking.riderId,
            routeCode = oldBooking.routeCode,
            searchAsParentStops = Nothing,
            toStationAddress = oldBooking.toStationAddress,
            toStationCode = oldBooking.toStationCode,
            toStationName = oldBooking.toStationName,
            toStationPoint = oldBooking.toStationPoint,
            validTill = Just validTill',
            vehicleNumber = Just newVehicleNo,
            vehicleType = oldBooking.vehicleType,
            createdAt = now,
            updatedAt = now
          }
  QFRFSSearch.create freshSearch
  let freshQuote =
        oldQuote
          { DFRFSQuote.id = freshQuoteId,
            DFRFSQuote.searchId = freshSearchId,
            DFRFSQuote.validTill = validTill',
            DFRFSQuote.vehicleNumber = Just newVehicleNo,
            DFRFSQuote.createdAt = now,
            DFRFSQuote.updatedAt = now
          }
  QFRFSQuote.create freshQuote
  freshCategories <-
    mapM
      ( \oldQc -> do
          newQcId <- generateGUID
          pure oldQc {DFRFSQuoteCategory.id = newQcId, DFRFSQuoteCategory.quoteId = freshQuoteId, DFRFSQuoteCategory.createdAt = now, DFRFSQuoteCategory.updatedAt = now}
      )
      oldQuoteCategories
  QFRFSQuoteCategory.createMany freshCategories
  logInfo $ "FRFSReschedule:mkFreshSearchAndFreshQuote oldBookingId=" <> oldBooking.id.getId <> " freshSearchId=" <> freshSearchId.getId <> " freshQuoteId=" <> freshQuoteId.getId
  pure (freshSearchId, freshQuote, freshCategories)

-- | Mint (and persist) a fresh internal search for the staging booking when the rider is moving to a
-- DIFFERENT boarding/alighting stop. Unlike 'mkFreshSearchAndFreshQuote' this does NOT copy the old quote:
-- the caller runs the real Direct search over this fresh search (which produces a genuine quote for the new
-- stops via on_search). Fields are derived from the old booking except the stations/route/point/name/address
-- (resolved for the new stops) and the vehicle number (from the selected trip's waybill). Returns the search.
mkFreshSearchForNewStops ::
  (ServiceFlow m r, HasShortDurationRetryCfg r c) =>
  DFRFSTicketBooking.FRFSTicketBooking ->
  DFRFSQuote.FRFSQuote ->
  Text -> -- new trip id (for vehicle + validTill)
  Text -> -- new boarding stop code
  Text -> -- new destination stop code
  Text -> -- new route code
  DIBC.IntegratedBPPConfig ->
  Maybe Int ->
  m DFRFSSearch.FRFSSearch
mkFreshSearchForNewStops oldBooking oldQuote newTripId newFromCode newToCode newRouteCode integratedBppConfig mbSearchTtlSec = do
  now <- getCurrentTime
  freshSearchId <- generateGUID
  oldQuoteCategories <- QFRFSQuoteCategory.findAllByQuoteId oldQuote.id
  let totalQty = sum (map (.selectedQuantity) oldQuoteCategories)
      validTill' = addUTCTime (maybe 30 intToNominalDiffTime mbSearchTtlSec) now
  newFromStation <- OTPRest.getStationByGtfsIdAndStopCode newFromCode integratedBppConfig >>= fromMaybeM (InvalidRequest $ "Invalid from station: " <> newFromCode)
  newToStation <- OTPRest.getStationByGtfsIdAndStopCode newToCode integratedBppConfig >>= fromMaybeM (InvalidRequest $ "Invalid to station: " <> newToCode)
  let (waybillNo, _tripNo) = JourneyUtils.getWaybillNoAndTripNoFromTripId newTripId
  eMeta <- withTryCatch "FRFSReschedule:getWaybillMetadata" (OTPRest.getWaybillMetadata waybillNo integratedBppConfig)
  newVehicleNo <- case eMeta of
    Left err -> do
      logError $ "FRFSReschedule:mkFreshSearchForNewStops failed to fetch waybill metadata for tripId=" <> newTripId <> ": " <> show err
      throwError $ InvalidRequest "Could not determine the vehicle for the selected trip, please try again"
    Right meta -> pure meta.vehicle_no
  let freshSearch =
        DFRFSSearch.FRFSSearch
          { busLocationData = [],
            clientBundleVersion = Nothing,
            clientSdkVersion = Nothing,
            cloudType = oldBooking.cloudType,
            fromStationAddress = newFromStation.address,
            fromStationCode = newFromStation.code,
            fromStationName = Just newFromStation.name,
            fromStationPoint = LatLong <$> newFromStation.lat <*> newFromStation.lon,
            hasApplicablePass = Nothing,
            enforceFRFSPass = Nothing,
            id = freshSearchId,
            integratedBppConfigId = oldBooking.integratedBppConfigId,
            isOnSearchReceived = Nothing,
            isSingleMode = oldBooking.isSingleMode,
            merchantId = oldBooking.merchantId,
            merchantOperatingCityId = oldBooking.merchantOperatingCityId,
            multimodalSearchRequestId = Nothing,
            onSearchFailed = Nothing,
            partnerOrgId = oldBooking.partnerOrgId,
            partnerOrgTransactionId = oldBooking.partnerOrgTransactionId,
            quantity = totalQty,
            recentLocationId = oldBooking.recentLocationId,
            riderId = oldBooking.riderId,
            routeCode = Just newRouteCode,
            searchAsParentStops = Nothing,
            toStationAddress = newToStation.address,
            toStationCode = newToStation.code,
            toStationName = Just newToStation.name,
            toStationPoint = LatLong <$> newToStation.lat <*> newToStation.lon,
            validTill = Just validTill',
            vehicleNumber = Just newVehicleNo,
            vehicleType = oldBooking.vehicleType,
            createdAt = now,
            updatedAt = now
          }
  QFRFSSearch.create freshSearch
  logInfo $ "FRFSReschedule:mkFreshSearchForNewStops oldBookingId=" <> oldBooking.id.getId <> " freshSearchId=" <> freshSearchId.getId <> " newFrom=" <> newFromCode <> " newTo=" <> newToCode <> " newRoute=" <> newRouteCode
  pure freshSearch

-- | Load-bearing: copy the new seats onto the reused payment's payment-category rows BEFORE the staging
-- confirm reads them (confirm resolves seats from findAllByPaymentId first). Matched 1:1 by category.
syncPaymentCategories ::
  (EsqDBFlow m r, MonadFlow m, CacheFlow m r) =>
  Id DFRFSTicketBookingPayment.FRFSTicketBookingPayment ->
  [DFRFSQuoteCategory.FRFSQuoteCategory] ->
  m ()
syncPaymentCategories paymentId updatedQuoteCategories = do
  now <- getCurrentTime
  paymentCategories <- QFRFSTicketBookingPaymentCategory.findAllByPaymentId paymentId
  forM_ paymentCategories $ \pc ->
    case find (\qc -> qc.category == pc.category) updatedQuoteCategories of
      Just qc ->
        QFRFSTicketBookingPaymentCategory.updateByPrimaryKey
          pc
            { DTBPC.seatIds = qc.seatIds,
              DTBPC.holdId = qc.holdId,
              DTBPC.seatLabels = qc.seatLabels,
              DTBPC.updatedAt = now
            }
      Nothing -> pure ()

completeReschedule ::
  (MonadFlow m, ServiceFlow m r, Redis.HedisFlow m r, HasBAPMetrics m r, HasFlowEnv m r '["maxNotificationShards" ::: Int]) =>
  Id DFRFSTicketBooking.FRFSTicketBooking ->
  Id DFRFSTicketBooking.FRFSTicketBooking ->
  Bool ->
  m ()
completeReschedule oldBookingId stagingBookingId isDashboard = do
  oldBooking <- QFRFSTicketBooking.findById oldBookingId >>= fromMaybeM (InvalidRequest "Old booking not found while completing reschedule")
  unless (oldBooking.status == DFRFSTicketBookingStatus.RESCHEDULED) $ do
    stagingBooking <- QFRFSTicketBooking.findById stagingBookingId >>= fromMaybeM (InvalidRequest "Staging booking not found while completing reschedule")
    now <- getCurrentTime
    -- Repoint the reused payment to the staging booking. A fully pass-covered reschedule has no payment
    -- row (the pass funded it), so there is nothing to repoint.
    mbPayment <- QFRFSTicketBookingPayment.findTicketBookingPayment stagingBooking
    whenJust mbPayment $ \payment ->
      QFRFSTicketBookingPayment.updateByPrimaryKey
        payment
          { DFRFSTicketBookingPayment.frfsTicketBookingId = stagingBookingId,
            DFRFSTicketBookingPayment.updatedAt = now
          }
    let negatePrice p = modifyPrice p negate
    oldRecons <- QFRFSRecon.findAllByFrfsTicketBookingId oldBookingId
    forM_ oldRecons $ \recon -> do
      reversalId <- generateGUID
      QFRFSRecon.create
        recon
          { DFRFSRecon.id = reversalId,
            DFRFSRecon.buyerFinderFee = negatePrice recon.buyerFinderFee,
            DFRFSRecon.fare = negatePrice recon.fare,
            DFRFSRecon.settlementAmount = negatePrice recon.settlementAmount,
            DFRFSRecon.totalOrderValue = negatePrice recon.totalOrderValue,
            DFRFSRecon.differenceAmount = negatePrice <$> recon.differenceAmount,
            DFRFSRecon.reconStatus = Just DFRFSRecon.PENDING,
            DFRFSRecon.settlementDate = Nothing,
            DFRFSRecon.settlementReferenceNumber = Nothing,
            DFRFSRecon.message = Just "RESCHEDULE_REVERSAL",
            DFRFSRecon.ticketStatus = Just DFRFSTicketStatus.RESCHEDULED,
            DFRFSRecon.date = show now,
            DFRFSRecon.time = show now,
            DFRFSRecon.createdAt = now,
            DFRFSRecon.updatedAt = now
          }
    void $ CQP.clearPSCache oldBooking.riderId
    oldQuoteCategories <- QFRFSQuoteCategory.findAllByQuoteId oldBooking.quoteId
    let oldSeatIds = concat (mapMaybe (.seatIds) oldQuoteCategories)
    case (oldBooking.tripId, oldBooking.fromStopIdx, oldBooking.toStopIdx) of
      (Just tripId, Just fromIdx, Just toIdx)
        | not (null oldSeatIds) -> SeatBooking.releaseConfirmedSeats tripId oldSeatIds fromIdx toIdx
      _ -> pure ()
    -- Commit marker (MUST stay last): finalize the old booking + its tickets only after the payment/recon
    -- migration and seat release above have all succeeded. The guard at the top keys on this RESCHEDULED
    -- status, so a retry after any partial failure re-runs every idempotent step above and lands here once.
    void $ QTicket.updateAllStatusByBookingId DFRFSTicketStatus.RESCHEDULED oldBookingId
    void $ FRFSUtils.markFRFSBookingStatus DFRFSTicketBookingStatus.RESCHEDULED "reschedule_completed" oldBooking
    whenJust oldBooking.overrideAppliedEntityId $ \entityId ->
      void . withTryCatch "completeReschedule:replaceTickets" $
        QPurchasedPassPayment.findByPrimaryKey (Id entityId) >>= \case
          Nothing -> logWarning $ "FRFSReschedule:completeReschedule pass payment not found, ticket statistics not moved paymentId=" <> entityId
          Just passPayment -> do
            oldDay <- FRFSPassOverride.bookingTripDay oldBooking
            newDay <- FRFSPassOverride.bookingTripDay stagingBooking
            oldQuantity <- FRFSPassOverride.ticketQuantityForBooking oldBooking
            newQuantity <- FRFSPassOverride.ticketQuantityForBooking stagingBooking
            FRFSPassTicketStatistics.replaceTickets
              passPayment
              oldDay
              (FRFSPassTicketStatistics.bookingUsage oldBooking oldQuantity)
              newDay
              (FRFSPassTicketStatistics.bookingUsage stagingBooking newQuantity)
    logInfo $ "FRFSReschedule:completeReschedule committed oldBookingId=" <> oldBookingId.getId <> " stagingBookingId=" <> stagingBookingId.getId
    when isDashboard $
      void . withTryCatch "completeReschedule:notifyOps" $ Notify.notifyFrfsRescheduledByOps oldBooking stagingBooking
  whenJust oldBooking.overrideAppliedEntityId $ \entityId -> do
    void . withTryCatch "completeReschedule:releaseWindow" $ do
      mbRider <- QPerson.findById oldBooking.riderId
      whenJust mbRider $ \rider ->
        FRFSPassOverride.releaseBookedTrip rider (Id entityId) oldBookingId.getId
          (fromMaybe oldBooking.createdAt oldBooking.startTime)
    void . withTryCatch "completeReschedule:migrateDebitMarker" $ do
      mbStaging <- QFRFSTicketBooking.findById stagingBookingId
      whenJust mbStaging $ \staging ->
        FRFSPassOverride.migrateTripDebitMarker oldBooking.searchId staging.searchId

rollbackFailedReschedule ::
  (MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r, HasBAPMetrics m r) =>
  Id DFRFSTicketBooking.FRFSTicketBooking ->
  m ()
rollbackFailedReschedule stagingBookingId = do
  stagingBooking <- QFRFSTicketBooking.findById stagingBookingId >>= fromMaybeM (InvalidRequest "Staging booking not found while rolling back reschedule")
  -- Release the staging booking's seats. If it already reached CONFIRMED, onConfirm converted the hold to a
  -- confirmed reservation (hold meta deleted, seat bits retained) -- so releaseHold would be a no-op and the
  -- seat would leak; release the confirmed seats instead. Otherwise the seats are still held, so drop the hold.
  if stagingBooking.status == DFRFSTicketBookingStatus.CONFIRMED
    then do
      stagingCats <- QFRFSQuoteCategory.findAllByQuoteId stagingBooking.quoteId
      let stagingSeatIds = concat (mapMaybe (.seatIds) stagingCats)
      case (stagingBooking.tripId, stagingBooking.fromStopIdx, stagingBooking.toStopIdx) of
        (Just tripId, Just fromIdx, Just toIdx)
          | not (null stagingSeatIds) -> SeatBooking.releaseConfirmedSeats tripId stagingSeatIds fromIdx toIdx
        _ -> pure ()
    else whenJust ((,) <$> stagingBooking.tripId <*> stagingBooking.holdId) $ \(tripId, holdId) ->
      SeatBooking.releaseHold tripId holdId
  whenJust stagingBooking.parentBookingId $ \oldBookingId -> do
    mbOldBooking <- QFRFSTicketBooking.findById oldBookingId
    whenJust mbOldBooking $ \oldBooking -> do
      mbOldPayment <- QFRFSTicketBookingPayment.findTicketBookingPayment oldBooking
      whenJust mbOldPayment $ \oldPayment -> do
        oldQuoteCategories <- QFRFSQuoteCategory.findAllByQuoteId oldBooking.quoteId
        syncPaymentCategories oldPayment.id oldQuoteCategories
  void $ FRFSUtils.markFRFSBookingStatus DFRFSTicketBookingStatus.FAILED "reschedule_rollback" stagingBooking
  whenJust stagingBooking.overrideAppliedEntityId $ \entityId -> do
    mbRider <- QPerson.findById stagingBooking.riderId
    whenJust mbRider $ \rider ->
      FRFSPassOverride.releaseBookedTrip rider (Id entityId) stagingBookingId.getId
        (fromMaybe stagingBooking.createdAt stagingBooking.startTime)
  logInfo $ "FRFSReschedule:rollbackFailedReschedule stagingBookingId=" <> stagingBookingId.getId
