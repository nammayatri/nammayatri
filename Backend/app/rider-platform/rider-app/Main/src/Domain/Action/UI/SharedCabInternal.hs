module Domain.Action.UI.SharedCabInternal
  ( getSharedCabNearbyDemand,
    getSharedCabRidePassengers,
    getSharedCabSession,
    postSharedCabBookingOperations,
    sharedCabEnabled,
  )
where

import qualified API.Types.UI.SharedCabInternal as API
import qualified BecknV2.OnDemand.Enums as Enums
import Data.List (lookup)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import qualified Data.Text as T
import qualified Domain.Types.FRFSTicketBooking as DFTB
import qualified Domain.Types.FRFSTicketBookingStatus as DFRFSTicketBookingStatus
import qualified Domain.Types.FRFSTicketStatus as DFRFSTicket
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.Journey as DJourney
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.RouteStopMapping as DRSM
import qualified Domain.Types.SharedCabSession as View
import qualified Domain.Types.SharedRoute as DSharedRoute
import qualified Environment
import EulerHS.Prelude hiding (id)
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import SharedLogic.FRFSCancelJourney (endJourneyIfOnlyTransitLeg)
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import qualified SharedLogic.SharedCab.Booking as Booking
import qualified SharedLogic.SharedCab.Config as Config
import qualified SharedLogic.SharedCab.Demand as Demand
import SharedLogic.SharedCab.LegState (isSharedCabAgency)
import SharedLogic.SharedCab.Lts (CabTrack (..), aheadStopCodes, isFreshPosition, nextStopCode, readRoutePosition)
import qualified SharedLogic.SharedRoute.Manifest as Manifest
import qualified Storage.CachedQueries.IntegratedBPPConfig as CQIBC
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.FRFSTicket as QFRFSTicket
import qualified Storage.Queries.FRFSTicketBooking as QFRFSTicketBooking
import qualified Storage.Queries.PersonExtra as QPersonExtra
import Tools.Error
import qualified Tools.Fields as Fields

checkToken :: Maybe Text -> Environment.Flow ()
checkToken mbToken = do
  internalAPIKey <- asks (.internalAPIKey)
  unless (Just internalAPIKey == mbToken) $
    throwError $ AuthBlocked "Invalid BPP internal api key"

getIntegratedBppConfig :: Id DIBC.IntegratedBPPConfig -> Environment.Flow DIBC.IntegratedBPPConfig
getIntegratedBppConfig ibcId = CQIBC.findById ibcId >>= fromMaybeM IntegratedBPPConfigNotFound

-- | The driver's identifier for its city config. IBC ids are per-DB UUIDs and never mirrored, so the driver app sends
-- integrated_bpp_config.agency_key, the GTFS agency gtfsId of the shared-cab feed ("<feed>:SHARED_CAB").
getIntegratedBppConfigByAgency :: Text -> Environment.Flow DIBC.IntegratedBPPConfig
getIntegratedBppConfigByAgency agencyId =
  SIBC.findSharedCabConfig agencyId DIBC.APPLICATION

routeStops :: DIBC.IntegratedBPPConfig -> Text -> Environment.Flow [DRSM.RouteStopMapping]
routeStops integratedBppConfig code = sortOn (.sequenceNum) <$> OTPRest.getRouteStopMappingByRouteCode code integratedBppConfig

routeDirection :: [DRSM.RouteStopMapping] -> Text
routeDirection = maybe "" (.stopName) . listToMaybe . reverse

getSharedCabNearbyDemand :: Maybe Text -> Maybe Text -> Text -> Double -> Double -> Maybe Text -> Environment.Flow [API.NearbyStandDemand]
getSharedCabNearbyDemand mbRouteCodes mbVehicleNumber agencyId latitude longitude mbToken = do
  checkToken mbToken
  integratedBppConfig <- getIntegratedBppConfigByAgency agencyId
  let cityId = integratedBppConfig.merchantOperatingCityId
  cfg <- Config.getTunables cityId
  whenJust mbVehicleNumber $ fork "sharedCabSessionSeen" . Demand.markSessionSeen cfg cityId.getId
  stands <- case filter (not . T.null) . map T.strip . T.splitOn "," <$> mbRouteCodes of
    Just routeCodes@(_ : _) -> do
      stops <- concat <$> mapM (routeStops integratedBppConfig) routeCodes
      Demand.routeStandDemand cityId.getId [(stop.stopCode, stop.stopPoint) | stop <- stops]
    _ -> Demand.nearbyStandDemand cfg cityId.getId (LatLong latitude longitude)
  pure [API.NearbyStandDemand {stopCode = s.stopCode, lat = s.point.lat, lon = s.point.lon, searching = s.searching} | s <- stands]

getSharedCabRidePassengers :: Text -> Maybe Text -> Environment.Flow [API.SharedRunPassenger]
getSharedCabRidePassengers rideId mbToken = do
  checkToken mbToken
  bookings <- QFRFSTicketBooking.findAllByRideIdAndStatuses (Just rideId) passengerStatuses
  if null bookings
    then pure []
    else do
      fork "sharedRunDropArrived" (dropArrivedRiders bookings)
      tickets <- QFRFSTicket.findAllByTicketBookingIds (map (.id) bookings)
      let statusByBooking = Map.fromList [(t.frfsTicketBookingId, t.status) | t <- tickets]
      persons <- QPersonExtra.findAllByIds (map (.riderId) bookings)
      parties <- Booking.partySizes bookings
      pure
        [ API.SharedRunPassenger
            { ticketBookingId = b.id.getId,
              firstName = riderFirstName persons b,
              seats = Booking.bookingSeats (Booking.partyOf parties b) (maybeToList mbStatus),
              boardStopCode = b.fromStationCode,
              dropStopCode = b.toStationCode,
              boarded = mbStatus == Just DFRFSTicket.INPROGRESS,
              fare = b.totalPrice.amount
            }
          | b <- bookings,
            let mbStatus = Map.lookup b.id statusByBooking
        ]

passengerStatuses :: [DFRFSTicketBookingStatus.FRFSTicketBookingStatus]
passengerStatuses = [DFRFSTicketBookingStatus.CONFIRMED]

riderFirstName :: [DP.Person] -> DFTB.FRFSTicketBooking -> Text
riderFirstName persons b = fromMaybe "Rider" $ listToMaybe [w | p <- persons, p.id == b.riderId, Just n <- [p.firstName], w <- T.words n]

-- | A shared-route run's passengers in the session's shape, read by the driver platform's run; a shared cab has no session here.
getSharedCabSession :: Maybe Text -> Text -> Text -> Text -> Maybe Text -> Environment.Flow View.SharedCabSession
getSharedCabSession mbRideId _agencyId _driver _plate mbToken = do
  checkToken mbToken
  rideId <- mbRideId & fromMaybeM (InvalidRequest "rideId is required")
  runSessionView rideId

-- | A shared-route run in the session's shape. The run is the driver platform's ride and its passengers the CONFIRMED
-- bookings placed on it, each shown at the stops it boards and alights; the dropped and no-show ones are off the rider list
-- but the boarded fares, dropped included, are the trip earnings the run's fare reads. Nothing of a cab's live state
-- applies (no offers, walk-ups, demand, fix or check-in). The route and stops come from the first passenger's booking,
-- as nothing else on this side names the run's route; an empty run shows none.
runSessionView :: Text -> Environment.Flow View.SharedCabSession
runSessionView rideId = do
  passengers <- Manifest.runPassengers rideId
  let live = [p | p <- passengers, p.state `elem` [DSharedRoute.WAITING, DSharedRoute.BOARDED]]
      carried = [p.booking.totalPrice.amount | p <- passengers, p.state `elem` [DSharedRoute.BOARDED, DSharedRoute.DROPPED]]
  (route, stops, addresses, feedKey) <- case [(p.booking, code) | p <- passengers, Just code <- [p.booking.routeCode]] of
    (booking, code) : _ -> do
      integratedBppConfig <- getIntegratedBppConfig booking.integratedBppConfigId
      route <- sessionRoute integratedBppConfig code
      stops <- routeStops integratedBppConfig code
      addresses <- Booking.stopAddresses integratedBppConfig.merchantOperatingCityId (map (.stopCode) stops)
      pure (route, stops, addresses, integratedBppConfig.feedKey)
    [] -> pure (View.SessionRoute {code = "", name = "", direction = "", nextStops = [], nextStopCodes = [], nextStopEtas = Just []}, [], Map.empty, "")
  let names = [(st.stopCode, st.stopName) | st <- stops]
      nameOf code = fromMaybe code (lookup code names)
      riderOf p =
        View.SharedCabRider
          { bookingId = p.booking.id.getId,
            firstName = p.firstName,
            seats = length p.tickets,
            boardStop = nameOf p.booking.fromStationCode,
            dropStop = nameOf p.booking.toStationCode,
            fare = p.booking.totalPrice.amount,
            riderStatus = if p.state == DSharedRoute.BOARDED then View.BOARDED else View.ARRIVING,
            minutesAway = Nothing,
            expiresAt = Nothing,
            chatChannelId = Nothing,
            callable = False,
            callNumber = Nothing,
            riderRating = Nothing,
            boardStopAddress = Map.lookup p.booking.fromStationCode addresses,
            dropStopAddress = Map.lookup p.booking.toStationCode addresses,
            distanceMeters = Nothing,
            boardStopCode = p.booking.fromStationCode,
            dropStopCode = p.booking.toStationCode
          }
      riders = map riderOf live
  pure
    View.SharedCabSession
      { route,
        tripId = rideId,
        gtfsId = feedKey,
        queuedRoute = Nothing,
        status = View.ACTIVE,
        pauseReason = Nothing,
        movement = View.SessionMovementMoving,
        capacity = sum (map (.seats) riders),
        walkupCount = 0,
        available = 0,
        version = 0,
        riders,
        stops = [sessionStopOf st.stopCode st.stopName st.stopPoint | st <- stops],
        shapePolyline = Nothing,
        vehicle = Nothing,
        tripEarnings = if null carried then Nothing else Just (sum carried)
      }

postSharedCabBookingOperations :: Id DFTB.FRFSTicketBooking -> Maybe Text -> API.SharedCabBookingOperationReq -> Environment.Flow View.SharedCabSession
postSharedCabBookingOperations bookingId mbToken req = do
  checkToken mbToken
  booking <- QFRFSTicketBooking.findById bookingId >>= fromMaybeM (InvalidRequest "Booking not found")
  rideId <- booking.rideId & fromMaybeM (InvalidRequest "Booking is not on a shared-route run")
  action <- case req.operation of
    API.BOARDED_WITHOUT_CODE -> pure (Manifest.Board Nothing)
    API.BOARDED_WITH_OTP -> Manifest.Board . Just <$> (req.otp & fromMaybeM (InvalidRequest "otp is required to board with OTP"))
    API.NO_SHOW -> pure Manifest.NoShow
    API.DROPPED -> pure Manifest.Drop
  Manifest.applyRunAction rideId booking action req.vehicleNumber
  runSessionView rideId

sessionRoute :: DIBC.IntegratedBPPConfig -> Text -> Environment.Flow View.SessionRoute
sessionRoute integratedBppConfig code = do
  mbRoute <- OTPRest.getRouteByRouteId integratedBppConfig code
  stops <- routeStops integratedBppConfig code
  pure
    View.SessionRoute
      { code,
        name = maybe code (.longName) mbRoute,
        direction = routeDirection stops,
        nextStops = map (.stopName) stops,
        nextStopCodes = map (.stopCode) stops,
        nextStopEtas = Just [View.NextStop {code = st.stopCode, name = st.stopName, etaSec = Nothing} | st <- stops]
      }

sessionStopOf :: Text -> Text -> LatLong -> View.SessionStop
sessionStopOf code name point = View.SessionStop {code, name, lat = point.lat, lon = point.lon}

sharedCabEnabled :: (MonadFlow m, EsqDBFlow m r, CacheFlow m r) => Id DMOC.MerchantOperatingCity -> m Bool
sharedCabEnabled cityId = do
  configs <- SIBC.findAllIntegratedBPPConfig cityId Enums.BUS DIBC.APPLICATION
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = cityId.getId}) Nothing
  pure $ any (isSharedCabAgency . (.agencyKey)) configs && (riderConfig >>= (.sharedCabConfig) >>= (.enabled)) /= Just False

dropArrivedRiders :: [DFTB.FRFSTicketBooking] -> Environment.Flow ()
dropArrivedRiders bookings =
  whenJust (listToMaybe [(run, routeCode, plate) | run <- bookings, Just routeCode <- [run.routeCode], Just plate <- [run.vehicleNumber]]) $ \(run, routeCode, plate) -> do
    cfg <- Config.getTunables run.merchantOperatingCityId
    now <- getCurrentTime
    mbTrack <- mfilter (isFreshPosition now cfg.ltsMaxAgeSec) <$> readRoutePosition run.integratedBppConfigId routeCode plate
    whenJust mbTrack $ \track -> whenJust (nextStopCode track) $ \nextStop -> do
      let ahead = aheadStopCodes track
          reached stop = stop `notElem` ahead || (stop == nextStop && track.onStop == Just True)
      forM_ (filter (reached . (.toStationCode)) bookings) markDropped

markDropped :: DFTB.FRFSTicketBooking -> Environment.Flow ()
markDropped booking = do
  rideOver <- Booking.withBookingLock booking.id $ do
    tickets <- QFRFSTicket.findAllByTicketBookingId booking.id
    let droppable = filter ((== DFRFSTicket.INPROGRESS) . (.status)) tickets
    forM_ droppable $ \ticket ->
      QFRFSTicket.updateStatusByTBookingIdAndTicketNumber DFRFSTicket.USED ticket.scannedByVehicleNumber booking.id ticket.ticketNumber
    pure $ not (null droppable) && notElem DFRFSTicket.ACTIVE (map (.status) tickets)
  when rideOver $
    withTryCatch "sharedCab:markDropped:endJourney" (endJourneyIfOnlyTransitLeg DJourney.FEEDBACK_PENDING booking.searchId.getId)
      >>= either (\e -> logError $ "shared-cab journey not ended for dropped booking " <> booking.id.getId <> ": " <> show e) pure
