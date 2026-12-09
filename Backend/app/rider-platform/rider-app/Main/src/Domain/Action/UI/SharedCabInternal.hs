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
import Data.Maybe (listToMaybe)
import qualified Data.Text as T
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.BookingCancellationReason as DBCR
import qualified Domain.Types.BookingStatus as DRB
import qualified Domain.Types.IntegratedBPPConfig as DIBC
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.RideStatus as DRide
import qualified Domain.Types.RouteStopMapping as DRSM
import qualified Domain.Types.SharedCabSession as View
import qualified Environment
import EulerHS.Prelude hiding (id)
import Kernel.External.Encryption (decrypt)
import Kernel.External.Maps.Types (LatLong (..))
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import qualified SharedLogic.IntegratedBPPConfig as SIBC
import qualified SharedLogic.SharedCab.Config as Config
import qualified SharedLogic.SharedCab.Demand as Demand
import SharedLogic.SharedCab.LegState (isSharedCabAgency)
import qualified SharedLogic.SharedRoute.Seats as Seats
import qualified Storage.CachedQueries.IntegratedBPPConfig as CQIBC
import qualified Storage.CachedQueries.OTPRest.OTPRest as OTPRest
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.PersonExtra as QPersonExtra
import qualified Storage.Queries.Ride as QRide
import Tools.Error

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

-- | The seats of a shared-route run, for the driver platform's ride screen and its verbs on them: every rider booking
-- on the run's ride (SharedLogic.SharedRoute.Seats), with where each one boards and alights (the stop codes of their
-- pickup and drop), where they stand and their fare. Cancelled seats are off the list.
getSharedCabRidePassengers :: Text -> Maybe Text -> Environment.Flow [API.SharedRunPassenger]
getSharedCabRidePassengers rideId mbToken = do
  checkToken mbToken
  seats <- runSeats (Id rideId)
  persons <- QPersonExtra.findAllByIds (map ((.riderId) . snd) seats)
  forM seats $ \(ride, seat) -> do
    let mbPerson = find ((== seat.riderId) . (.id)) persons
    mobileNumber <- maybe (pure Nothing) (mapM decrypt . (.mobileNumber)) mbPerson
    pure
      API.SharedRunPassenger
        { ticketBookingId = seat.id.getId,
          firstName = fromMaybe "Rider" (mbPerson >>= (.firstName) >>= listToMaybe . T.words),
          seats = 1,
          boardStopCode = fromMaybe "" (Seats.stopCodeOf (Seats.seatPickup seat)),
          dropStopCode = fromMaybe "" (Seats.seatDrop seat >>= Seats.stopCodeOf),
          boarded = ride.status == DRide.INPROGRESS,
          dropped = ride.status == DRide.COMPLETED,
          fare = seat.estimatedFare.amount,
          mobileNumber,
          mobileCountryCode = mbPerson >>= (.mobileCountryCode)
        }

-- | The seats on this ride of the run that did not leave it: each seat's ride on the run's BPP ride with its booking.
runSeats :: Id DRide.BPPRide -> Environment.Flow [(DRide.Ride, DRB.Booking)]
runSeats bppRideId =
  filter (\(ride, seat) -> ride.status /= DRide.CANCELLED && (seat.status == DRB.COMPLETED || not (Seats.seatEnded seat.status))) <$> Seats.ridesOnRun bppRideId

getSharedCabSession :: Maybe Text -> Text -> Text -> Text -> Maybe Text -> Environment.Flow View.SharedCabSession
getSharedCabSession mbRideId _agencyId _driver _plate mbToken = do
  checkToken mbToken
  rideId <- mbRideId & fromMaybeM (InvalidRequest "rideId is required")
  runSessionView (Id rideId)

-- | A shared-route run in the session's shape. The run is the driver platform's ride and its passengers the seats on it,
-- each shown at the stops it boards and alights; the dropped seats are off the rider list but their fares, with those
-- on board, are the trip earnings the run's fare reads. Nothing of a cab's live state applies (no offers, walk-ups,
-- demand, fix or check-in). The route and stops are the run's, kept once under the run's key (the seats' item id).
runSessionView :: Id DRide.BPPRide -> Environment.Flow View.SharedCabSession
runSessionView bppRideId = do
  seats <- runSeats bppRideId
  stops <- maybe (pure []) (Seats.runStops . snd) (listToMaybe seats)
  persons <- QPersonExtra.findAllByIds (map ((.riderId) . snd) seats)
  let live = [(ride, seat) | (ride, seat) <- seats, ride.status /= DRide.COMPLETED]
      carried = [seat.estimatedFare.amount | (ride, seat) <- seats, ride.status `elem` [DRide.INPROGRESS, DRide.COMPLETED]]
      stopName stop = fromMaybe (fromMaybe "" (Seats.stopCodeOf stop)) (stop.address.title <|> stop.address.area)
      riderOf (ride, seat) =
        let pickup = Seats.seatPickup seat
            mbDrop = Seats.seatDrop seat
         in View.SharedCabRider
              { bookingId = seat.id.getId,
                firstName = fromMaybe "Rider" (find ((== seat.riderId) . (.id)) persons >>= (.firstName) >>= listToMaybe . T.words),
                seats = 1,
                boardStop = stopName pickup,
                dropStop = maybe "" stopName mbDrop,
                fare = seat.estimatedFare.amount,
                riderStatus = if ride.status == DRide.INPROGRESS then View.BOARDED else View.ARRIVING,
                minutesAway = Nothing,
                expiresAt = Nothing,
                chatChannelId = Nothing,
                callable = True,
                callNumber = Nothing,
                riderRating = Nothing,
                boardStopAddress = pickup.address.street <|> pickup.address.area,
                dropStopAddress = mbDrop >>= (\d -> d.address.street <|> d.address.area),
                distanceMeters = Nothing,
                boardStopCode = fromMaybe "" (Seats.stopCodeOf pickup),
                dropStopCode = fromMaybe "" (mbDrop >>= Seats.stopCodeOf)
              }
      routeOf = case stops of
        [] -> View.SessionRoute {code = "", name = "", direction = "", nextStops = [], nextStopCodes = [], nextStopEtas = Just []}
        _ ->
          View.SessionRoute
            { code = maybe "" (.bppEstimateId) (snd <$> listToMaybe seats),
              name = maybe "" stopName (listToMaybe (reverse stops)),
              direction = maybe "" stopName (listToMaybe (reverse stops)),
              nextStops = map stopName stops,
              nextStopCodes = map (fromMaybe "" . Seats.stopCodeOf) stops,
              nextStopEtas = Just [View.NextStop {code = fromMaybe "" (Seats.stopCodeOf st), name = stopName st, etaSec = Nothing} | st <- stops]
            }
  pure
    View.SharedCabSession
      { route = routeOf,
        tripId = bppRideId.getId,
        gtfsId = "",
        queuedRoute = Nothing,
        status = View.ACTIVE,
        pauseReason = Nothing,
        movement = View.SessionMovementMoving,
        capacity = length live,
        walkupCount = 0,
        available = 0,
        version = 0,
        riders = map riderOf live,
        stops = [sessionStopOf (fromMaybe "" (Seats.stopCodeOf st)) (stopName st) (LatLong st.lat st.lon) | st <- stops],
        shapePolyline = Nothing,
        vehicle = Nothing,
        tripEarnings = if null carried then Nothing else Just (sum carried)
      }

-- | The driver's verb on one seat of their run: boarding (with the seat's own ride OTP when the driver asks it), a
-- no-show, a drop. The seat moves as a ride does (SharedLogic.SharedRoute.Seats); the run's session follows.
postSharedCabBookingOperations :: Id DRB.Booking -> Maybe Text -> API.SharedCabBookingOperationReq -> Environment.Flow View.SharedCabSession
postSharedCabBookingOperations bookingId mbToken req = do
  checkToken mbToken
  seat <- QRB.findById bookingId >>= fromMaybeM (BookingDoesNotExist bookingId.getId)
  unless (Seats.isSeat seat) $ throwError (InvalidRequest $ "Booking " <> bookingId.getId <> " is not a seat on a shared-route run")
  ride <- QRide.findActiveByRBId seat.id >>= fromMaybeM (InvalidRequest $ "Seat " <> bookingId.getId <> " has no ride on a run yet")
  case req.operation of
    API.BOARDED_WITHOUT_CODE -> board seat ride
    API.BOARDED_WITH_OTP -> do
      otp <- req.otp & fromMaybeM (InvalidRequest "otp is required to board with OTP")
      unless (otp == ride.otp) $ throwError (InvalidRequest "The code does not match this rider's ride OTP")
      board seat ride
    API.NO_SHOW
      | ride.status == DRide.INPROGRESS -> throwError (InvalidRequest $ "Seat " <> bookingId.getId <> " has already boarded")
      | otherwise -> Seats.noShowSeat seat (Just ride) DBCR.ByDriver
    API.DROPPED
      | ride.status /= DRide.INPROGRESS -> throwError (InvalidRequest $ "Seat " <> bookingId.getId <> " has not boarded")
      | otherwise -> Seats.dropSeat seat ride
  runSessionView ride.bppRideId
  where
    board seat ride
      | ride.status == DRide.INPROGRESS = pure ()
      | ride.status `elem` [DRide.NEW, DRide.UPCOMING] = Seats.boardSeat seat ride
      | otherwise = throwError (InvalidRequest $ "Seat " <> seat.id.getId <> " cannot board: its ride is " <> show ride.status)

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
