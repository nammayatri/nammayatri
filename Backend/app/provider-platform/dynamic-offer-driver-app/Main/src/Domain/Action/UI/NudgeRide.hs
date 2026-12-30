module Domain.Action.UI.NudgeRide
  ( postNudgeRideRespond,
    postNudgeRideNudgeRideIdNudgeEvent,
    getNudgeRideActive,
    endNudgeRide,
    endNudgeRideForAutoAssign,
    NudgeEndMode (..),
  )
where

import qualified API.Types.UI.NudgeRide as API
import Data.List.NonEmpty (nonEmpty)
import qualified Domain.Action.UI.Ride.Common as RideCommon
import qualified Domain.Types.Booking as DBooking
import Domain.Types.DriverInformation (onNudgeRide, onRide)
import Domain.Types.Merchant
import Domain.Types.MerchantOperatingCity
import Domain.Types.Person
import qualified Domain.Types.Ride as DRide
import Environment
import Kernel.External.Maps as Maps
import Kernel.External.Types (ServiceFlow)
import qualified Kernel.External.Types as KET
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.APISuccess
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified Lib.LocationUpdates.Internal as LocUpdInternal
import qualified Lib.Payment.Storage.Beam.BeamFlow as PaymentBeamFlow
import qualified SharedLogic.External.LocationTrackingService.Flow as LF
import qualified SharedLogic.External.LocationTrackingService.Types as LTS
import SharedLogic.Finance.PostActions (PostActionsEnv)
import qualified SharedLogic.NudgeRide as NudgeRide
import qualified SharedLogic.NudgeRide.Payout as NudgePayout
import Storage.Beam.Finance ()
import Storage.Beam.Payment ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.Vehicle as QVeh
import Tools.Error
import qualified Tools.Maps as TMaps

data NudgeEndMode
  = NudgeEndWithPoint LatLong
  | NudgeEndWithoutPoint

type BaseNudgeRideConstraints m r =
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    CoreMetrics m,
    EncFlow m r,
    Redis.HedisLTSFlowEnv r,
    Redis.HedisFlow m r,
    LTS.HasLocationService m r,
    HasRequestId r,
    Finance.HasActorInfo m r,
    FinanceBeamFlow.BeamFlow m r,
    PaymentBeamFlow.BeamFlow m r,
    PostActionsEnv r
  )

type EndNudgeRideConstraints m r =
  ( BaseNudgeRideConstraints m r,
    ServiceFlow m r,
    HasFlowEnv m r '["snapToRoadSnippetThreshold" ::: HighPrecMeters],
    HasFlowEnv m r '["droppedPointsThreshold" ::: HighPrecMeters],
    HasFlowEnv m r '["osrmMatchThreshold" ::: HighPrecMeters],
    HasFlowEnv m r '["maxStraightLineRectificationThreshold" ::: HighPrecMeters]
  )

-- | Snap callback: given a list of waypoints, return the updated ride.
-- Pass `\_ -> pure ride` to skip snap-to-road entirely.
type SnapAction m = [LatLong] -> m DRide.Ride

nudgeSnapAction ::
  EndNudgeRideConstraints m r =>
  DBooking.Booking ->
  DRide.Ride ->
  SnapAction m
nudgeSnapAction booking ride locs = do
  snapResult <-
    try @_ @SomeException $
      TMaps.snapToRoadWithFallback Nothing booking.providerId booking.merchantOperatingCityId
        False
        (Just ride.id.getId)
        Maps.SnapToRoadReq {points = locs, distanceUnit = Meter, calculateDistanceFrom = Nothing}
  case snapResult of
    Left err -> logWarning ("nudge snap failed for " <> ride.id.getId <> ": " <> show err) >> pure ride
    Right (_, Left snapErr) -> logWarning ("nudge snap failed for " <> ride.id.getId <> ": " <> show snapErr) >> pure ride
    Right (_, Right resp) -> do
      let newDist = ride.traveledDistance + resp.distance
      QRide.updateTraveledDistanceByRideId ride.id newDist
      pure ride {DRide.traveledDistance = newDist}

endNudgeRide ::
  (BaseNudgeRideConstraints m r, HasShortDurationRetryCfg r c) =>
  SnapAction m ->
  Id Person ->
  DRide.Ride ->
  DBooking.Booking ->
  NudgeEndMode ->
  m ()
endNudgeRide snapAction driverId ride booking mode = case mode of
  NudgeEndWithoutPoint -> do
    let waypointsKey = "waypoints:" <> driverId.getId
    pointsResult <- try @_ @SomeException $ Redis.lRange waypointsKey 0 (-1)
    points <- case pointsResult of
      Left err -> do
        logWarning $ "nudge waypoint read failed for " <> ride.id.getId <> ": " <> show err
        pure ([] :: [LatLong])
      Right pts -> pure pts
    QRB.updateStatus booking.id DBooking.COMPLETED
    QRide.updateStatus ride.id DRide.COMPLETED
    clearNudgeDistanceState driverId
    clearOnNudgeRide driverId
    fork "nudge-ride-waypoint-flush" $ do
      finalRide <- case nonEmpty points of
        Nothing -> pure ride
        Just pts -> snapAction (toList pts)
      NudgePayout.triggerNudgeRidePayout booking finalRide driverId
  NudgeEndWithPoint pt -> do
    QRB.updateStatus booking.id DBooking.COMPLETED
    QRide.updateStatusAndEndTimeAndLoc ride.id DRide.COMPLETED pt
    rideEndResult <- try @_ @SomeException $ LF.rideEnd ride.id pt.lat pt.lon booking.providerId (cast driverId) Nothing Nothing Nothing
    clearNudgeDistanceState driverId
    clearOnNudgeRide driverId
    finalRide <- case rideEndResult of
      Left err -> do
        logWarning $ "nudge rideEnd failed for " <> ride.id.getId <> ": " <> show err
        pure ride
      Right res -> do
        let pts = filter (\(l :: LTS.LocationUpdate) -> maybe True (< 50) l.acc) (toList res.loc)
        case nonEmpty (map (\l -> LatLong l.lat l.lon) pts) of
          Nothing -> pure ride
          Just locs -> snapAction (toList locs)
    NudgePayout.triggerNudgeRidePayout booking finalRide driverId
  where
    clearNudgeDistanceState did = do
      clearResult <- try @_ @SomeException $ LocUpdInternal.clearAccumulatedDistanceState did
      case clearResult of
        Left err -> logWarning $ "nudge clearAccumulatedDistanceState failed for " <> ride.id.getId <> ": " <> show err
        Right () -> pure ()
    clearOnNudgeRide did = do
      clearResult <- try @_ @SomeException $ QDI.updateOnNudgeRide (Just False) did
      case clearResult of
        Left err -> logWarning $ "nudge updateOnNudgeRide failed for " <> ride.id.getId <> ": " <> show err
        Right () -> pure ()

postNudgeRideRespond ::
  (Maybe (Id Person), Id Merchant, Id MerchantOperatingCity) ->
  API.NudgeRideDecision ->
  Flow API.NudgeRideDecisionResult
postNudgeRideRespond (mbPersonId, merchantId, merchantOpCityId) event = do
  driverId <- fromMaybeM (InvalidRequest "Driver not authenticated") mbPersonId
  let lockKey = "NudgeRideStart:DID:-" <> driverId.getId
  resp <- Redis.whenWithLockRedisAndReturnValue lockKey 60 $
    case event of
      API.StartNudge startData -> do
        driverInfo <- QDI.findById (cast driverId) >>= fromMaybeM (DriverNotFound driverId.getId)
        when (driverInfo.onRide || fromMaybe False driverInfo.onNudgeRide) $
          throwError $ InvalidRequest "Driver is already on a ride"
        merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
        driver <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
        vehicle <- QVeh.findById driverId >>= fromMaybeM (VehicleNotFound driverId.getId)
        -- Nudge rides skip the normal ride start, which clears the previous ride's points; the payout would count them.
        -- Clear before creating the ride or setting onNudgeRide so a Redis error cannot strand the driver.
        LocUpdInternal.clearAccumulatedDistanceState driverId
        nudgeRideId <- Id <$> generateGUID
        let driverLoc = fromMaybe startData.hotspotLoc startData.point
        (booking, ride) <-
          NudgeRide.createNudgeBookingAndRideInDB
            merchant
            driver
            vehicle
            merchantOpCityId
            driverLoc
            startData.hotspotLoc
            nudgeRideId
            (Just driverLoc)
            False
            startData.estimatedFare
            startData.estimatedDistanceMeters
        QDI.updateOnNudgeRide (Just True) driverId
        let rideInfo =
              Just $
                LTS.Car $
                  LTS.CarRideInfo
                    { pickupLocation = driverLoc,
                      minDistanceBetweenTwoPoints = Nothing,
                      rideStops = Nothing,
                      dropLocation = Just startData.hotspotLoc,
                      isManualArrival = Nothing
                    }
        void $ LF.rideStart ride.id driverLoc.lat driverLoc.lon booking.providerId (cast driverId) rideInfo Nothing
        pure API.NudgeRideDecisionResult {nudgeRideId = Just ride.id}
      API.CancelNudge cancelData -> do
        merchant <- CQM.findById merchantId >>= fromMaybeM (MerchantNotFound merchantId.getId)
        driver <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
        vehicle <- QVeh.findById driverId >>= fromMaybeM (VehicleNotFound driverId.getId)
        nudgeRideId <- Id <$> generateGUID
        let driverLoc = fromMaybe cancelData.hotspotLoc cancelData.point
        void $
          NudgeRide.createNudgeBookingAndRideInDB
            merchant
            driver
            vehicle
            merchantOpCityId
            driverLoc
            cancelData.hotspotLoc
            nudgeRideId
            Nothing
            True
            0
            0
        pure API.NudgeRideDecisionResult {nudgeRideId = Nothing}
  either (const $ throwError $ InternalError "Failed to acquire lock for NudgeRideStart") pure resp

postNudgeRideNudgeRideIdNudgeEvent ::
  (Maybe (Id Person), Id Merchant, Id MerchantOperatingCity) ->
  Id DRide.Ride ->
  API.CompleteNudgeData ->
  Flow APISuccess
postNudgeRideNudgeRideIdNudgeEvent (mbPersonId, _, _) nudgeRideId completeData = do
  driverId <- fromMaybeM (InvalidRequest "Driver not authenticated") mbPersonId
  let lockKey = "NudgeRideEvent:RID:-" <> nudgeRideId.getId
  Redis.whenWithLockRedis lockKey 60 $ do
    ride <- QRide.findById nudgeRideId >>= fromMaybeM (RideDoesNotExist nudgeRideId.getId)
    unless (ride.driverId == driverId) $ throwError NotAnExecutor
    booking <- QRB.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
    unless (booking.bookingType == Just DBooking.NudgeRide) $ throwError $ InvalidRequest "Not a nudge ride"
    unless (ride.status == DRide.INPROGRESS) $ throwError $ RideInvalidStatus ("Nudge ride is not in progress, current status: " <> show ride.status)
    endNudgeRide (nudgeSnapAction booking ride) driverId ride booking (maybe NudgeEndWithoutPoint NudgeEndWithPoint completeData.point)
  return Success

endNudgeRideForAutoAssign ::
  (BaseNudgeRideConstraints m r, HasShortDurationRetryCfg r c) =>
  Id Person ->
  m ()
endNudgeRideForAutoAssign driverId = do
  rides <- QRide.getActiveNudgeRidesByDriverId (cast driverId)
  case rides of
    [] -> do
      logWarning $ "endNudgeRideForAutoAssign: no active nudge ride found, clearing flag for driver " <> driverId.getId
      QDI.updateOnNudgeRide (Just False) driverId
    ride : _ -> do
      booking <- QRB.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
      endNudgeRide (\_ -> pure ride) driverId ride booking NudgeEndWithoutPoint

getNudgeRideActive ::
  (Maybe (Id Person), Id Merchant, Id MerchantOperatingCity) ->
  Flow [RideCommon.DriverRideRes]
getNudgeRideActive (mbPersonId, _, _) = do
  driverId <- fromMaybeM (InvalidRequest "Driver not authenticated") mbPersonId
  rides <- QRide.getActiveNudgeRidesByDriverId driverId
  driverInfo <- QDI.findById driverId >>= fromMaybeM (DriverNotFound driverId.getId)
  driverPerson <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
  let driverLanguage = fromMaybe KET.ENGLISH driverPerson.language
  ridesWithBookings <- mapM (\ride -> (ride,) <$> (QRB.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId))) rides
  mapM (RideCommon.buildDriverRideResItem True driverPerson.clientFeatures driverId driverInfo driverLanguage Nothing Nothing) ridesWithBookings
