{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Lib.LocationUpdates
  ( module Reexport,
    LocationUpdateFlow,
    whenWithLocationUpdatesLock,
    buildRideInterpolationHandler,
    LoadedRide (..),
    buildRidePickupInterpolationHandler,
    pickupSnapEntityIdSuffix,
    editDestinationSnapEntityIdSuffix,
    approxRouteEntityIdSuffix,
    snapToRoadReqPoints,
    withoutPreviousBatchSegment,
  )
where

import qualified BecknV2.OnDemand.Enums as Enums
import Control.Applicative ((<|>))
import qualified Data.HashMap.Strict as HMS
import qualified Data.Map as M
import qualified Domain.Action.UI.Ride.EndRide.RecomputeDecision as RD
import Domain.Types.Booking
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantPushNotification as Fields
import Domain.Types.Person
import Domain.Types.Ride
import qualified Domain.Types.RideRoute as RI
import Domain.Types.TranslationKeys (DriverPushKey (..))
import Domain.Types.TransporterConfig
import qualified Domain.Types.Trip as Trip
import Environment (RideEventsPublisherCfg)
import Kernel.Beam.Functions (runInReplica)
import Kernel.External.Maps
import Kernel.Prelude
import Kernel.Sms.Config (SmsConfig)
import Kernel.Storage.Clickhouse.Config (ClickhouseFlow)
import Kernel.Storage.Esqueleto.Config
import Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (KafkaProducerTools)
import qualified Kernel.Tools.Metrics.CoreMetrics as CoreMetrics
import Kernel.Types.Id
import Kernel.Utils.CalculateDistance
import Kernel.Utils.Common
import Kernel.Utils.ComputeIntersection (LineSegment (..))
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Finance.Core.Types as Finance
import "location-updates" Lib.LocationUpdates as Reexport
import Lib.Scheduler (SchedulerType)
import Lib.SessionizerMetrics.Types.Event (EventStreamFlow)
import qualified SharedLogic.CallBAP as BP
import SharedLogic.CallBAPInternal (AppBackendBapInternal)
import qualified SharedLogic.External.LocationTrackingService.Types as LT
import qualified SharedLogic.GpsDetectedTolls as GpsDetectedTolls
import SharedLogic.Ride
import Storage.Beam.Toll ()
import qualified Storage.CachedQueries.Merchant.MerchantPushNotification as CPN
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.DriverStats as QDriverStats
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.QueriesExtra.BookingLite as QBookingLite
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.RiderDetails as QRiderDetails
import qualified Storage.Queries.Vehicle as QVeh
import qualified Toll.SharedLogic.TollsDetector as TollsDetector
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Maps as TMaps
import Tools.Metrics.ARDUBPPMetrics.Types
import qualified Tools.Notifications as TN
import TransactionLogs.Types

type LocationUpdateFlow m r c =
  ( CacheFlow m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    HasLongDurationRetryCfg r c,
    ClickhouseFlow m r,
    EncFlow m r,
    Redis.HedisLTSFlowEnv r,
    MonadMask m,
    HasBPPMetrics m r,
    HasPrettyLogger m r,
    EventStreamFlow m r,
    HasCallStack,
    CoreMetrics.CoreMetrics m,
    HasFlowEnv m r '["smsCfg" ::: SmsConfig],
    HasField "jobInfoMap" r (M.Map Text Bool),
    HasField "maxShards" r Int,
    HasField "schedulerSetName" r Text,
    HasField "schedulerType" r SchedulerType,
    HasField "blackListedJobs" r [Text],
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    HasFlowEnv m r '["ltsCfg" ::: LT.LocationTrackingeServiceConfig],
    HasFlowEnv m r '["snapToRoadSnippetThreshold" ::: HighPrecMeters],
    HasFlowEnv m r '["droppedPointsThreshold" ::: HighPrecMeters],
    HasFlowEnv m r '["osrmMatchThreshold" ::: HighPrecMeters],
    HasFlowEnv m r '["maxStraightLineRectificationThreshold" ::: HighPrecMeters],
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["appBackendBapInternal" ::: AppBackendBapInternal],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasField "rideEventsPublisherCfg" r (Maybe RideEventsPublisherCfg),
    Finance.HasActorInfo m r
  )

getDeviationForPoint :: LatLong -> [LatLong] -> Meters
getDeviationForPoint pt estimatedRoute =
  highPrecMetersToMeters (minimum $ map (distanceBetweenInMeters pt) estimatedRoute)

getMaxDeviation :: [LatLong] -> [LatLong] -> Meters -> Meters -> Meters -> Meters
getMaxDeviation _ [] _ _ acc = acc
getMaxDeviation estimatedRoute (pt : batchWaypoints) pt1 pt2 acc = do
  let currDeviation = getDeviationForPoint pt estimatedRoute
      currentWindowDeviation = min pt1 (min pt2 currDeviation)
  getMaxDeviation estimatedRoute batchWaypoints pt2 currDeviation (max acc currentWindowDeviation)

isWithinTolerance :: LatLong -> [LatLong] -> Meters -> Bool
isWithinTolerance pt estimatedRoute routeDeviationThreshold = do
  let minDistance = highPrecMetersToMeters (minimum $ map (distanceBetweenInMeters pt) estimatedRoute)
   in minDistance <= routeDeviationThreshold

checkForDeviation :: Meters -> [LatLong] -> [LatLong] -> Int -> Bool
checkForDeviation _ _ [] deviationCount
  | deviationCount >= 3 = True
  | otherwise = False
checkForDeviation routeDeviationThreshold estimatedRoute (pt : batchWaypoints) deviationCount
  | deviationCount >= 3 = True
  | otherwise = do
    if isWithinTolerance pt estimatedRoute routeDeviationThreshold
      then checkForDeviation routeDeviationThreshold estimatedRoute batchWaypoints 0
      else checkForDeviation routeDeviationThreshold estimatedRoute batchWaypoints (deviationCount + 1)

updateDeviation :: LocationUpdateFlow m r c => TransporterConfig -> Bool -> Maybe Booking -> Maybe Ride -> [LatLong] -> m Bool
updateDeviation _ _ _ Nothing _ = do
  logInfo "No ride found to check deviation"
  return False
updateDeviation transportConfig safetyCheckEnabled mbLoadedBooking (Just ride) batchWaypoints = do
  let rideId = ride.id
  logDebug $ "Safety check : " <> show safetyCheckEnabled
  booking <- maybe (QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)) pure mbLoadedBooking
  (alreadyDeviated, safetyAlertAlreadyTriggered) <- getDeviationAndSafetyDetails ride
  if safetyAlertAlreadyTriggered && alreadyDeviated
    then do
      logInfo $ "Safety alert and deviation already triggered for rideId: " <> getId rideId
      return True
    else do
      let routeDeviationThreshold = transportConfig.routeDeviationThreshold
          nightSafetyRouteDeviationThreshold = transportConfig.nightSafetyRouteDeviationThreshold
          key = multipleRouteKey booking.transactionId
          shouldPerformSafetyCheck = safetyCheckEnabled && not safetyAlertAlreadyTriggered
          isOndcScheduledRideSupportEnabled = fromMaybe False transportConfig.enableOndcScheduledRideSupport
      multipleRoutes :: Maybe [RI.RouteAndDeviationInfo] <- Redis.runInMultiCloudRedisMaybeResult $ Redis.withMasterRedis $ Redis.get key
      case multipleRoutes of
        Just routes -> do
          isRouteDeviated <- checkMultipleRoutesForDeviation routes batchWaypoints routeDeviationThreshold nightSafetyRouteDeviationThreshold ride booking shouldPerformSafetyCheck isOndcScheduledRideSupportEnabled
          updateRouteDeviationDetails isRouteDeviated alreadyDeviated
        Nothing -> do
          isRouteDeviated <- checkForDeviationInSingleRoute batchWaypoints routeDeviationThreshold nightSafetyRouteDeviationThreshold ride booking isOndcScheduledRideSupportEnabled
          updateRouteDeviationDetails isRouteDeviated alreadyDeviated
  where
    updateRouteDeviationDetails :: LocationUpdateFlow m r c => Bool -> Bool -> m Bool
    updateRouteDeviationDetails isRouteDeviated alreadyDeviated = do
      when (isRouteDeviated && not alreadyDeviated) $ do
        logInfo $ "Deviation detected for rideId: " <> getId ride.id
        QRide.updateDriverDeviatedFromRoute ride.id True
      return isRouteDeviated

    getDeviationAndSafetyDetails rideDetails = do
      let alreadyDeviated = fromMaybe False rideDetails.driverDeviatedFromRoute
      return (alreadyDeviated, rideDetails.safetyAlertTriggered)

checkMultipleRoutesForDeviation :: LocationUpdateFlow m r c => [RI.RouteAndDeviationInfo] -> [LatLong] -> Meters -> Meters -> Ride -> Booking -> Bool -> Bool -> m Bool
checkMultipleRoutesForDeviation routes batchWaypoints routeDeviationThreshold nightSafetyRouteDeviationThreshold ride booking safetyCheckEnabled isOndcScheduledRideSupportEnabled = do
  let rideId = ride.id
  logInfo $ "Checking for deviation in multiple routes for rideId: " <> getId rideId
  let updatedRoutesInfo = map checkRouteForDeviation routes
  logInfo $ "Updated routes info for rideId: " <> getId rideId <> " is: " <> show updatedRoutesInfo
  setExp (multipleRouteKey booking.transactionId) updatedRoutesInfo 14400
  fork "Performing safety check" $
    when (safetyCheckEnabled && all (\route -> RI.safetyDeviation $ RI.deviationInfo route) updatedRoutesInfo) $ performSafetyCheck ride booking isOndcScheduledRideSupportEnabled
  return $ all (\route -> RI.deviation $ RI.deviationInfo route) updatedRoutesInfo
  where
    checkRouteForDeviation :: RI.RouteAndDeviationInfo -> RI.RouteAndDeviationInfo
    checkRouteForDeviation route@RI.RouteAndDeviationInfo {..} =
      case routeInfo.points of
        Nothing -> route
        Just points ->
          if not safetyCheckEnabled
            then
              route
                { RI.deviationInfo =
                    RI.DeviationInfo
                      { deviation =
                          deviationInfo.deviation || checkForDeviation routeDeviationThreshold points batchWaypoints 0,
                        safetyDeviation = False
                      }
                }
            else do
              case (deviationInfo.safetyDeviation, deviationInfo.deviation) of
                (True, _) -> route
                (False, True) -> do
                  let isSafetyDeviated = checkForDeviation nightSafetyRouteDeviationThreshold points batchWaypoints 0
                  route
                    { RI.deviationInfo =
                        RI.DeviationInfo
                          { deviation = True,
                            safetyDeviation = isSafetyDeviated
                          }
                    }
                (False, False) -> do
                  let deviation = getMaxDeviation points batchWaypoints 0 0 0
                  route
                    { RI.deviationInfo =
                        RI.DeviationInfo
                          { deviation = deviation >= routeDeviationThreshold,
                            safetyDeviation = deviation >= nightSafetyRouteDeviationThreshold
                          }
                    }

checkForDeviationInSingleRoute :: LocationUpdateFlow m r c => [LatLong] -> Meters -> Meters -> Ride -> Booking -> Bool -> m Bool
checkForDeviationInSingleRoute batchWaypoints routeDeviationThreshold nightSafetyRouteDeviationThreshold ride booking isOndcScheduledRideSupportEnabled = do
  let rideId = ride.id
  logInfo $ "Checking for deviation in single route for rideId: " <> getId rideId
  let key = searchRequestKey booking.transactionId
  mbRouteInfo :: Maybe RI.RouteInfo <- Redis.runInMultiCloudRedisMaybeResult $ Redis.withMasterRedis $ Redis.get key
  case mbRouteInfo of
    Just routeInfo -> do
      let multipleRoutesEntity =
            [ RI.RouteAndDeviationInfo
                { routeInfo = routeInfo,
                  deviationInfo = RI.DeviationInfo {deviation = False, safetyDeviation = False}
                }
            ]
      checkMultipleRoutesForDeviation multipleRoutesEntity batchWaypoints routeDeviationThreshold nightSafetyRouteDeviationThreshold ride booking False isOndcScheduledRideSupportEnabled
    Nothing -> do
      logWarning $ "Ride route info not found for rideId: " <> getId rideId
      return False

updateTollRouteDeviation :: LocationUpdateFlow m r c => Id DMOC.MerchantOperatingCity -> Id Person -> Maybe Ride -> [LatLong] -> Maybe LineSegment -> m (Bool, Bool)
updateTollRouteDeviation _ _ Nothing _ _ = do
  logInfo "No ride found to check deviation"
  return (False, False)
updateTollRouteDeviation merchantOpCityId driverId (Just ride) batchWaypoints mbPreviousRouteSegment = do
  let driverDeviatedToTollRoute = fromMaybe False ride.driverDeviatedToTollRoute
  mbTollInfoOnCurrentRoute <-
    TollsDetector.getTollInfoOnRoute
      merchantOpCityId.getId
      (Just $ TollsDetector.TollTracking TollsDetector.TollTrackingDeviation driverId.getId)
      mbPreviousRouteSegment
      (withoutPreviousBatchSegment mbPreviousRouteSegment batchWaypoints)
  let isTollPresentOnCurrentRoute = isJust mbTollInfoOnCurrentRoute
  -- Collect payment: keep the tolls found on the driven route, not just the flag. Mid-ride the
  -- ride's own toll fields stay empty until end ride, so this is what lets the collect-payment
  -- preview bill a toll the driver has already crossed. End ride does not read it.
  -- Failures are swallowed: an exception here would abort the batch and flag the ride's distance
  -- calculation as failed, which changes what end ride bills. Not forked, since it read-modify-writes.
  whenJust mbTollInfoOnCurrentRoute $ \tollInfo ->
    withTryCatch "recordGpsDetectedTolls" (GpsDetectedTolls.recordGpsDetectedTolls merchantOpCityId ride.id tollInfo)
      >>= either (\e -> logError $ "recordGpsDetectedTolls failed for ride " <> ride.id.getId <> ": " <> show e) pure
  when (isTollPresentOnCurrentRoute && not driverDeviatedToTollRoute) $ do
    QRide.updateDriverDeviatedToTollRoute ride.id isTollPresentOnCurrentRoute
  return (driverDeviatedToTollRoute, isTollPresentOnCurrentRoute)

-- | The batch the per-batch toll check scans, without the segment it already scanned last batch.
--
-- Each batch reaches the deviation checks with the previous batch's last two points in front of it,
-- so route checks see a continuous line. The segment between those two points was the last segment
-- of the previous batch, so scanning it again counts a toll crossed on it twice (two toll-crossed
-- pushes, and the collect-payment preview billing the toll twice). Dropping the first point keeps the
-- segment that joins the two batches, which no batch has scanned yet; the previous segment is still
-- passed to the detector separately, where polygon start gates need it.
-- Anything that does not start with the previous segment (the first batch of a ride) is returned as is.
withoutPreviousBatchSegment :: Maybe LineSegment -> [LatLong] -> [LatLong]
withoutPreviousBatchSegment (Just (LineSegment segStart segEnd)) (p1 : rest@(p2 : _))
  | p1 == segStart && p2 == segEnd = rest
withoutPreviousBatchSegment _ waypoints = waypoints

getTravelledDistanceAndTollInfo :: LocationUpdateFlow m r c => Id DMOC.MerchantOperatingCity -> Maybe Booking -> Maybe Ride -> Meters -> Maybe TollsDetector.TollInfo -> m (Meters, Maybe TollsDetector.TollInfo)
getTravelledDistanceAndTollInfo _ _ Nothing _ estimatedTollInfo = do
  logInfo "No ride found to get travelled distance"
  return (0, estimatedTollInfo)
getTravelledDistanceAndTollInfo merchantOperatingCityId mbLoadedBooking (Just ride) estimatedDistance estimatedTollInfo = do
  let rideId = ride.id
  transactionId <- case mbLoadedBooking of
    Just booking -> pure booking.transactionId
    Nothing -> (.transactionId) <$> (QBookingLite.findByIdLite (cast ride.bookingId) >>= fromMaybeM (BookingNotFound ride.bookingId.getId))
  let key = multipleRouteKey transactionId
  multipleRoutes :: Maybe [RI.RouteAndDeviationInfo] <- Redis.runInMultiCloudRedisMaybeResult $ Redis.withMasterRedis $ Redis.get key
  case multipleRoutes of
    Just routes -> do
      let undeviatedRoute = find (not . RI.deviation . RI.deviationInfo) routes
      case undeviatedRoute of
        Just route -> do
          let distance = RI.distance $ RI.routeInfo route
              routePoints = RI.points $ RI.routeInfo route
          tollChargesInfo <- join <$> mapM (TollsDetector.getTollInfoOnRoute merchantOperatingCityId.getId Nothing Nothing) routePoints
          return $ (fromMaybe estimatedDistance distance, tollChargesInfo <|> estimatedTollInfo)
        Nothing -> do
          logInfo $ "UndeviatedRoute not found for ride" <> show rideId
          return (estimatedDistance, estimatedTollInfo)
    Nothing -> do
      logInfo $ "MultipleRoutes not found for ride" <> show rideId
      return (estimatedDistance, estimatedTollInfo)

-- | The ride and booking a ride end has loaded already, so that its distance calculation does not load them again.
data LoadedRide m = LoadedRide
  { loadedRide :: Ride,
    loadedBooking :: Booking,
    -- | The ride as it is now, for its deviation flags: 'bulkLocUpdate' changes them too, without the ride end's lock.
    rereadRide :: m (Maybe Ride)
  }

buildRideInterpolationHandler :: LocationUpdateFlow m r c => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe (Id Ride) -> Bool -> Maybe Integer -> Maybe (LoadedRide m) -> m (RideInterpolationHandler Person m)
buildRideInterpolationHandler merchantId merchantOpCityId rideId isEndRide mbBatchSize mbLoaded = do
  transportConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  let snapToRoad' shouldRectifyDistantPointsFailure =
        if transportConfig.useWithSnapToRoadFallback
          then TMaps.snapToRoadWithFallback shouldRectifyDistantPointsFailure merchantId merchantOpCityId False (fmap getId rideId)
          else snapToRoadWithService (fmap getId rideId)
      enableNightSafety = not isEndRide
      enableSafetyCheckWrtTripCategory = \case
        Trip.Delivery _ -> False
        _ -> True
  return $
    mkRideInterpolationHandler
      (fromMaybe transportConfig.normalRideBulkLocUpdateBatchSize mbBatchSize) -- keeping batch size of 98 by default for bulk location updates to trigger snapToRoad
      snapToRoadReqPoints
      isEndRide
      (\driverId dist googleSnapCalls osrmSnapCalls numberOfSelfTuned isDistCalcFailed -> QRide.updateDistance driverId dist googleSnapCalls osrmSnapCalls numberOfSelfTuned isDistCalcFailed)
      (\driverId tollCharges tollNames tollIds -> void (QRide.updateTollChargesAndNamesAndIds driverId tollCharges tollNames tollIds))
      ( \driverId accurateWaypoints allWaypoints mbPreviousRouteSegment -> do
          ride <- maybe (findRide driverId) (.rereadRide) mbLoaded
          let isSafetyCheckEnabledForTripCategory = maybe True (enableSafetyCheckWrtTripCategory . (.tripCategory)) ride
          routeDeviation <-
            if null accurateWaypoints
              then pure False
              else updateDeviation transportConfig (enableNightSafety && isSafetyCheckEnabledForTripCategory) ((.loadedBooking) <$> mbLoaded) ride accurateWaypoints
          (tollRouteDeviation, isTollPresentOnCurrentRoute) <- updateTollRouteDeviation merchantOpCityId driverId ride allWaypoints mbPreviousRouteSegment
          return (routeDeviation, tollRouteDeviation, isTollPresentOnCurrentRoute)
      )
      ( \mbDriverId mbPreviousRouteSegment ->
          TollsDetector.getTollInfoOnRoute
            merchantOpCityId.getId
            (mbDriverId <&> \driverId -> TollsDetector.TollTracking TollsDetector.TollTrackingSnapToRoad driverId.getId)
            mbPreviousRouteSegment
      )
      ( \driverId estimatedDistance estimatedTollInfo -> do
          ride <- maybe (findRide driverId) (pure . Just . (.loadedRide)) mbLoaded
          getTravelledDistanceAndTollInfo merchantOpCityId ((.loadedBooking) <$> mbLoaded) ride estimatedDistance estimatedTollInfo
      )
      transportConfig.routeMismatchThresholdAtRideEnd
      ( \driverId -> do
          ride <- maybe (findRide driverId) (pure . Just . (.loadedRide)) mbLoaded
          whenJust ride $ \ride' -> QRide.updateRouteDeviatedAtRideEnd ride'.id True
      )
      (RD.mkRecomputeConfig transportConfig).cfgRecomputeIfPickupDropNotOutsideOfThreshold
      snapToRoad'
      ( \driverId -> do
          person <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
          mbMerchantPN <- CPN.findMatchingMerchantPNByKey merchantOpCityId DriverPush_Ride_TollCrossed Nothing Nothing person.language Nothing
          whenJust mbMerchantPN $ \merchantPN -> do
            let entityData = TN.mkNotifReq person.id.getId (TN.pushContentOfRow merchantPN [])
            TN.notifyDriverOnEvents person.merchantOperatingCityId person.id person.deviceToken entityData merchantPN.fcmNotificationType
      )
      ( \driverId -> do
          driver <- QPerson.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
          driverStats <- QDriverStats.findById driver.id >>= fromMaybeM DriverInfoNotFound
          mbRide <- findRide driverId
          mbBooking <- maybe (return Nothing) (QBooking.findById . bookingId) mbRide
          vehicle <- QVeh.findById driver.id >>= fromMaybeM (DriverWithoutVehicle driver.id.getId)
          BP.sendTollCrossedUpdateToBAP mbBooking mbRide driver driverStats vehicle
      )
  where
    findRide driverId = maybe (QRide.getCurrentActiveByDriverId driverId) QRide.findById rideId

    snapToRoadWithService rideId' req = do
      resp <- TMaps.snapToRoad merchantId merchantOpCityId rideId' req
      return ([Google], Right resp)

-- | Pickup-leg variant of 'buildRideInterpolationHandler' used to compute
-- @distanceToPickup@. Redis state is kept fully separate from the on-ride buffers by
-- callers passing a 'pickupLegDriverId' (":pickup"-suffixed) id.
buildRidePickupInterpolationHandler :: LocationUpdateFlow m r c => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Maybe (Id Ride) -> Bool -> Maybe Integer -> m (RideInterpolationHandler Person m)
buildRidePickupInterpolationHandler _merchantId merchantOpCityId rideId isEndRide mbBatchSize = do
  transportConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOpCityId.getId)
  -- Pickup leg never falls back to another provider: OSRM's value is taken as-is,
  -- or the pickup distance calculation is marked failed. This avoids paying for
  -- Google as a fallback on the pickup leg, which has no accuracy requirement
  -- justifying that cost.
  let snapToRoad' _shouldRectifyDistantPointsFailure = TMaps.snapToRoadOSRMOnly merchantOpCityId ((<> pickupSnapEntityIdSuffix) . getId <$> rideId)
  return $
    mkRideInterpolationHandler
      (fromMaybe transportConfig.normalRideBulkLocUpdateBatchSize mbBatchSize)
      snapToRoadReqPoints
      isEndRide
      (\_driverId dist _googleSnapCalls _osrmSnapCalls _numberOfSelfTuned isDistCalcFailed -> whenJust rideId $ \rid -> updatePickupDistance rid dist isDistCalcFailed)
      (\_driverId _tollCharges _tollNames _tollIds -> pure ()) -- no toll accounting on the pickup leg
      (\_driverId _accurateWaypoints _allWaypoints _mbPreviousRouteSegment -> pure (False, False, False)) -- no route-deviation / safety checks on the pickup leg
      (\_mbDriverId _mbPreviousRouteSegment -> const (pure Nothing)) -- no toll detection on the pickup leg
      (\_driverId estimatedDistance estimatedTollInfo -> pure (estimatedDistance, estimatedTollInfo))
      Nothing
      (\_driverId -> pure ())
      False -- getRecomputeIfPickupDropNotOutsideOfThreshold
      snapToRoad'
      (\_driverId -> pure ())
      (\_driverId -> pure ())

snapToRoadReqPoints :: Integer
snapToRoadReqPoints = 98

pickupSnapEntityIdSuffix :: Text
pickupSnapEntityIdSuffix = ":pickup"

approxRouteEntityIdSuffix :: Text
approxRouteEntityIdSuffix = ":approxRoute"

editDestinationSnapEntityIdSuffix :: Text
editDestinationSnapEntityIdSuffix = ":editDestination"

-- | Ratio of measured-to-estimated pickup distance past which the measurement is treated
-- as a snap-to-road artefact rather than a real detour. The pickup leg runs OSRM-only and
-- never rectifies distant points (see 'buildRidePickupInterpolationHandler'), so GPS noise
-- inflates it with nothing to bound it. Driving three times the road distance the pool
-- measured at assignment is not a plausible detour on a leg a couple of kilometres long.
implausiblePickupDistanceRatio :: HighPrecMeters
implausiblePickupDistanceRatio = 3

-- | Floor below which the ratio check is not applied, so short legs — where the estimate
-- is small and a few hundred metres of circling for a gate or a U-turn is normal — are
-- never flagged.
implausiblePickupDistanceFloor :: HighPrecMeters
implausiblePickupDistanceFloor = 1000

-- | Persists the measured pickup distance, treating a measurement far above what the
-- driver pool measured at assignment as a failed calculation.
--
-- Flagging follows the same contract as an OSRM failure: no value is written and
-- @pickupDistanceCalculationFailed@ is set, so pickup-distance reporting and the
-- @completed@ stage of @BPP_pickup_distance_meters@ skip the ride instead of averaging in
-- a number the driver never drove. The rejected value is logged for diagnosis.
updatePickupDistance :: LocationUpdateFlow m r c => Id Ride -> HighPrecMeters -> Bool -> m ()
updatePickupDistance rideId measured isDistCalcFailed
  | isDistCalcFailed = QRide.updateDistanceToPickup rideId measured True
  | otherwise = do
    mbRide <- QRide.findById rideId
    mbBooking <- maybe (return Nothing) (QBooking.findById . (.bookingId)) mbRide
    let mbEstimated = metersToHighPrecMeters <$> (mbBooking >>= (.distanceToPickup))
        implausible = maybe False (\estimated -> measured > max implausiblePickupDistanceFloor (implausiblePickupDistanceRatio * estimated)) mbEstimated
    when implausible $
      whenJust mbEstimated $ \estimated ->
        logWarning $
          "Discarding implausible pickup distance for rideId="
            <> rideId.getId
            <> " measured="
            <> show measured
            <> " estimatedAtAssignment="
            <> show estimated
    QRide.updateDistanceToPickup rideId measured implausible

whenWithLocationUpdatesLock :: (HedisFlow m r, MonadMask m) => Id Person -> m a -> m a
whenWithLocationUpdatesLock driverId f = do
  redisLockDriverId <- Redis.tryLockRedis lockKey 60
  if redisLockDriverId
    then do
      logDebug $ lockKey <> " Locked"
      finally
        f
        ( do
            Redis.unlockRedis lockKey
            logDebug $ "DriverId: " <> show driverId <> " Unlocked"
        )
    else do
      logDebug $ lockKey <> " unable to get lock"
      throwError (HitsLimitError 5)
  where
    lockKey = "DriverLocationUpdate:DriverId-" <> driverId.getId

performSafetyCheck :: LocationUpdateFlow m r c => Ride -> Booking -> Bool -> m ()
performSafetyCheck ride booking isOndcScheduledRideSupportEnabled = do
  let rideId = ride.id
  logInfo $ "Performing safety check for rideId: " <> getId rideId
  when (not ride.safetyAlertTriggered) $
    unless (booking.bookingType == Just NudgeRide) $ do
      riderId <-
        booking.riderId
          & fromMaybeM (BookingFieldNotPresent "riderId")
      riderDetails <- runInReplica $ QRiderDetails.findById riderId >>= fromMaybeM (RiderDetailsNotFound ride.id.getId)
      void $ QRide.updateSafetyAlertTriggered ride.id
      when (riderDetails.nightSafetyChecks || isOndcScheduledRideSupportEnabled) $ do
        driver <- QPerson.findById ride.driverId >>= fromMaybeM (PersonNotFound ride.driverId.getId)
        vehicle <- QVeh.findById ride.driverId >>= fromMaybeM (DriverWithoutVehicle ride.driverId.getId)
        BP.sendSafetyAlertToBAP booking ride Enums.DEVIATION driver vehicle
