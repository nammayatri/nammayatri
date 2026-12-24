{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Lib.LocationUpdates.Internal
  ( RideInterpolationHandler (..),
    SnapToRoadState (..),
    onRideSnapToRoadStateKey,
    recalcDistanceBatches,
    addPointsImplementation,
    getWaypointsNumberImplementation,
    getFirstNwaypointsImplementation,
    getAllWaypointsImplementation,
    deleteFirstNwaypointsImplementation,
    interpolatePointsAndCalculateDistanceAndTollImplementation,
    clearLocationUpdatesImplementation,
    addInterpolatedPointsImplementation,
    clearInterpolatedPointsImplementation,
    clearAccumulatedDistanceState,
    expireInterpolatedPointsImplementation,
    getInterpolatedPointsImplementation,
    isDistanceCalculationFailedImplementation,
    wrapDistanceCalculationImplementation,
    processWaypoints,
    processWaypointsPickup,
    mkRideInterpolationHandler,
    getPassedThroughDrop,
    updatePassedThroughDrop,
    getEditDestinationWaypoints,
    deleteEditDestinationWaypoints,
    addEditDestinationSnappedWayPoints,
    deleteAndPushEditDestinationSnappedWayPoints,
    getEditDestinationSnappedWaypoints,
    deleteEditDestinationSnappedWaypoints,
    getTravelledDistance,
  )
where

import qualified Control.Monad.Catch as C
import EulerHS.Prelude hiding (id, state)
import Kernel.External.Maps as Maps
import Kernel.Prelude (last)
import Kernel.Storage.Hedis
import qualified Kernel.Storage.Hedis as Hedis
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Tools.Metrics.CoreMetrics as Metrics
import Kernel.Types.Common
import Kernel.Types.Error (GenericError (InternalError))
import Kernel.Types.Id (Id (..))
import Kernel.Utils.Common
import Kernel.Utils.ComputeIntersection
import Lib.LocationUpdates.TollTypes
  ( TollInfo (..),
    estimatedTollInfoFromCharges,
    onRideTollIdsRedisKey,
  )

data RideInterpolationHandler person m = RideInterpolationHandler
  { batchSize :: Integer,
    maxSnapToRoadReqPoints :: Integer,
    addPoints :: Id person -> NonEmpty LatLong -> m (),
    clearLocationUpdates :: Id person -> m (),
    getWaypointsNumber :: Id person -> m Integer,
    getFirstNwaypoints :: Id person -> Integer -> m [LatLong],
    getAllWaypoints :: Id person -> m [LatLong],
    deleteFirstNwaypoints :: Id person -> Integer -> m (),
    addInterpolatedPoints :: Id person -> NonEmpty LatLong -> m (),
    clearInterpolatedPoints :: Id person -> m (),
    expireInterpolatedPoints :: Id person -> m (),
    getInterpolatedPoints :: Id person -> m [LatLong],
    interpolatePointsAndCalculateDistanceAndToll :: Maybe LatLong -> Maybe MapsServiceConfig -> Bool -> Id person -> Maybe LineSegment -> [LatLong] -> m (HighPrecMeters, [LatLong], [MapsService], Bool, Maybe TollInfo),
    wrapDistanceCalculation :: Id person -> m () -> m (),
    isDistanceCalculationFailed :: Id person -> m Bool,
    updateDistance :: Id person -> HighPrecMeters -> Int -> Int -> Maybe Int -> Bool -> m (),
    updateTollChargesAndNamesAndIds :: Id person -> HighPrecMoney -> [Text] -> [Text] -> m (),
    updateRouteDeviation :: Id person -> [LatLong] -> [LatLong] -> Maybe LineSegment -> m (Bool, Bool, Bool),
    getTravelledDistanceAndTollInfo :: Id person -> Meters -> Maybe TollInfo -> m (Meters, Maybe TollInfo),
    routeMismatchThresholdAtRideEnd :: Maybe Meters, -- Nothing disables the end-ride distance mismatch check (toll mismatch is always checked)
    markRouteDeviatedAtRideEnd :: Id person -> m (),
    getRecomputeIfPickupDropNotOutsideOfThreshold :: Bool,
    sendTollCrossedNotificationToDriver :: Id person -> m (),
    sendTollCrossedUpdateToBAP :: Id person -> m ()
  }

--------------------------------------------------------------------------------

-- | How long, in seconds, a ride's distance state survives without GPS. Five days, because intercity and rental trips
-- can go silent for more than a day; it is cleared at ride start and ride end.
onRideStateExpiry :: Int
onRideStateExpiry = 432000

-- | The same for the two GPS point lists. Three days, shorter than the rest because they grow with the ride.
onRidePointsExpiry :: Int
onRidePointsExpiry = 259200

wrapDistanceCalculationImplementation :: (C.MonadMask m, Log m, HedisFlow m r) => Id person -> m () -> m ()
wrapDistanceCalculationImplementation driverId action =
  action `C.catchAll` \e -> C.mask_ $ do
    logError $ "failed distance calculation: " <> show e
    Hedis.setExp (getFailedDistanceCalculationKey driverId) () onRideStateExpiry

getFailedDistanceCalculationKey :: Id person -> Text
getFailedDistanceCalculationKey driverId = mconcat [driverId.getId, ":locationUpdatesFailed"]

isDistanceCalculationFailedImplementation :: (HedisFlow m r) => Id person -> m Bool
isDistanceCalculationFailedImplementation driverId = isJust <$> (Hedis.withMasterRedis $ Hedis.get @() (getFailedDistanceCalculationKey driverId))

resetFailedDistanceCalculationFlag :: (HedisFlow m r) => Id person -> m ()
resetFailedDistanceCalculationFlag driverId = Hedis.del $ getFailedDistanceCalculationKey driverId

processWaypoints ::
  (CacheFlow m r, Log m, MonadThrow m, MonadFlow m) =>
  RideInterpolationHandler person m ->
  Id person ->
  Bool ->
  Meters ->
  Maybe HighPrecMoney ->
  Maybe [Text] ->
  Maybe [Text] ->
  Bool ->
  Maybe MapsServiceConfig ->
  Bool ->
  Bool ->
  Bool ->
  Bool ->
  [(LatLong, Int64)] ->
  NonEmpty (LatLong, Int64) ->
  m ()
processWaypoints ih@RideInterpolationHandler {..} driverId ending estDist estTollCharges estTollNames estTollIds pickupDropOutsideThreshold rectifyDistantPointsFailureUsing isTollApplicable enableTollCrossedNotifications passedThroughDrop isMeterRide accWaypointsWithTime allWaypointsWithTime = do
  let accWaypoints = map fst accWaypointsWithTime
      allWaypoints = fmap fst allWaypointsWithTime
  calculationFailed <- isDistanceCalculationFailed driverId
  when calculationFailed do
    logWarning "Failed to calculate actual distance for this ride, ignoring"
  wrapDistanceCalculation driverId $ do
    whenJust (nonEmpty accWaypointsWithTime) $ addEditDestinationPoints driverId
    whenJust (nonEmpty accWaypoints) $ addPoints driverId
    recalcDistanceBatches ih ending driverId estDist estTollCharges estTollNames estTollIds pickupDropOutsideThreshold rectifyDistantPointsFailureUsing isTollApplicable enableTollCrossedNotifications accWaypoints allWaypoints calculationFailed passedThroughDrop isMeterRide

-- | Pickup variant of 'processWaypoints'.
processWaypointsPickup ::
  (CacheFlow m r, Log m, MonadThrow m, MonadFlow m) =>
  RideInterpolationHandler person m ->
  Id person ->
  Bool ->
  [(LatLong, Int64)] ->
  NonEmpty (LatLong, Int64) ->
  m ()
processWaypointsPickup ih@RideInterpolationHandler {..} driverId ending accWaypointsWithTime allWaypointsWithTime = do
  let accWaypoints = map fst accWaypointsWithTime
      allWaypoints = fmap fst allWaypointsWithTime
  calculationFailed <- isDistanceCalculationFailed driverId
  when calculationFailed do
    logWarning "Failed to calculate actual pickup distance for this ride, ignoring"
  wrapDistanceCalculation driverId $ do
    whenJust (nonEmpty accWaypoints) $ addPoints driverId
    recalcDistanceBatches ih ending driverId 0 Nothing Nothing Nothing ending Nothing False False accWaypoints allWaypoints calculationFailed False False

lastTwoOnRidePointsRedisKey :: Id person -> Text
lastTwoOnRidePointsRedisKey driverId = "Driver-Location-Last-Two-OnRide-Points:DriverId-" <> driverId.getId

data SnapToRoadState = SnapToRoadState
  { distanceTravelled :: HighPrecMeters,
    googleSnapToRoadCalls :: Int,
    osrmSnapToRoadCalls :: Int,
    numberOfSelfTuned :: Maybe Int,
    passThroughDropThreshold :: Maybe Bool,
    startPatchingDistance :: Maybe Bool,
    distanceCalcReferencePoint :: Maybe LatLong
  }
  deriving (Generic, FromJSON, ToJSON)

onRideSnapToRoadStateKey :: Id person -> Text
onRideSnapToRoadStateKey driverId = "Driver-Location-OnRide-SnapToRoad:DriverId-" <> driverId.getId

onRideTollChargesKey :: Id person -> Text
onRideTollChargesKey driverId = "OnRideTollCharges:" <> driverId.getId

onRideTollNamesKey :: Id person -> Text
onRideTollNamesKey driverId = "OnRideTollNames:" <> driverId.getId

onRideTollIdsKey :: Id person -> Text
onRideTollIdsKey driverId = onRideTollIdsRedisKey driverId.getId

takeLastTwo :: [a] -> [a]
takeLastTwo xs = drop (max 0 (length xs - 2)) xs

fromBool :: Num a => Bool -> a
fromBool False = 0
fromBool True = 1

recalcDistanceBatches ::
  (CacheFlow m r, Monad m, Log m, MonadFlow m) =>
  RideInterpolationHandler person m ->
  Bool ->
  Id person ->
  Meters ->
  Maybe HighPrecMoney ->
  Maybe [Text] ->
  Maybe [Text] ->
  Bool ->
  Maybe MapsServiceConfig ->
  Bool ->
  Bool ->
  [LatLong] ->
  NonEmpty LatLong ->
  Bool ->
  Bool ->
  Bool ->
  m ()
recalcDistanceBatches h@RideInterpolationHandler {..} ending driverId estDist estTollCharges estTollNames estTollIds pickupDropOutsideThreshold rectifyDistantPointsFailureUsing isTollApplicable enableTollCrossedNotifications accWaypoints allWaypoints calculationFailed passedThroughDrop isMeterRide = do
  prevBatchTwoEndPoints :: Maybe [LatLong] <- Redis.safeGet $ lastTwoOnRidePointsRedisKey driverId
  let prevPoints = fromMaybe [] prevBatchTwoEndPoints
      modifiedAccurateWaypoints = prevPoints <> accWaypoints
      modifiedAllWaypoints = prevPoints <> toList allWaypoints
      mbPreviousRouteSegment = lineSegmentFromPoints prevPoints
  (routeDeviation, tollRouteDeviation, isTollPresentOnCurrentRoute) <- updateRouteDeviation driverId modifiedAccurateWaypoints modifiedAllWaypoints mbPreviousRouteSegment
  when (isTollApplicable && enableTollCrossedNotifications && isTollPresentOnCurrentRoute) $
    fork "Toll Crossed OnUpdate" $ do
      sendTollCrossedNotificationToDriver driverId
      sendTollCrossedUpdateToBAP driverId
  unless (null accWaypoints) $ do
    let currentLastTwoPoints = takeLastTwo (toList accWaypoints)
    Redis.setExp (lastTwoOnRidePointsRedisKey driverId) currentLastTwoPoints onRideStateExpiry
    _ <- processPassedThroughDrop
    let snapToRoadCallCondition = routeDeviation || pickupDropOutsideThreshold || isJust rectifyDistantPointsFailureUsing || isJust estTollCharges || tollRouteDeviation
    if ending
      then do
        let estimatedTollInfo =
              estimatedTollInfoFromCharges
                <$> estTollCharges
                <*> estTollNames
                <*> estTollIds
        (distanceToBeUpdated, tollChargesInfo) <-
          if snapToRoadCallCondition
            then pure (estDist, estimatedTollInfo)
            else getTravelledDistanceAndTollInfo driverId estDist estimatedTollInfo
        let routeMismatchCondition =
              not snapToRoadCallCondition
                && ( (isTollApplicable && ((.tollCharges) <$> tollChargesInfo) /= estTollCharges)
                       || maybe False (\threshold -> abs (distanceToBeUpdated - estDist) > threshold) routeMismatchThresholdAtRideEnd
                   )
        when routeMismatchCondition $ do
          logInfo $ "Cached route disagrees with the quote at ride end (distance " <> show distanceToBeUpdated <> ", tolls " <> show tollChargesInfo <> " vs quoted distance " <> show estDist <> ", tolls " <> show estTollCharges <> "), snapping the GPS for driverId " <> driverId.getId
          markRouteDeviatedAtRideEnd driverId
        if snapToRoadCallCondition || routeMismatchCondition
          then do
            currSnapToRoadState <- processSnapToRoadCall mbPreviousRouteSegment
            updateDistance driverId currSnapToRoadState.distanceTravelled currSnapToRoadState.googleSnapToRoadCalls currSnapToRoadState.osrmSnapToRoadCalls currSnapToRoadState.numberOfSelfTuned calculationFailed
            when isTollApplicable $ do
              mbTollCharges :: Maybe HighPrecMoney <- Redis.safeGet (onRideTollChargesKey driverId)
              tollNames :: [Text] <- Redis.lRange (onRideTollNamesKey driverId) 0 (-1)
              tollIds :: [Text] <- Redis.lRange (onRideTollIdsKey driverId) 0 (-1)
              whenJust mbTollCharges $ \tollCharges -> updateTollChargesAndNamesAndIds driverId tollCharges tollNames tollIds
          else do
            updateDistance driverId (metersToHighPrecMeters distanceToBeUpdated) 0 0 (Just 0) calculationFailed
            whenJust tollChargesInfo $ \tollInfo ->
              when isTollApplicable $
                updateTollChargesAndNamesAndIds driverId tollInfo.tollCharges tollInfo.tollNames tollInfo.tollIds
      else do
        isAtLeastBatchPlusOne <- atLeastBatchPlusOne
        when (snapToRoadCallCondition && isAtLeastBatchPlusOne) $ do
          currSnapToRoadState <- processSnapToRoadCall mbPreviousRouteSegment
          updateDistance driverId currSnapToRoadState.distanceTravelled currSnapToRoadState.googleSnapToRoadCalls currSnapToRoadState.osrmSnapToRoadCalls currSnapToRoadState.numberOfSelfTuned calculationFailed
          Redis.setExp (onRideSnapToRoadStateKey driverId) currSnapToRoadState onRideStateExpiry
  where
    pointsRemaining = (> 0) <$> getWaypointsNumber driverId
    continueCondition = if ending then pointsRemaining else atLeastBatchPlusOne
    atLeastBatchPlusOne = (> batchSize) <$> getWaypointsNumber driverId

    recalcDistanceBatches' mbPreviousRouteSegment isFirstCall snapToRoad'@SnapToRoadState {..} snapToRoadCallFailed = do
      batchLeft <- continueCondition
      if (batchLeft && not isMeterRide) || (batchLeft && isMeterRide && isFirstCall)
        then do
          (dist, newReferencePoint, startPatching, servicesUsed, snapCallFailed) <- recalcDistanceBatchStep h isMeterRide distanceCalcReferencePoint rectifyDistantPointsFailureUsing isTollApplicable driverId mbPreviousRouteSegment
          let googleCalled = Google `elem` servicesUsed
              osrmCalled = OSRM `elem` servicesUsed
              selfTunedCount = SelfTuned `elem` servicesUsed
              isPassedThroughDrop = bool passThroughDropThreshold (Just True) passedThroughDrop
              updDistance = bool dist (distanceTravelled + dist) (startPatching || fromMaybe True startPatchingDistance)
          if snapCallFailed
            then pure (SnapToRoadState distanceTravelled (googleSnapToRoadCalls + fromBool googleCalled) (osrmSnapToRoadCalls + fromBool osrmCalled) ((\numberOfSelfTuned' -> fromBool selfTunedCount + numberOfSelfTuned') <$> numberOfSelfTuned) isPassedThroughDrop (Just (startPatching || fromMaybe True startPatchingDistance)) newReferencePoint, snapCallFailed)
            else recalcDistanceBatches' mbPreviousRouteSegment False (SnapToRoadState updDistance (googleSnapToRoadCalls + fromBool googleCalled) (osrmSnapToRoadCalls + fromBool osrmCalled) ((\numberOfSelfTuned' -> fromBool selfTunedCount + numberOfSelfTuned') <$> numberOfSelfTuned) isPassedThroughDrop (Just (startPatching || fromMaybe True startPatchingDistance)) newReferencePoint) snapCallFailed
        else pure (snapToRoad', snapToRoadCallFailed)

    processSnapToRoadCall mbPreviousRouteSegment = do
      prevSnapToRoadState :: SnapToRoadState <-
        Redis.safeGet (onRideSnapToRoadStateKey driverId)
          <&> fromMaybe (SnapToRoadState 0 0 0 (Just 0) (Just passedThroughDrop) (Just False) Nothing)
      (currSnapToRoadState, snapToRoadCallFailed) <- recalcDistanceBatches' mbPreviousRouteSegment True prevSnapToRoadState False
      when snapToRoadCallFailed $ do
        updateDistance driverId currSnapToRoadState.distanceTravelled currSnapToRoadState.googleSnapToRoadCalls currSnapToRoadState.osrmSnapToRoadCalls currSnapToRoadState.numberOfSelfTuned calculationFailed
        throwError $ InternalError $ "Snap to road call failed for driverId =" <> driverId.getId
      return currSnapToRoadState

    processPassedThroughDrop = do
      prevSnapToRoadState :: SnapToRoadState <-
        Redis.safeGet (onRideSnapToRoadStateKey driverId)
          <&> fromMaybe (SnapToRoadState 0 0 0 (Just 0) (Just passedThroughDrop) (Just False) Nothing)
      let isPassedThroughDrop = bool prevSnapToRoadState.passThroughDropThreshold (Just True) passedThroughDrop
      let currSnapToRoadState = prevSnapToRoadState {passThroughDropThreshold = isPassedThroughDrop}
      Redis.setExp (onRideSnapToRoadStateKey driverId) currSnapToRoadState onRideStateExpiry

recalcDistanceBatchStep ::
  (CacheFlow m r, Monad m, Log m, MonadFlow m) =>
  RideInterpolationHandler person m ->
  Bool ->
  Maybe LatLong ->
  Maybe MapsServiceConfig ->
  Bool ->
  Id person ->
  Maybe LineSegment ->
  m (HighPrecMeters, Maybe LatLong, Bool, [MapsService], Bool)
recalcDistanceBatchStep RideInterpolationHandler {..} isMeterRide distanceCalcReferencePoint rectifyDistantPointsFailureUsing isTollApplicable driverId mbPreviousRouteSegment = do
  (startPatching, distanceCalcReferencePoint') <-
    if isMeterRide
      then do
        pointsTillNow <- getWaypointsNumber driverId
        let pointToRemove = pointsTillNow - maxSnapToRoadReqPoints
        when (pointToRemove > 0) $ deleteFirstNwaypoints driverId pointToRemove
        pure $ bool (False, Nothing) (True, distanceCalcReferencePoint) (pointToRemove > 0) -- means we have covered 99 points once, now we have to start patching
      else pure (True, Nothing)
  batchWaypoints <- getFirstNwaypoints driverId (maxSnapToRoadReqPoints + 1)
  (distance, interpolatedWps, servicesUsed, snapToRoadFailed, mbTollChargesAndNames) <- interpolatePointsAndCalculateDistanceAndToll distanceCalcReferencePoint' rectifyDistantPointsFailureUsing isTollApplicable driverId mbPreviousRouteSegment batchWaypoints
  whenJust mbTollChargesAndNames $ \tollInfo -> do
    void $ Redis.rPushExp (onRideTollNamesKey driverId) tollInfo.tollNames 21600
    void $ Redis.rPushExp (onRideTollIdsKey driverId) tollInfo.tollIds 21600
    void $ Redis.incrby Redis.ApproxCounter (onRideTollChargesKey driverId) (round tollInfo.tollCharges.getHighPrecMoney)
    Redis.expire (onRideTollChargesKey driverId) 21600 -- 6 hours
  whenJust (nonEmpty interpolatedWps) $ \nonEmptyInterpolatedWps -> do
    addInterpolatedPoints driverId nonEmptyInterpolatedWps
  when snapToRoadFailed $ do
    whenJust (nonEmpty batchWaypoints) $ \nonEmptyBatchWaypoints ->
      addInterpolatedPoints driverId nonEmptyBatchWaypoints
  unless isMeterRide $ deleteFirstNwaypoints driverId maxSnapToRoadReqPoints -- delete the batch irrespective of the snapToRoadFailed
  unless snapToRoadFailed $ do
    logInfo $ mconcat ["points interpolation: input=", show batchWaypoints, "; output=", show interpolatedWps]
    logInfo $ mconcat ["calculated distance for ", show (length interpolatedWps), " points, ", "distance is ", show distance]
    when isTollApplicable $ do
      mbTollCharges :: Maybe HighPrecMoney <- Redis.safeGet (onRideTollChargesKey driverId)
      tollNames :: [Text] <- Redis.lRange (onRideTollNamesKey driverId) 0 (-1)
      tollIds :: [Text] <- Redis.lRange (onRideTollIdsKey driverId) 0 (-1)
      whenJust mbTollCharges $ \tollCharges -> updateTollChargesAndNamesAndIds driverId tollCharges tollNames tollIds
  let newReferencePoint = if snapToRoadFailed then Nothing else lastMaybe interpolatedWps
  pure (distance, newReferencePoint, startPatching, servicesUsed, snapToRoadFailed)
  where
    lastMaybe [] = Nothing
    lastMaybe xs = Just $ last xs

redisOnRideKeysCleanup :: (HedisFlow m env) => Id person -> m ()
redisOnRideKeysCleanup driverId = do
  Redis.del (lastTwoOnRidePointsRedisKey driverId)
  Redis.del (onRideSnapToRoadStateKey driverId)
  Redis.del (onRideTollChargesKey driverId)
  Redis.del (onRideTollNamesKey driverId)
  Redis.del (onRideTollIdsKey driverId)

-------------------------------------------------------------------------
mkRideInterpolationHandler ::
  ( HedisFlow m r,
    HasPrettyLogger m r,
    HasCallStack,
    Metrics.CoreMetrics m,
    EncFlow m r,
    HasFlowEnv m r '["snapToRoadSnippetThreshold" ::: HighPrecMeters],
    HasFlowEnv m r '["droppedPointsThreshold" ::: HighPrecMeters],
    HasFlowEnv m r '["osrmMatchThreshold" ::: HighPrecMeters]
  ) =>
  Integer ->
  Integer ->
  Bool ->
  (Id person -> HighPrecMeters -> Int -> Int -> Maybe Int -> Bool -> m ()) ->
  (Id person -> HighPrecMoney -> [Text] -> [Text] -> m ()) ->
  (Id person -> [LatLong] -> [LatLong] -> Maybe LineSegment -> m (Bool, Bool, Bool)) ->
  (Maybe (Id person) -> Maybe LineSegment -> RoutePoints -> m (Maybe TollInfo)) ->
  (Id person -> Meters -> Maybe TollInfo -> m (Meters, Maybe TollInfo)) ->
  Maybe Meters ->
  (Id person -> m ()) ->
  Bool ->
  (Maybe MapsServiceConfig -> Maps.SnapToRoadReq -> m ([Maps.MapsService], Either String Maps.SnapToRoadResp)) ->
  (Id person -> m ()) ->
  (Id person -> m ()) ->
  RideInterpolationHandler person m
mkRideInterpolationHandler batchSize maxSnapToRoadReqPoints isEndRide updateDistance updateTollChargesAndNamesAndIds updateRouteDeviation getTollInfoOnTheRoute getTravelledDistanceAndTollInfo routeMismatchThresholdAtRideEnd markRouteDeviatedAtRideEnd getRecomputeIfPickupDropNotOutsideOfThreshold snapToRoadCall sendTollCrossedNotificationToDriver sendTollCrossedUpdateToBAP =
  RideInterpolationHandler
    { batchSize = batchSize,
      maxSnapToRoadReqPoints = maxSnapToRoadReqPoints,
      addPoints = addPointsImplementation,
      clearLocationUpdates = clearLocationUpdatesImplementation,
      getWaypointsNumber = getWaypointsNumberImplementation,
      getFirstNwaypoints = getFirstNwaypointsImplementation,
      getAllWaypoints = getAllWaypointsImplementation,
      deleteFirstNwaypoints = deleteFirstNwaypointsImplementation,
      addInterpolatedPoints = addInterpolatedPointsImplementation,
      clearInterpolatedPoints = clearInterpolatedPointsImplementation,
      getInterpolatedPoints = getInterpolatedPointsImplementation,
      expireInterpolatedPoints = expireInterpolatedPointsImplementation,
      interpolatePointsAndCalculateDistanceAndToll = interpolatePointsAndCalculateDistanceAndTollImplementation isEndRide snapToRoadCall getTollInfoOnTheRoute,
      isDistanceCalculationFailed = isDistanceCalculationFailedImplementation,
      wrapDistanceCalculation = wrapDistanceCalculationImplementation,
      ..
    }

makeWaypointsRedisKey :: Id person -> Text
makeWaypointsRedisKey driverId = mconcat ["waypoints", ":", driverId.getId]

addPointsImplementation :: (HedisFlow m env) => Id person -> NonEmpty LatLong -> m ()
addPointsImplementation driverId waypoints = do
  let key = makeWaypointsRedisKey driverId
      numPoints = length waypoints
  rPush key waypoints
  Hedis.expire key onRidePointsExpiry
  logInfo $ mconcat ["added ", show numPoints, " points for driverId = ", driverId.getId]

makeEditDestinationWaypointsRedisKey :: Id person -> Text
makeEditDestinationWaypointsRedisKey driverId = mconcat ["editDestinationWaypoints", ":", driverId.getId]

makeEditDestinationSnappedWaypointsRedisKey :: Id person -> Text
makeEditDestinationSnappedWaypointsRedisKey driverId = mconcat ["editDestinationSnappedWaypoints", ":", driverId.getId]

addEditDestinationSnappedWayPoints :: (HedisFlow m env) => Id person -> NonEmpty (LatLong, Bool) -> m ()
addEditDestinationSnappedWayPoints driverId waypoints = do
  let key = makeEditDestinationSnappedWaypointsRedisKey driverId
  rPush key waypoints
  Hedis.expire key 86400 -- 24 hours

deleteAndPushEditDestinationSnappedWayPoints :: (HedisFlow m env) => Id person -> NonEmpty (LatLong, Bool) -> m ()
deleteAndPushEditDestinationSnappedWayPoints driverId waypoints = do
  let key = makeEditDestinationSnappedWaypointsRedisKey driverId
  Hedis.del key
  rPush key waypoints
  Hedis.expire key 86400 -- 24 hours

getEditDestinationSnappedWaypoints :: (HedisFlow m env, MonadTime m, Log m) => Id person -> m [(LatLong, Bool)]
getEditDestinationSnappedWaypoints driverId = lRange (makeEditDestinationSnappedWaypointsRedisKey driverId) 0 (-1)

deleteEditDestinationSnappedWaypoints :: (HedisFlow m env) => Id person -> m ()
deleteEditDestinationSnappedWaypoints driverId = do
  let key = makeEditDestinationSnappedWaypointsRedisKey driverId
  Hedis.del key

addEditDestinationPoints :: (HedisFlow m env) => Id person -> NonEmpty (LatLong, Int64) -> m ()
addEditDestinationPoints driverId waypointsWithTime = do
  let key = makeEditDestinationWaypointsRedisKey driverId
  rPush key waypointsWithTime
  Hedis.expire key 86400 -- 24 hours

deleteEditDestinationWaypoints :: (HedisFlow m env) => Id person -> m ()
deleteEditDestinationWaypoints driverId = do
  let key = makeEditDestinationWaypointsRedisKey driverId
  Hedis.del key

getEditDestinationWaypoints :: (HedisFlow m env, MonadTime m, Log m) => Id person -> m [(LatLong, Int64)]
getEditDestinationWaypoints driverId = lRange (makeEditDestinationWaypointsRedisKey driverId) 0 (-1)

clearLocationUpdatesImplementation :: (HedisFlow m env) => Id person -> m ()
clearLocationUpdatesImplementation driverId = do
  let key = makeWaypointsRedisKey driverId
  clearList key
  logInfo $ mconcat ["cleared location updates for driverId = ", driverId.getId]
  resetFailedDistanceCalculationFlag driverId

getWaypointsNumberImplementation :: (HedisFlow m env) => Id person -> m Integer
getWaypointsNumberImplementation = lLen . makeWaypointsRedisKey

getFirstNwaypointsImplementation :: (HedisFlow m env) => Id person -> Integer -> m [LatLong]
getFirstNwaypointsImplementation driverId num = lRange (makeWaypointsRedisKey driverId) 0 (num - 1)

getAllWaypointsImplementation :: (HedisFlow m env) => Id person -> m [LatLong]
getAllWaypointsImplementation driverId = lRange (makeWaypointsRedisKey driverId) 0 (-1)

deleteFirstNwaypointsImplementation :: (HedisFlow m env) => Id person -> Integer -> m ()
deleteFirstNwaypointsImplementation driverId numToDel = lTrim (makeWaypointsRedisKey driverId) numToDel (-1)

makeInterpolatedPointsRedisKey :: Id person -> Text
makeInterpolatedPointsRedisKey driverId = mconcat ["interpolatedPoints", ":", driverId.getId]

addInterpolatedPointsImplementation :: (HedisFlow m env) => Id person -> NonEmpty LatLong -> m ()
addInterpolatedPointsImplementation driverId waypoints = do
  let key = makeInterpolatedPointsRedisKey driverId
      numPoints = length waypoints
  rPush key waypoints
  Hedis.expire key onRidePointsExpiry
  logInfo $ mconcat ["added ", show numPoints, " interpolated points for driverId = ", driverId.getId]

clearInterpolatedPointsImplementation :: HedisFlow m env => Id person -> m ()
clearInterpolatedPointsImplementation driverId = do
  let key = makeInterpolatedPointsRedisKey driverId
  clearList key
  redisOnRideKeysCleanup driverId
  logInfo $ mconcat ["cleared interpolated location updates for driverId = ", driverId.getId]

-- | Drops every Redis key the distance accumulator keeps for @driverId@: the raw waypoint
-- buffer, the interpolated points, the last-two-points carry-over and the cumulative
-- 'SnapToRoadState' (whose @distanceTravelled@ is what each batch adds onto). Callers pass
-- the id of the leg they are resetting — the pickup leg uses a distinct suffixed id, so
-- resetting it never touches the on-ride buffers. Safe to call when nothing is buffered.
clearAccumulatedDistanceState :: HedisFlow m env => Id person -> m ()
clearAccumulatedDistanceState driverId = do
  clearLocationUpdatesImplementation driverId
  clearInterpolatedPointsImplementation driverId

getInterpolatedPointsImplementation :: HedisFlow m env => Id person -> m [LatLong]
getInterpolatedPointsImplementation = Hedis.getList . makeInterpolatedPointsRedisKey

lineSegmentFromPoints :: [LatLong] -> Maybe LineSegment
lineSegmentFromPoints [startPoint, endPoint] = Just $ LineSegment startPoint endPoint
lineSegmentFromPoints _ = Nothing

expireInterpolatedPointsImplementation :: HedisFlow m env => Id person -> m ()
expireInterpolatedPointsImplementation driverId = do
  let key = makeInterpolatedPointsRedisKey driverId
  Hedis.expire key 86400 -- 24 hours

interpolatePointsAndCalculateDistanceAndTollImplementation ::
  ( HasCallStack,
    EncFlow m r,
    Metrics.CoreMetrics m,
    HasFlowEnv m r '["snapToRoadSnippetThreshold" ::: HighPrecMeters],
    HasFlowEnv m r '["droppedPointsThreshold" ::: HighPrecMeters],
    HasFlowEnv m r '["osrmMatchThreshold" ::: HighPrecMeters]
  ) =>
  Bool ->
  (Maybe MapsServiceConfig -> Maps.SnapToRoadReq -> m ([Maps.MapsService], Either String Maps.SnapToRoadResp)) ->
  (Maybe (Id person) -> Maybe LineSegment -> RoutePoints -> m (Maybe TollInfo)) ->
  Maybe LatLong ->
  Maybe MapsServiceConfig ->
  Bool ->
  Id person ->
  Maybe LineSegment ->
  [LatLong] ->
  m (HighPrecMeters, [LatLong], [Maps.MapsService], Bool, Maybe TollInfo)
interpolatePointsAndCalculateDistanceAndTollImplementation isEndRide snapToRoadCall getTollInfoOnTheRoute distanceCalcReferencePoint rectifyDistantPointsFailureUsing isTollApplicable driverId mbPreviousRouteSegment wps = do
  if isEndRide && isAllPointsEqual wps
    then pure (0, take 1 wps, [], False, Nothing)
    else do
      (servicesUsed, res) <- snapToRoadCall rectifyDistantPointsFailureUsing $ Maps.SnapToRoadReq {points = wps, distanceUnit = Meter, calculateDistanceFrom = distanceCalcReferencePoint}
      case res of
        Left _ -> pure (0, [], [], True, Nothing)
        Right response -> do
          tollInfo <-
            if isTollApplicable
              then getTollInfoOnTheRoute (Just driverId) mbPreviousRouteSegment response.snappedPoints
              else return Nothing
          pure (response.distance, response.snappedPoints, servicesUsed, False, tollInfo)

isAllPointsEqual :: [LatLong] -> Bool
isAllPointsEqual [] = True
isAllPointsEqual [_] = True
isAllPointsEqual (x : xs) = all (\t -> (abs (x.lat - t.lat) <= eps) && (abs (x.lon - t.lon) <= eps)) xs

eps :: Double
eps = 0.0001

getPassedThroughDrop :: (HedisFlow m env) => Id person -> m Bool
getPassedThroughDrop driverId = do
  prevSnapToRoadState :: SnapToRoadState <-
    Redis.safeGet (onRideSnapToRoadStateKey driverId)
      <&> fromMaybe (SnapToRoadState 0 0 0 (Just 0) (Just False) (Just False) Nothing)
  fromMaybe False <$> pure prevSnapToRoadState.passThroughDropThreshold

getTravelledDistance :: (HedisFlow m env) => Id person -> m HighPrecMeters
getTravelledDistance driverId = do
  prevSnapToRoadState :: SnapToRoadState <-
    Redis.safeGet (onRideSnapToRoadStateKey driverId)
      <&> fromMaybe (SnapToRoadState 0 0 0 (Just 0) (Just False) (Just False) Nothing)
  pure prevSnapToRoadState.distanceTravelled

updatePassedThroughDrop :: (HedisFlow m env) => Id person -> m ()
updatePassedThroughDrop driverId = do
  prevSnapToRoadState :: SnapToRoadState <-
    Redis.safeGet (onRideSnapToRoadStateKey driverId)
      <&> fromMaybe (SnapToRoadState 0 0 0 (Just 0) (Just False) (Just False) Nothing)
  Redis.setExp (onRideSnapToRoadStateKey driverId) prevSnapToRoadState {passThroughDropThreshold = Just False} onRideStateExpiry
