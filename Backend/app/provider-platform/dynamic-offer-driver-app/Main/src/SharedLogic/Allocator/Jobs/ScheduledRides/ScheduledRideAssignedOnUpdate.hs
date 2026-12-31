{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
--}

module SharedLogic.Allocator.Jobs.ScheduledRides.ScheduledRideAssignedOnUpdate where

import qualified AWS.S3 as S3
import qualified Control.Monad.Catch as C
import qualified Data.HashMap.Strict as HMS
import qualified Data.Map as M
import qualified Domain.Action.UI.Ride.CancelRide as RideCancel
import qualified Domain.Types.Booking as DRB
import Domain.Types.CancellationReason as DCR
import qualified Domain.Types.DriverLocation as Fields
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.TransporterConfig as DTC
import qualified Domain.Types.Vehicle as DVeh
import qualified Environment
import Kernel.Beam.Functions (runInReplica)
import Kernel.External.Maps.HasCoordinates (HasCoordinates (..))
import Kernel.External.Maps.Interface.Types
import Kernel.External.Maps.Types (LatLong (..))
import qualified Kernel.External.Maps.Types as Maps
import Kernel.External.Types
import Kernel.Prelude
import qualified Kernel.Storage.Clickhouse.Config as CH
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (KafkaProducerTools)
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics, DeploymentVersion)
import Kernel.Types.Id (Id)
import Kernel.Types.Version (CloudType)
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Finance.Core.Types as Finance
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import Lib.Scheduler
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import Lib.SessionizerMetrics.Types.Event
import SharedLogic.Allocator
import qualified SharedLogic.Analytics as Analytics
import SharedLogic.CallBAP
import SharedLogic.CallBAPInternal
import qualified SharedLogic.External.LocationTrackingService.Flow as LF
import qualified SharedLogic.External.LocationTrackingService.Flow as LTF
import qualified SharedLogic.External.LocationTrackingService.Types as LT
import SharedLogic.GoogleTranslate (TranslateFlow)
import qualified SharedLogic.ScheduledBooking.OverlapCheck as SBOC
import SharedLogic.SearchTry (scheduledRideActivationChecksEnabled)
import qualified SharedLogic.SearchTryLocker as CS
import qualified Storage.CachedQueries.ValueAddNP as CValueAddNP
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.Ride as QRide
import qualified Storage.Queries.Vehicle as QVeh
import qualified Tools.Fields as Fields
import qualified Tools.Maps as TMaps
import qualified Tools.Metrics as Metrics
import TransactionLogs.Types

type ScheduledRideAssignedOnUpdateFlow m r c =
  ( EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    CacheFlow m r,
    HasField "modelNamesHashMap" r (HMS.HashMap Text Text),
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["cloudType" ::: Maybe CloudType],
    HasField "s3Env" r (S3.S3Env m),
    LT.HasLocationService m r,
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    EsqDBReplicaFlow m r,
    HasField "searchRequestExpirationSeconds" r NominalDiffTime,
    HasField "jobInfoMap" r (M.Map Text Bool),
    HasField "maxShards" r Int,
    HasField "schedulerSetName" r Text,
    HasField "schedulerType" r SchedulerType,
    Metrics.HasSendSearchRequestToDriverMetrics m r,
    Metrics.HasDriverSearchRequestResponseMetrics m r,
    Metrics.HasBPPMetrics m r,
    HasLongDurationRetryCfg r c,
    HasField "singleBatchProcessingTempDelay" r NominalDiffTime,
    TranslateFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    EventStreamFlow m r,
    Redis.HedisLTSFlowEnv r,
    Metrics.HasCoreMetrics r,
    HasField "enableAPILatencyLogging" r Bool,
    HasField "enableAPIPrometheusMetricLogging" r Bool,
    HasFlowEnv m r '["appBackendBapInternal" ::: AppBackendBapInternal],
    HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
    HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
    HasField "blackListedJobs" r [Text],
    HasField "enableLtsPoolDataForPooling" r Bool,
    HasField "ijBehaviorTickPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg),
    CH.ClickhouseFlow m r,
    Finance.HasActorInfo m r,
    BeamFlow m r,
    CoreMetrics m,
    HasField "driverQuoteExpirationSeconds" r NominalDiffTime,
    HasFlowEnv m r '["version" ::: DeploymentVersion],
    HasPrettyLogger m r,
    ServiceFlow m r,
    HasField "quoteRespondCoolDown" r Int,
    HasField "driverUnlockDelay" r Seconds,
    C.MonadCatch m,
    Analytics.PublishesFleetAnalytics m
  )

sendScheduledRideAssignedOnUpdate ::
  ScheduledRideAssignedOnUpdateFlow m r c =>
  Job 'ScheduledRideAssignedOnUpdate ->
  m ExecutionResult
sendScheduledRideAssignedOnUpdate Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) do
  mbRide <- QRide.findById jobInfo.jobData.rideId
  maybe (return $ Terminate "Job Terminated because Ride not found") handleScheduledRide mbRide
  where
    jobData = jobInfo.jobData
    bookingId = jobData.bookingId
    driverId = jobData.driverId

    handleScheduledRide ride
      | ride.status /= DRide.UPCOMING = return $ Terminate "Job is terminated due to invalid ride status "
      | otherwise = do
        mbActivationData <- mkScheduledActivationData ride
        maybe
          (cancelOrReallocateWithReason ride "Ride is Reallocated driverInfo/driver/vehicle/booking/transporterConfig not found" (RideCancel.ApplicationRequestorId id.getId))
          (handleScheduledActivation ride)
          mbActivationData

    handleScheduledActivation ride (driverInfo, booking, driver, vehicle, transporterConfig)
      | not activationChecksEnabled && driverInfo.onRide = do
        now <- getCurrentTime
        logWarning "Scheduled ride activation skipped because driver is on another ride and activation checks are disabled; ops intervention required"
        return $ ReSchedule (addUTCTime transporterConfig.scheduledRideJobRescheduleTime now) -- might keep rescheduling, leaving it to ops
      | not activationChecksEnabled = do
        logWarning "Scheduled ride activation checks are off for this booking, activating scheduled ride without scheduler checks"
        activateScheduledRide driverId bookingId booking ride driver vehicle transporterConfig
        return Complete
      -- the checks are against this booking's own pickup, time and place: the driver's earliest hold
      -- (driverInfo.latestScheduledBooking / latestScheduledPickup) is this booking only while a driver may hold one
      -- scheduled ride, and may be cleared
      | otherwise = runScheduledActivationChecks ride driverInfo booking driver vehicle transporterConfig booking.startTime
      where
        activationChecksEnabled = scheduledRideActivationChecksEnabled booking.tripCategory transporterConfig.scheduledRideConfig

    mkScheduledActivationData ride = do
      runMaybeT $ do
        driverInfo <- MaybeT $ QDI.findById driverId
        driver <- MaybeT . runInReplica $ QP.findById driverId
        booking <- MaybeT $ QBooking.findById bookingId
        vehicle <- MaybeT . runInReplica $ QVeh.findById driverId
        transporterConfig <- MaybeT $ getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = ride.merchantOperatingCityId.getId}) Nothing
        return (driverInfo, booking, driver, vehicle, transporterConfig)

    runScheduledActivationChecks ride driverInfo booking driver vehicle transporterConfig scheduledPickupTime
      | not driverInfo.active = do
        cancelOrReallocateWithReason ride "Ride is Reallocated because driver is not active" (RideCancel.ApplicationRequestorId id.getId)
      | driverInfo.onRide = waitForCurrentRideToFinish ride booking transporterConfig scheduledPickupTime
      | otherwise = checkFreeDriverCanReachPickup ride booking driver vehicle transporterConfig scheduledPickupTime

    checkFreeDriverCanReachPickup ride booking driver vehicle transporterConfig scheduledPickupTime = do
      mbCurrentDriverLocation <- fetchDriverLocation "driversLocation:callPayout"
      maybe
        (cancelOrReallocateWithReason ride "Ride is Reallocated current driver location not found" (RideCancel.ApplicationRequestorId id.getId))
        ( \dloc -> do
            let merchantId = booking.providerId
                merchantOperatingCityId = booking.merchantOperatingCityId
                pickupLoc = LatLong {lat = booking.fromLocation.lat, lon = booking.fromLocation.lon}
                currentDriverLocation = LatLong {lat = dloc.lat, lon = dloc.lon}
                requestor = RideCancel.MerchantRequestorId (merchantId, merchantOperatingCityId)
                req =
                  TMaps.GetDistanceReq
                    { origin = currentDriverLocation,
                      destination = pickupLoc,
                      travelMode = Just TMaps.CAR,
                      distanceUnit = Meter,
                      sourceDestinationMapping = Nothing
                    }
            responseArray <- getDistancesWithRetry scheduledActivationDistanceRetries [req] (TMaps.getDistanceForScheduledRides merchantId ride.merchantOperatingCityId (Just ride.id.getId))
            whenDriverCanReachPickup ride transporterConfig scheduledPickupTime responseArray (RideCancel.ApplicationRequestorId id.getId) requestor $ do
              activateScheduledRide driverId bookingId booking ride driver vehicle transporterConfig
              return Complete
        )
        mbCurrentDriverLocation

    waitForCurrentRideToFinish ride booking transporterConfig scheduledPickupTime = do
      now <- getCurrentTime
      mbCurrentRideData <- runMaybeT $ do
        activeRide <- MaybeT $ QRide.getLatestActiveByDriverId driverId
        merchantId <- MaybeT $ return ride.merchantId
        dropLoc' <- MaybeT $ return activeRide.toLocation
        let dropLoc = LatLong {lat = dropLoc'.lat, lon = dropLoc'.lon}
            scheduledPickup = LatLong {lat = booking.fromLocation.lat, lon = booking.fromLocation.lon}
        return (dropLoc, merchantId, scheduledPickup)
      maybe
        (cancelOrReallocateWithReason ride "Ride is Reallocated because any one of the above values are Nothing." (RideCancel.ApplicationRequestorId id.getId))
        (\(dropLoc, merchantId, scheduledPickup) -> checkDriverCanFinishCurrentRide ride merchantId dropLoc scheduledPickup transporterConfig scheduledPickupTime now)
        mbCurrentRideData

    checkDriverCanFinishCurrentRide ride merchantId dropLoc scheduledPickup transporterConfig scheduledPickupTime now = do
      mbCurrentDriverLocation <- fetchDriverLocation "driversLocation:sendScheduledRideAssignedOnUpdate"
      maybe
        (cancelOrReallocateWithReason ride "Ride is Reallocated current driver location not found" (RideCancel.MerchantRequestorId (merchantId, ride.merchantOperatingCityId)))
        ( \dloc -> do
            let req1 =
                  TMaps.GetDistanceReq
                    { origin = LatLong {lat = dloc.lat, lon = dloc.lon},
                      destination = dropLoc,
                      travelMode = Just TMaps.CAR,
                      distanceUnit = Meter,
                      sourceDestinationMapping = Nothing
                    }
                req2 =
                  TMaps.GetDistanceReq
                    { origin = dropLoc,
                      destination = scheduledPickup,
                      travelMode = Just TMaps.CAR,
                      distanceUnit = Meter,
                      sourceDestinationMapping = Nothing
                    }
            responseArray <- getDistancesWithRetry scheduledActivationDistanceRetries [req1, req2] (TMaps.getDistanceForScheduledRides merchantId ride.merchantOperatingCityId (Just ride.id.getId))
            let requestor = RideCancel.MerchantRequestorId (merchantId, ride.merchantOperatingCityId)
            whenDriverCanReachPickup ride transporterConfig scheduledPickupTime responseArray requestor requestor $
              return $ ReSchedule (addUTCTime transporterConfig.scheduledRideJobRescheduleTime now)
        )
        mbCurrentDriverLocation

    whenDriverCanReachPickup ::
      ScheduledRideAssignedOnUpdateFlow m r c =>
      DRide.Ride ->
      DTC.TransporterConfig ->
      UTCTime ->
      [Result a b] ->
      RideCancel.RequestorId ->
      RideCancel.RequestorId ->
      m ExecutionResult ->
      m ExecutionResult
    whenDriverCanReachPickup ride transporterConfig scheduledPickupTime responseArray apiFailureRequestor tooFarRequestor onReachable
      | any resultFailed responseArray =
        cancelOrReallocateWithReason ride "Ride is Reallocated due to getDistance API failure" apiFailureRequestor
      | otherwise = do
        isDriverTooFar <- isDriverTooFarFromScheduledPickup transporterConfig (sumDuration responseArray) scheduledPickupTime
        if isDriverTooFar
          then cancelOrReallocateWithReason ride "Ride is Cancelled because driver can't reach pickup of its scheduled booking on time" tooFarRequestor
          else onReachable

    cancelOrReallocateWithReason ::
      ScheduledRideAssignedOnUpdateFlow m r c =>
      DRide.Ride ->
      Text ->
      RideCancel.RequestorId ->
      m ExecutionResult
    cancelOrReallocateWithReason ride cReason requestor = do
      cancelOrReallocate ride cReason True requestor
      return $ Terminate ("Job is Terminated and " <> cReason)

    fetchDriverLocation logTag = do
      driverLocations <- withTryCatch logTag $ LTF.driversLocation [driverId]
      case driverLocations of
        Left err -> do
          logError $ logTag <> " failed: " <> show err
          return Nothing
        Right locations -> return $ listToMaybe locations

    isDriverTooFarFromScheduledPickup transporterConfig estimatedDurationSeconds scheduledPickupTime = do
      now <- getCurrentTime
      let expectedEndTime = addUTCTime (secondsToNominalDiffTime estimatedDurationSeconds) now
      let scheduledPickupTimeWithGraceTime = addUTCTime (transporterConfig.graceTimeForScheduledRidePickup) scheduledPickupTime
      return $ expectedEndTime > scheduledPickupTimeWithGraceTime

activateScheduledRide ::
  ScheduledRideAssignedOnUpdateFlow m r c =>
  Id DP.Person ->
  Id DRB.Booking ->
  DRB.Booking ->
  DRide.Ride ->
  DP.Person ->
  DVeh.Vehicle ->
  DTC.TransporterConfig ->
  m ()
activateScheduledRide driverId bookingId booking ride driver vehicle transporterConfig =
  -- under the ride's activation lock, and only while the ride is still upcoming: the scheduler's job, the driver's own
  -- read of the ride ('activateScheduledRideIfDue') and an activation at the pickup can all arrive at once
  Redis.whenWithLockRedis (activationLockKey ride.id) 10 $ do
    stillUpcoming <- maybe False ((== DRide.UPCOMING) . (.status)) <$> QRide.findById ride.id
    when stillUpcoming $ do
      let merchantId = booking.providerId
          merchantOperatingCityId = booking.merchantOperatingCityId
      -- activation releases this hold: re-point the gate at the earliest remaining one (single-slot -> clear)
      -- recompute the gate under the per-driver hold lock to avoid racing an accept/release
      CS.withDriverScheduledHoldLock driverId $ do
        mbNextHold <- SBOC.nextScheduledHoldAfterRelease transporterConfig driverId bookingId
        void $ QDI.updateOnRideAndLatestScheduledBookingAndPickup True (fst <$> mbNextHold) (snd <$> mbNextHold) driverId
      whenJust (booking.toLocation) $ \toLoc -> do
        QDI.updateTripCategoryAndTripEndLocationByDriverId driverId (Just ride.tripCategory) (Just (Maps.LatLong toLoc.lat toLoc.lon))
      void $ QRide.updateStatus ride.id DRide.NEW
      void $ LF.rideDetails ride.id DRide.NEW booking.providerId ride.driverId booking.fromLocation.lat booking.fromLocation.lon (Just ride.isAdvanceBooking) (Just (LT.Car $ LT.CarRideInfo {pickupLocation = LatLong (booking.fromLocation.lat) (booking.fromLocation.lon), minDistanceBetweenTwoPoints = Nothing, rideStops = Just $ map (\stop -> LatLong stop.lat stop.lon) booking.stops, dropLocation = Nothing, isManualArrival = transporterConfig.enableManualArrival}))
      -- Forked: a BAP NACK throws, and the tail below still has the pickup monitor to schedule.
      fork "scheduled ride activation push to BAP" $ do
        notifyDriverOnScheduledRideAssigned booking ride driver
        -- The job still reports Complete so the pickup monitor gets scheduled, so a dropped push is only visible here: name the ids, since nothing retries.
        let logPushFailure pushResult = case pushResult of
              Left err -> logError $ "scheduled ride activation push to BAP failed; bookingId=" <> booking.id.getId <> " rideId=" <> ride.id.getId <> " bapId=" <> booking.bapId <> "; error: " <> show err
              Right _ -> pure ()
        -- 3P BAPs NACK a repeated RIDE_ASSIGNED; ours take it fine, so their activation message is unchanged.
        isValueAddNP <- CValueAddNP.isValueAddNP booking.bapId
        -- ride is the pre-activation copy (UPCOMING); the push must say NEW, or ours keeps the ride upcoming.
        let activatedRide = ride {DRide.status = DRide.NEW}
        -- For 3P BAPs, only the driver's /arrived/pickup call announces arrival, even if the driver is already at the pickup.
        if isValueAddNP
          then withTryCatch "scheduledRideActivationPush" (sendRideAssignedUpdateToBAP booking activatedRide driver vehicle) >>= logPushFailure
          else withTryCatch "scheduledRideActivationPush" (sendRideEnroutePickupStatusToBAP booking ride driver vehicle) >>= logPushFailure
      -- On activation, start the per-tick pickup monitor (distance or ETA per scheduledMonitoringMode); no-op when scheduled monitoring is unconfigured.
      whenJust transporterConfig.pickupStallMonitoringConfig $ \monitoringConfig ->
        when (isJust monitoringConfig.scheduledMonitoringMode) $
          createJobIn @_ @'CheckDriverPickupProgress (Just merchantId) (Just merchantOperatingCityId) (fromIntegral monitoringConfig.tickIntervalSec) $
            CheckDriverPickupProgressJobData
              { bookingId = booking.id,
                rideId = ride.id,
                driverId = driverId
              }

activationLockKey :: Id DRide.Ride -> Text
activationLockKey rideId = "ScheduledRideActivation:" <> rideId.getId

-- | A scheduled ride still upcoming once its activation time (pickup less the buffer) has passed is activated by the
-- driver's own read of it: the scheduler's job ('sendScheduledRideAssignedOnUpdate') did not run, or not yet. The driver
-- asking for the ride is live, so the job's reallocation checks are not run; a driver on another ride is left to the
-- job, which waits for that ride. Gives the ride as it is now.
activateScheduledRideIfDue ::
  ScheduledRideAssignedOnUpdateFlow m r c =>
  DRide.Ride ->
  DRB.Booking ->
  m DRide.Ride
activateScheduledRideIfDue ride booking
  | ride.status /= DRide.UPCOMING || not booking.isScheduled = pure ride
  | otherwise = do
    now <- getCurrentTime
    mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
    case mbTransporterConfig of
      Just transporterConfig | addUTCTime (negate transporterConfig.scheduleRideBufferTime) booking.startTime <= now -> do
        driverInfo <- QDI.findById ride.driverId
        driver <- runInReplica $ QP.findById ride.driverId
        vehicle <- runInReplica $ QVeh.findById ride.driverId
        case (driverInfo, driver, vehicle) of
          (Just info, Just driver', Just vehicle') | not info.onRide -> do
            logInfo $ "scheduled ride " <> ride.id.getId <> " activated on the driver's read: its activation time has passed"
            activateScheduledRide ride.driverId booking.id booking ride driver' vehicle' transporterConfig
            fromMaybe ride {DRide.status = DRide.NEW} <$> QRide.findById ride.id
          _ -> pure ride
      _ -> pure ride

cancelOrReallocate ::
  ( EsqDBFlow m r,
    EncFlow m r,
    HasHttpClientOptions r c,
    HasShortDurationRetryCfg r c,
    CacheFlow m r,
    HasField "modelNamesHashMap" r (HMS.HashMap Text Text),
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasField "s3Env" r (S3.S3Env m),
    LT.HasLocationService m r,
    HasFlowEnv m r '["cloudType" ::: Maybe CloudType],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    EsqDBReplicaFlow m r,
    HasField "searchRequestExpirationSeconds" r NominalDiffTime,
    HasField "jobInfoMap" r (M.Map Text Bool),
    HasField "maxShards" r Int,
    HasField "schedulerSetName" r Text,
    HasField "schedulerType" r SchedulerType,
    Metrics.HasSendSearchRequestToDriverMetrics m r,
    Metrics.HasDriverSearchRequestResponseMetrics m r,
    Metrics.HasBPPMetrics m r,
    HasLongDurationRetryCfg r c,
    HasField "singleBatchProcessingTempDelay" r NominalDiffTime,
    TranslateFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    EventStreamFlow m r,
    Redis.HedisLTSFlowEnv r,
    Metrics.HasCoreMetrics r,
    HasField "enableAPILatencyLogging" r Bool,
    HasField "enableAPIPrometheusMetricLogging" r Bool,
    HasFlowEnv m r '["appBackendBapInternal" ::: AppBackendBapInternal],
    HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
    HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
    HasField "blackListedJobs" r [Text],
    HasField "enableLtsPoolDataForPooling" r Bool,
    HasField "ijBehaviorTickPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg),
    CH.ClickhouseFlow m r,
    Finance.HasActorInfo m r,
    BeamFlow m r,
    CoreMetrics m,
    HasField "driverQuoteExpirationSeconds" r NominalDiffTime,
    HasFlowEnv m r '["version" ::: DeploymentVersion],
    HasPrettyLogger m r,
    ServiceFlow m r,
    HasField "quoteRespondCoolDown" r Int,
    HasField "driverUnlockDelay" r Seconds,
    C.MonadCatch m,
    Analytics.PublishesFleetAnalytics m
  ) =>
  DRide.Ride ->
  Text ->
  Bool ->
  RideCancel.RequestorId ->
  m ()
cancelOrReallocate ride cReason isForceReallocation req = do
  let cancelReq =
        RideCancel.CancelRideReq
          { reasonCode = DCR.CancellationReasonCode cReason,
            additionalInfo = Nothing,
            doCancellationRateBasedBlocking = Nothing
          }
  (_cancellationCnt, _isGoToDisabled) <- RideCancel.cancelRideImpl RideCancel.cancelRideHandle req ride.id cancelReq isForceReallocation False
  pure ()

data Result a b = APIFailed | DistanceResp (GetDistanceResp a b)

resultFailed :: Result a b -> Bool
resultFailed APIFailed = True
resultFailed _ = False

sumDuration :: [Result a b] -> Seconds
sumDuration = foldr accumulate 0
  where
    accumulate (DistanceResp resp) acc = acc + resp.duration
    accumulate APIFailed acc = acc

-- The one-shot activation gate is deadline-boxed: retry the distance call a bounded number of times
-- (immediate, no backoff) so a transient maps blip doesn't fail-closed reallocate, then fall through.
scheduledActivationDistanceRetries :: Int
scheduledActivationDistanceRetries = 3

getDistancesWithRetry ::
  ( ServiceFlow m r,
    HasCoordinates a,
    HasCoordinates b
  ) =>
  Int ->
  [TMaps.GetDistanceReq a b] ->
  ( TMaps.GetDistanceReq a b ->
    m (GetDistanceResp a b)
  ) ->
  m [Result a b]
getDistancesWithRetry attemptsLeft reqs func = do
  responseArray <- errorCatchAndHandle reqs func
  if any resultFailed responseArray && attemptsLeft > 1
    then do
      logWarning $ "scheduled activation getDistance failed, retrying (" <> show (attemptsLeft - 1) <> " attempts left)"
      getDistancesWithRetry (attemptsLeft - 1) reqs func
    else pure responseArray

errorCatchAndHandle ::
  ( ServiceFlow m r,
    HasCoordinates a,
    HasCoordinates b
  ) =>
  [TMaps.GetDistanceReq a b] ->
  ( TMaps.GetDistanceReq a b ->
    m (GetDistanceResp a b)
  ) ->
  m [Result a b]
errorCatchAndHandle reqs func = processRequests reqs
  where
    processRequests [] = return []
    processRequests (req : rest) = do
      resp <- withTryCatch "DistanceResp:errorCatchAndHandle" $ func req
      case resp of
        Left _ -> return [APIFailed]
        Right result -> do
          restResults <- processRequests rest
          return (DistanceResp result : restResults)
