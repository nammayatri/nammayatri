{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Proximity watchdog for a stand-by better-driver search: cancels it once the
-- currently-assigned driver gets close to pickup.
--
-- Its own job rather than part of CheckDriverPickupProgress, which doesn't run without
-- pickupStallMonitoringConfig and skips its distance maths for scheduled rides. Reads
-- LTS directly each tick rather than waiting for bulkLocPickupUpdate, which only fires
-- once ~100 points have piled up.
module SharedLogic.Allocator.Jobs.CheckBetterDriverSearchProximity (checkBetterDriverSearchProximity, betterDriverSearchProximityInitialDelaySec, cancelBetterDriverSearchAndPullOffers) where

import qualified AWS.S3 as S3
import qualified Data.HashMap.Strict as HMS
import qualified Data.Map as M
import qualified Domain.Types.Booking as DB
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.SearchRequest as DSR
import qualified Domain.Types.SearchRequestForDriver as DSRD
import qualified Domain.Types.SearchTry as DST
import Kernel.External.Maps (HasCoordinates (getCoordinates))
import Kernel.External.Maps.Types
import Kernel.External.Types
import Kernel.Prelude
import qualified Kernel.Storage.Clickhouse.Config as CH
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (KafkaProducerTools)
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics, DeploymentVersion)
import Kernel.Types.Id
import Kernel.Types.Version (CloudType)
import Kernel.Utils.CalculateDistance (distanceBetweenInMeters)
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Finance.Core.Types as Finance
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import Lib.Scheduler
import Lib.SessionizerMetrics.Types.Event
import SharedLogic.Allocator
import SharedLogic.CallBAP (betterDriverCutoffRadius)
import SharedLogic.CallBAPInternal (AppBackendBapInternal)
import qualified SharedLogic.DriverPool as DP
import qualified SharedLogic.External.LocationTrackingService.Flow as LTSF
import qualified SharedLogic.External.LocationTrackingService.Types as LT
import SharedLogic.GoogleTranslate (TranslateFlow)
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.DriverQuote as QDQ
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.SearchRequestForDriver as QSRD
import qualified Storage.Queries.SearchTry as QST
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Metrics as Metrics
import qualified Tools.Notifications as Notify
import TransactionLogs.Types

betterDriverSearchProximityInitialDelaySec :: NominalDiffTime
betterDriverSearchProximityInitialDelaySec = 10

proximityCheckFloorSec, proximityCheckCapSec :: Double
proximityCheckFloorSec = 5
proximityCheckCapSec = 50

proximityMinSpeedMps, proximityMaxSpeedMps, proximityFallbackSpeedMps :: Double
proximityMinSpeedMps = 2
proximityMaxSpeedMps = 25
proximityFallbackSpeedMps = 8

nextCheckDelay :: Double -> Maybe Double -> NominalDiffTime
nextCheckDelay distanceToAbortRadius mbObservedSpeed =
  let speedMps = max proximityMinSpeedMps . min proximityMaxSpeedMps $ fromMaybe proximityFallbackSpeedMps mbObservedSpeed
      secondsToReach = distanceToAbortRadius / speedMps
   in realToFrac . max proximityCheckFloorSec $ min proximityCheckCapSec secondsToReach

observedSpeedMps :: [LT.LocationUpdate] -> Maybe Double
observedSpeedMps locs = do
  (prev, curr) <- lastTwo locs
  t1 <- prev.ts
  t2 <- curr.ts
  let elapsedSec = fromIntegral (t2 - t1) :: Double
      movedMeters = realToFrac (distanceBetweenInMeters (LatLong prev.lat prev.lon) (LatLong curr.lat curr.lon)) :: Double
  if elapsedSec > 0 then Just (movedMeters / elapsedSec) else Nothing
  where
    lastTwo [a, b] = Just (a, b)
    lastTwo (_ : xs) = lastTwo xs
    lastTwo [] = Nothing

checkBetterDriverSearchProximity ::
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
    Metrics.HasCoreMetrics r,
    HasField "enableAPILatencyLogging" r Bool,
    HasField "enableAPIPrometheusMetricLogging" r Bool,
    HasFlowEnv m r '["appBackendBapInternal" ::: AppBackendBapInternal],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasField "serviceClickhouseCfg" r CH.ClickhouseCfg,
    HasField "serviceClickhouseEnv" r CH.ClickhouseEnv,
    HasField "blackListedJobs" r [Text],
    HasField "enableLtsPoolDataForPooling" r Bool,
    Redis.HedisLTSFlowEnv r,
    CH.ClickhouseFlow m r,
    Finance.HasActorInfo m r,
    BeamFlow m r,
    CoreMetrics m,
    HasField "driverQuoteExpirationSeconds" r NominalDiffTime,
    HasFlowEnv m r '["version" ::: DeploymentVersion],
    HasPrettyLogger m r,
    ServiceFlow m r,
    HasField "quoteRespondCoolDown" r Int,
    HasField "driverUnlockDelay" r Seconds
  ) =>
  Job 'CheckBetterDriverSearchProximity ->
  m ExecutionResult
checkBetterDriverSearchProximity Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) do
  let jobData = jobInfo.jobData
      searchTryId = jobData.searchTryId
      bookingId = jobData.bookingId
      rideId = jobData.rideId
      driverId = jobData.driverId
      merchantId = jobData.merchantId
      rescheduleIn waitFor = do
        now <- getCurrentTime
        return $ ReSchedule (addUTCTime waitFor now)
  mbSearchTry <- QST.findById searchTryId
  case mbSearchTry of
    Nothing -> return $ Terminate "Stand-by search try not found"
    Just searchTry
      | searchTry.status /= DST.ACTIVE -> return Complete -- already resolved (swapped, cancelled, or expired) elsewhere
      | searchTry.searchRepeatType /= DST.BETTER_DRIVER_SEARCH -> return Complete -- promoted to a real reallocation; no longer this job's concern
      | otherwise -> do
        mbBooking <- QBooking.findById bookingId
        case mbBooking of
          Nothing -> return $ Terminate "Booking not found"
          Just booking -> do
            mbTransporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
            case mbTransporterConfig >>= (.betterDriverSearchMaxRadiusMeters) of
              Nothing -> return $ Terminate "No better-driver search radius configured for this city"
              Just searchRadius -> do
                driverLocationResp <- LTSF.pickupDriverLocation rideId merchantId driverId
                case lastMaybe driverLocationResp.loc of
                  Nothing -> rescheduleIn betterDriverSearchProximityInitialDelaySec -- no fresh pickup-leg location yet
                  Just latest -> do
                    cutoffRadius <- betterDriverCutoffRadius searchRadius (mbTransporterConfig >>= (.betterDriverProximityAbortRadiusMeters)) booking driverId
                    let pickupLoc = getCoordinates booking.fromLocation
                        distance = distanceBetweenInMeters (LatLong latest.lat latest.lon) pickupLoc
                    if distance < cutoffRadius
                      then do
                        QST.cancelBetterDriverSearch searchTry.requestId bookingId.getId
                        pullActiveRequests merchantId searchTry
                        return Complete
                      else rescheduleIn $ nextCheckDelay (realToFrac (distance - cutoffRadius)) (observedSpeedMps driverLocationResp.loc)
  where
    lastMaybe [] = Nothing
    lastMaybe [x] = Just x
    lastMaybe (_ : xs) = lastMaybe xs

cancelBetterDriverSearchAndPullOffers ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    ServiceFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r
  ) =>
  Id DM.Merchant ->
  Id DSR.SearchRequest ->
  Id DB.Booking ->
  m ()
cancelBetterDriverSearchAndPullOffers merchantId requestId bookingId =
  QST.findActiveBetterDriverSearch requestId bookingId.getId >>= \mbSearchTry ->
    whenJust mbSearchTry $ \searchTry -> do
      QST.cancelBetterDriverSearch requestId bookingId.getId
      pullActiveRequests merchantId searchTry

pullActiveRequests ::
  ( EsqDBFlow m r,
    CacheFlow m r,
    ServiceFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r
  ) =>
  Id DM.Merchant ->
  DST.SearchTry ->
  m ()
pullActiveRequests merchantId searchTry = do
  activeSearchReqs <- QSRD.findAllActiveBySRId searchTry.requestId DSRD.Active
  now <- getCurrentTime
  let (driverSearchReqs, expiredSearchReqs) = QSRD.partitionRespondable now activeSearchReqs
  QSRD.setInactiveAndPulledByIds driverSearchReqs
  QSRD.setInactiveByIds expiredSearchReqs
  QDQ.setInactiveBySRId searchTry.requestId
  for_ driverSearchReqs $ \driverReq -> do
    DP.removeSearchReqIdFromMap merchantId driverReq.driverId driverReq.requestId
    DP.decrementSrdSentCount driverReq.createdAt driverReq.driverId
    driver <- QPerson.findById driverReq.driverId >>= fromMaybeM (PersonNotFound driverReq.driverId.getId)
    Notify.notifyOnCancelSearchRequest searchTry.merchantOperatingCityId driver driverReq.searchTryId searchTry.tripCategory
