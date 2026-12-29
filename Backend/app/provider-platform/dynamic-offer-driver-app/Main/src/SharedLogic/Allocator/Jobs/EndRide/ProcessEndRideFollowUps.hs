{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The safety net for the end-ride work the reply does not wait for (counts, ride-ended event, driver score,
--   finance, BAP message). The server creates this job before it saves the ride and runs
--   'processEndRideFollowUps' itself right after; the job runs the same function later, and is retried on
--   failure, so a restart can't lose the work. The steps are guarded per ride inside that function, so a
--   second run finishes what is missing and never counts the ride twice.
module SharedLogic.Allocator.Jobs.EndRide.ProcessEndRideFollowUps
  ( processEndRideFollowUpsJob,
  )
where

import qualified Data.HashMap.Strict as HMS
import qualified Data.Map as M
import Domain.Action.UI.Ride.EndRide.Internal (KeyClaim (Claimed), isSameRideEnd, lockEndRideFollowUps, processEndRideFollowUps, unlockEndRideFollowUps)
import qualified Domain.Types.Booking as Fields
import qualified Domain.Types.Ride as DRide
import qualified Environment
import Kernel.Prelude
import Kernel.Storage.Clickhouse.Config (ClickhouseFlow)
import qualified Kernel.Storage.Esqueleto as Esq
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer, KafkaProducerTools)
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import qualified Lib.Finance.Core.Types as Finance
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.IncentiveJourney.Storage.Beam.BeamFlow as IJBeamFlow
import Lib.Scheduler
import Lib.SessionizerMetrics.Types.Event (EventStreamFlow)
import SharedLogic.Allocator
import qualified SharedLogic.CallBAP as CallBAP
import qualified SharedLogic.External.LocationTrackingService.Types as LT
import SharedLogic.Finance.PostActions (PostActionsEnv)
import qualified SharedLogic.MerchantPaymentMethod as DMPM
import Storage.Beam.IncentiveJourney ()
import qualified Storage.CachedQueries.Merchant.MerchantPaymentMethod as CQMPM
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.FareParameters as QFare
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import TransactionLogs.Types (KeyConfig, TokenConfig)

processEndRideFollowUpsJob ::
  ( CacheFlow m r,
    EsqDBFlow m r,
    EncFlow m r,
    Finance.HasActorInfo m r,
    Esq.EsqDBReplicaFlow m r,
    HasField "maxShards" r Int,
    EventStreamFlow m r,
    HasField "schedulerSetName" r Text,
    HasField "schedulerType" r SchedulerType,
    HasField "jobInfoMap" r (M.Map Text Bool),
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    LT.HasLocationService m r,
    HasShortDurationRetryCfg r c,
    HasLongDurationRetryCfg r c,
    HasHttpClientOptions r c,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HMS.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HMS.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    PostActionsEnv r,
    ClickhouseFlow m r,
    HasField "blackListedJobs" r [Text],
    HasField "activeDriversListKeyShards" r Int,
    HasField "enableDriverFeeShardedFanOut" r Bool,
    HasField "rideEventsPublisherCfg" r (Maybe Environment.RideEventsPublisherCfg),
    HasKafkaProducer r,
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r,
    BeamFlow m r,
    IJBeamFlow.BeamFlow m r,
    CoreMetrics m
  ) =>
  Job 'ProcessEndRideFollowUps ->
  m ExecutionResult
processEndRideFollowUpsJob Job {id, jobInfo, createdAt} = withLogTag ("JobId-" <> id.getId) $ do
  let rideId = jobInfo.jobData.rideId
  now <- getCurrentTime
  let pastWaitCap = diffUTCTime now createdAt >= endRideStatusWaitCap
      retryInAMinute = pure $ ReSchedule (addUTCTime 60 now)
  locked <- (== Claimed) <$> lockEndRideFollowUps rideId
  -- Past the cap it runs without the lock rather than drop the work: the steps themselves are claimed per ride.
  if not locked && not pastWaitCap
    then do
      logInfo $ "ProcessEndRideFollowUps: the follow-ups of ride " <> rideId.getId <> " are locked; retrying in a minute"
      retryInAMinute
    else do
      result <- withTryCatch "processEndRideFollowUpsJob" $ do
        ride <- QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
        case ride.status of
          DRide.COMPLETED
            | isJust jobInfo.jobData.endedAt && not (isSameRideEnd jobInfo.jobData.endedAt ride) -> do
              logWarning $ "ProcessEndRideFollowUps: ride " <> rideId.getId <> " was completed by another ride end than the one that created this job; that one does the follow-ups"
              pure Complete
            | otherwise -> do
              runFollowUps ride
              pure Complete
          DRide.CANCELLED -> do
            logWarning $ "ProcessEndRideFollowUps: ride " <> rideId.getId <> " is CANCELLED; nothing to do"
            pure Complete
          -- The job is created before the ride is saved, so the save is still running or has failed. After a
          -- failed save the driver ends the ride again, which creates a job of its own.
          _
            | pastWaitCap -> do
              logWarning $ "ProcessEndRideFollowUps: ride " <> rideId.getId <> " is still " <> show ride.status <> "; its end was not saved, giving up"
              pure Complete
            | otherwise -> retryInAMinute
      when locked $ unlockEndRideFollowUps rideId
      either throwM pure result
  where
    runFollowUps (ride :: DRide.Ride) = do
      let jobData = jobInfo.jobData
      booking <- QRB.findById jobData.bookingId >>= fromMaybeM (BookingNotFound jobData.bookingId.getId)
      -- A job of an older build does not carry the fare params: those the end-ride transaction persisted and
      -- linked on the ride, or the booking's own when the fare wasn't recomputed.
      fareParams <- case (jobData.endedFareParams, ride.fareParametersId) of
        (Just fareParamsAtEnd, _) -> pure fareParamsAtEnd
        (Nothing, Just fareParamsId) -> fromMaybe booking.fareParams <$> QFare.findById fareParamsId
        (Nothing, Nothing) -> pure booking.fareParams
      driverInfo <- QDI.findById (cast ride.driverId) >>= fromMaybeM DriverInfoNotFound
      transporterConfig <-
        getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = booking.merchantOperatingCityId.getId}) Nothing
          >>= fromMaybeM (TransporterConfigNotFound booking.merchantOperatingCityId.getId)
      let notifyCompleteToBAP = do
            mbPaymentMethod <- forM booking.paymentMethodId $ \paymentMethodId ->
              CQMPM.findByIdAndMerchantOpCityId paymentMethodId booking.merchantOperatingCityId
                >>= fromMaybeM (MerchantPaymentMethodNotFound paymentMethodId.getId)
            -- With the vehicle fallback: by now the driver may have no vehicle linked any more.
            CallBAP.sendRideCompletedUpdateToBAP booking ride fareParams (DMPM.mkPaymentMethodInfo <$> mbPaymentMethod) Nothing ride.tripEndPos True
          -- An older build did not carry the actor either; its rides count as ended by the driver.
          (actorType, actorId) = maybe (Finance.PERSON, Just ride.driverId.getId) (\actor -> (actor.actorType, actor.actorId)) jobData.endedBy
      Finance.withActorInfo actorType actorId $
        processEndRideFollowUps (jobData.coversAllSteps == Just True) notifyCompleteToBAP booking ride jobData.riderDetailsId jobData.fareBeforePaymentCharge fareParams driverInfo transporterConfig

endRideStatusWaitCap :: NominalDiffTime
endRideStatusWaitCap = 3600
