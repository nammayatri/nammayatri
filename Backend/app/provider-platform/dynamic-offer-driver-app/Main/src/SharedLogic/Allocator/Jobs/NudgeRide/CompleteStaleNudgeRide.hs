module SharedLogic.Allocator.Jobs.NudgeRide.CompleteStaleNudgeRide
  ( completeStaleNudgeRideJob,
  )
where

import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.Ride as DRide
import Kernel.External.Types (SchedulerFlow)
import Kernel.Prelude
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Scheduler
import SharedLogic.Allocator (AllocatorJobType (..), CompleteStaleNudgeRideJobData (..))
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.Ride as QRide

completeStaleNudgeRideJob ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r,
    CoreMetrics m,
    HasFlowEnv m r '["selfBaseUrl" ::: BaseUrl],
    HasField "blackListedJobs" r [Text],
    SchedulerFlow r,
    HasKafkaProducer r
  ) =>
  Job 'CompleteStaleNudgeRide ->
  m ExecutionResult
completeStaleNudgeRideJob Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) $ do
  let jobData = jobInfo.jobData
      rideId = jobData.rideId
  mbRide <- QRide.findById rideId
  case mbRide of
    Nothing -> do
      logInfo $ "Ride not found for CompleteStaleNudgeRide job: " <> rideId.getId
      pure Complete
    Just ride | ride.status == DRide.COMPLETED -> do
      logInfo $ "NudgeRide already completed: " <> rideId.getId
      pure Complete
    Just ride -> do
      mbBooking <- QBooking.findById ride.bookingId
      case (ride.status, mbBooking) of
        (_, Nothing) ->
          logWarning $ "Booking not found for stale NudgeRide: " <> ride.bookingId.getId
        (DRide.NEW, Just booking) | booking.bookingType == Just DBooking.NudgeRide -> do
          logInfo $ "NudgeRide unanswered, cancelling: " <> rideId.getId
          QRide.updateStatus rideId DRide.CANCELLED
          QBooking.updateStatus booking.id DBooking.CANCELLED
        (DRide.INPROGRESS, Just booking) | booking.bookingType == Just DBooking.NudgeRide -> do
          endNudgeRide rideId booking ride
        _ -> pure ()
      pure Complete

endNudgeRide ::
  ( MonadFlow m,
    EsqDBFlow m r,
    CacheFlow m r
  ) =>
  Id DRide.Ride ->
  DBooking.Booking ->
  DRide.Ride ->
  m ()
endNudgeRide rideId booking ride = do
  now <- getCurrentTime
  let finalRide =
        ride
          { DRide.status = DRide.COMPLETED,
            DRide.chargeableDistance = Just (roundToIntegral ride.traveledDistance),
            DRide.tripEndTime = Just now
          }
  QRide.updateAll rideId finalRide
  QBooking.updateStatus booking.id DBooking.COMPLETED
