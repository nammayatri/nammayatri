{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The settle job of a ride's fare Charge, scheduled at ride end after the city's settle delay
--   (SharedLogic.RiderPayment.Purpose.RideFare.executeSettle). The job type keeps its historical name
--   so jobs scheduled before this module restore.
module SharedLogic.Scheduler.Jobs.ExecutePaymentIntent where

import qualified Data.HashMap.Strict as HM
import Kernel.Beam.Functions (runInReplica)
import Kernel.External.Types (SchedulerFlow, ServiceFlow)
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer, KafkaProducerTools)
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Utils.Common
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import Lib.Scheduler
import SharedLogic.JobScheduler
import qualified SharedLogic.Payment as SPayment
import qualified SharedLogic.RiderPayment.Purpose.RideFare as RideFare
import Storage.Beam.Payment ()
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import qualified Tools.Fields as Fields

executePaymentIntentJob ::
  ( EncFlow m r,
    CacheFlow m r,
    Finance.HasActorInfo m r,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    SchedulerFlow r,
    ServiceFlow m r,
    MonadMask m,
    CoreMetrics m,
    HasRequestId r,
    FinanceBeamFlow.BeamFlow m r,
    HasField "blackListedJobs" r [Text],
    HasShortDurationRetryCfg r c,
    HasKafkaProducer r,
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl]
  ) =>
  Job 'ExecutePaymentIntent ->
  m ExecutionResult
executePaymentIntentJob Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) do
  let jobData = jobInfo.jobData
      personId = jobData.personId
      rideId = jobData.rideId
  Redis.withWaitAndLockRedisWithTimeout (SPayment.paymentJobExecLockKey rideId.getId) 10 20 50000 $ do
    ride <- runInReplica $ QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
    booking <- runInReplica $ QRB.findById ride.bookingId >>= fromMaybeM (BookingDoesNotExist ride.bookingId.getId)
    person <- runInReplica $ QPerson.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
    paid <- RideFare.executeSettle ride booking person
    logInfo $ "ride fare settle job for ride " <> rideId.getId <> ": " <> (if paid then "paid" else "unfunded, the rider owes dues")
  return Complete
