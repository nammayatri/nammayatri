{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The one deadline job of a rider Charge (SharedLogic.RiderPayment.Charge), whatever its purpose:
--
--     ChargeExpiry      a Charge funded before confirm. A payment made inside the pay window is
--                       honoured first; a never-staffed booking past its grace is cancelled and its
--                       Charges returned; a stranded hold on a booking that already ended is returned.
--     ChargeSettlement  a held Charge whose policy settles after a delay: the purpose's settle hook
--                       runs (the fare captures its intent first, a fee or tip settles and tells the
--                       BPP and the invoice).
module SharedLogic.Scheduler.Jobs.RiderChargeDeadline
  ( DeadlineFlow,
    riderChargeDeadlineJob,
    expireBookingCharges,
    settleCharge,
  )
where

import qualified Beckn.ACL.Cancel as CancelACL
import qualified Data.HashMap.Strict as HM
import qualified Domain.Action.UI.Cancel as DCancel
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.Extra.RiderCharge as RC
import Kernel.External.Types (SchedulerFlow, ServiceFlow)
import Kernel.Prelude
import Kernel.Sms.Config (SmsConfig)
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer, KafkaProducerTools)
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Domain.Types.Transfer as Fields
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified Lib.Finance.Storage.Queries.Transfer as QTransfer
import Lib.Scheduler
import qualified SharedLogic.CallBPP as CallBPP
import qualified SharedLogic.CallFRFSBPP as CallFRFSBPP
import SharedLogic.JobScheduler
import qualified SharedLogic.Payment as SPayment
import qualified SharedLogic.RiderPayment.BeforeConfirm as BeforeConfirm
import SharedLogic.RiderPayment.Charge (Charge)
import qualified SharedLogic.RiderPayment.Charge as Charge
import qualified SharedLogic.RiderPayment.Purpose.Cancellation as Cancellation
import qualified SharedLogic.RiderPayment.Purpose.RideFare as RideFare
import qualified SharedLogic.RiderPayment.Purpose.Tip as Tip
import Storage.Beam.Payment ()
import Storage.Beam.SchedulerJob ()
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.Person as QPerson
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import Tools.Metrics (HasBAPMetrics)
import TransactionLogs.Types (KeyConfig, TokenConfig)
import qualified UrlShortner.Common as UrlShortner

-- | Everything either deadline may need: the expiry reconciles orders and tells the BPP, the
--   settlement runs the purposes' settle hooks.
type DeadlineFlow m r c =
  ( EsqDBFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    CacheFlow m r,
    Finance.HasActorInfo m r,
    EsqDBReplicaFlow m r,
    ServiceFlow m r,
    EncFlow m r,
    MonadMask m,
    SchedulerFlow r,
    CoreMetrics m,
    HasRequestId r,
    HasShortDurationRetryCfg r c,
    HasLongDurationRetryCfg r c,
    CallFRFSBPP.BecknAPICallFlow m r,
    HasFlowEnv m r '["googleSAPrivateKey" ::: String],
    HasBAPMetrics m r,
    HasFlowEnv m r '["smsCfg" ::: SmsConfig],
    HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig],
    HasField "ltsHedisEnv" r Redis.HedisEnv,
    HasField "isMetroTestTransaction" r Bool,
    HasKafkaProducer r,
    FinanceBeamFlow.BeamFlow m r,
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HM.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasField "blackListedJobs" r [Text]
  )

riderChargeDeadlineJob :: (DeadlineFlow m r c) => Job 'RiderChargeDeadline -> m ExecutionResult
riderChargeDeadlineJob Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) $ do
  let RiderChargeDeadlineJobData {chargeId, deadline} = jobInfo.jobData
  mbRow <- QTransfer.findByPrimaryKey chargeId
  case mbRow of
    Nothing -> logError $ "RiderChargeDeadline: charge " <> chargeId.getId <> " not found; nothing to do"
    Just row -> do
      resolved <- Charge.fromRow row
      case (deadline, resolved) of
        (ChargeExpiry, Nothing) -> do
          -- a before-confirm Charge is keyed on its booking; a booking row that never materialised
          -- leaves at most an orphan hold under that id
          BeforeConfirm.releaseOrphan (Id row.referenceId)
          logInfo $ "RiderChargeDeadline: booking " <> row.referenceId <> " never materialised, released any orphan hold"
        (ChargeExpiry, Just (_, booking)) -> expireBookingCharges booking
        (ChargeSettlement, Nothing) -> logError $ "RiderChargeDeadline: booking of charge " <> chargeId.getId <> " (reference " <> row.referenceId <> ") not found; cannot settle"
        (ChargeSettlement, Just (charge, booking)) -> settleCharge charge booking
  -- never reschedules itself: one deadline, one decision
  pure Complete

-- | The expiry decision of a booking's before-confirm Charges, all at once (they share the booking's
--   fate). A payment made inside the pay window is honoured first: credit, hold, confirm. A hold moves
--   the repair deadline to startTime + holdGrace, so a booking just paid for is not repaired.
expireBookingCharges :: (DeadlineFlow m r c) => DRB.Booking -> m ()
expireBookingCharges booking0 = do
  cs <- BeforeConfirm.charges booking0
  if null cs
    then logInfo $ "RiderChargeDeadline: booking " <> booking0.id.getId <> " carries no before-confirm charge; nothing to expire"
    else do
      void . withTryCatch "chargeDeadline:reconcileBeforeRepair" $ BeforeConfirm.reconcile False booking0
      booking <- fromMaybe booking0 <$> QRB.findById booking0.id
      repaired <- BeforeConfirm.expireOrRepair booking
      if repaired
        then do
          whenJust booking.bppBookingId $ \bppBookingId ->
            void . withTryCatch "chargeDeadline:notifyBpp" $ do
              cancelRes <- DCancel.buildLocalCancelRes booking bppBookingId
              withShortRetry $ CallBPP.cancelV2 booking.merchantId booking.providerUrl =<< CancelACL.buildCancelReqV2 cancelRes Nothing
          BeforeConfirm.reconcile True booking
        else when (booking.status `elem` DRB.terminalBookingStatus) $ do
          stranded <- or <$> mapM (fmap (not . null . (.pending)) . Charge.holdStateOf) cs
          when stranded $ do
            logError $ "RiderChargeDeadline: resolving stranded hold on terminal booking " <> booking.id.getId <> " (status " <> show booking.status <> ")"
            void . withTryCatch "chargeDeadline:returnStrandedHold" $ Charge.unwind booking

-- | The settlement deadline: the purpose's settle hook.
settleCharge :: (DeadlineFlow m r c) => Charge -> DRB.Booking -> m ()
settleCharge charge booking = case charge.purpose of
  RC.RideFare -> case charge.rideId of
    Nothing -> logError $ "RiderChargeDeadline: fare charge " <> charge.id.getId <> " has no ride; cannot settle"
    Just rideId ->
      Redis.withWaitAndLockRedisWithTimeout (SPayment.paymentJobExecLockKey rideId.getId) 10 20 50000 $ do
        ride <- QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
        person <- QPerson.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
        paid <- RideFare.executeSettle ride booking person
        logInfo $ "ride fare settle for ride " <> rideId.getId <> ": " <> (if paid then "paid" else "unfunded, the rider owes dues")
  RC.CancellationFee -> Cancellation.settleDue charge booking
  RC.Tip -> Tip.settleDue charge booking
  RC.BookingDeposit -> logError $ "RiderChargeDeadline: a booking deposit (" <> charge.id.getId <> ") has no settlement deadline; it is forfeited or returned with its booking"
