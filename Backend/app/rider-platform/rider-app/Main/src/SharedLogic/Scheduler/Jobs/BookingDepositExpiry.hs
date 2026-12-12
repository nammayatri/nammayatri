{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The one expiry decision of a booking-deposit Charge (SharedLogic.RiderPayment.Purpose.Deposit):
--   a payment made inside the pay window is honoured first; a never-staffed booking past its grace is
--   cancelled and its deposit returned; a stranded hold on a booking that already ended is returned too.
module SharedLogic.Scheduler.Jobs.BookingDepositExpiry where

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
import Kernel.Streaming.Kafka.Producer.Types (KafkaProducerTools)
import Kernel.Utils.Common
import qualified Lib.Finance.Core.Types as Finance
import Lib.Scheduler
import qualified SharedLogic.CallBPP as CallBPP
import qualified SharedLogic.CallFRFSBPP as CallFRFSBPP
import SharedLogic.JobScheduler
import qualified SharedLogic.RiderPayment.Charge as Charge
import qualified SharedLogic.RiderPayment.Purpose.Deposit as Deposit
import Storage.Beam.Payment ()
import Storage.Beam.SchedulerJob ()
import qualified Storage.Queries.Booking as QRB
import qualified Tools.Fields as Fields
import Tools.Metrics (HasBAPMetrics)
import TransactionLogs.Types (KeyConfig, TokenConfig)
import qualified UrlShortner.Common as UrlShortner

bookingDepositExpiryJob ::
  ( EsqDBFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    CacheFlow m r,
    Finance.HasActorInfo m r,
    EsqDBReplicaFlow m r,
    ServiceFlow m r,
    EncFlow m r,
    MonadMask m,
    SchedulerFlow r,
    HasShortDurationRetryCfg r c,
    HasLongDurationRetryCfg r c,
    CallFRFSBPP.BecknAPICallFlow m r,
    HasFlowEnv m r '["googleSAPrivateKey" ::: String],
    HasBAPMetrics m r,
    HasFlowEnv m r '["smsCfg" ::: SmsConfig],
    HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig],
    HasField "ltsHedisEnv" r Redis.HedisEnv,
    HasField "isMetroTestTransaction" r Bool,
    HasFlowEnv m r '["kafkaProducerTools" ::: KafkaProducerTools],
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasFlowEnv m r '["ondcTokenHashMap" ::: HM.HashMap KeyConfig TokenConfig],
    HasFlowEnv m r '["nwAddress" ::: BaseUrl],
    HasFlowEnv m r '["fabricGatewayBaseUrl" ::: BaseUrl],
    HasField "blackListedJobs" r [Text]
  ) =>
  Job 'BookingDepositExpiry ->
  m ExecutionResult
bookingDepositExpiryJob Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) $ do
  let bookingId = jobInfo.jobData.bookingId
  mbBooking <- QRB.findById bookingId
  case mbBooking of
    Nothing -> do
      Deposit.releaseOrphan bookingId
      logInfo $ "BookingDepositExpiry: booking never materialised, released any orphan hold: " <> bookingId.getId
      pure Complete
    Just booking | isNothing booking.bookingDepositAmount -> do
      logInfo $ "BookingDepositExpiry: booking " <> bookingId.getId <> " carries no booking deposit; nothing to expire"
      pure Complete
    Just booking0 -> do
      -- Honour a payment made inside the pay window before deciding to expire: credit, hold, confirm. A hold
      -- moves the repair deadline to startTime + holdGrace, so a booking just paid for is not repaired.
      void . withTryCatch "bookingDepositExpiry:reconcileBeforeRepair" $ Deposit.reconcile False booking0
      booking <- fromMaybe booking0 <$> QRB.findById bookingId
      repaired <- Deposit.expireOrRepair booking
      unless repaired $
        when (booking.status `elem` DRB.terminalBookingStatus) $ do
          mbCharge <- Charge.findForBooking booking.id RC.BookingDeposit
          stranded <- maybe (pure False) (fmap (not . null . (.pending)) . Charge.holdStateOf) mbCharge
          when stranded $ do
            logError $ "BookingDepositExpiry: resolving stranded hold on terminal booking " <> bookingId.getId <> " (status " <> show booking.status <> ")"
            void . withTryCatch "bookingDepositExpiry:returnStrandedHold" $ Deposit.returnDeposit booking
      when repaired $
        whenJust booking.bppBookingId $ \bppBookingId ->
          void . withTryCatch "bookingDepositExpiry:notifyBpp" $ do
            cancelRes <- DCancel.buildLocalCancelRes booking bppBookingId
            withShortRetry $ CallBPP.cancelV2 booking.merchantId booking.providerUrl =<< CancelACL.buildCancelReqV2 cancelRes Nothing
      when repaired $ Deposit.reconcile True booking
      -- Never reschedules itself: one hold, one expiry decision.
      pure Complete
