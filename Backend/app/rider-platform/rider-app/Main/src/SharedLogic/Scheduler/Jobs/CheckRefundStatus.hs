{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.Scheduler.Jobs.CheckRefundStatus where

import qualified Domain.Action.UI.BBPS as BBPS
import qualified Domain.Action.UI.FRFSTicketService as FRFSTicketService
import qualified Domain.Action.UI.ParkingBooking as ParkingBooking
import qualified Domain.Action.UI.Pass as Pass
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import Kernel.External.MasterCloudForward (HasMasterCloudForwarder)
import qualified Kernel.External.Payment.Types as PaymentTypes
import Kernel.External.Types (SchedulerFlow, ServiceFlow)
import Kernel.Prelude
import Kernel.Sms.Config (SmsConfig)
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Types.Version (CloudType (..))
import Kernel.Utils.Common
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.JourneyModule.Utils as JMU
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PaymentOrder as DPaymentOrder
import qualified Lib.Payment.Domain.Types.Refunds as DRefunds
import qualified Lib.Payment.Storage.HistoryQueries.Refunds as HQRefunds
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QPaymentOrder
import Lib.Scheduler
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import qualified SharedLogic.CallFRFSBPP as CallFRFSBPP
import qualified SharedLogic.Finance.Rails as FinanceRails
import SharedLogic.JobScheduler
import qualified SharedLogic.Payment as SPayment
import qualified SharedLogic.RiderPayment.BeforeConfirm as BeforeConfirm
import qualified SharedLogic.RiderPayment.Refund as Refund
import Storage.Beam.SchedulerJob ()
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.Ride as QRide
import qualified Tools.Fields as Fields
import Tools.Metrics.BAPMetrics (HasBAPMetrics)
import qualified Tools.Payment as Payment
import qualified UrlShortner.Common as UrlShortner

checkRefundStatusJob ::
  ( CacheFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    EsqDBFlow m r,
    Finance.HasActorInfo m r,
    EncFlow m r,
    SchedulerFlow r,
    EsqDBReplicaFlow m r,
    HasLongDurationRetryCfg r c,
    HasShortDurationRetryCfg r c,
    CallFRFSBPP.BecknAPICallFlow m r,
    ServiceFlow m r,
    HasRequestId r,
    HasFlowEnv m r '["googleSAPrivateKey" ::: String],
    HasBAPMetrics m r,
    HasFlowEnv m r '["smsCfg" ::: SmsConfig],
    HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig],
    Redis.HedisLTSFlowEnv r,
    HasField "cloudType" r (Maybe CloudType),
    HasField "isMetroTestTransaction" r Bool,
    HasField "blackListedJobs" r [Text],
    HasMasterCloudForwarder r,
    HasField "enableAPILatencyLogging" r Bool,
    HasField "enableAPIPrometheusMetricLogging" r Bool,
    MonadMask m
  ) =>
  Job 'CheckRefundStatus ->
  m ExecutionResult
checkRefundStatusJob Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) do
  let jobData = jobInfo.jobData
      refundId = Id jobData.refundId
      currentRetries = jobData.numberOfRetries
  refundEntry <- HQRefunds.findById refundId >>= fromMaybeM (InvalidRequest $ "refund not found for id: " <> show refundId)
  paymentOrder <- QPaymentOrder.findByShortId refundEntry.orderId >>= fromMaybeM (InvalidRequest $ "payment order not found for refund: " <> show refundEntry.id.getId)
  person <- QP.findById (cast paymentOrder.personId) >>= fromMaybeM (PersonNotFound paymentOrder.personId.getId)
  retryStatus <- processRefundStatus refundEntry person paymentOrder
  -- Poll pacing is kernel class config (hard defaults inside the helper); the
  -- RiderConfig fields were deleted.
  (baseInterval, maxRetries) <- FinanceRails.refundPollPacing person.merchantId.getId person.merchantOperatingCityId.getId
  when retryStatus $ do
    if currentRetries >= maxRetries
      then do
        logInfo $ "Maximum retries reached for refund " <> refundId.getId <> ". Stopping further checks."
      else do
        let nextSchedule = baseInterval * (2 ^ currentRetries)
            newJobData =
              CheckRefundStatusJobData
                { refundId = refundId.getId,
                  numberOfRetries = currentRetries + 1
                }
        createJobIn @_ @'CheckRefundStatus (Just person.merchantId) (Just person.merchantOperatingCityId) nextSchedule (newJobData :: CheckRefundStatusJobData)
        logInfo $ "Scheduled next refund status check for " <> refundId.getId <> " in " <> show nextSchedule <> " (retry " <> show (currentRetries + 1) <> "/" <> show maxRetries <> ")"
  return Complete

processRefundStatus ::
  forall m r c.
  ( CacheFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    EsqDBFlow m r,
    Finance.HasActorInfo m r,
    EncFlow m r,
    SchedulerFlow r,
    EsqDBReplicaFlow m r,
    HasLongDurationRetryCfg r c,
    HasShortDurationRetryCfg r c,
    CallFRFSBPP.BecknAPICallFlow m r,
    ServiceFlow m r,
    HasRequestId r,
    HasFlowEnv m r '["googleSAPrivateKey" ::: String],
    HasBAPMetrics m r,
    HasFlowEnv m r '["smsCfg" ::: SmsConfig],
    HasFlowEnv m r '["urlShortnerConfig" ::: UrlShortner.UrlShortnerConfig],
    Redis.HedisLTSFlowEnv r,
    HasField "cloudType" r (Maybe CloudType),
    HasField "isMetroTestTransaction" r Bool,
    HasField "blackListedJobs" r [Text],
    HasMasterCloudForwarder r,
    HasField "enableAPILatencyLogging" r Bool,
    HasField "enableAPIPrometheusMetricLogging" r Bool,
    MonadMask m
  ) =>
  DRefunds.Refunds ->
  DP.Person ->
  DPaymentOrder.PaymentOrder ->
  m Bool
processRefundStatus refundEntry person paymentOrder = do
  let nonTerminalStatuses = [Payment.REFUND_PENDING, Payment.MANUAL_REVIEW]
      paymentServiceType = fromMaybe Payment.FRFSMultiModalBooking paymentOrder.paymentServiceType
  -- A refund the kernel tracks whose API call threw is recorded FAILURE but may have reached the
  -- gateway: keep asking it until the gateway answers.
  kernelTransfer <- Refund.transferOfAttempt refundEntry.id
  let unknownDepositOutcome = isJust kernelTransfer && Refund.unknownRefundOutcome refundEntry
      stillOpen = refundEntry.status `elem` nonTerminalStatuses || unknownDepositOutcome
  case kernelTransfer of
    _ | not stillOpen -> return False
    -- Stripe keeps a refund as its own object: the order's status does not carry it
    Just t | Refund.isChargeRefund t && paymentOrder.serviceProvider `elem` [PaymentTypes.Stripe, PaymentTypes.StripeTest] -> do
      rideId <- Id <$> paymentOrder.domainEntityId & fromMaybeM (InternalError $ "No ride mapping found for order: " <> paymentOrder.id.getId)
      ride <- QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
      booking <- QBooking.findById ride.bookingId >>= fromMaybeM (BookingNotFound ride.bookingId.getId)
      void $ SPayment.getRefundStatusForOrder booking.merchantId booking.merchantOperatingCityId booking.paymentMode paymentOrder.id (Just refundEntry.id)
      refreshed <- fromMaybe refundEntry <$> HQRefunds.findById refundEntry.id
      let unknownOutcome = Refund.unknownRefundOutcome refreshed
      Refund.landAttempt Refund.fullAfterEffects refreshed.id refreshed.status unknownOutcome
      return $ refreshed.status `elem` nonTerminalStatuses || unknownOutcome
    _ -> do
      let orderStatusCall = Payment.orderStatus person.merchantId person.merchantOperatingCityId Nothing paymentServiceType (Just person.id.getId) person.clientSdkVersion paymentOrder.isMockPayment
          commonMerchantOperatingCityId = Kernel.Types.Id.cast @DMOC.MerchantOperatingCity @DPayment.MerchantOperatingCity person.merchantOperatingCityId
      paymentStatusResponse <- DPayment.orderStatusService commonMerchantOperatingCityId paymentOrder.personId paymentOrder.id orderStatusCall
      let matchingRefund = find (\refund -> refund.requestId == refundEntry.id.getId) paymentStatusResponse.refunds
      case matchingRefund of
        Just refund -> do
          let newStatus = refund.status
          when (newStatus /= refundEntry.status) $ do
            void $ DPayment.upsertRefundStatus commonMerchantOperatingCityId paymentOrder refund
            logInfo $ "Updated refund status for " <> refundEntry.id.getId <> " to " <> show newStatus

          -- a kernel-tracked refund lands here with the full environment (push, invoice email) before
          -- the generic handler below sees the same answer and finds nothing left to move
          when (isJust kernelTransfer) $ do
            refreshed <- fromMaybe refundEntry <$> HQRefunds.findById refundEntry.id
            Refund.landAttempt Refund.fullAfterEffects refundEntry.id newStatus (Refund.unknownRefundOutcome refreshed)
          when (newStatus `notElem` nonTerminalStatuses) $ do
            let fulfillmentHandler = mkFulfillmentHandler paymentServiceType (cast paymentOrder.merchantId) paymentOrder.id
            void $ SPayment.orderStatusHandler person.merchantOperatingCityId fulfillmentHandler paymentServiceType paymentOrder orderStatusCall
          return True
        Nothing -> return unknownDepositOutcome
  where
    -- Helper to create fulfillment handler based on payment service type
    mkFulfillmentHandler :: Payment.PaymentServiceType -> Id DM.Merchant -> Id DPaymentOrder.PaymentOrder -> DPayment.PaymentStatusResp -> m (DPayment.PaymentFulfillmentStatus, Maybe Text, Maybe Text)
    mkFulfillmentHandler serviceType merchantId orderId paymentStatusResp = case serviceType of
      Payment.FRFSBooking -> FRFSTicketService.frfsOrderStatusHandler merchantId paymentStatusResp JMU.switchFRFSQuoteTierUtil
      Payment.FRFSBusBooking -> FRFSTicketService.frfsOrderStatusHandler merchantId paymentStatusResp JMU.switchFRFSQuoteTierUtil
      Payment.FRFSMultiModalBooking -> FRFSTicketService.frfsOrderStatusHandler merchantId paymentStatusResp JMU.switchFRFSQuoteTierUtil
      Payment.FRFSPassPurchase -> do
        status <- DPayment.getTransactionStatus paymentStatusResp
        Pass.passOrderStatusHandler orderId merchantId status
      Payment.ParkingBooking -> do
        status <- DPayment.getTransactionStatus paymentStatusResp
        ParkingBooking.parkingBookingOrderStatusHandler orderId merchantId status
      Payment.BBPS -> do
        paymentFulfillStatus <- BBPS.bbpsOrderStatusHandler merchantId paymentStatusResp
        pure (paymentFulfillStatus, Nothing, Nothing)
      -- Ride-hailing orders land through the rider payment webhook (the fallback would answer with no
      -- domain entity and clear the order's booking link). The deposit confirm is suppressed here.
      Payment.BookingDeposit -> BeforeConfirm.onOrderStatus True orderId paymentStatusResp
      Payment.RideBooking -> BeforeConfirm.onOrderStatus True orderId paymentStatusResp
      _ -> SPayment.fallbackOrderStatusHandler paymentStatusResp
