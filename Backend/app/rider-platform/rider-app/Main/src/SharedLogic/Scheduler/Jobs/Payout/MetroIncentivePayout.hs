{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module SharedLogic.Scheduler.Jobs.Payout.MetroIncentivePayout where

import qualified Domain.Action.Internal.Payout as DAP
import Domain.Types.FRFSTicketBooking
import Domain.Types.Merchant as DM
import Domain.Types.MerchantOperatingCity as DMOC
import Domain.Types.PayoutConfig
import Kernel.External.Encryption (decrypt)
import qualified Kernel.External.Payout.Interface as Payout
import Kernel.External.Types (SchedulerFlow)
import Kernel.Prelude
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import qualified Kernel.Storage.Hedis.Queries as Hedis
import Kernel.Streaming.Kafka.Producer.Types (HasKafkaProducer)
import Kernel.Types.Error
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig, getOneConfig)
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import Lib.Finance.Transfer.Rail (RailSubmitResult (..))
import qualified Lib.Payment.Domain.Action as Payout
import qualified Lib.Payment.Domain.Types.Common as DLP
import qualified Lib.Payment.Domain.Types.PayoutOrder as Fields
import Lib.Scheduler
import Lib.Scheduler.JobStorageType.SchedulerType (createJobIn)
import qualified SharedLogic.Finance.Rails as FinanceRails
import qualified SharedLogic.Finance.RidePayment as RidePaymentFinance
import SharedLogic.JobScheduler
import SharedLogic.PayoutStatusCheck (afterPayoutOrderCreated)
import Storage.Beam.Payment ()
import Storage.Beam.SchedulerJob ()
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Merchant.PayoutConfig as CQPayoutCfg
import Storage.ConfigPilot.Config.PayoutConfig (PayoutConfigDimensions (..))
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))
import qualified Storage.Queries.FRFSTicketBooking as QFTB
import qualified Storage.Queries.Person as QPerson
import qualified Tools.Fields as Fields
import qualified Tools.Payout as TP

sendCustomerRefund ::
  ( EncFlow m r,
    CacheFlow m r,
    MonadFlow m,
    EsqDBFlow m r,
    EsqDBReplicaFlow m r,
    SchedulerFlow r,
    HasFlowEnv m r '["selfBaseUrl" ::: BaseUrl],
    HasKafkaProducer r,
    FinanceBeamFlow.BeamFlow m r,
    HasField "blackListedJobs" r [Text],
    Finance.HasActorInfo m r
  ) =>
  Job 'MetroIncentivePayout ->
  m ExecutionResult
sendCustomerRefund Job {id, jobInfo} = withLogTag ("JobId-" <> id.getId) do
  let jobData = jobInfo.jobData
      merchantOpCityId = jobData.merchantOperatingCityId
      merchantId = jobData.merchantId
      statusForRetry = jobData.statusForRetry
      toScheduleNextPayout = jobData.toScheduleNextPayout
  payoutConfig <- getOneConfig (PayoutConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId, vehicleCategory = Nothing, isPayoutEnabled = Just True, payoutEntity = Just METRO_TICKET_CASHBACK}) (Just (maybeToList <$> CQPayoutCfg.findByMerchantOpCityIdAndIsPayoutEnabledAndPayoutEntity merchantOpCityId True METRO_TICKET_CASHBACK (Just [])))
  riderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = merchantOpCityId.getId}) Nothing >>= fromMaybeM (InternalError $ "RiderConfig not found for mocId: " <> show merchantOpCityId.getId)
  let rescheduleTimeDiff = payoutConfig <&> (.timeDiff)
  eligibleBookingsList <- QFTB.findAllByCashbackStatus riderConfig.payoutBatchSize (Just 0) (Just statusForRetry)
  logDebug $ "Bookings eligible for cashback: " <> show eligibleBookingsList
  if null eligibleBookingsList
    then do
      when toScheduleNextPayout $ do
        case rescheduleTimeDiff of
          Just timeDiff' -> do
            logDebug "Rescheduling the Job for Next Day"
            createJobIn @_ @'MetroIncentivePayout (Just merchantId) (Just merchantOpCityId) timeDiff' $
              MetroIncentivePayoutJobData
                { merchantOperatingCityId = merchantOpCityId,
                  toScheduleNextPayout = toScheduleNextPayout,
                  schedulePayoutForDay = Nothing,
                  ..
                }
          Nothing -> pure ()
      return Complete
    else do
      for_ eligibleBookingsList $ \booking -> do
        fork ("processing Payout for riderId : " <> show booking.riderId.getId <> "and bookingId : " <> show booking.id.getId) $ do
          callPayout merchantId (cast merchantOpCityId) booking payoutConfig statusForRetry

      ReSchedule <$> getRescheduledTime riderConfig.payoutBatchDelay

getRescheduledTime :: (MonadFlow m) => NominalDiffTime -> m UTCTime
getRescheduledTime gap = addUTCTime gap <$> getCurrentTime

callPayout ::
  ( EncFlow m r,
    CacheFlow m r,
    MonadFlow m,
    EsqDBReplicaFlow m r,
    EsqDBFlow m r,
    SchedulerFlow r,
    HasFlowEnv m r '["selfBaseUrl" ::: BaseUrl],
    HasKafkaProducer r,
    FinanceBeamFlow.BeamFlow m r,
    Finance.HasActorInfo m r,
    HasField "blackListedJobs" r [Text]
  ) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  FRFSTicketBooking ->
  Maybe PayoutConfig ->
  CashbackStatus ->
  m ()
callPayout merchantId merchantOpCityId booking payoutConfig statusForRetry = do
  case payoutConfig of
    Just config -> do
      uid <- generateGUID
      person <- QPerson.findById booking.riderId >>= fromMaybeM (PersonNotFound booking.riderId.getId)
      merchantOperatingCity <- CQMOC.findById person.merchantOperatingCityId >>= fromMaybeM (MerchantOperatingCityNotFound person.merchantOperatingCityId.getId)
      case booking.payerVpa of
        Just payoutVpa -> do
          Redis.withWaitAndLockRedisWithTimeout (DAP.payoutProcessingLockKey booking.id.getId) 3 3 50000 $ do
            QFTB.updatePayoutStatusById (Just PROCESSING) booking.id
            QFTB.updatePayoutOrderId (Just uid) booking.id
            phoneNo <- mapM decrypt person.mobileNumber
            emailId <- mapM decrypt person.email
            let amount = fromMaybe 0 booking.eventDiscountAmount
                currency = booking.totalPrice.currency
                entityName = DLP.METRO_BOOKING_CASHBACK
                payoutServiceFlow = Payout.JuspayFlow -- Stripe payouts are not supported
                createPayoutOrderReq = Payout.mkCreatePayoutServiceReq uid amount currency phoneNo emailId person.id.getId config.remark person.firstName (Just payoutVpa) config.orderType payoutServiceFlow Nothing Nothing
            logDebug $ "calling create payoutOrder with riderId: " <> person.id.getId <> " | amount: " <> show booking.eventDiscountAmount <> " | orderId: " <> show uid
            let createPayoutOrderCall = TP.createPayoutOrder person.clientSdkVersion person.merchantId person.merchantOperatingCityId (Just person.id.getId)
            -- Metro cashback accrues into the rider's ledger wallet and pays out through a
            -- kernel transfer — the only money path. The accrual is anchored on the
            -- booking id, so a retried payout never grants the amount twice. When nothing
            -- was submitted (confirmed rejection / kernel gate), the booking keeps its
            -- bounded retry accounting so the next batch can try again.
            let submitViaKernel =
                  Payout.createPayoutServiceWithStatusCheck (cast merchantId) (Just $ cast merchantOpCityId) (cast person.id) (Just [booking.id.getId]) (Just entityName) (show merchantOperatingCity.city) createPayoutOrderReq createPayoutOrderCall Nothing afterPayoutOrderCreated <&> \case
                    (_, Just payoutOrder) -> RailAccepted {railOrderId = payoutOrder.orderId, railStatus = show payoutOrder.status}
                    (Just _, Nothing) -> RailAmbiguous "payout order missing after create"
                    (Nothing, Nothing) -> RailAmbiguous "no response from payout service"
                onNotSubmitted reason = do
                  logError $ "metro cashback payout not submitted, bookingId: " <> booking.id.getId <> " orderId: " <> uid <> " reason: " <> reason
                  eligibleForRetryInNextBatch <- isEligibleForRetryInNextBatch (mkMetroCashbackManualTrackingKey booking.id.getId) config.maxRetryCount
                  let newStatus =
                        if eligibleForRetryInNextBatch
                          then statusForRetry
                          else if statusForRetry == MANUAL_VERIFICATION then PROCESSING else MANUAL_VERIFICATION
                  Redis.withWaitAndLockRedisWithTimeout (DAP.payoutProcessingLockKey booking.id.getId) 3 3 50000 $
                    QFTB.updatePayoutStatusById (Just newStatus) booking.id
            FinanceRails.runAwardPayoutTransfer
              merchantId.getId
              merchantOpCityId.getId
              currency
              person.id.getId
              uid
              booking.id.getId
              amount
              RidePaymentFinance.ridePaymentRefMetroCashback
              RidePaymentFinance.ridePaymentRefMetroCashbackPayout
              RidePaymentFinance.metroCashbackPayoutLedgerRefs
              submitViaKernel
              onNotSubmitted
              -- Parked (unknown submit outcome): never blind-retried — main retried any
              -- exception, which risked double-pays; instead the booking escalates to
              -- manual verification immediately so ops sees it (transfer row has detail).
              ( \reason -> do
                  logError $ "metro cashback payout parked for booking " <> booking.id.getId <> ": " <> reason
                  Redis.withWaitAndLockRedisWithTimeout (DAP.payoutProcessingLockKey booking.id.getId) 3 3 50000 $
                    QFTB.updatePayoutStatusById (Just MANUAL_VERIFICATION) booking.id
              )
        Nothing -> do
          Redis.withWaitAndLockRedisWithTimeout (DAP.payoutProcessingLockKey booking.id.getId) 3 3 50000 $ do
            QFTB.updatePayoutStatusById (Just MANUAL_VERIFICATION) booking.id
          pure ()
    Nothing -> pure ()

isEligibleForRetryInNextBatch :: (MonadFlow m, CacheFlow m r) => Text -> Int -> m Bool
isEligibleForRetryInNextBatch key maxCount = do
  count <-
    Hedis.get key >>= \case
      Just count -> return count
      Nothing -> return 0
  if count < maxCount
    then do
      void $ Hedis.incr Hedis.ApproxCounter key
      Hedis.expire key (60 * 60 * 6)
      return True
    else return False

mkMetroCashbackManualTrackingKey :: Text -> Text
mkMetroCashbackManualTrackingKey bookingId = "ErrCntPayout:FRFSBookingId:" <> bookingId
