{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Action.UI.Payout
  ( juspayPayoutWebhookHandler,
    castPayoutOrderStatus,
    payoutProcessingLockKey,
    processPreviousPayoutAmount,
    PayoutSettlementFlow,
    CallPayoutServiceAction,
    SettlementHooks (..),
    defaultSettlementHooks,
    payoutSettlementAction,
    payoutSettlementActionWith,
    settleDriverWalletPayoutLedger,
    settleDriverWalletPayoutLedgerFor,
    settleWalletPayoutAcceptedAsPaid,
    refreshPayoutOrderWithSettlement,
    stripePayoutWebhookHandler,
    stripeTestPayoutWebhookHandler,
  )
where

import Data.Time (utctDay)
import qualified Domain.Action.UI.DriverCoin as DriverCoin
import qualified Domain.Types.Booking as Fields
import qualified Domain.Types.DailyStats as DS
import qualified Domain.Types.DriverFee as DDF
import qualified Domain.Types.DriverStats as Fields
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import qualified Domain.Types.Extra.MerchantServiceConfig as DEMSC
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantServiceConfig as DMSC
import qualified Domain.Types.PayoutConfig as DPC
import qualified Domain.Types.Person as Person
import qualified Domain.Types.Plan as DP
import qualified Domain.Types.ScheduledPayout as DSP
import qualified Domain.Types.SubscriptionConfig as Fields
import Domain.Types.TranslationKeys (DriverPushKey (..))
import qualified Domain.Types.TransporterConfig as DTC
import qualified Domain.Types.Vehicle as Fields
import qualified Domain.Types.VehicleCategory as DVC
import Environment
import Kernel.Beam.Functions as B (runInReplica)
import Kernel.External.Encryption (decrypt)
import qualified Kernel.External.Notification.FCM.Types as FCM
import qualified Kernel.External.Payment.Stripe.Types.Common as PaymentStripe
import qualified Kernel.External.Payout.Interface as Juspay
import qualified Kernel.External.Payout.Interface.Events.Types as PayoutEvents
import qualified Kernel.External.Payout.Interface.Juspay as Juspay
import qualified Kernel.External.Payout.Interface.Stripe as IStripe
import qualified Kernel.External.Payout.Interface.Types as IPayout
import qualified Kernel.External.Payout.Juspay.Types.Payout as Payout
import qualified Kernel.External.Payout.Types as TPayout
import Kernel.External.Types (ServiceFlow)
import Kernel.Prelude
import Kernel.Sms.Config (SmsConfig (..))
import Kernel.Storage.Clickhouse.Config (ClickhouseFlow)
import Kernel.Storage.Esqueleto.Config (EsqDBReplicaFlow)
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Tools.Logging (withDynamicLogLevel)
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Common hiding (id)
import Kernel.Types.Id
import Kernel.Types.Servant (RawByteString (..))
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.Finance.Balance (withOwnerLock)
import qualified Lib.Finance.Core.Types as Finance
import Lib.Finance.Domain.Types.Account (CounterpartyType)
import qualified Lib.Finance.Domain.Types.Account as Fields
import qualified Lib.Finance.Domain.Types.LedgerEntry as Fields
import qualified Lib.Finance.Domain.Types.Transfer as DTransfer
import Lib.Finance.FinanceM (FinanceCtx)
import Lib.Finance.Invoice.Email (currencySymbol)
import Lib.Finance.Ledger.PayoutSettlement (findActivePayoutHold, postOnceByReference)
import Lib.Finance.Ledger.Service (markEntriesAsClaimed)
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified Lib.Finance.Storage.Queries.Transfer as QTransfer
import qualified Lib.Finance.Transfer.Backfill as Backfill
import qualified Lib.Finance.Transfer.Outcome as TransferOutcome
import qualified Lib.Finance.Transfer.Rail as Rail
import qualified Lib.Payment.Domain.Action as DPayment
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PayoutOrder as DPayoutOrder
import qualified Lib.Payment.Domain.Types.PayoutRequest as DPR
import qualified Lib.Payment.Payout.Request as PayoutRequest
import qualified Lib.Payment.Payout.RequestStatus as RequestStatus
import Lib.Payment.Payout.Retry (parkPayoutForRetry, stripeLedgerTransferMade)
import Lib.Payment.Payout.StatusCheck (isPayoutOrderFailed, isPayoutOrderSuccess)
import qualified Lib.Payment.Storage.Beam.BeamFlow as PaymentBeamFlow
import qualified Lib.Payment.Storage.Queries.PayoutOrder as QPayoutOrder
import qualified Lib.Payment.Storage.Queries.PayoutRequest as QPR
import Servant (BasicAuthData)
import qualified SharedLogic.DriverFee as SLDriverFee
import SharedLogic.DriverOnboarding (isFleetRole)
import SharedLogic.Finance.PostActions (PostActionsEnv, runFinance)
import qualified SharedLogic.Finance.Rails as Rails
import SharedLogic.Finance.Wallet
import qualified SharedLogic.IncentiveJourney as SLIJ
import SharedLogic.Merchant
import qualified SharedLogic.MessageBuilder as MessageBuilder
import SharedLogic.PayoutStatusCheck (afterPayoutOrderCreated)
import qualified SharedLogic.Ride as SharedRide
import Storage.Beam.Finance ()
import Storage.Beam.Payment ()
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.SubscriptionConfig as CQSC
import Storage.ConfigPilot.Config.MerchantServiceConfig (MerchantServiceConfigDimensions (..))
import Storage.ConfigPilot.Config.PayoutConfig (PayoutConfigDimensions (..))
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.Booking as QRB
import qualified Storage.Queries.DailyStats as QDailyStats
import qualified Storage.Queries.DriverFee as QDF
import qualified Storage.Queries.DriverInformation as QDI
import qualified Storage.Queries.DriverStats as QDriverStats
import qualified Storage.Queries.Person as QP
import qualified Storage.Queries.ScheduledPayout as QSP
import qualified Storage.Queries.ScheduledPayoutExtra as QSPE
import qualified Storage.Queries.Vehicle as QV
import Tools.Error
import qualified Tools.Fields as Fields
import qualified Tools.Notifications as Notify
import qualified Tools.Payout as Payout
import qualified Tools.SMS as Sms

-- webhook ----------------------------------------------------------

type CallPayoutServiceAction m =
  Text ->
  Id Person.Person ->
  DPC.PayoutConfig ->
  m (Payout.PayoutOrderStatus, Text)

type PayoutSettlementFlow m r =
  ( ServiceFlow m r,
    EsqDBFlow m r,
    CacheFlow m r,
    EsqDBReplicaFlow m r,
    EncFlow m r,
    Finance.HasActorInfo m r,
    PaymentBeamFlow.BeamFlow m r,
    FinanceBeamFlow.BeamFlow m r,
    Redis.HedisFlow m r,
    Redis.HedisLTSFlowEnv r,
    ClickhouseFlow m r,
    HasFlowEnv m r '["smsCfg" ::: SmsConfig],
    PostActionsEnv r
  )

juspayPayoutWebhookHandler ::
  ShortId DM.Merchant ->
  Maybe Context.City ->
  Maybe DP.ServiceNames ->
  BasicAuthData ->
  Value ->
  Flow AckResponse
juspayPayoutWebhookHandler merchantShortId mbOpCity mbServiceName authData value = do
  (psc, merchantOperatingCityId, merchantId) <- fetchPaymentServiceConfig merchantShortId mbOpCity mbServiceName TPayout.Juspay
  orderStatusResp <- Juspay.payoutOrderStatusWebhook psc authData value
  osr <- case orderStatusResp of
    Nothing -> throwError $ InternalError "Order Contents not found."
    Just osr' -> pure osr'
  logDebug $ "Webhook Payout Resp: " <> show osr
  case osr of
    IPayout.OrderStatusPayoutResp {..} -> do
      payoutSettlementAction merchantId merchantOperatingCityId payoutStatus amount payoutOrderId callJuspayPayoutServiceAction
    IPayout.BadStatusResp -> pure ()
  pure Ack
  where
    callJuspayPayoutServiceAction :: CallPayoutServiceAction Flow
    callJuspayPayoutServiceAction payoutOrderId driverId payoutConfig = do
      driver <- B.runInReplica $ QP.findById driverId >>= fromMaybeM (PersonDoesNotExist driverId.getId)
      payoutOrder <- QPayoutOrder.findByOrderId payoutOrderId >>= fromMaybeM (PayoutOrderNotFound payoutOrderId)
      let payoutServiceNameCons = case payoutOrder.entityName of
            Just DPayment.SPECIAL_ZONE_PAYOUT -> DEMSC.RidePayoutService
            _ -> DEMSC.PayoutService
      (_payoutServiceFlow, payoutServiceName, mbPersonBankAccount) <- Payout.getPayoutStatusServiceFlow Payout.MerchantServiceUsageConfigOption payoutServiceNameCons driver.clientSdkVersion driver.merchantOperatingCityId driverId
      let createPayoutOrderStatusReq = DPayment.PayoutStatusServiceReq {orderId = payoutOrderId, mbExpand = payoutConfig.expand}
          createPayoutOrderStatusCall = Payout.payoutOrderStatus payoutServiceName driver.merchantOperatingCityId driverId mbPersonBankAccount
      payoutStatusResp <- DPayment.payoutStatusService (cast driver.merchantId) (cast driver.id) createPayoutOrderStatusReq createPayoutOrderStatusCall
      pure (payoutStatusResp.status, payoutStatusResp.orderId)

castPayoutOrderStatus :: Payout.PayoutOrderStatus -> DS.PayoutStatus
castPayoutOrderStatus payoutOrderStatus =
  case payoutOrderStatus of
    Payout.SUCCESS -> DS.Success
    Payout.FULFILLMENTS_SUCCESSFUL -> DS.Success
    Payout.ERROR -> DS.Failed
    Payout.FAILURE -> DS.Failed
    Payout.FULFILLMENTS_FAILURE -> DS.Failed
    Payout.CANCELLED -> DS.ManualReview
    Payout.FULFILLMENTS_CANCELLED -> DS.ManualReview
    Payout.FULFILLMENTS_MANUAL_REVIEW -> DS.ManualReview
    _ -> DS.Processing

casPayoutOrderStatusToDFeeStatus :: Payout.PayoutOrderStatus -> DDF.DriverFeeStatus
casPayoutOrderStatusToDFeeStatus payoutOrderStatus =
  case payoutOrderStatus of
    Payout.SUCCESS -> DDF.REFUNDED
    Payout.FULFILLMENTS_SUCCESSFUL -> DDF.REFUNDED
    Payout.ERROR -> DDF.REFUND_FAILED
    Payout.FAILURE -> DDF.REFUND_FAILED
    Payout.FULFILLMENTS_FAILURE -> DDF.REFUND_FAILED
    Payout.CANCELLED -> DDF.REFUND_MANUAL_REVIEW_REQUIRED
    Payout.FULFILLMENTS_CANCELLED -> DDF.REFUND_MANUAL_REVIEW_REQUIRED
    Payout.FULFILLMENTS_MANUAL_REVIEW -> DDF.REFUND_MANUAL_REVIEW_REQUIRED
    _ -> DDF.REFUND_PENDING

castPayoutOrderStatusToScheduledPayoutStatus :: Payout.PayoutOrderStatus -> DSP.ScheduledPayoutStatus
castPayoutOrderStatusToScheduledPayoutStatus payoutOrderStatus =
  case payoutOrderStatus of
    Payout.SUCCESS -> DSP.CREDITED
    Payout.FULFILLMENTS_SUCCESSFUL -> DSP.CREDITED
    Payout.ERROR -> DSP.AUTO_PAY_FAILED
    Payout.FAILURE -> DSP.AUTO_PAY_FAILED
    Payout.FULFILLMENTS_FAILURE -> DSP.AUTO_PAY_FAILED
    Payout.CANCELLED -> DSP.CANCELLED
    Payout.FULFILLMENTS_CANCELLED -> DSP.CANCELLED
    Payout.FULFILLMENTS_MANUAL_REVIEW -> DSP.PROCESSING
    _ -> DSP.PROCESSING

payoutProcessingLockKey :: Text -> Text
payoutProcessingLockKey driverId = "Payout:Processing:DriverId" <> driverId

-- stripe webhook ---------------------------------------------------

stripePayoutWebhookHandler,
  stripeTestPayoutWebhookHandler ::
    ShortId DM.Merchant ->
    Maybe Context.City ->
    Maybe DP.ServiceNames ->
    Maybe Text ->
    RawByteString ->
    Flow AckResponse
stripePayoutWebhookHandler = stripePayoutWebhookHandler' DMPM.LIVE
stripeTestPayoutWebhookHandler = stripePayoutWebhookHandler' DMPM.TEST

stripePayoutWebhookHandler' ::
  DMPM.PaymentMode ->
  ShortId DM.Merchant ->
  Maybe Context.City ->
  Maybe DP.ServiceNames ->
  Maybe Text ->
  RawByteString ->
  Flow AckResponse
stripePayoutWebhookHandler' paymentMode merchantShortId mbOpCity mbServiceName mbSigHeader rawBytes = withDynamicLogLevel "payment-mode" $ do
  logDebug $ "paymentMode|payoutWebhook|endpointMode=" <> show paymentMode
  let serviceName = case paymentMode of
        DMPM.LIVE -> TPayout.Stripe
        DMPM.TEST -> TPayout.StripeTest
  (payoutServiceConfig, merchantOperatingCityId, merchantId) <- fetchPaymentServiceConfig merchantShortId mbOpCity mbServiceName serviceName
  let checkDuplicatedEvent eventId =
        isDuplicateStripeWebhookEvent
          (stripePayoutWebhookEventDedupKey paymentMode eventId)
          stripeWebhookEventDedupTtl7Days
  let modeCheckedPayoutWebhookAction resp respDump =
        if resp.livemode /= (paymentMode == DMPM.LIVE)
          then do
            logInfo $ "Stripe payout webhook livemode mismatch; ignoring. endpointMode=" <> show paymentMode <> " eventLivemode=" <> show resp.livemode
            pure Ack
          else stripePayoutWebhookAction merchantId merchantOperatingCityId resp respDump
  IStripe.payoutStripeServiceEventWebhook payoutServiceConfig checkDuplicatedEvent modeCheckedPayoutWebhookAction mbSigHeader rawBytes

-- | TTL for Stripe webhook event deduplication (covers Stripe retry window with margin).
stripeWebhookEventDedupTtl7Days :: Redis.ExpirationTime
stripeWebhookEventDedupTtl7Days = 7 * 24 * 60 * 60

stripePayoutWebhookEventDedupKey :: DMPM.PaymentMode -> Id PaymentStripe.Event -> Text
stripePayoutWebhookEventDedupKey paymentMode eventId = "Stripe:Payout:" <> show paymentMode <> ":Webhook:Event-" <> eventId.getId

-- | Marks a Stripe webhook event as seen (SET NX + EX). Returns 'True' if this delivery is a duplicate.
isDuplicateStripeWebhookEvent :: (Redis.HedisFlow m env, TryException m) => Text -> Redis.ExpirationTime -> m Bool
isDuplicateStripeWebhookEvent key ttl =
  not <$> Redis.setNxExpire key ttl True

stripePayoutWebhookAction ::
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  PayoutEvents.PayoutServiceEventResp ->
  Text ->
  Flow AckResponse
stripePayoutWebhookAction merchantId merchantOperatingCityId resp respDump = do
  let stripeWebhookData = DPayment.mkPayoutStripeWebhookData resp.eventData
      commonMerchantOperatingCityId = Kernel.Types.Id.cast @DMOC.MerchantOperatingCity @DPayment.MerchantOperatingCity merchantOperatingCityId
  case stripeWebhookData of
    DPayment.PayoutStripePayoutWebhookData pObj -> do
      payoutOrderId <- pObj.orderId & fromMaybeM (InvalidRequest $ "order_id not found in Stripe payout metadata for eventId: " <> resp.id.getId)
      payoutSettlementAction merchantId merchantOperatingCityId (IStripe.castPayoutStatus pObj.status) pObj.amount payoutOrderId (callStripePayoutServiceAction stripeWebhookData pObj)
    DPayment.PayoutStripeTransferWebhookData _tObj -> do
      void $ DPayment.stripePayoutWebhookService commonMerchantOperatingCityId resp respDump stripeWebhookData
    DPayment.SkipPayoutStripeWebhookData -> do
      void $ DPayment.stripePayoutWebhookService commonMerchantOperatingCityId resp respDump stripeWebhookData
  pure Ack
  where
    callStripePayoutServiceAction :: DPayment.PayoutStripeWebhookData -> PayoutEvents.Payout -> CallPayoutServiceAction Flow
    callStripePayoutServiceAction stripeWebhookData pObj payoutOrderId _driverId _payoutConfig = do
      let commonMerchantOperatingCityId = Kernel.Types.Id.cast @DMOC.MerchantOperatingCity @DPayment.MerchantOperatingCity merchantOperatingCityId
      void $ DPayment.stripePayoutWebhookService commonMerchantOperatingCityId resp respDump stripeWebhookData
      pure (IStripe.castPayoutStatus pObj.status, payoutOrderId)

fetchPaymentServiceConfig ::
  ShortId DM.Merchant ->
  Maybe Context.City ->
  Maybe DP.ServiceNames ->
  TPayout.PayoutService ->
  Flow (IPayout.PayoutServiceConfig, Id DMOC.MerchantOperatingCity, Id DM.Merchant)
fetchPaymentServiceConfig merchantShortId mbOpCity mbServiceName service = do
  merchant <- findMerchantByShortId merchantShortId
  merchantOperatingCityId <- CQMOC.getMerchantOpCityId Nothing merchant mbOpCity
  let merchantId = merchant.id
  payoutServiceName' <- case mbServiceName of
    Just serviceName | serviceName == DP.YATRI_RENTAL -> return $ DEMSC.RidePayoutService service
    Just serviceName -> do
      subscriptionConfig <- do
        CQSC.findSubscriptionConfigsByMerchantOpCityIdAndServiceName merchantOperatingCityId Nothing serviceName
          >>= fromMaybeM (NoSubscriptionConfigForService merchantOperatingCityId.getId $ show serviceName)
      case fromMaybe (DEMSC.PayoutService service) subscriptionConfig.payoutServiceName of
        DEMSC.PayoutService subscriptionService -> DEMSC.PayoutService <$> guardSubscriptionPayoutService subscriptionService
        DEMSC.RentalPayoutService subscriptionService -> DEMSC.RentalPayoutService <$> guardSubscriptionPayoutService subscriptionService
        DEMSC.RidePayoutService subscriptionService -> DEMSC.RidePayoutService <$> guardSubscriptionPayoutService subscriptionService
        _ -> throwError $ InternalError "Unknown Payout Service"
    Nothing -> return $ DEMSC.PayoutService service
  merchantServiceConfig <-
    getOneConfig (MerchantServiceConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, merchantId = Nothing, serviceName = Just payoutServiceName'}) Nothing
      >>= fromMaybeM (MerchantServiceConfigNotFound merchantId.getId "Payout" (show service))
  psc <- case merchantServiceConfig.serviceConfig of
    DMSC.PayoutServiceConfig psc' -> pure psc'
    DMSC.RentalPayoutServiceConfig psc' -> pure psc'
    DMSC.RidePayoutServiceConfig psc' -> pure psc'
    _ -> throwError $ InternalError "Unknown Service Config"
  pure (psc, merchantOperatingCityId, merchantId)
  where
    guardSubscriptionPayoutService subscriptionService = do
      let webhookFlow = TPayout.castPayoutServiceFlow service
      unless (TPayout.castPayoutServiceFlow subscriptionService == webhookFlow) $
        throwError $ InternalError "Unknown Payout Service"
      pure case webhookFlow of
        TPayout.StripeFlow -> service -- we should keep differentiation between Stripe and StripeTest, depending to which webhook triggered
        TPayout.JuspayFlow -> subscriptionService
        TPayout.BulkFlow -> service -- HDFC CBX has no webhook; here only for exhaustiveness

payoutSettlementAction ::
  (PayoutSettlementFlow m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  IPayout.PayoutOrderStatus ->
  HighPrecMoney ->
  Text ->
  CallPayoutServiceAction m ->
  m ()
payoutSettlementAction = payoutSettlementActionWith defaultSettlementHooks

-- | Overridable parts of the shared settlement. The HDFC CBX bulk path passes its own push.
newtype SettlementHooks m = SettlementHooks
  { -- | Tell the driver how a wallet payout ended. Runs inside the settlement, after the ledger.
    notifyWalletPayout :: Person.Person -> DPayoutOrder.PayoutOrder -> IPayout.PayoutOrderStatus -> HighPrecMoney -> m ()
  }

defaultSettlementHooks :: (PayoutSettlementFlow m r) => SettlementHooks m
defaultSettlementHooks =
  SettlementHooks
    { notifyWalletPayout = \person payoutOrder updPayoutStatus amount -> do
        let (pushKey, defaultTitle, defaultMessage, notificationType) =
              if isPayoutOrderSuccess updPayoutStatus
                then (DriverPush_Payout_Completed, "Payout Complete", "Your payout of " <> currencySymbol payoutOrder.amount.currency <> show amount <> " has been successfully settled to your bank account.", FCM.PAYOUT_COMPLETED)
                else (DriverPush_Payout_Failed, "Payout Failed", "Your payout of " <> currencySymbol payoutOrder.amount.currency <> show amount <> " has failed. Please retry or contact support.", FCM.PAYOUT_FAILED)
        content <- Notify.buildMerchantPNContentWithFallback person.merchantOperatingCityId person.language pushKey [("amount", show amount)] (defaultTitle, defaultMessage)
        Notify.sendNotificationToDriver person.merchantOperatingCityId FCM.SHOW Nothing notificationType content person person.deviceToken
    }

payoutSettlementActionWith ::
  (PayoutSettlementFlow m r) =>
  SettlementHooks m ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  IPayout.PayoutOrderStatus ->
  HighPrecMoney ->
  Text ->
  CallPayoutServiceAction m ->
  m ()
payoutSettlementActionWith hooks merchantId merchantOperatingCityId payoutStatus amount payoutOrderId callPayoutServiceAction = do
  payoutOrder <- QPayoutOrder.findByOrderId payoutOrderId >>= fromMaybeM (PayoutOrderNotFound payoutOrderId)
  runPayoutSettlementWith hooks merchantId merchantOperatingCityId payoutStatus amount payoutOrder callPayoutServiceAction

runPayoutSettlement ::
  (PayoutSettlementFlow m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  IPayout.PayoutOrderStatus ->
  HighPrecMoney ->
  DPayoutOrder.PayoutOrder ->
  CallPayoutServiceAction m ->
  m ()
runPayoutSettlement = runPayoutSettlementWith defaultSettlementHooks

runPayoutSettlementWith ::
  (PayoutSettlementFlow m r) =>
  SettlementHooks m ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  IPayout.PayoutOrderStatus ->
  HighPrecMoney ->
  DPayoutOrder.PayoutOrder ->
  CallPayoutServiceAction m ->
  m ()
runPayoutSettlementWith hooks merchantId merchantOperatingCityId payoutStatus amount payoutOrder callPayoutServiceAction =
  case payoutOrder.entityName of
    Just DPayment.SPECIAL_ZONE_PAYOUT ->
      settleSpecialZonePayout merchantOperatingCityId payoutOrder callPayoutServiceAction
    _
      | isPayoutOrderSuccess payoutOrder.status ->
        -- This arm handles a case main silently 200-ed (contradiction after success);
        -- it must never turn a previously-acknowledged webhook into a 5xx the provider
        -- then retries forever — failures are logged for ops instead.
        reportContradictionAfterSuccess merchantOperatingCityId payoutStatus amount payoutOrder callPayoutServiceAction
          `catchAny` \e -> logError $ "reportContradictionAfterSuccess failed for order " <> payoutOrder.orderId <> ": " <> show e
      | otherwise ->
        settlePayoutEntities hooks merchantId merchantOperatingCityId payoutStatus amount payoutOrder callPayoutServiceAction

-- | The provider contradicts a wallet payout that already settled as paid (a failure or a
--   reversal arriving after SUCCESS). Everything the legacy entities recorded stays as it
--   is; only the kernel transfer is told, so a failure parks it in NEEDS_REVIEW and a reversal
--   returns the money to the wallet. Acts on a transfer that is SUCCEEDED or already parked
--   (a reversal can follow a failure); the kernel makes a repeated failure or reversal a no-op.
reportContradictionAfterSuccess ::
  (PayoutSettlementFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  IPayout.PayoutOrderStatus ->
  HighPrecMoney ->
  DPayoutOrder.PayoutOrder ->
  CallPayoutServiceAction m ->
  m ()
reportContradictionAfterSuccess merchantOperatingCityId payoutStatus amount payoutOrder callPayoutServiceAction =
  when (payoutOrder.entityName == Just DPayment.DRIVER_WALLET_TRANSACTION && contradictsPaid payoutStatus) $
    whenJust (listToMaybe (fromMaybe [] payoutOrder.entityIds)) $ \payoutRequestId -> do
      let driverId = Id payoutOrder.customerId
      QTransfer.findByReference walletReferencePayout payoutRequestId >>= \case
        Just transfer
          | transfer.status `elem` [DTransfer.SUCCEEDED, DTransfer.NEEDS_REVIEW] ->
            -- Waits for the lock: a SUCCESS order is never re-polled, so a skipped contradiction would be lost.
            withOwnerLock driverId.getId $ do
              payoutConfig <- getPayoutConfigForCustomer merchantOperatingCityId payoutOrder.customerId
              -- the provider's current word, same as the normal settlement re-polls
              (updPayoutStatus, _) <- callPayoutServiceAction payoutOrder.orderId driverId payoutConfig
              when (contradictsPaid updPayoutStatus) $ do
                logError $ "Provider contradicted a settled wallet payout " <> payoutRequestId <> ": " <> show updPayoutStatus
                person <- QP.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
                transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOperatingCityId.getId)
                mbPayoutReq <- QPR.findById (Id payoutRequestId)
                whenJust mbPayoutReq $ \payoutReq ->
                  settleDriverWalletPayoutLedger merchantOperatingCityId payoutOrder person transporterConfig payoutReq amount updPayoutStatus
        _ -> pure ()
  where
    contradictsPaid st = case Rails.classifyPayoutOrderStatus (show st) of
      Rail.OutcomeFailed _ -> True
      Rail.OutcomeReversed _ -> True
      _ -> False

-- | Ops accepted a wallet payout the partner had already reported as paid and a later contradiction parked.
--   The order already says SUCCESS, so the normal settlement would treat this as a contradiction and do
--   nothing; the ledger is told the payout succeeded directly, under the wallet lock.
settleWalletPayoutAcceptedAsPaid ::
  (PayoutSettlementFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  DPayoutOrder.PayoutOrder ->
  m ()
settleWalletPayoutAcceptedAsPaid merchantOperatingCityId payoutOrder = do
  let driverId = Id payoutOrder.customerId
  whenJust (listToMaybe (fromMaybe [] payoutOrder.entityIds)) $ \payoutRequestId ->
    -- Waits for the lock, so ops never get a success back for a settlement that did not run.
    withOwnerLock driverId.getId $ do
      payoutReq <- QPR.findById (Id payoutRequestId) >>= fromMaybeM (InternalError ("PayoutRequest not found: " <> payoutRequestId))
      person <- QP.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
      transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOperatingCityId.getId)
      settleDriverWalletPayoutLedger merchantOperatingCityId payoutOrder person transporterConfig payoutReq payoutOrder.amount.amount Payout.SUCCESS

settleSpecialZonePayout ::
  (PayoutSettlementFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  DPayoutOrder.PayoutOrder ->
  CallPayoutServiceAction m ->
  m ()
settleSpecialZonePayout merchantOperatingCityId payoutOrder callPayoutServiceAction = do
  let mbPayoutRequestId = listToMaybe (fromMaybe [] payoutOrder.entityIds)
  case mbPayoutRequestId of
    Nothing -> throwError $ InternalError "PayoutRequest ID not found"
    Just payoutRequestId -> do
      mbPayoutRequest <- QPR.findById (Id payoutRequestId)
      payoutConfig <- getPayoutConfigForCustomer merchantOperatingCityId payoutOrder.customerId
      (updPayoutStatus, _) <- callPayoutServiceAction payoutOrder.orderId (Id payoutOrder.customerId) payoutConfig
      case mbPayoutRequest of
        Just payoutRequest -> do
          let newStatus = RequestStatus.castPayoutOrderStatusToPayoutRequestStatus updPayoutStatus
          when (payoutRequest.status /= newStatus && payoutRequest.status `notElem` [DPR.CREDITED, DPR.CASH_PAID, DPR.CASH_PENDING]) do
            when (newStatus `elem` [DPR.CANCELLED, DPR.AUTO_PAY_FAILED, DPR.FAILED]) $ do
              SharedRide.safeRevertVehicleBalanceForPayout payoutRequest
            when (newStatus `elem` [DPR.CREDITED, DPR.CASH_PAID]) $ do
              let redisKey = mkSpecialZonePayoutSmsKey payoutRequest.id newStatus
              alreadySent <- Redis.get redisKey
              case (alreadySent :: Maybe Bool) of
                Just True -> pure ()
                _ -> do
                  Redis.setExp redisKey True (60 * 60 * 24)
                  fork "Send Special Zone Payout SMS to Driver" $
                    sendSpecialZonePayoutSms merchantOperatingCityId payoutRequest
        Nothing -> do
          scheduledPayout <- QSP.findById (Id payoutRequestId) >>= fromMaybeM (InternalError $ "PayoutRequest/ScheduledPayout Not Found: " <> show payoutRequestId)
          let newStatus = castPayoutOrderStatusToScheduledPayoutStatus updPayoutStatus
          when (scheduledPayout.status /= newStatus && scheduledPayout.status `notElem` [DSP.CREDITED, DSP.CASH_PAID, DSP.CASH_PENDING]) do
            let statusMsg = "Bank Webhook: " <> show updPayoutStatus
            QSPE.updateStatusWithHistoryById newStatus (Just statusMsg) scheduledPayout

settlePayoutEntities ::
  (PayoutSettlementFlow m r) =>
  SettlementHooks m ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  IPayout.PayoutOrderStatus ->
  HighPrecMoney ->
  DPayoutOrder.PayoutOrder ->
  CallPayoutServiceAction m ->
  m ()
settlePayoutEntities hooks merchantId merchantOperatingCityId payoutStatus amount payoutOrder callPayoutServiceAction = do
  payoutConfig <- getPayoutConfigForCustomer merchantOperatingCityId payoutOrder.customerId
  when (isPayoutOrderSuccess payoutStatus) do
    person' <- QP.findById (Id payoutOrder.customerId) >>= fromMaybeM (PersonNotFound payoutOrder.customerId)
    let isFleetOwnerRole = isFleetRole person'.role
    unless isFleetOwnerRole do
      addPayoutToDriverStatsOnce payoutOrder amount
      updateDFeeStatusForPayoutRegistrationRefund payoutOrder.customerId
  case payoutOrder.entityName of
    Just DPayment.DRIVER_DAILY_STATS -> do
      forM_ (listToMaybe =<< payoutOrder.entityIds) $ \dailyStatsId -> do
        dailyStats <- QDailyStats.findByPrimaryKey dailyStatsId >>= fromMaybeM (InternalError "DailyStats Not Found")
        Redis.withWaitAndLockRedisWithTimeout (payoutProcessingLockKey dailyStats.driverId.getId) 3 3 50000 $ do
          let dPayoutStatus = castPayoutOrderStatus payoutStatus
          when (dailyStats.payoutStatus /= DS.Success) $ do
            QDailyStats.updatePayoutStatusById dPayoutStatus dailyStatsId
        fork "Update Payout Status and Transactions for DailyStats" $ do
          callPayoutService dailyStats.driverId payoutConfig
    Just DPayment.MANUAL -> do
      forM_ (listToMaybe =<< payoutOrder.entityIds) $ \driverId -> do
        fork "Update Payout Status and Transactions for Manual Payout" $ do
          callPayoutService (Id driverId) payoutConfig
    Just DPayment.INCENTIVE_JOURNEY_CASHBACK -> do
      let driverId = Id payoutOrder.customerId
      fork "Update Payout Status and Transactions for Incentive Journey Cashback" $ do
        callPayoutService driverId payoutConfig
    Just DPayment.REGISTRATION_REFUND -> do
      let driverId = Id payoutOrder.customerId
      fork "Update Payout Status and Transactions for Payout Registration Refund Payout" $ do
        callPayoutService driverId payoutConfig
    Just DPayment.COINS_REDEMPTION -> do
      let driverId = Id payoutOrder.customerId
      fork "Update Payout Status and Transactions for Coins Redemption" $ do
        callPayoutServiceForCoinsRedemption driverId payoutConfig
    Just DPayment.BACKLOG -> do
      whenJust payoutOrder.entityIds $ \entityIds -> do
        fork "Update Payout Status for Backlog" $ do
          mapM_ (updateStatsWithLock payoutConfig) entityIds
    Just DPayment.RETRY_VIA_DASHBOARD -> do
      whenJust payoutOrder.entityIds $ \entityIds -> do
        fork "Update Payout Status for Retried Orders" $ do
          mapM_ (updateStatsWithLock payoutConfig) entityIds
    Just DPayment.DAILY_STATS_VIA_DASHBOARD -> do
      forM_ (listToMaybe =<< payoutOrder.entityIds) $ \dailyStatsId -> do
        dailyStats <- QDailyStats.findByPrimaryKey dailyStatsId >>= fromMaybeM (InternalError "DailyStats Not Found")
        Redis.withWaitAndLockRedisWithTimeout (payoutProcessingLockKey dailyStats.driverId.getId) 3 3 50000 $ do
          let dPayoutStatus = castPayoutOrderStatus payoutStatus
          when (dailyStats.payoutStatus /= DS.Success) $ QDailyStats.updatePayoutStatusById dPayoutStatus dailyStatsId
        fork "Update Payout Status For DailyStats Via Dashboard" $ do
          callPayoutService dailyStats.driverId payoutConfig
    Just DPayment.DRIVER_FEE -> do
      let dPayoutStatus = casPayoutOrderStatusToDFeeStatus payoutStatus
      driverIdsWithServiceName <- do
        forM (fromMaybe [] payoutOrder.entityIds) $ \driverFeeId -> do
          driverFee <- QDF.findById (Id driverFeeId) >>= fromMaybeM (InternalError "DriverFee Not Found")
          Redis.withWaitAndLockRedisWithTimeout (payoutProcessingLockKey driverFee.driverId.getId) 3 3 50000 $ do
            let refundData =
                  DDF.RefundInfo
                    { status = Just dPayoutStatus,
                      refundEntityId = Nothing,
                      refundedAmount = Nothing,
                      refundedAt = Nothing,
                      refundedBy = Nothing
                    }
            when (driverFee.status == DDF.REFUND_PENDING) $ QDF.updateRefundData (Id driverFeeId) refundData
          fork "Update Payout Status and Transactions for DriverFee" $ do
            callPayoutService driverFee.driverId payoutConfig
          return (driverFee.driverId, driverFee.serviceName)
      let mbDriverIdAndServiceName = listToMaybe driverIdsWithServiceName
      whenJust mbDriverIdAndServiceName $ \(driverId, serviceName) -> do
        when (dPayoutStatus == DDF.REFUNDED) $ do
          dueDriverFees <- QDF.findAllByStatusAndDriverIdWithServiceName driverId [DDF.PAYMENT_OVERDUE] Nothing serviceName
          SLDriverFee.adjustDues dueDriverFees
    Just DPayment.DRIVER_WALLET_TRANSACTION -> do
      let driverId = Id payoutOrder.customerId
      let mbPayoutRequestId = listToMaybe (fromMaybe [] payoutOrder.entityIds)
      mbPayoutReq <- case mbPayoutRequestId of
        Nothing -> pure Nothing
        Just prId -> QPR.findById (Id prId)

      -- Waits for the lock: a status refresh may already have stored SUCCESS, and a SUCCESS order is
      -- never refreshed again, so a skipped settlement would leave the hold unsettled for good.
      withOwnerLock driverId.getId $ do
        (updPayoutStatus, _) <- callPayoutServiceAction payoutOrder.orderId driverId payoutConfig
        person <- QP.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
        transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOperatingCityId.getId)
        parked <- forM mbPayoutReq $ \payoutReq -> do
          mbTransfer <-
            if isPayoutOrderFailed updPayoutStatus
              then QTransfer.findByReference walletReferencePayout payoutReq.id.getId
              else pure Nothing
          case mbTransfer of
            Just transfer
              | stripeLedgerTransferMade transfer payoutReq payoutOrder && transfer.status `notElem` [DTransfer.SUCCEEDED, DTransfer.FAILED, DTransfer.REVERSED] ->
                parkPayoutForRetry payoutReq.id (fromMaybe (show updPayoutStatus) payoutOrder.responseMessage) $> True
            _ -> settleDriverWalletPayoutLedger merchantOperatingCityId payoutOrder person transporterConfig payoutReq amount updPayoutStatus $> False
        unless (parked == Just True) $
          hooks.notifyWalletPayout person payoutOrder updPayoutStatus amount
    _ -> pure ()
  where
    updateDFeeStatusForPayoutRegistrationRefund driverId = do
      mbDriverFee <- QDF.findLatestByFeeTypeAndStatusWithServiceName DDF.PAYOUT_REGISTRATION [DDF.REFUND_PENDING] (Id driverId) DP.YATRI_SUBSCRIPTION
      whenJust mbDriverFee $ \driverFee -> do
        now <- getCurrentTime
        QDF.updateStatus DDF.REFUNDED driverFee.id now

    callPayoutService driverId payoutConfig = do
      void $ callPayoutServiceAction payoutOrder.orderId driverId payoutConfig

    callPayoutServiceForCoinsRedemption driverId payoutConfig = do
      (updPayoutOrderStatus, orderId) <- callPayoutServiceAction payoutOrder.orderId driverId payoutConfig
      case updPayoutOrderStatus of
        Payout.FULFILLMENTS_FAILURE ->
          DriverCoin.refundCoins driverId merchantId merchantOperatingCityId orderId
        _ -> pure ()

    updateStatsWithLock payoutConfig dStatsId = do
      let dPayoutStatus = castPayoutOrderStatus payoutStatus
      dailyStats <- QDailyStats.findByPrimaryKey dStatsId >>= fromMaybeM (InternalError "DailyStats Not Found")
      Redis.withWaitAndLockRedisWithTimeout (payoutProcessingLockKey dailyStats.driverId.getId) 3 3 50000 $ do
        when (dailyStats.payoutStatus /= DS.Success) $ QDailyStats.updatePayoutStatusById dPayoutStatus dStatsId
      callPayoutServiceAction payoutOrder.orderId dailyStats.driverId payoutConfig

-- | The Stripe payout charge (opt-in via payoutFee.feeBearer), shared by the kernel and
--   legacy settlement paths. Q = fixed + rate% of the payout amount; posts
--   SellerExpense -> SellerLiability, plus OwnerLiability -> SellerRevenue when the
--   driver bears it. A given funder replaces the configured bearer.
postWalletPayoutFeeLegs ::
  (PayoutSettlementFlow m r) =>
  FinanceCtx ->
  DTC.TransporterConfig ->
  Maybe StripeChargeFunder ->
  HighPrecMoney ->
  m ()
postWalletPayoutFeeLegs walletCtx transporterConfig mbChargeFunder amount =
  case transporterConfig.driverWalletConfig.payoutFee >>= \cfg -> (cfg,) <$> cfg.feeBearer of
    Nothing -> pure ()
    Just (payoutFeeCfg, payoutBearer) -> do
      let payoutChargeAmount = computeStripePayoutFee payoutFeeCfg amount
      chargeEntryIds <-
        postOnceByReference walletReferencePGPayoutCharges walletCtx (recordStripeChargeLedger walletCtx (fromMaybe (payoutBearerToFunder payoutBearer) mbChargeFunder) payoutChargeAmount walletReferencePGPayoutCharges)
          >>= fromEitherM (\e -> InternalError ("Failed to post PG payout charge: " <> show e))
      markEntriesAsClaimed chargeEntryIds

-- | Ledger step of a finished driver wallet payout: on success the hold is paid out, on failure it
--   goes back to the wallet. Shared with the HDFC CBX bulk path; callers hold the running-balance lock.
settleDriverWalletPayoutLedger ::
  (PayoutSettlementFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  DPayoutOrder.PayoutOrder ->
  Person.Person ->
  DTC.TransporterConfig ->
  DPR.PayoutRequest ->
  HighPrecMoney ->
  IPayout.PayoutOrderStatus ->
  m ()
settleDriverWalletPayoutLedger merchantOperatingCityId payoutOrder =
  settleDriverWalletPayoutLedgerFor merchantOperatingCityId payoutOrder.merchantId

-- | 'settleDriverWalletPayoutLedger' for a payout known by its merchant rather than its order.
--   One path: every payout settles through the kernel transfer verbs. A payout initiated
--   before the kernel owned the flow has no Transfer row, so one is backfilled from the
--   PayoutRequest (live hold + reserved entry ids) and settles down the same path.
settleDriverWalletPayoutLedgerFor ::
  (PayoutSettlementFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  Text -> -- merchantId
  Person.Person ->
  DTC.TransporterConfig ->
  DPR.PayoutRequest ->
  HighPrecMoney ->
  IPayout.PayoutOrderStatus ->
  m ()
settleDriverWalletPayoutLedgerFor merchantOperatingCityId merchantId person transporterConfig payoutReq amount updPayoutStatus = do
  let driverId = person.id
      counterparty = counterpartyFromRole person.role
  let walletCtx = buildDriverChargeCtx counterparty driverId.getId merchantId merchantOperatingCityId.getId transporterConfig.currency payoutReq.id.getId (fromMaybe False transporterConfig.driverWalletConfig.enableWalletGatedTierCheck)
  transfer <-
    QTransfer.findByReference walletReferencePayout payoutReq.id.getId >>= \case
      Just t -> pure t
      Nothing -> backfillPreMigrationPayoutTransfer counterparty driverId.getId merchantOperatingCityId transporterConfig payoutReq amount
  let rail = Rails.settlementRailByKey (fromMaybe DTransfer.JUSPAY_PAYOUT transfer.railKey)
  void $
    TransferOutcome.applyRailStatus runFinance rail walletPayoutLedgerRefs walletCtx transfer.id (show updPayoutStatus)
      >>= fromEitherM (\err -> InternalError ("Failed to apply payout outcome for transfer " <> transfer.id.getId <> ": " <> show err))
  -- A payout that waived its fee recorded it as zero: the platform bears its payout charge.
  let mbChargeFunder = if payoutReq.payoutFee == Just 0 then Just FundByPlatform else Nothing
  when (isPayoutOrderSuccess updPayoutStatus) $
    postWalletPayoutFeeLegs walletCtx transporterConfig mbChargeFunder amount
  when (isPayoutOrderSuccess updPayoutStatus || isPayoutOrderFailed updPayoutStatus) $
    PayoutRequest.clearPayoutLedgerEntryIds payoutReq.id.getId

-- | Mint a Transfer row for a payout that predates the kernel owning the flow. The row
--   carries the live hold (so the kernel settle claims it, not re-posts it) and the
--   reserved earning entries from the PayoutRequest row, falling back to the Redis
--   stash — the stash's only remaining reader.
backfillPreMigrationPayoutTransfer ::
  (PayoutSettlementFlow m r) =>
  CounterpartyType ->
  Text -> -- ownerId
  Id DMOC.MerchantOperatingCity ->
  DTC.TransporterConfig ->
  DPR.PayoutRequest ->
  HighPrecMoney ->
  m DTransfer.Transfer
backfillPreMigrationPayoutTransfer counterparty ownerId merchantOperatingCityId transporterConfig payoutReq amount = do
  account <-
    getWalletAccountByOwner counterparty ownerId
      >>= fromMaybeM (InternalError ("No wallet account for pre-migration payout " <> payoutReq.id.getId))
  mbHold <- findActivePayoutHold walletReferencePayout payoutReq.id.getId
  coveredIds <- case payoutReq.ledgerEntryIds of
    Just ids | not (null ids) -> pure ids
    _ -> PayoutRequest.getPayoutLedgerEntryIds payoutReq
  Backfill.backfillTransfer
    Backfill.BackfillSpec
      { direction = DTransfer.OUTBOUND,
        railKey = DTransfer.JUSPAY_PAYOUT, -- classification is rail-agnostic at settle time
        railOrderId = payoutReq.payoutTransactionId,
        accountId = account.id,
        amount = amount,
        feeAmount = 0,
        currency = transporterConfig.currency,
        referenceType = walletReferencePayout,
        referenceId = payoutReq.id.getId,
        knownEntryIds = maybe [] (\h -> [h.id]) mbHold,
        coveredEntryIds = map Id coveredIds,
        merchantId = account.merchantId,
        merchantOperatingCityId = merchantOperatingCityId.getId
      }

-- | Adds a payout to driver_stats once per order, since a settle can run more than once for it. The
--   key is in the master cloud's Redis so a webhook and a status check in different clouds agree.
addPayoutToDriverStatsOnce :: (PayoutSettlementFlow m r) => DPayoutOrder.PayoutOrder -> HighPrecMoney -> m ()
addPayoutToDriverStatsOnce payoutOrder amount = do
  let key = "payoutDriverStatsCounted:" <> payoutOrder.orderId
      oneDay = 24 * 3600
  isFirstTime <- Redis.runInMasterCloudRedisCell $ Redis.setNxExpire key oneDay True
  if not isFirstTime
    then logInfo ("Payout already added to driver_stats: " <> payoutOrder.orderId)
    else do
      result <- try $ do
        driverStats <- QDriverStats.findById (Id payoutOrder.customerId) >>= fromMaybeM (PersonNotFound payoutOrder.customerId)
        QDriverStats.updateTotalPayoutAmountPaid (Just (fromMaybe 0 driverStats.totalPayoutAmountPaid + amount)) (Id payoutOrder.customerId)
      case result of
        Right () -> pure ()
        Left (err :: SomeException) -> do
          Redis.runInMasterCloudRedisCell $ Redis.del key -- so the next settle adds it
          throwM err

-- | Poll Juspay and run the same settlement as the webhook when payout_order is not
-- already SUCCESS; otherwise return the order as-is.
refreshPayoutOrderWithSettlement ::
  (PayoutSettlementFlow m r) =>
  DPayoutOrder.PayoutOrder ->
  m DPayoutOrder.PayoutOrder
refreshPayoutOrderWithSettlement payoutOrder =
  -- HDFC bulk orders (with a batch) cannot be polled one by one; only the batch status check updates them.
  if isPayoutOrderSuccess payoutOrder.status || isJust payoutOrder.batchId
    then pure payoutOrder
    else case payoutOrder.entityName of
      Nothing -> pure payoutOrder
      Just _ -> do
        person <- QP.findById (Id payoutOrder.customerId) >>= fromMaybeM (PersonNotFound payoutOrder.customerId)
        let merchantOpCityId = maybe person.merchantOperatingCityId Id payoutOrder.merchantOperatingCityId
            merchantId = Id payoutOrder.merchantId
        payoutConfig <- getPayoutConfigForCustomer merchantOpCityId payoutOrder.customerId
        let callAction = callPayoutServiceActionForRefresh merchantId merchantOpCityId payoutOrder.entityName
        -- The partner says it never received this order (only ever accepted for an order whose create call
        -- threw): nothing was sent. The order is closed as failed and every status call that follows,
        -- including the one inside the settlement, answers FAILURE so the usual failure settlement frees
        -- the held money.
        let callActionNeverReceived oid driverId' cfg =
              withTryCatch "payoutOrderStatus" (callAction oid driverId' cfg) >>= \case
                Right res -> pure res
                Left err
                  | PayoutRequest.isOrderNotFoundAtPartner err -> do
                    closed <- PayoutRequest.markPayoutOrderNeverReceived payoutOrder
                    if closed then pure (Payout.FAILURE, oid) else throwM err
                  | otherwise -> throwM err
        (updPayoutStatus, _) <- callActionNeverReceived payoutOrder.orderId (Id payoutOrder.customerId) payoutConfig
        runPayoutSettlement merchantId merchantOpCityId updPayoutStatus payoutOrder.amount.amount payoutOrder callActionNeverReceived
        QPayoutOrder.findByOrderId payoutOrder.orderId >>= \case
          Nothing -> throwError $ PayoutOrderNotFound payoutOrder.orderId
          Just finalOrder -> pure finalOrder

getPayoutConfigForCustomer ::
  (CacheFlow m r, EsqDBFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  Text ->
  m DPC.PayoutConfig
getPayoutConfigForCustomer merchantOperatingCityId customerId = do
  mbVehicle <- QV.findById (Id customerId)
  let vehicleCategory = fromMaybe DVC.AUTO_CATEGORY ((.category) =<< mbVehicle)
  getOneConfig
    (PayoutConfigDimensions {merchantOperatingCityId = merchantOperatingCityId.getId, vehicleCategory = Just vehicleCategory, isPayoutEnabled = Nothing})
    Nothing
    >>= fromMaybeM (PayoutConfigNotFound (show vehicleCategory) merchantOperatingCityId.getId)

callPayoutServiceActionForRefresh ::
  (PayoutSettlementFlow m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Maybe DPayment.EntityName ->
  CallPayoutServiceAction m
callPayoutServiceActionForRefresh _merchantId merchantOpCityId mbEntityName payoutOrderId driverId payoutConfig = do
  driver <- B.runInReplica $ QP.findById driverId >>= fromMaybeM (PersonDoesNotExist driverId.getId)
  let payoutServiceNameCons = case mbEntityName of
        Just DPayment.SPECIAL_ZONE_PAYOUT -> DEMSC.RidePayoutService
        _ -> DEMSC.PayoutService
  (_payoutServiceFlow, payoutServiceName, mbPersonBankAccount) <-
    Payout.getPayoutStatusServiceFlow Payout.MerchantServiceUsageConfigOption payoutServiceNameCons driver.clientSdkVersion merchantOpCityId driverId
  let createPayoutOrderStatusReq = DPayment.PayoutStatusServiceReq {orderId = payoutOrderId, mbExpand = payoutConfig.expand}
      createPayoutOrderStatusCall = Payout.payoutOrderStatus payoutServiceName merchantOpCityId driverId mbPersonBankAccount
  payoutStatusResp <- DPayment.payoutStatusService (cast driver.merchantId) (cast driver.id) createPayoutOrderStatusReq createPayoutOrderStatusCall
  pure (payoutStatusResp.status, payoutStatusResp.orderId)

processPreviousPayoutAmount ::
  SLIJ.JourneyCashPayoutFlow m r =>
  Id Person.Person ->
  Maybe Text ->
  Id DMOC.MerchantOperatingCity ->
  m ()
processPreviousPayoutAmount personId mbVpa merchOpCity = do
  when (isJust mbVpa) $
    void $ SLIJ.retryVerifiedVpaJourneyCashPayouts personId
  mbVehicle <- QV.findById personId
  let vehicleCategory = fromMaybe DVC.AUTO_CATEGORY ((.category) =<< mbVehicle)
  payoutConfig <- getOneConfig (PayoutConfigDimensions {merchantOperatingCityId = merchOpCity.getId, vehicleCategory = Just vehicleCategory, isPayoutEnabled = Nothing}) Nothing >>= fromMaybeM (PayoutConfigNotFound (show vehicleCategory) merchOpCity.getId)
  redisLockDriverId <- Redis.tryLockRedis lockKey 10800
  dInfo <- QDI.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
  when (payoutConfig.isPayoutEnabled && redisLockDriverId && dInfo.isBlockedForReferralPayout /= Just True) do
    dailyStats_ <- QDailyStats.findAllByPayoutStatusAndReferralEarningsAndDriver DS.PendingForVpa personId
    transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchOpCity.getId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchOpCity.getId)
    localTime <- getLocalCurrentTime transporterConfig.timeDiffFromUtc
    let dailyStats = filter (\ds -> (ds.activatedValidRides <= transporterConfig.maxPayoutReferralForADay) && ds.merchantLocalDate /= (utctDay localTime)) dailyStats_ -- filter out the flagged payouts and current day payout earning
    when (length dailyStats > 0) $ do
      person <- QP.findById personId >>= fromMaybeM (PersonNotFound personId.getId)
      let statsIds = map (.id) dailyStats
          pendingAmount = sum (map (.referralEarnings) dailyStats) + sum (map (.d2dReferralEarnings) dailyStats)
      (payoutServiceFlow, payoutServiceName, mbPersonBankAccount) <- Payout.getCreatePayoutServiceFlow Payout.MerchantServiceUsageConfigOption DEMSC.PayoutService person.clientSdkVersion merchOpCity person.id
      let payoutVpaValid = case payoutServiceFlow of
            TPayout.JuspayFlow -> isJust mbVpa
            TPayout.StripeFlow -> True
            TPayout.BulkFlow -> False
      case (payoutVpaValid, pendingAmount <= payoutConfig.thresholdPayoutAmountPerPerson) of
        (True, True) -> do
          uid <- generateGUID
          Redis.withWaitAndLockRedisWithTimeout (payoutProcessingLockKey personId.getId) 3 3 50000 $ do
            mapM_ (QDailyStats.updatePayoutStatusById DS.Processing) statsIds
            mapM_ (QDailyStats.updatePayoutOrderId (Just uid)) statsIds
          phoneNo <- mapM decrypt person.mobileNumber
          let createPayoutOrderReq = DPayment.mkCreatePayoutServiceReq uid pendingAmount transporterConfig.currency phoneNo person.email personId.getId payoutConfig.remark (Just person.firstName) mbVpa payoutConfig.orderType payoutServiceFlow Nothing Nothing
          let entityName = DPayment.BACKLOG
              createPayoutOrderCall = Payout.createPayoutOrder payoutServiceName merchOpCity person.id mbPersonBankAccount
          merchantOperatingCity <- CQMOC.findById (cast merchOpCity) >>= fromMaybeM (MerchantOperatingCityNotFound merchOpCity.getId)
          logDebug $ "calling create payoutOrder with driverId: " <> personId.getId <> " | amount: " <> show pendingAmount <> " | orderId: " <> show uid
          void $ DPayment.createPayoutService (cast person.merchantId) (Just $ cast merchOpCity) (cast personId) (Just statsIds) (Just entityName) (show merchantOperatingCity.city) createPayoutOrderReq createPayoutOrderCall Nothing afterPayoutOrderCreated
        (_, False) -> do
          Redis.withWaitAndLockRedisWithTimeout (payoutProcessingLockKey personId.getId) 3 3 50000 $ do
            mapM_ (QDailyStats.updatePayoutStatusById DS.ManualReview) statsIds -- don't pay if amount is greater than threshold amount
        _ -> pure ()
  where
    lockKey = "ProcessBacklogPayout:DriverId-" <> personId.getId

mkSpecialZonePayoutSmsKey :: Id DPR.PayoutRequest -> DPR.PayoutRequestStatus -> Text
mkSpecialZonePayoutSmsKey payoutRequestId status =
  "SpecialZonePayoutSms:" <> payoutRequestId.getId <> ":" <> show status

sendSpecialZonePayoutSms ::
  (PayoutSettlementFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  DPR.PayoutRequest ->
  m ()
sendSpecialZonePayoutSms merchantOpCityId payoutRequest = do
  case payoutRequest.amount of
    Nothing -> logInfo $ "Skipping special zone payout SMS, amount missing for payoutRequest " <> payoutRequest.id.getId
    Just amountVal ->
      when (amountVal > 0.0) $ do
        let driverId = Id payoutRequest.beneficiaryId :: Id Person.Person
        driver <- QP.findById driverId >>= fromMaybeM (PersonNotFound driverId.getId)
        mbDisplayBookingId <- case payoutRequest.entityRefId of
          Nothing -> pure Nothing
          Just bookingIdTxt -> do
            mbBooking <- QRB.findById (Id bookingIdTxt)
            pure (mbBooking >>= (.displayBookingId))
        smsCfg <- asks (.smsCfg)
        mobile <- mapM decrypt driver.mobileNumber >>= fromMaybeM (PersonFieldNotPresent "mobileNumber")
        let countryCode = fromMaybe "+91" driver.mobileCountryCode
            phoneNumber = countryCode <> mobile
            sender = smsCfg.sender
        (mbSender, message, templateId, messageType) <-
          MessageBuilder.buildDriverPayoutMessage
            merchantOpCityId
            driver.language
            MessageBuilder.BuildDriverPayoutMessageReq
              { payoutAmount = show amountVal,
                bookingId = mbDisplayBookingId
              }
        Sms.sendSMS driver.merchantId merchantOpCityId (Sms.SendSMSReq message phoneNumber (fromMaybe sender mbSender) templateId messageType)
          >>= Sms.checkSmsResult
