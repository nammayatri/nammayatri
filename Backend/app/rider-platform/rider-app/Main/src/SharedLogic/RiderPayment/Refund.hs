{-
  SharedLogic.RiderPayment.Refund

  Money going back to the instrument the rider paid with. Every refund is a finance-kernel OUTBOUND
  transfer on the refund rail (Lib.Finance.Transfer.Outbound): the kernel holds the wallet, the rail
  asks the gateway, and the gateway's answer settles the hold (money gone) or voids it (money back in
  the wallet). Two kinds share that path and differ only in where the money comes from:

    top-up refund     an unspent top-up of a booking that ended (a deposit, a booth prepayment):
    (RiderWalletRefund) the money is already in the wallet; the transfer takes it from there
    charge refund     part of a fare or fee the rider was charged and ops agreed to give back: the
    (RideRefund)      transfer first credits the wallet with one leg per refunded component (the
                      kernel's accrual), then sends it on. A gateway failure leaves the money in the
                      wallet; a retry sends it again.

  Raising one lives in SharedLogic.RiderPayment.Charge (it builds the rail from the gateway call);
  this module is the half every status handler needs, so it stays free of SharedLogic.Payment:
  the vocabulary, the gateway-status mapping, and 'landAttempt', the ONE landing for a gateway
  answer, whoever brings it (the webhook, the status poll job, the dashboard's refresh, the raise
  itself when the gateway answers at once). The transfer is keyed on the refund request attempt
  (request id ":" try), so ops see and retry every attempt from the refund queue.

  Ledger vocabulary:
    credit (charge refund)   <component>Refund + VAT   BuyerExternal -> OwnerLiability, settled
    hold                     RIDER_WALLET_REFUND_HOLD  OwnerLiability -> OwnerPayoutLiability
    settlement               RIDER_WALLET_REFUND       OwnerPayoutLiability -> BuyerAsset
-}
module SharedLogic.RiderPayment.Refund
  ( -- * Vocabulary
    topUpRefundRefType,
    chargeRefundRefType,
    refundHoldRefType,
    refundSettlementRefType,
    refundLedgerRefs,
    attemptReference,
    requestIdOf,
    isChargeRefund,
    storeSplits,
    storedSplits,
    transferOfAttempt,

    -- * Status
    classifyRefundStatus,
    unknownRefundOutcome,
    requestStatusOf,

    -- * Landing
    LandFlow,
    FullFlow,
    AfterEffects (..),
    quietAfterEffects,
    fullAfterEffects,
    landAttempt,
    reflect,
    onGatewayRefundStatus,

    -- * The BPP
    tellBppRaised,
    tellBppFailed,
    mkRefundLedgerComponents,
  )
where

import Control.Applicative ((<|>))
import qualified Data.Aeson as Aeson
import qualified Data.HashMap.Strict as HM
import qualified Data.Text as T
import qualified Domain.Types.EmailTemplate as DET
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.RefundRequest as DRefundRequest
import qualified Domain.Types.Ride as DRide
import qualified Kernel.External.Payment.Interface as Payment
import Kernel.External.Types (SchedulerFlow, ServiceFlow)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Tools.Metrics.CoreMetrics (CoreMetrics)
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Domain.Types.Transfer as DT
import Lib.Finance.FinanceM (AccountRole (..), runFinance)
import Lib.Finance.Ledger.PayoutSettlement (PayoutLedgerRefs (..))
import qualified Lib.Finance.Storage.Queries.Transfer as QTransfer
import Lib.Finance.Transfer.Outcome (applyTransferOutcome)
import Lib.Finance.Transfer.Rail (TransferOutcome (..))
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Payment.Domain.Types.Refunds as DRefunds
import qualified Lib.Payment.Storage.Queries.PaymentOrder as QOrder
import qualified SharedLogic.CallBPPInternal as CallBPPInternal
import qualified SharedLogic.Finance.RidePayment as RidePayment
import qualified SharedLogic.InvoiceEmailSchedule as SInvoiceEmailSchedule
import qualified SharedLogic.RiderPayment.Wallet as Wallet
import Storage.Beam.Payment ()
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.Queries.RefundRequest as QRefundRequest
import qualified Storage.Queries.Ride as QRide
import Tools.Error
import qualified Tools.Notifications as Notify

-- ---------------------------------------------------------------------------
-- Vocabulary
-- ---------------------------------------------------------------------------

-- | An unspent top-up going back (the money is in the wallet already).
topUpRefundRefType :: Text
topUpRefundRefType = "RiderWalletRefund"

-- | Part of a settled Charge going back (credited to the wallet first).
chargeRefundRefType :: Text
chargeRefundRefType = "RideRefund"

refundHoldRefType :: Text
refundHoldRefType = "RIDER_WALLET_REFUND_HOLD"

refundSettlementRefType :: Text
refundSettlementRefType = "RIDER_WALLET_REFUND"

refundLedgerRefs :: PayoutLedgerRefs
refundLedgerRefs =
  PayoutLedgerRefs
    { holdReferenceType = refundHoldRefType,
      settlementReferenceType = refundSettlementRefType,
      settlementToRole = BuyerAsset
    }

-- | The transfer's reference id: one per attempt of a refund request, so a retry after a failure is
--   a new transfer and the kernel's idempotency (one row per reference) still holds.
attemptReference :: DRefundRequest.RefundRequest -> Text
attemptReference req = req.id.getId <> ":" <> show req.refundsTries

requestIdOf :: DT.Transfer -> Id DRefundRequest.RefundRequest
requestIdOf t = Id (T.takeWhile (/= ':') t.referenceId)

isChargeRefund :: DT.Transfer -> Bool
isChargeRefund t = t.referenceType == chargeRefundRefType

-- | The per-component split a charge refund was raised with, kept on the transfer (the kernel
--   never reads it) so every landing can build the invoice and the BPP sync from it.
storeSplits :: [RidePayment.RefundComponentSplit] -> Maybe Aeson.Value
storeSplits [] = Nothing
storeSplits splits = Just (Aeson.toJSON splits)

storedSplits :: DT.Transfer -> [RidePayment.RefundComponentSplit]
storedSplits t = fromMaybe [] $ do
  meta <- t.metadata
  raw <- meta.railExtra
  case Aeson.fromJSON raw of
    Aeson.Success splits -> Just splits
    Aeson.Error _ -> Nothing

-- | The kernel transfer of a gateway refund attempt, if the refund went through the kernel.
transferOfAttempt :: (CacheFlow m r, EsqDBFlow m r) => Id DRefunds.Refunds -> m (Maybe DT.Transfer)
transferOfAttempt refundsId =
  mfilter (\t -> t.referenceType `elem` [topUpRefundRefType, chargeRefundRefType]) <$> QTransfer.findByRailOrderId (Just refundsId.getId)

-- ---------------------------------------------------------------------------
-- Status
-- ---------------------------------------------------------------------------

-- | THE mapping from the gateway's refund status to the kernel's outcome. Unparseable text parks
--   the transfer for review, never a guess.
classifyRefundStatus :: Text -> TransferOutcome
classifyRefundStatus raw = case readMaybe (toString raw) of
  Just Payment.REFUND_SUCCESS -> OutcomeSucceeded
  Just Payment.REFUND_FAILURE -> OutcomeFailed raw
  Just Payment.REFUND_CANCELED -> OutcomeFailed raw
  Just Payment.REFUND_PENDING -> OutcomePending
  Just Payment.MANUAL_REVIEW -> OutcomeNeedsReview raw
  Just Payment.REFUND_REQUIRES_ACTION -> OutcomeNeedsReview raw
  Nothing -> OutcomeNeedsReview ("unknown refund status " <> raw)

-- | A refund attempt whose API call threw: recorded FAILURE, but the gateway may still have taken
--   it. Not a decline; the transfer waits for the gateway's own answer. A decline is different: the
--   gateway answered and refused (its error code is on the row), nothing is in motion.
unknownRefundOutcome :: DRefunds.Refunds -> Bool
unknownRefundOutcome r =
  r.status == Payment.REFUND_FAILURE && r.isApiCallSuccess == Just False && r.idAssignedByServiceProvider == Nothing
    && maybe True (`notElem` decisiveGatewayErrors) r.errorCode
  where
    -- Kernel.External.Payment.Stripe.Types.Error.toErrorCode for CardError / InvalidRequestError:
    -- the gateway read the request and said no. An API error, an idempotency clash or an unknown
    -- failure may have gone through on its side.
    decisiveGatewayErrors = ["STRIPE_CARD_ERROR", "STRIPE_INVALID_REQUEST_ERROR"]

-- | The refund request's status, read off the transfer. An open transfer keeps the request APPROVED.
requestStatusOf :: DT.TransferStatus -> DRefundRequest.RefundRequestStatus
requestStatusOf = \case
  DT.SUCCEEDED -> DRefundRequest.REFUNDED
  DT.FAILED -> DRefundRequest.FAILED
  DT.REVERSED -> DRefundRequest.FAILED
  _ -> DRefundRequest.APPROVED

-- ---------------------------------------------------------------------------
-- Landing
-- ---------------------------------------------------------------------------

-- | What any landing needs: the kernel, the refund request, the ride, the BPP.
type LandFlow m r =
  ( CacheFlow m r,
    EsqDBFlow m r,
    Finance.HasActorInfo m r,
    MonadMask m,
    CoreMetrics m,
    HasFlowEnv m r '["internalEndPointHashMap" ::: HM.HashMap BaseUrl BaseUrl],
    HasRequestId r
  )

-- | A landing that may also push to the rider and schedule the invoice email.
type FullFlow m r =
  ( LandFlow m r,
    ServiceFlow m r,
    HasFlowEnv m r '["maxNotificationShards" ::: Int],
    SchedulerFlow r,
    HasField "blackListedJobs" r [Text]
  )

-- | The side effects of a landing that need more than 'LandFlow': the caller says which it can run.
data AfterEffects m = AfterEffects
  { notify :: DRefundRequest.RefundRequest -> m (),
    invoiceEmail :: Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Id DRide.Ride -> Id DRefundRequest.RefundRequest -> m ()
  }

-- | A landing from a path without the notification environment (the generic payment status
--   handler): the money and the statuses move, the push and the email are left to the next landing
--   with the full environment (the webhook, the status poll job), which runs them on its transition.
quietAfterEffects :: (MonadFlow m) => AfterEffects m
quietAfterEffects =
  AfterEffects
    { notify = \req -> logInfo $ "refund " <> req.id.getId <> ": status " <> show req.status <> " landed without notification environment; push deferred",
      invoiceEmail = \_ _ rideId reqId -> logInfo $ "refund " <> reqId.getId <> " of ride " <> rideId.getId <> ": invoice email deferred"
    }

fullAfterEffects :: (FullFlow m r) => AfterEffects m
fullAfterEffects =
  AfterEffects
    { notify = Notify.notifyRefunds,
      invoiceEmail = \merchantId mocId rideId reqId -> SInvoiceEmailSchedule.scheduleInvoiceEmail merchantId mocId rideId DET.REFUND_INVOICE (Just reqId.getId)
    }

-- | A gateway answer for a refund attempt: the kernel settles or voids the hold, and the refund
--   request, the ride and the BPP follow the transfer. Nothing happens for an attempt the kernel
--   does not know (a refund from before the kernel path).
landAttempt :: (LandFlow m r) => AfterEffects m -> Id DRefunds.Refunds -> Payment.RefundStatus -> Bool -> m ()
landAttempt effects refundsId status unknownOutcome =
  transferOfAttempt refundsId >>= \case
    Nothing -> logDebug $ "refund attempt " <> refundsId.getId <> " has no kernel transfer; nothing to land"
    Just t -> do
      let outcome
            | unknownOutcome = OutcomeNeedsReview "gateway call failed without an id; awaiting its answer"
            | otherwise = classifyRefundStatus (show status)
      settleOutcome effects t (Just (show status)) outcome

-- | A transfer the raise just returned in a terminal state (the rail rejected it, the kernel parked
--   it): the request and the BPP learn of it as if it had landed.
reflect :: (LandFlow m r) => AfterEffects m -> DT.Transfer -> m ()
reflect effects t =
  QRefundRequest.findById (requestIdOf t) >>= \case
    Nothing -> logError $ "refund transfer " <> t.id.getId <> ": request " <> (requestIdOf t).getId <> " not found"
    Just req -> afterOutcome effects req (t {DT.status = DT.CREATED}) t

-- | Apply a kernel outcome to a refund transfer and run what follows. Serialised per transfer: a
--   webhook and a poll can carry the same answer at once, and the after-effects must run once.
settleOutcome :: (LandFlow m r) => AfterEffects m -> DT.Transfer -> Maybe Text -> TransferOutcome -> m ()
settleOutcome effects t0 mbRaw outcome =
  Redis.withWaitAndLockRedis ("riderRefund:land:" <> t0.id.getId) 10 5000 $ do
    before <- fromMaybe t0 <$> QTransfer.findById t0.id
    QRefundRequest.findById (requestIdOf before) >>= \case
      Nothing -> logError $ "refund transfer " <> before.id.getId <> ": request " <> (requestIdOf before).getId <> " not found"
      Just req -> do
        let ctx = Wallet.mkWalletCtx req.personId (Id before.merchantId) (Id before.merchantOperatingCityId) before.currency before.referenceId
        applyTransferOutcome runFinance refundLedgerRefs ctx before.id mbRaw outcome >>= \case
          Left err -> logError $ "refund transfer " <> before.id.getId <> ": outcome not applied: " <> show err
          Right after -> afterOutcome effects req before after

-- | The refund request follows the transfer; a charge refund that just ended also updates the ride,
--   tells the rider, writes the refund invoice and tells the BPP, once per transition.
afterOutcome :: (LandFlow m r) => AfterEffects m -> DRefundRequest.RefundRequest -> DT.Transfer -> DT.Transfer -> m ()
afterOutcome effects req before after = do
  let newStatus = requestStatusOf after.status
      refundsId = (Id <$> after.railOrderId) <|> req.refundsId
      transitioned = before.status /= after.status
      -- a repeated answer for an earlier attempt says nothing about the one in flight
      isLatestAttempt = after.referenceId == attemptReference req
  when ((transitioned || isLatestAttempt) && (req.status /= newStatus || refundsId /= req.refundsId)) $
    QRefundRequest.updateRefundIdAndStatus refundsId newStatus req.id
  when (isChargeRefund after && transitioned) $ do
    let req' = req {DRefundRequest.status = newStatus, DRefundRequest.refundsId = refundsId}
    mbRideId <- rideOfRequest req
    whenJust mbRideId $ \rideId -> QRide.updateRefundRequestStatus (Just newStatus) rideId
    when (newStatus /= req.status) $ effects.notify req'
    case after.status of
      DT.SUCCEEDED -> whenJust mbRideId $ \rideId -> do
        let splits = storedSplits after
        created <- RidePayment.createRefundInvoice rideId.getId req.id.getId splits
        when created $ effects.invoiceEmail req.merchantId req.merchantOperatingCityId rideId req.id
        tellBpp req' rideId CallBPPInternal.REFUNDED (Just (mkRefundLedgerComponents splits))
      s | s `elem` [DT.FAILED, DT.REVERSED] -> whenJust mbRideId $ \rideId -> tellBpp req' rideId CallBPPInternal.FAILED Nothing
      _ -> pure ()

-- | The ride a refund request is about: the one its payment order was minted for.
rideOfRequest :: (CacheFlow m r, EsqDBFlow m r) => DRefundRequest.RefundRequest -> m (Maybe (Id DRide.Ride))
rideOfRequest req = do
  mbOrder <- maybe (pure Nothing) QOrder.findById req.orderId
  pure $ Id <$> ((.domainEntityId) =<< mbOrder)

-- | The generic payment status handler's landing: every refund attempt of an order, as the gateway
--   reports it now.
onGatewayRefundStatus :: (LandFlow m r) => DOrder.PaymentOrder -> DRefunds.Refunds -> m ()
onGatewayRefundStatus _order refund = landAttempt quietAfterEffects refund.id refund.status (unknownRefundOutcome refund)

-- ---------------------------------------------------------------------------
-- The BPP
-- ---------------------------------------------------------------------------

-- | Ops approved a charge refund: the BPP mirrors it on its side (the driver's share, the commission).
tellBppRaised :: (LandFlow m r) => DRefundRequest.RefundRequest -> DRide.Ride -> [RidePayment.RefundComponentSplit] -> m ()
tellBppRaised req ride splits = tellBpp req ride.id CallBPPInternal.APPROVED (Just (mkRefundLedgerComponents splits))

-- | An approved charge refund never started: the BPP lets go of what it held for it.
tellBppFailed :: (LandFlow m r) => DRefundRequest.RefundRequest -> DRide.Ride -> m ()
tellBppFailed req ride = tellBpp req ride.id CallBPPInternal.FAILED Nothing

tellBpp :: (LandFlow m r) => DRefundRequest.RefundRequest -> Id DRide.Ride -> CallBPPInternal.RefundLedgerStatus -> Maybe [CallBPPInternal.RefundLedgerComponent] -> m ()
tellBpp req rideId status components = do
  ride <- QRide.findById rideId >>= fromMaybeM (RideNotFound rideId.getId)
  merchant <- CQM.findById req.merchantId >>= fromMaybeM (MerchantNotFound req.merchantId.getId)
  CallBPPInternal.refundLedger merchant.driverOfferApiKey merchant.driverOfferBaseUrl ride.bppRideId.getId $
    CallBPPInternal.RefundLedgerReq
      { refundRequestId = req.id.getId,
        refundsAmount = fromMaybe req.transactionAmount req.refundsAmount,
        deductFromDriver = req.deductFromDriver,
        refundRequestStatus = status,
        refundComponents = components
      }

-- | The per-component refund DTOs the BPP consumes.
mkRefundLedgerComponents :: [RidePayment.RefundComponentSplit] -> [CallBPPInternal.RefundLedgerComponent]
mkRefundLedgerComponents =
  map (\s -> CallBPPInternal.RefundLedgerComponent {component = s.component, fareAmount = s.fareAmount, taxAmount = s.vatAmount, refundShare = s.refundShare})
