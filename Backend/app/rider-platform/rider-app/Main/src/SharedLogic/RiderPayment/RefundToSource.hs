{-
  SharedLogic.RiderPayment.RefundToSource

  Loaded money going back to the instrument it came from. A refund to source is keyed on the top-up
  ORDER it gives back (never on a Charge): the wallet is debited by two PENDING legs
  (wallet -> external -> cash out) when the refund is raised, and the gateway's answer settles them
  (money gone) or voids them (money back in the wallet). Only money that entered through that order
  may leave through it; a refund never spends another order's credit.

  This module is the half the payment status handlers need (SharedLogic.Payment imports it, so it
  must stay free of SharedLogic imports); raising a refund lives in SharedLogic.RiderPayment.Charge.

  Reference vocabulary (new writes use the first name; the deposit-era name is read too):
    ledger legs     RIDER_WALLET_REFUND      (legacy BOOKING_DEPOSIT_REFUND)
    transfer rows   RiderWalletRefund        (legacy BookingDepositRefund), one per gateway attempt
-}
module SharedLogic.RiderPayment.RefundToSource
  ( refundLedgerRefType,
    refundLedgerRefTypes,
    refundTransferRefType,
    legsFor,
    hasLegsFor,
    onGatewayRefundStatus,
    trackAttempt,
    refundStatusToRowStatus,
  )
where

import qualified Domain.Types.BookingPayment as DBP
import qualified Domain.Types.Person as DP
import qualified Domain.Types.RefundRequest as DRefundRequest
import qualified Kernel.External.Payment.Interface as Payment
import Kernel.Prelude
import Kernel.Types.Common (Currency, HighPrecMoney)
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import qualified Lib.Finance.Ledger.Service as Ledger
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Payment.Domain.Types.Refunds as DRefunds
import qualified SharedLogic.Finance.Rails as FinanceRails
import qualified SharedLogic.RiderPayment.Wallet as Wallet
import Storage.Beam.Payment ()
import qualified Storage.Queries.BookingPayment as QBookingPayment
import qualified Storage.Queries.RefundRequest as QRefundRequest

refundLedgerRefType :: Text
refundLedgerRefType = "RIDER_WALLET_REFUND"

refundLedgerRefTypes :: [Text]
refundLedgerRefTypes = [refundLedgerRefType, "BOOKING_DEPOSIT_REFUND"]

refundTransferRefType :: Text
refundTransferRefType = "RiderWalletRefund"

-- | The refund legs of a top-up order, whichever name they were written under.
legsFor :: (FinanceBeamFlow.BeamFlow m r) => Id DOrder.PaymentOrder -> m [LE.LedgerEntry]
legsFor orderId = concat <$> mapM (`Ledger.getEntriesByReference` orderId.getId) refundLedgerRefTypes

hasLegsFor :: (FinanceBeamFlow.BeamFlow m r) => Id DOrder.PaymentOrder -> m Bool
hasLegsFor orderId = not . null <$> legsFor orderId

-- | One tracking row per gateway attempt (the Refunds row id), with the same canonical status every
--   transfer carries. Tracking only: a failure here never fails the refund it describes.
trackAttempt :: (FinanceBeamFlow.BeamFlow m r) => Id DP.Person -> Text -> Text -> Currency -> HighPrecMoney -> Text -> Payment.RefundStatus -> m ()
trackAttempt riderId merchantId merchantOpCityId currency amount refundsId refundStatus = do
  FinanceRails.mintRiderRefundTransfer refundTransferRefType riderId.getId merchantId merchantOpCityId currency amount refundsId
  FinanceRails.updateRiderRefundTransferStatus refundTransferRefType refundsId (Just (show refundStatus)) (FinanceRails.refundStatusToTransferStatus refundStatus)

-- | A gateway refund status landed (webhook, poll, status sync) for a refund of a top-up order:
--   settle or void the legs, close the auto-approved refund request, and mirror it on the Charge row.
--   A thrown refund call (recorded FAILURE with no gateway id) is not a decline: only the gateway's
--   own later answer may resolve it.
onGatewayRefundStatus ::
  (FinanceBeamFlow.BeamFlow m r, Finance.HasActorInfo m r, MonadMask m) =>
  DOrder.PaymentOrder ->
  DRefunds.Refunds ->
  m ()
onGatewayRefundStatus order refund = do
  let unknown = Wallet.unknownRefundOutcome refund
      rowStatus = if unknown then DBP.REFUND_INITIATED else refundStatusToRowStatus refund
  unless unknown $
    FinanceRails.updateRiderRefundTransferStatus refundTransferRefType refund.id.getId (Just (show refund.status)) (FinanceRails.refundStatusToTransferStatus refund.status)
  topUpReqs <- filter (\r -> r.refundPurpose == DRefundRequest.BOOKING_DEPOSIT) <$> QRefundRequest.findAllByOrderId order.id
  unless (null topUpReqs) $
    -- waits for an in-flight refund call on this order, so the request it links is visible here
    Wallet.withRefundToSourceCallLock order.id . Wallet.withRefundToSourceLock order.id $
      QRefundRequest.findByRefundsId (Just refund.id) >>= \mbReq ->
        whenJust mbReq $ \req ->
          when (req.status == DRefundRequest.APPROVED && refund.status `elem` [Payment.REFUND_SUCCESS, Payment.REFUND_FAILURE, Payment.REFUND_CANCELED] && not unknown) $ do
            forM_ refundLedgerRefTypes $ \refType -> Wallet.resolveRefundToSourceLegs req.personId refType order.id refund.status
            QRefundRequest.updateRefundStatus (requestStatusOf refund.status) req.id
  rows <- QBookingPayment.findAllByOrderId order.id
  forM_ rows $ \row ->
    when (row.status /= rowStatus) $ QBookingPayment.updateStatusById rowStatus row.id
  where
    requestStatusOf = \case
      Payment.REFUND_SUCCESS -> DRefundRequest.REFUNDED
      Payment.REFUND_FAILURE -> DRefundRequest.FAILED
      Payment.REFUND_CANCELED -> DRefundRequest.FAILED
      _ -> DRefundRequest.APPROVED

-- | How a refund attempt shows on the Charge row.
refundStatusToRowStatus :: DRefunds.Refunds -> DBP.BookingPaymentStatus
refundStatusToRowStatus refund = case refund.status of
  Payment.REFUND_SUCCESS -> DBP.REFUNDED
  Payment.REFUND_FAILURE -> DBP.REFUND_FAILED
  _ -> case refund.isApiCallSuccess of
    Nothing -> DBP.REFUND_PENDING
    Just True -> DBP.REFUND_INITIATED
    Just False -> DBP.REFUND_FAILED
