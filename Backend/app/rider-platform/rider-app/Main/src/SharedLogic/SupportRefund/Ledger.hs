-- | Ledger entries of a support refund. The refund is paid by hand outside the system; the ledger
-- only records it:
--
--   approved (or hold released)  SellerExpense -> SupportRefundPayable   "SupportRefund"
--   marked paid                  SupportRefundPayable -> SellerAsset     "SupportRefundPaid"
--   marked failed                reversal of the "SupportRefund" entry
--
-- SupportRefundPayable is the customer's account in the SUPPORT_REFUND sub-ledger. No payout job
-- reads that sub-ledger, and its config rows keep transfer-out off (seed 0012), so the balance
-- is never paid out automatically.
--
-- reference_id is the ride or ticket booking id; entity_reference_id is the request id. The UTR of a
-- payment is kept on the request (unique) and its PAID event, not on the entry.
module SharedLogic.SupportRefund.Ledger
  ( supportRefundRefType,
    supportRefundPaidRefType,
    postApproved,
    postPaid,
    reverseApproved,
  )
where

import qualified Domain.Types.SupportRefundRequest as DSR
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import Lib.Finance.FinanceM
import qualified Lib.Finance.Ledger.Service as Ledger
import qualified Lib.Finance.Storage.Beam.BeamFlow as BeamFlow
import qualified SharedLogic.Finance.RidePayment as RidePaymentFinance
import Tools.Error

supportRefundRefType :: Text
supportRefundRefType = "SupportRefund"

supportRefundPaidRefType :: Text
supportRefundPaidRefType = "SupportRefundPaid"

-- | @isOnline@ is how the customer paid the ride or ticket (online or cash), as the ride's own
--   entries record it: the ride-payment code reads it as ONLINE or CASH.
ctxFor :: DSR.SupportRefundRequest -> Bool -> FinanceCtx
ctxFor req isOnline =
  (RidePaymentFinance.buildRiderFinanceCtx req.merchantId.getId req.merchantOperatingCityId.getId req.currency isOnline req.customerId.getId req.subjectId Nothing Nothing Nothing)
    { entityReferenceId = Just req.id.getId,
      entityReferenceType = Just LE.SupportRefundRequest
    }

metadataFor :: Text -> LE.LedgerEntryMetadata
metadataFor reason =
  LE.LedgerEntryMetadata
    { d2cReferralEarnings = Nothing,
      d2dReferralEarnings = Nothing,
      dailyStatsId = Nothing,
      driverPayable = Nothing,
      payoutOrderId = Nothing,
      reason = Just reason,
      subscriptionAllocations = Nothing
    }

postOne ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r, MonadFlow m) =>
  DSR.SupportRefundRequest ->
  Bool ->
  AccountRole ->
  AccountRole ->
  Text ->
  m (Id LE.LedgerEntry)
postOne req isOnline fromRole toRole refType =
  runFinance (ctxFor req isOnline) (transfer fromRole toRole req.amount refType (Just $ metadataFor (show req.reason))) >>= \case
    Left err -> throwError $ InternalError $ "Support refund " <> req.id.getId <> ": ledger entry " <> refType <> " failed: " <> show err
    Right (Just entryId, _) -> pure entryId
    Right (Nothing, _) -> throwError $ InternalError $ "Support refund " <> req.id.getId <> ": ledger entry " <> refType <> " was not posted"

-- | The company now owes the customer the refund.
postApproved :: (BeamFlow.BeamFlow m r, HasActorInfo m r, MonadFlow m) => DSR.SupportRefundRequest -> Bool -> m (Id LE.LedgerEntry)
postApproved req isOnline = postOne req isOnline SellerExpense SupportRefundPayable supportRefundRefType

-- | Finance paid the customer by hand (the UTR is recorded on the request by the caller).
postPaid :: (BeamFlow.BeamFlow m r, HasActorInfo m r, MonadFlow m) => DSR.SupportRefundRequest -> Bool -> m (Id LE.LedgerEntry)
postPaid req isOnline = postOne req isOnline SupportRefundPayable SellerAsset supportRefundPaidRefType

-- | The payout failed: nothing is owed on this request any more (a re-raise owes it again).
reverseApproved :: (BeamFlow.BeamFlow m r, HasActorInfo m r, MonadFlow m) => DSR.SupportRefundRequest -> Id LE.LedgerEntry -> Text -> m ()
reverseApproved req entryId reason =
  Ledger.createReversal entryId reason >>= \case
    Left err -> throwError $ InternalError $ "Support refund " <> req.id.getId <> ": reversal failed: " <> show err
    Right _ -> pure ()
