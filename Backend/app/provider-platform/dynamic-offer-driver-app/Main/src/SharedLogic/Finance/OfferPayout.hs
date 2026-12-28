-- | The offer amount of a cash manual-offer ride, held at ride end as a pending entry until ops approve its payout.
module SharedLogic.Finance.OfferPayout
  ( isPendingOfferAmount,
    isRejectedOfferAmount,
    hasOfferPayoutRequest,
    createOfferPayoutRequest,
    rejectOfferPayout,
  )
where

import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney)
import Kernel.Types.Error (GenericError (InvalidRequest))
import Kernel.Types.Id (Id (..))
import Kernel.Utils.Common (fromMaybeM, generateGUID, getCurrentTime, throwError)
import Lib.Finance (FinanceCtx (counterpartyId, merchantId, merchantOpCityId, referenceId))
import Lib.Finance.Balance (ownerLockKey)
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import qualified Lib.Finance.Ledger.Service as LedgerService
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified Lib.Finance.Storage.Queries.LedgerEntry as QLedgerEntry
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PayoutRequest as PR
import qualified Lib.Payment.Payout.Request as PayoutRequest
import Lib.Payment.Payout.RequestStatus (recordHistory)
import qualified Lib.Payment.Storage.Beam.BeamFlow as PaymentBeamFlow
import qualified Lib.Payment.Storage.Queries.PayoutRequest as QPayoutRequest
import qualified Lib.Payment.Storage.Queries.PayoutRequestExtra as QPayoutRequestExtra
import SharedLogic.Finance.Wallet (walletReferenceOfferAmount)

-- | Waiting for ops' approval: not in the wallet yet.
isPendingOfferAmount :: LE.LedgerEntry -> Bool
isPendingOfferAmount entry = entry.referenceType == walletReferenceOfferAmount && entry.status == LE.PENDING

-- | Rejected by ops: it never reached the wallet.
isRejectedOfferAmount :: LE.LedgerEntry -> Bool
isRejectedOfferAmount entry = entry.referenceType == walletReferenceOfferAmount && entry.status == LE.VOIDED

-- | Whether the booking's offer amount has its payout request already: it is then approved or rejected there.
hasOfferPayoutRequest :: (PaymentBeamFlow.BeamFlow m r) => FinanceCtx -> m Bool
hasOfferPayoutRequest ctx =
  any ((== Just DPayment.DRIVER_WALLET_TRANSACTION) . (.entityName)) <$> QPayoutRequestExtra.findAllByEntityRefId ctx.referenceId

-- | The payout request of the offer amount, waiting for ops' approval; one per booking, paid to the wallet's owner.
createOfferPayoutRequest ::
  (PaymentBeamFlow.BeamFlow m r, FinanceBeamFlow.BeamFlow m r, Finance.HasActorInfo m r) =>
  FinanceCtx ->
  HighPrecMoney ->
  Id LE.LedgerEntry ->
  m ()
createOfferPayoutRequest ctx amount entryId = do
  let bookingId = ctx.referenceId
      walletOwnerId = ctx.counterpartyId
  existing <- QPayoutRequestExtra.findAllByEntityRefId bookingId
  unless (any ((== Just DPayment.DRIVER_WALLET_TRANSACTION) . (.entityName)) existing) $ do
    now <- getCurrentTime
    payoutRequestId <- Id <$> generateGUID
    PayoutRequest.createPayoutRequest
      PR.PayoutRequest
        { id = payoutRequestId,
          entityName = Just DPayment.DRIVER_WALLET_TRANSACTION,
          entityId = walletOwnerId,
          entityRefId = Just bookingId,
          beneficiaryId = walletOwnerId,
          batchId = Nothing,
          amount = Just amount,
          status = PR.APPROVAL_PENDING,
          retryCount = Nothing,
          failureReason = Nothing,
          payoutTransactionId = Nothing,
          expectedCreditTime = Nothing,
          scheduledAt = Nothing,
          cashMarkedById = Nothing,
          cashMarkedByName = Nothing,
          cashMarkedAt = Nothing,
          merchantId = ctx.merchantId,
          merchantOperatingCityId = ctx.merchantOpCityId,
          customerVpa = Nothing,
          customerPhone = Nothing,
          customerEmail = Nothing,
          customerName = Nothing,
          bankName = Nothing,
          bankAccountLast4 = Nothing,
          remark = Just "Offer amount",
          orderType = Nothing,
          city = Nothing,
          payoutFee = Just 0,
          payoutType = Just PR.ADHOC,
          coverageFrom = Nothing,
          coverageTo = Nothing,
          ledgerEntryIds = Just [entryId.getId],
          createdAt = now,
          updatedAt = now
        }

-- | Rejects a payout waiting for approval: its pending entry is voided, so nothing reaches the wallet.
--   Runs under the payout lock approve takes, so a reject and an approve of the same request can't both go through.
rejectOfferPayout ::
  (PaymentBeamFlow.BeamFlow m r, FinanceBeamFlow.BeamFlow m r, Finance.HasActorInfo m r) =>
  PR.PayoutRequest ->
  Text ->
  m ()
rejectOfferPayout waiting reason =
  PayoutRequest.runPayoutUnderLock (ownerLockKey waiting.beneficiaryId) 10 (Just <$> findAwaitingApproval) reject
  where
    findAwaitingApproval = do
      payoutRequest <- QPayoutRequest.findById waiting.id >>= fromMaybeM (InvalidRequest "Payout request not found")
      unless (payoutRequest.status == PR.APPROVAL_PENDING) $
        throwError (InvalidRequest "The payout is not awaiting approval")
      entries <- forM (fromMaybe [] payoutRequest.ledgerEntryIds) $ \entryId ->
        QLedgerEntry.findById (Id entryId) >>= fromMaybeM (InvalidRequest $ "Ledger entry " <> entryId <> " not found")
      -- A settled entry is in the wallet already; voiding it would not take it back out. A voided one is
      -- from an earlier reject that stopped before closing the request.
      unless (all ((`elem` [LE.PENDING, LE.VOIDED]) . (.status)) entries) $
        throwError (InvalidRequest "The payout's amount is already in the wallet")
      pure (payoutRequest, entries)
    reject (payoutRequest, entries) = do
      forM_ entries $ \entry -> LedgerService.voidEntry entry.id ("Offer payout rejected: " <> reason)
      QPayoutRequest.updateStatusWithReasonById PR.CANCELLED (Just reason) payoutRequest.id
      recordHistory (Just payoutRequest.status) PR.CANCELLED (Just $ "Rejected: " <> reason) payoutRequest
