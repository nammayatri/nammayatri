-- | The offer amount of a cash manual-offer ride, held at ride end as a pending entry until ops approve its payout.
module SharedLogic.Finance.OfferPayout
  ( isPendingOfferAmount,
    createOfferPayoutRequest,
  )
where

import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney)
import Kernel.Types.Id (Id (..))
import Kernel.Utils.Common (generateGUID, getCurrentTime)
import Lib.Finance (FinanceCtx (counterpartyId, merchantId, merchantOpCityId, referenceId))
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import qualified Lib.Finance.Storage.Beam.BeamFlow as FinanceBeamFlow
import qualified Lib.Payment.Domain.Types.Common as DPayment
import qualified Lib.Payment.Domain.Types.PayoutRequest as PR
import qualified Lib.Payment.Payout.Request as PayoutRequest
import qualified Lib.Payment.Storage.Beam.BeamFlow as PaymentBeamFlow
import qualified Lib.Payment.Storage.Queries.PayoutRequestExtra as QPayoutRequestExtra
import SharedLogic.Finance.Wallet (walletReferenceOfferAmount)

-- | Not paid out yet, so not in the wallet and hidden from the driver.
isPendingOfferAmount :: LE.LedgerEntry -> Bool
isPendingOfferAmount entry = entry.referenceType == walletReferenceOfferAmount && entry.status == LE.PENDING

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
