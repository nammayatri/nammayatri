{-
  Shared enrichment helper for recon recipes whose source or target is a
  SubscriptionPurchase row. Emits a set of Aeson key-value pairs that
  callers splice into their srcMeta / tgtMeta blob.

  Fields produced (all persisted inside 'entityMeta' JSONB on the entry):

    * subscriptionAmountExclGst   — from the matching IndirectTaxTransaction's
                                    taxableValue; falls back to planFee when
                                    no tax txn exists.
    * gstOnSubscription           — IndirectTaxTransaction.totalGstAmount.
    * totalTransactionAmount      — amountExclGst + gst.
    * planName                    — Plan.name resolved via subscription.planId.
    * remainingSubscriptionBalance — result of
                                    'getSubscriptionRemainingAvailableBalance',
                                    with the settled-consumed total derived
                                    from RideSubscriptionDebit +
                                    ExpiryCreditTransfer ledger entries.

  Perf note: three extra queries per subscription (plan, indirect tax, ledger).
  At hourly chunk sizes the volume is bounded; if this ever gets tight we
  batch-load these up-front in the calling recipe.
-}
module SharedLogic.Finance.Reconciliation.SubscriptionMeta
  ( subscriptionMetaPairs,
  )
where

import Data.Aeson ((.=))
import Data.Aeson.Types (Pair)
import Data.List (nub)
import qualified Domain.Types.Plan as Fields
import qualified Domain.Types.SubscriptionPurchase as DSP
import Kernel.Prelude
import Kernel.Types.CacheFlow (CacheFlow)
import Kernel.Types.Common (EsqDBFlow, MonadFlow)
import qualified Lib.Finance.Domain.Types.IndirectTaxTransaction as Fields
import qualified Lib.Finance.Domain.Types.Invoice as FInvoice
import qualified Lib.Finance.Domain.Types.LedgerEntry as Fields
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Finance.Storage.Queries.IndirectTaxTransaction as QIndirectTax
import qualified Lib.Finance.Storage.Queries.InvoiceExtra as QFinanceInvoiceExtra
import qualified Lib.Finance.Storage.Queries.LedgerEntryExtra as QLedgerExtra
import Lib.Finance.Utils.GstBreakdown (summariseInvoiceTaxTxns)
import SharedLogic.Finance.Prepaid
  ( expiryCreditTransferReferenceType,
    getSubscriptionRemainingAvailableBalance,
    prepaidRideDebitReferenceType,
  )
import qualified Storage.Queries.Plan as QPlan
import qualified Tools.Fields as Fields

subscriptionMetaPairs ::
  (BeamFlow m r, CacheFlow m r, EsqDBFlow m r, MonadFlow m) =>
  DSP.SubscriptionPurchase ->
  m [Pair]
subscriptionMetaPairs sub = do
  mbPlan <- QPlan.findByPrimaryKey sub.planId
  taxTxns <- QIndirectTax.findByReferenceId sub.id.getId
  -- Prepaid subscription invoices are written with invoice.referenceId =
  -- Nothing (SharedLogic/Finance/Prepaid.hs), so we can't resolve them via
  -- the subscription id. Look each up by invoice_number from the ITT rows
  -- instead; this is how we know an ITT row's invoice is still active.
  let txnInvoiceNums = nub $ mapMaybe (.invoiceNumber) taxTxns
  subscriptionInvoices <- QFinanceInvoiceExtra.findByNumbers txnInvoiceNums
  consumedEntries <-
    QLedgerExtra.findByReferenceIn
      [prepaidRideDebitReferenceType, expiryCreditTransferReferenceType]
      sub.id.getId
  let settledConsumed = sum (map (.amount) consumedEntries)
  mbRemaining <- getSubscriptionRemainingAvailableBalance sub settledConsumed
  -- Summarise across all ITT rows for the subscription: each row now carries
  -- only a scaled slice of cgst/sgst/igst and a per-component taxable_value,
  -- so picking one would give a partial amount. Keep only rows belonging to
  -- an active (non-Voided, non-Cancelled) invoice so a regenerated or
  -- cancelled subscription invoice doesn't double-count.
  let activeInvoiceNums = [inv.invoiceNumber | inv <- subscriptionInvoices, inv.status `notElem` [FInvoice.Voided, FInvoice.Cancelled]]
      isFromActive mbNum = maybe False (`elem` activeInvoiceNums) mbNum
      mbTaxTxn = summariseInvoiceTaxTxns $ filter (isFromActive . (.invoiceNumber)) taxTxns
      amountExclGst = maybe sub.planFee (.taxableValue) mbTaxTxn
      gst = maybe 0 (.totalGstAmount) mbTaxTxn
      totalInclGst = amountExclGst + gst
  pure
    [ "subscriptionAmountExclGst" .= amountExclGst,
      "gstOnSubscription" .= gst,
      "totalTransactionAmount" .= totalInclGst,
      "planName" .= fmap (.name) mbPlan,
      "remainingSubscriptionBalance" .= mbRemaining
    ]
