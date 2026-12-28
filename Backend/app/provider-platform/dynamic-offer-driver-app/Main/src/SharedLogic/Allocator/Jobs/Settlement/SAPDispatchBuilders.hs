module SharedLogic.Allocator.Jobs.Settlement.SAPDispatchBuilders
  ( -- JV event labels → sap_journal_entry.description (phase-1). May become a dedicated field later.
    onlineRideRevRecLabel,
    offlineCashRideLabel,
    buyerAppSettlementLabel,
    driverEarningAccrualLabel,
    payoutInitiatedLabel,
    payoutSettledAtBankLabel,
    payoutFailedLabel,
    payoutReversalLabel,
    tdsReimbursementLabel,
    subscriptionRideRevenueLabel,
    subscriptionExpiryRevenueLabel,
    subscriptionPurchaseLabel,
    pgOrderLabel,
    pgRefundLabel,
    pgChargebackLabel,
    -- JV builders (used by SAPReportDispatch)
    onlineRideRevRecLegs,
    offlineCashTaxRecoveryLegs,
    driverEarningAccrualLegs,
    subscriptionRevenueLegs,
    mkBapHeaderAttrs,
    mkOnlineRideRevRecSpecsByBapId,
    mkBuyerAppSettlementSpecsByBapId,
    mkDriverEarningAccrualSpecsByBapId,
    mkLedgerAdjustmentSpecs,
    mkSubscriptionPurchaseSpecs,
    -- Journal Entry Transaction persistence
    saveRevenueRecognitionTransactions,
    saveSubscriptionTransactions,
    savePGSettlementTransactions,
    pgTxnTypeToSJE,
  )
where

import qualified Data.Map.Strict as M
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import Kernel.Prelude
import Kernel.Types.Id (Id (..))
import Kernel.Utils.Common
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Domain.Types.JournalEntryTransaction as JET
import qualified Lib.Finance.Domain.Types.PgPaymentSettlementReport as PgDom
import qualified Lib.Finance.Domain.Types.SapJournalEntry as SJE
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import SharedLogic.Allocator.Jobs.Settlement.RideRevenueTotals
import SharedLogic.Allocator.Jobs.Settlement.SAPDispatchCommon
import SharedLogic.Allocator.Jobs.Settlement.SubscriptionTotals (PGSettlementTransactionRow (..), SubscriptionTotals (..), SubscriptionTransactionRow (..))

-- ---------------------------------------------------------------------------
-- JV event labels (written to sap_journal_entry.description; shared with SAP GET drill-down)
-- ---------------------------------------------------------------------------

onlineRideRevRecLabel :: Text
onlineRideRevRecLabel = "Buyer App Online Ride Completed"

offlineCashRideLabel :: Text
offlineCashRideLabel = "Cash Ride Driver Earning Tax Recovery"

buyerAppSettlementLabel :: Text
buyerAppSettlementLabel = "Online Ride Buyer App Settlement"

driverEarningAccrualLabel :: Text
driverEarningAccrualLabel = "Online Ride Driver Earning"

payoutInitiatedLabel :: Text
payoutInitiatedLabel = "Payout request by Driver"

payoutSettledAtBankLabel :: Text
payoutSettledAtBankLabel = "Payout Settlement to FO"

payoutFailedLabel :: Text
payoutFailedLabel = "Payout failed at processing stage"

payoutReversalLabel :: Text
payoutReversalLabel = "Payout Reversal in Bank - Driver"

tdsReimbursementLabel :: Text
tdsReimbursementLabel = "TDS Reimbursement Payable"

subscriptionRideRevenueLabel :: Text
subscriptionRideRevenueLabel = "Subscription Ride Revenue Recognised"

subscriptionExpiryRevenueLabel :: Text
subscriptionExpiryRevenueLabel = "Subscription Expiry Revenue Recognised"

subscriptionPurchaseLabel :: Text
subscriptionPurchaseLabel = "Online Subscription Sale"

pgOrderLabel :: Text
pgOrderLabel = "Online Subscription PG Settlement - Order"

pgRefundLabel :: Text
pgRefundLabel = "Online Subscription PG Settlement - Refund"

pgChargebackLabel :: Text
pgChargebackLabel = "Online Subscription PG Settlement - Chargeback"

-- ---------------------------------------------------------------------------
-- JV leg builders
-- ---------------------------------------------------------------------------

-- | Entry 1 — Online ride (per Buyer App MID):
--     Dr BUYER_APP_RECEIVABLE grossAmount / Cr BUYER_APP_POOL grossAmount
onlineRideRevRecLegs :: RideFareRevRecTotals -> [JVLeg]
onlineRideRevRecLegs totals =
  [ JVLeg buyerAppReceivableAcct Debit totals.grossAmount,
    JVLeg buyerAppPoolAcct Credit totals.grossAmount
  ]

-- | Entry 3 — Offline cash ride tax recovery (no revenue leg — driver kept the fare):
--     Dr DRIVER_BALANCE (GST + TDS)
--     Cr CGST + Cr SGST + Cr IGST + Cr TDS_PAYABLE
offlineCashTaxRecoveryLegs :: RideFareRevRecTotals -> [JVLeg]
offlineCashTaxRecoveryLegs totals =
  let debitTotal = totals.cgst + totals.sgst + totals.igst + totals.tdsAmount
   in [ JVLeg driverBalanceAcct Debit debitTotal,
        JVLeg cgstPayableAcct Credit totals.cgst,
        JVLeg sgstPayableAcct Credit totals.sgst,
        JVLeg igstPayableAcct Credit totals.igst,
        JVLeg tdsPayableAcct Credit totals.tdsAmount
      ]

-- | Entry 4 — Online driver earning (per Buyer App MID):
--     Dr BUYER_APP_POOL grossAmount
--     Cr DRIVER_BALANCE (netAmount - tdsAmount)
--     Cr CGST + Cr SGST + Cr IGST + Cr TDS_PAYABLE
driverEarningAccrualLegs :: RideFareRevRecTotals -> [JVLeg]
driverEarningAccrualLegs totals =
  [ JVLeg buyerAppPoolAcct Debit totals.grossAmount,
    JVLeg driverBalanceAcct Credit (totals.netAmount - totals.tdsAmount),
    JVLeg cgstPayableAcct Credit totals.cgst,
    JVLeg sgstPayableAcct Credit totals.sgst,
    JVLeg igstPayableAcct Credit totals.igst,
    JVLeg tdsPayableAcct Credit totals.tdsAmount
  ]

subscriptionRevenueLegs :: SubscriptionRevenueTotals -> [JVLeg]
subscriptionRevenueLegs totals =
  [ JVLeg deferredRevenueAcct Debit totals.recognizedAmount,
    JVLeg subscriptionRevenueAcct Credit totals.recognizedAmount
  ]

mkBapHeaderAttrs :: Text -> M.Map Text Text -> JVHeaderAttrs
mkBapHeaderAttrs bapId bapNameMap =
  JVHeaderAttrs
    { attrName1 = Just "Buyer Merchant Id",
      attrValue1 = Just bapId,
      attrName2 = Just "Buyer Merchant Name",
      attrValue2 = M.lookup bapId bapNameMap,
      attrName3 = Nothing,
      attrValue3 = Nothing,
      attrName4 = Nothing,
      attrValue4 = Nothing,
      attrName5 = Nothing,
      attrValue5 = Nothing
    }

-- ---------------------------------------------------------------------------
-- JVSpec builders (per bapId / per config / per category)
-- ---------------------------------------------------------------------------

mkOnlineRideRevRecSpecsByBapId ::
  (BeamFlow m r, Finance.HasActorInfo m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Currency ->
  M.Map Text (RideFareRevRecTotals, [RideRevenueTransactionRow]) ->
  M.Map Text Text ->
  [JVSpec m]
mkOnlineRideRevRecSpecsByBapId mId mocid currency onlineMap bapNameMap =
  map
    ( \(bId, (t, rows)) ->
        JVSpec
          { label = onlineRideRevRecLabel,
            legs = onlineRideRevRecLegs t,
            transactionType = SJE.RideFareRevenue,
            txnCount = t.txnCount,
            headerAttrs = mkBapHeaderAttrs bId bapNameMap,
            bapId = Just bId,
            bapName = M.lookup bId bapNameMap,
            saveRows = \sapEntryId sapBatchId -> saveRevenueRecognitionTransactions mId mocid sapEntryId sapBatchId onlineRideRevRecLabel JET.Booking SJE.RideFareRevenue currency rows
          }
    )
    (M.toList onlineMap)

mkBuyerAppSettlementSpecsByBapId ::
  (BeamFlow m r, Finance.HasActorInfo m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Currency ->
  M.Map Text (BuyerAppSettlementTotals, [RideRevenueTransactionRow]) ->
  M.Map Text Text ->
  [JVSpec m]
mkBuyerAppSettlementSpecsByBapId mId mocid currency settlementMap bapNameMap =
  map
    ( \(bId, (t, rows)) ->
        JVSpec
          { label = buyerAppSettlementLabel,
            legs = [JVLeg bankAcctIncoming Debit t.settledAmount, JVLeg buyerAppReceivableAcct Credit t.settledAmount],
            transactionType = SJE.BuyerAppSettlement,
            txnCount = t.txnCount,
            headerAttrs = mkBapHeaderAttrs bId bapNameMap,
            bapId = Just bId,
            bapName = M.lookup bId bapNameMap,
            saveRows = \sapEntryId sapBatchId -> saveRevenueRecognitionTransactions mId mocid sapEntryId sapBatchId buyerAppSettlementLabel JET.Booking SJE.BuyerAppSettlement currency rows
          }
    )
    (M.toList settlementMap)

mkDriverEarningAccrualSpecsByBapId ::
  (BeamFlow m r, Finance.HasActorInfo m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Currency ->
  M.Map Text (RideFareRevRecTotals, [RideRevenueTransactionRow]) ->
  M.Map Text Text ->
  [JVSpec m]
mkDriverEarningAccrualSpecsByBapId mId mocid currency onlineMap bapNameMap =
  map
    ( \(bId, (t, rows)) ->
        JVSpec
          { label = driverEarningAccrualLabel,
            legs = driverEarningAccrualLegs t,
            transactionType = SJE.DriverEarningAccrual,
            txnCount = t.txnCount,
            headerAttrs = mkBapHeaderAttrs bId bapNameMap,
            bapId = Just bId,
            bapName = M.lookup bId bapNameMap,
            saveRows = \sapEntryId sapBatchId -> saveRevenueRecognitionTransactions mId mocid sapEntryId sapBatchId driverEarningAccrualLabel JET.Booking SJE.DriverEarningAccrual currency rows
          }
    )
    (M.toList onlineMap)

mkLedgerAdjustmentSpecs ::
  (BeamFlow m r, Finance.HasActorInfo m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Currency ->
  [(LedgerAdjustmentJVConfig, (PayoutEventTotals, [RideRevenueTransactionRow]))] ->
  [JVSpec m]
mkLedgerAdjustmentSpecs mId mocid currency =
  map $ \(cfg, (t, rows)) ->
    JVSpec
      { label = cfg.label,
        legs = [JVLeg cfg.debitAcct Debit t.totalAmount, JVLeg cfg.creditAcct Credit t.totalAmount],
        transactionType = cfg.transactionType,
        txnCount = t.txnCount,
        headerAttrs = noHeaderAttrs,
        bapId = Nothing,
        bapName = Nothing,
        saveRows = \sapEntryId sapBatchId -> saveRevenueRecognitionTransactions mId mocid sapEntryId sapBatchId cfg.label cfg.referenceJetType cfg.transactionType currency rows
      }

mkSubscriptionPurchaseSpecs ::
  (BeamFlow m r, Finance.HasActorInfo m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Currency ->
  (SubscriptionTotals, [SubscriptionTransactionRow]) ->
  [JVSpec m]
mkSubscriptionPurchaseSpecs mId mocId currency (subTotals, subRows) =
  [ JVSpec
      { label = subscriptionPurchaseLabel,
        legs =
          [ JVLeg pgClearingAcct Debit subTotals.grossAmount,
            JVLeg deferredRevenueAcct Credit subTotals.netAmount,
            JVLeg cgstPayableAcct Credit subTotals.cgst,
            JVLeg sgstPayableAcct Credit subTotals.sgst,
            JVLeg igstPayableAcct Credit subTotals.igst
          ],
        transactionType = SJE.SubscriptionPurchase,
        txnCount = subTotals.txnCount,
        headerAttrs = noHeaderAttrs,
        bapId = Nothing,
        bapName = Nothing,
        saveRows = \sapEntryId batchId -> saveSubscriptionTransactions mId mocId sapEntryId batchId currency subRows
      }
  ]

-- ---------------------------------------------------------------------------
-- Journal Entry Transaction persistence (individual source transactions)
-- ---------------------------------------------------------------------------

saveRevenueRecognitionTransactions ::
  (BeamFlow m r, Finance.HasActorInfo m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Id SJE.SapJournalEntry ->
  Text ->
  Text ->
  JET.ReferenceType ->
  SJE.TransactionType ->
  Currency ->
  [RideRevenueTransactionRow] ->
  m ()
saveRevenueRecognitionTransactions mId mocId sapEntryId batchId label refType txnType currency =
  saveJournalEntryTransactions mId mocId sapEntryId batchId currency $ \row ->
    JournalTxnRowFields
      { debitAmount = row.amount,
        creditAmount = row.amount,
        description = label,
        referenceId = Just row.referenceId,
        referenceType = Just refType,
        transactionType = txnType,
        status = row.txnStatus
      }

saveSubscriptionTransactions ::
  (BeamFlow m r, Finance.HasActorInfo m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  (Id SJE.SapJournalEntry) ->
  Text ->
  Currency ->
  [SubscriptionTransactionRow] ->
  m ()
saveSubscriptionTransactions mId mocId sapEntryId batchId currency =
  saveJournalEntryTransactions mId mocId sapEntryId batchId currency $ \row ->
    JournalTxnRowFields
      { debitAmount = row.debitAmount,
        creditAmount = row.creditAmount,
        description = "Subscription Purchase",
        referenceId = Just row.subscriptionId,
        referenceType = Just JET.SubscriptionPurchase,
        transactionType = SJE.SubscriptionPurchase,
        status = row.status
      }

savePGSettlementTransactions ::
  (BeamFlow m r, Finance.HasActorInfo m r) =>
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  (Id SJE.SapJournalEntry) ->
  Text ->
  Currency ->
  [PGSettlementTransactionRow] ->
  m ()
savePGSettlementTransactions mId mocId sapEntryId batchId currency =
  saveJournalEntryTransactions mId mocId sapEntryId batchId currency $ \row ->
    JournalTxnRowFields
      { debitAmount = row.amount,
        creditAmount = row.amount,
        description = show row.txnType,
        referenceId = row.subscriptionPurchaseId,
        referenceType = JET.SubscriptionPurchase <$ row.subscriptionPurchaseId,
        transactionType = pgTxnTypeToSJE row.txnType,
        status = row.txnStatus
      }

pgTxnTypeToSJE :: PgDom.TxnType -> SJE.TransactionType
pgTxnTypeToSJE t = case t of
  PgDom.ORDER -> SJE.Order
  PgDom.REFUND -> SJE.Refund
  PgDom.CHARGEBACK -> SJE.Chargeback
