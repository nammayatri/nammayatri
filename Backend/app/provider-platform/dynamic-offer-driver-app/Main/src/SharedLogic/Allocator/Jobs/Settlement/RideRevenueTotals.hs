module SharedLogic.Allocator.Jobs.Settlement.RideRevenueTotals
  ( RideFareRevRecTotals (..),
    BuyerAppSettlementTotals (..),
    PayoutEventTotals (..),
    LedgerAdjustmentJVConfig (..),
    ledgerAdjustmentJVConfigs,
    TdsTotals (..),
    SubscriptionRevenueTotals (..),
    RideRevenueTransactionRow (..),
    fetchRideFareRevRecTotals,
    fetchBuyerAppSettlementTotalsByBapId,
    fetchPayoutEventTotals,
    fetchTdsTotals,
    fetchLedgerAdjustmentTotals,
    fetchSubscriptionRevenueTotals,
  )
where

import qualified BecknV2.OnDemand.FareBreakup.Tax as Tax
import BecknV2.RSF.Utils (roundToPaise)
import qualified Data.HashSet as HS
import Data.List (partition)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Database.Beam as B
import qualified Database.Beam.Query ()
import qualified Domain.Types.Booking as DBooking
import qualified Domain.Types.LedgerAdjustmentRequest as DLA
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Ride as DRide
import qualified EulerHS.Language as L
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Id (Id (..))
import Kernel.Utils.Common
import qualified Lib.Finance.Domain.Types.DirectTaxTransaction as DDirectTaxTransaction
import qualified Lib.Finance.Domain.Types.IndirectTaxTransaction as ITTDomain
import qualified Lib.Finance.Domain.Types.Invoice as FInvoice
import qualified Lib.Finance.Domain.Types.JournalEntryTransaction as JET
import qualified Lib.Finance.Domain.Types.LedgerEntry as LedgerDomain
import qualified Lib.Finance.Domain.Types.SapJournalEntry as SJE
import qualified Lib.Finance.Domain.Types.StateTransition as ST
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Finance.Storage.Beam.IndirectTaxTransaction as Fields
import qualified Lib.Finance.Storage.Beam.Invoice as Fields
import qualified Lib.Finance.Storage.Beam.LedgerEntry as Fields
import qualified Lib.Finance.Storage.Queries.DirectTaxTransaction as QDirectTaxTransaction
import qualified Lib.Finance.Storage.Queries.LedgerEntryExtra as QLedgerEntryExtra
import qualified Lib.Finance.Storage.Queries.StateTransition as QTransition
import qualified Lib.Payment.Domain.Types.PayoutOrder as DPayoutOrder
import qualified Lib.Payment.Storage.Queries.PayoutOrder as QPayoutOrder
import SharedLogic.Allocator.Jobs.Settlement.SAPDispatchCommon (driverBalanceAcct, tdsPayableAcct)
import qualified SharedLogic.Finance.Wallet as Wallet
import qualified Storage.Beam.Booking as Fields
import qualified Storage.Beam.Common as BeamCommon
import qualified Storage.Beam.Ride as Fields
import qualified Storage.Beam.RsfOrderState as Fields
import qualified Storage.Queries.Booking as QBooking
import qualified Storage.Queries.LedgerAdjustmentRequestExtra as QLedgerAdjustmentRequestExtra
import Tools.Error (BookingError (..), SAPSettlementFetchError (..))

-- ---------------------------------------------------------------------------
-- Per-transaction row (persisted to journal_entry_transaction after SAP success)
-- ---------------------------------------------------------------------------

-- | One source business transaction that contributed to an aggregated SAP JV.
data RideRevenueTransactionRow = RideRevenueTransactionRow
  { amount :: HighPrecMoney,
    referenceId :: Text, -- bookingId / payoutId / DTT.referenceId
    txnStatus :: Text -- show SETTLED / "Deducted" / ...
  }
  deriving (Generic, Show, Eq)

-- ---------------------------------------------------------------------------
-- Per-event aggregates (WS3 ride accounting → SAP GL matrix)
-- ---------------------------------------------------------------------------

-- | Shared fare + GST + TDS split per booking.
--   Used by three dispatch legs (all keyed on the same ITT + DTT rows per booking):
--     * Online ride JV           Dr BUYER_APP_RECEIVABLE grossAmount / Cr BUYER_APP_POOL grossAmount
--     * Online driver-earning JV Dr BUYER_APP_POOL grossAmount / Cr DRIVER_BALANCE (netAmount - tdsAmount)
--                                                              + Cr GST + Cr TDS_PAYABLE tdsAmount
--     * Offline-cash tax recov.  Dr DRIVER_BALANCE (GST + tdsAmount) / Cr GST + Cr TDS_PAYABLE tdsAmount
--   grossAmount = netAmount + cgst + sgst + igst (buyer-side total — TDS is withheld, not added).
data RideFareRevRecTotals = RideFareRevRecTotals
  { grossAmount :: HighPrecMoney,
    netAmount :: HighPrecMoney,
    cgst :: HighPrecMoney,
    sgst :: HighPrecMoney,
    igst :: HighPrecMoney,
    tdsAmount :: HighPrecMoney,
    txnCount :: Int
  }
  deriving (Generic, Show, Eq)

-- | Buyer-app settlement: Dr BANK / BUYER_APP_POOL / Cr BUYER_APP_RECEIVABLE
data BuyerAppSettlementTotals = BuyerAppSettlementTotals
  { settledAmount :: HighPrecMoney,
    txnCount :: Int
  }
  deriving (Generic, Show, Eq)

-- | Payout event totals — one per lifecycle event (INITIATED, SETTLED_AT_BANK, FAILED, REVERSED).
-- Sourced from payout_lifecycle_event table.
data PayoutEventTotals = PayoutEventTotals
  { totalAmount :: HighPrecMoney,
    txnCount :: Int
  }
  deriving (Generic, Show, Eq)

-- | Config for one SAP JV sourced from ledger_adjustment_request.
-- Add a row to 'ledgerAdjustmentJVConfigs' to post a new adjustment type — no other code change needed.
data LedgerAdjustmentJVConfig = LedgerAdjustmentJVConfig
  { label :: Text,
    category :: DLA.AdjustmentCategory,
    referenceType :: Text,
    transactionType :: SJE.TransactionType,
    referenceJetType :: JET.ReferenceType,
    debitAcct :: Text,
    creditAcct :: Text
  }
  deriving (Generic, Show, Eq)

tdsThresholdDeductionJVConfig :: LedgerAdjustmentJVConfig
tdsThresholdDeductionJVConfig =
  LedgerAdjustmentJVConfig
    { label = "TDS Threshold deduction",
      category = DLA.TdsDeductionDebit,
      referenceType = Wallet.walletReferenceTDSDeductionThreshold,
      transactionType = SJE.TDS,
      referenceJetType = JET.LedgerAdjustmentRequest,
      debitAcct = driverBalanceAcct,
      creditAcct = tdsPayableAcct
    }

ledgerAdjustmentJVConfigs :: [LedgerAdjustmentJVConfig]
ledgerAdjustmentJVConfigs =
  [ tdsThresholdDeductionJVConfig
  ]

-- | TDS threshold / reimbursement (WS3 matrix).
--   deduction* from direct_tax_transaction (tdsTreatment=Deducted);
--   reimbursement* from DTT Reimbursed rows written at WS3 Credit post
--   (FO TDS-cert flow: WS8 submit → maker-checker adjustment).
data TdsTotals = TdsTotals
  { deductionAmount :: HighPrecMoney,
    reimbursementAmount :: HighPrecMoney,
    deductionCount :: Int,
    reimbursementCount :: Int
  }
  deriving (Generic, Show, Eq)

-- | Subscription revenue recognised: Dr DEFERRED_REVENUE / Cr SUBSCRIPTION_REVENUE.
--   Ride vs expiry are separate SAP JVs (different description labels).
data SubscriptionRevenueTotals = SubscriptionRevenueTotals
  { recognizedAmount :: HighPrecMoney,
    txnCount :: Int
  }
  deriving (Generic, Show, Eq)

type RideRevenueTotalsFlow m r = (BeamFlow m r, EsqDBFlow m r, MonadFlow m, CacheFlow m r)

-- ---------------------------------------------------------------------------
-- Ride fare rev-rec (online / offline-cash)
-- ---------------------------------------------------------------------------

-- | Fetch all ride fare ITT rows, partition into online (grouped by bapId) and cash (flat).
-- Booking join removed from the query — bapId is resolved from the booking lookup instead.
fetchRideFareRevRecTotals ::
  (RideRevenueTotalsFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  UTCTime ->
  UTCTime ->
  m (M.Map Text (RideFareRevRecTotals, [RideRevenueTransactionRow]), (RideFareRevRecTotals, [RideRevenueTransactionRow]))
fetchRideFareRevRecTotals merchantOpCityId fromTime toTime = do
  rawIttRows <- findRideFareITTRowsByLedgerTaxRefs merchantOpCityId fromTime toTime (Wallet.walletReferenceRideTax Tax.GST) (Wallet.walletReferenceRideTax Tax.VAT) (Wallet.walletReferenceCustomerCancellationTax Tax.GST)
  let rideFareRows = aggregateIttByBooking rawIttRows
  bookings <- QBooking.findAllByIds (Id . (\(refId, _, _, _, _, _) -> refId) <$> rideFareRows)
  onlineBookings <- filterM Wallet.resolveIsOnlineFromBooking bookings
  tdsByBookingId <- fetchRideTdsByBookingIds (map (\(refId, _, _, _, _, _) -> refId) rideFareRows)
  let onlineBookingIds = HS.fromList $ map (.id.getId) onlineBookings
      bapIdByBookingId = M.fromList [(b.id.getId, b.bapId) | b <- onlineBookings]
      (onlineRows, cashRows) = partition (\(refId, _, _, _, _, _) -> refId `HS.member` onlineBookingIds) rideFareRows
  onlineRevRec <- rideFareRevRecTotalsByBapId tdsByBookingId bapIdByBookingId onlineRows
  pure (onlineRevRec, rideFareRevRecTotalsFlat tdsByBookingId cashRows)

aggregateIttByBooking ::
  [(Text, HighPrecMoney, HighPrecMoney, HighPrecMoney, HighPrecMoney, LedgerDomain.EntryStatus)] ->
  [(Text, HighPrecMoney, HighPrecMoney, HighPrecMoney, HighPrecMoney, LedgerDomain.EntryStatus)]
aggregateIttByBooking rows =
  M.elems $ foldl' go M.empty rows
  where
    go acc row@(refId, _, _, _, _, _) = M.insertWith merge refId row acc
    merge (rNew, nNew, cNew, sNew, iNew, _stNew) (_rOld, nOld, cOld, sOld, iOld, stOld) =
      (rNew, nOld + nNew, cOld + cNew, sOld + sNew, iOld + iNew, stOld)

-- | Per-ride TDS withheld (Deducted) from direct_tax_transaction, keyed by bookingId.
fetchRideTdsByBookingIds ::
  (RideRevenueTotalsFlow m r) =>
  [Text] ->
  m (M.Map Text HighPrecMoney)
fetchRideTdsByBookingIds [] = pure M.empty
fetchRideTdsByBookingIds bookingIds = do
  rideFareRows <- QDirectTaxTransaction.findByReferenceIdsAndTransactionType bookingIds DDirectTaxTransaction.RideFare
  cancellationRows <- QDirectTaxTransaction.findByReferenceIdsAndTransactionType bookingIds DDirectTaxTransaction.Cancellation
  pure $
    M.fromListWith
      (+)
      [ (dtt.referenceId, dtt.tdsAmount)
        | dtt <- rideFareRows <> cancellationRows,
          dtt.tdsTreatment == DDirectTaxTransaction.Deducted
      ]

-- | Flat totals — used for offline-cash ride tax recovery (Entry 3).
rideFareRevRecTotalsFlat :: M.Map Text HighPrecMoney -> [(Text, HighPrecMoney, HighPrecMoney, HighPrecMoney, HighPrecMoney, LedgerDomain.EntryStatus)] -> (RideFareRevRecTotals, [RideRevenueTransactionRow])
rideFareRevRecTotalsFlat tdsByBookingId rawRows =
  let (totals, txnRowsRev) = foldl' go (RideFareRevRecTotals 0 0 0 0 0 0 0, []) rawRows
   in (totals, reverse txnRowsRev)
  where
    go (acc, rs) (refId, netAmt, cgstAmt, sgstAmt, igstAmt, st) =
      let gross = netAmt + cgstAmt + sgstAmt + igstAmt
          tds = fromMaybe 0 $ M.lookup refId tdsByBookingId
          cashRowAmount = cgstAmt + sgstAmt + igstAmt + tds
       in ( acc{netAmount = acc.netAmount + netAmt,
                cgst = acc.cgst + cgstAmt,
                sgst = acc.sgst + sgstAmt,
                igst = acc.igst + igstAmt,
                tdsAmount = acc.tdsAmount + tds,
                grossAmount = acc.grossAmount + gross,
                txnCount = acc.txnCount + 1
               },
            RideRevenueTransactionRow {amount = cashRowAmount, referenceId = refId, txnStatus = show st} : rs
          )

-- | Grouped by bapId — used for online ride rev-rec SAP dispatch.
rideFareRevRecTotalsByBapId ::
  (MonadThrow m, Log m) =>
  M.Map Text HighPrecMoney ->
  M.Map Text Text ->
  [(Text, HighPrecMoney, HighPrecMoney, HighPrecMoney, HighPrecMoney, LedgerDomain.EntryStatus)] ->
  m (M.Map Text (RideFareRevRecTotals, [RideRevenueTransactionRow]))
rideFareRevRecTotalsByBapId tdsByBookingId bapIdByBookingId rawRows =
  M.map (\(t, rs) -> (t, reverse rs)) <$> foldlM go M.empty rawRows
  where
    go acc (refId, netAmt, cgstAmt, sgstAmt, igstAmt, st) = do
      bapId <- M.lookup refId bapIdByBookingId & fromMaybeM (BookingNotFound refId)
      let gross = netAmt + cgstAmt + sgstAmt + igstAmt
          tds = fromMaybe 0 $ M.lookup refId tdsByBookingId
          row = RideRevenueTransactionRow {amount = gross, referenceId = refId, txnStatus = show st}
          entry = (RideFareRevRecTotals gross netAmt cgstAmt sgstAmt igstAmt tds 1, [row])
      pure $ M.insertWith mergeRevRecEntry bapId entry acc
    mergeRevRecEntry (newT, newR) (oldT, oldR) =
      ( RideFareRevRecTotals
          { grossAmount = oldT.grossAmount + newT.grossAmount,
            netAmount = oldT.netAmount + newT.netAmount,
            cgst = oldT.cgst + newT.cgst,
            sgst = oldT.sgst + newT.sgst,
            igst = oldT.igst + newT.igst,
            tdsAmount = oldT.tdsAmount + newT.tdsAmount,
            txnCount = oldT.txnCount + newT.txnCount
          },
        newR ++ oldR
      )

-- | List RideFare/Cancellation Output ITT rows whose booking also has a SETTLED
-- tax ledger with the given online-or-cash reference types.
-- EXISTS (not inner join): online GST posts two ride-tax legs (BuyerAsset →
-- BuyerExternal pass-through + BuyerExternal → GovtIndirect); a join would
-- return the same ITT twice and the fold would double totals.
findRideFareITTRowsByLedgerTaxRefs ::
  (RideRevenueTotalsFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  UTCTime ->
  UTCTime ->
  Text ->
  Text ->
  Text ->
  m [(Text, HighPrecMoney, HighPrecMoney, HighPrecMoney, HighPrecMoney, LedgerDomain.EntryStatus)]
findRideFareITTRowsByLedgerTaxRefs merchantOpCityId startTime endTime taxRefA taxRefB taxRefC = do
  dbConf <- getReplicaBeamConfig
  res <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          fmap
            ( \itt ->
                ( itt.referenceId,
                  itt.taxableValue,
                  itt.cgstAmount,
                  itt.sgstAmount,
                  itt.igstAmount
                )
            )
            $ B.filter_'
              ( \itt ->
                  itt.merchantOperatingCityId B.==?. B.val_ merchantOpCityId.getId
                    B.&&?. ( itt.transactionType B.==?. B.val_ ITTDomain.RideFare
                               B.||?. itt.transactionType B.==?. B.val_ ITTDomain.Cancellation
                           )
                    B.&&?. itt.gstCreditType B.==?. B.val_ ITTDomain.Output
                    B.&&?. B.sqlBool_ (itt.transactionDate B.>=. B.val_ startTime)
                    B.&&?. B.sqlBool_ (itt.transactionDate B.<=. B.val_ endTime)
                    B.&&?. B.sqlBool_
                      ( B.exists_ $
                          B.filter_
                            ( \le ->
                                le.referenceId B.==. itt.referenceId
                                  B.&&. (le.referenceType B.==. B.val_ taxRefA B.||. le.referenceType B.==. B.val_ taxRefB B.||. le.referenceType B.==. B.val_ taxRefC)
                                  B.&&. le.merchantOperatingCityId B.==. B.val_ merchantOpCityId.getId
                                  B.&&. le.status B.==. B.val_ LedgerDomain.SETTLED
                                  B.&&. B.isNothing_ le.reversalOf
                            )
                            (B.all_ (BeamCommon.financeLedgerEntry BeamCommon.atlasDB))
                      )
                    B.&&?. B.sqlBool_
                      ( B.not_ $
                          B.exists_ $
                            B.filter_
                              ( \inv ->
                                  B.just_ inv.invoiceNumber B.==. itt.invoiceNumber
                                    B.&&. inv.status `B.in_` [B.as_ @FInvoice.InvoiceStatus (B.val_ FInvoice.Voided), B.val_ FInvoice.Cancelled]
                              )
                              (B.all_ (BeamCommon.financeInvoice BeamCommon.atlasDB))
                      )
              )
              (B.all_ (BeamCommon.indirectTaxTransaction BeamCommon.atlasDB))
  case res of
    Right rows ->
      pure [(refId, net, cgst, sgst, igst, LedgerDomain.SETTLED) | (refId, net, cgst, sgst, igst) <- rows]
    Left err -> do
      L.logError ("findRideFareITTRowsByLedgerTaxRefs" :: Text) $
        "failed for mocId=" <> merchantOpCityId.getId <> " taxRefs=" <> taxRefA <> "/" <> taxRefB <> "/" <> taxRefC <> " error=" <> show err
      throwError $ RideFareITTRowsFetchFailed (show err)

-- ---------------------------------------------------------------------------
-- Buyer-app settlement (from rsf_order_state)
-- ---------------------------------------------------------------------------

-- | Buyer-app settlement grouped by bapId: COALESCE(ride.fareAmount, booking.estimatedFare)
-- from rsf_order_state joined with ride (COMPLETED) and booking, where reportedStatus = "01".
fetchBuyerAppSettlementTotalsByBapId ::
  (RideRevenueTotalsFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  UTCTime ->
  UTCTime ->
  m (M.Map Text (BuyerAppSettlementTotals, [RideRevenueTransactionRow]))
fetchBuyerAppSettlementTotalsByBapId merchantOpCityId fromTime toTime = do
  rawRows <- findSettledRsfOrderRows merchantOpCityId fromTime toTime
  let result = foldl' go M.empty rawRows
  pure $ M.map (\(t, rs) -> (t, reverse rs)) result
  where
    go acc (bapId, orderId, amount) =
      let row = RideRevenueTransactionRow {amount = amount, referenceId = orderId, txnStatus = "SETTLED"}
          entry = (BuyerAppSettlementTotals amount 1, [row])
       in M.insertWith mergeSettlementEntry bapId entry acc
    mergeSettlementEntry (newT, newR) (oldT, oldR) =
      ( BuyerAppSettlementTotals
          { settledAmount = oldT.settledAmount + newT.settledAmount,
            txnCount = oldT.txnCount + newT.txnCount
          },
        newR ++ oldR
      )

-- | Fetch settled RSF order rows: reportedStatus = "01", joined with ride and booking.
-- Mirrors RSFLedger.rideFare logic: ride.fareAmount first, then cancellationChargesOnCancel
-- for cancelled rides, then booking.estimatedFare as final fallback.
findSettledRsfOrderRows ::
  (RideRevenueTotalsFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  UTCTime ->
  UTCTime ->
  m [(Text, Text, HighPrecMoney)]
findSettledRsfOrderRows merchantOpCityId startTime endTime = do
  dbConf <- getReplicaBeamConfig
  res <-
    L.runDB dbConf $
      L.findRows $
        B.select $
          fmap
            ( \(ros, rd, bk) ->
                ( ros.bapId,
                  ros.orderId,
                  rd.fareAmount,
                  rd.status,
                  rd.cancellationChargesOnCancel,
                  bk.estimatedFare
                )
            )
            $ B.filter_'
              ( \(ros, rd, _bk) ->
                  ros.merchantOperatingCityId B.==?. B.val_ merchantOpCityId.getId
                    B.&&?. ros.reportedStatus B.==?. B.val_ (Just "01")
                    B.&&?. B.sqlBool_ (ros.lastReportedAt B.>=. B.val_ (Just startTime))
                    B.&&?. B.sqlBool_ (ros.lastReportedAt B.<=. B.val_ (Just endTime))
                    B.&&?. B.sqlBool_ (B.not_ (B.isNothing_ ros.bapId))
                    B.&&?. B.sqlBool_ (rd.status B.==. B.val_ DRide.COMPLETED B.||. rd.status B.==. B.val_ DRide.CANCELLED)
              )
              ( do
                  ros <- B.all_ (BeamCommon.rsfOrderState BeamCommon.atlasDB)
                  rd <-
                    B.join_
                      (BeamCommon.ride BeamCommon.atlasDB)
                      (\rd -> rd.bookingId B.==. ros.orderId)
                  bk <-
                    B.join_
                      (BeamCommon.booking BeamCommon.atlasDB)
                      (\bk -> bk.id B.==. ros.orderId)
                  pure (ros, rd, bk)
              )
  case res of
    Right rows ->
      pure $ catMaybes [(\b -> (b, oid, settlementFare mbFare rdStatus mbCancelCharge estFare)) <$> mbBapId | (mbBapId, oid, mbFare, rdStatus, mbCancelCharge, estFare) <- rows]
    Left err -> do
      L.logError ("findSettledRsfOrderRows" :: Text) $
        "failed for mocId=" <> merchantOpCityId.getId <> " error=" <> show err
      throwError $ SettledRsfOrderRowsFetchFailed (show err)
  where
    settlementFare mbFare rdStatus mbCancelCharge estFare
      | Just fare <- mbFare = roundToPaise fare
      | rdStatus == DRide.CANCELLED = roundToPaise (fromMaybe 0 mbCancelCharge)
      | otherwise = roundToPaise estFare

-- ---------------------------------------------------------------------------
-- Payout (from finance_state_transition + payout_order)
-- ---------------------------------------------------------------------------

-- | Fetch payout event totals for a given lifecycle event.
fetchPayoutEventTotals ::
  (RideRevenueTotalsFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  ST.PaymentEvent ->
  UTCTime ->
  UTCTime ->
  m (PayoutEventTotals, [RideRevenueTransactionRow])
fetchPayoutEventTotals merchantOpCityId event fromTime toTime = do
  transitions <-
    QTransition.findByEntityTypeAndEventAndMocIdAndCreatedAtRange
      ST.PayoutOrder
      event
      merchantOpCityId.getId
      fromTime
      toTime
  let orderIds = (.entityId) <$> transitions
  orders <- QPayoutOrder.findAllByIds orderIds
  let fetchedOrderIds = HS.fromList (map (.id.getId) orders)
      orphanEntityIds = [t.entityId | t <- transitions, not (HS.member t.entityId fetchedOrderIds)]
  unless (null orphanEntityIds) $
    logError $
      "fetchPayoutEventTotals orphan state-transitions (no payout_order row): mocId="
        <> merchantOpCityId.getId
        <> " event="
        <> show event
        <> " count="
        <> show (length orphanEntityIds)
        <> " sample="
        <> T.intercalate "," (take 20 orphanEntityIds)
  let txnRows =
        [ RideRevenueTransactionRow
            { amount = o.amount.amount,
              referenceId = o.id.getId,
              txnStatus = show event
            }
          | (o :: DPayoutOrder.PayoutOrder) <- orders
        ]
      totals =
        PayoutEventTotals
          { totalAmount = sum (map (\(o :: DPayoutOrder.PayoutOrder) -> o.amount.amount) orders),
            txnCount = length orders
          }
  pure (totals, txnRows)

-- ---------------------------------------------------------------------------
-- TDS
-- ---------------------------------------------------------------------------

-- | TDS deduction + reimbursement from direct_tax_transaction.
--   TDS deduction query removed — now handled via ledger adjustments (TdsThresholdDeduction config).
fetchTdsTotals ::
  (RideRevenueTotalsFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  UTCTime ->
  UTCTime ->
  m (TdsTotals, [RideRevenueTransactionRow], [RideRevenueTransactionRow])
fetchTdsTotals merchantOpCityId fromTime toTime = do
  let findByTreatment treatment =
        QDirectTaxTransaction.findByTdsTreatmentAndDateRange Nothing Nothing merchantOpCityId.getId treatment fromTime toTime
  reimbursedRows <- findByTreatment DDirectTaxTransaction.Reimbursed
  let (totals, reimbursementRowsRev) = foldl' goReimbursement (TdsTotals 0 0 0 0, []) reimbursedRows
  pure (totals, [], reverse reimbursementRowsRev)
  where
    goReimbursement (acc, rs) dtt =
      ( acc {reimbursementAmount = acc.reimbursementAmount + dtt.tdsAmount, reimbursementCount = acc.reimbursementCount + 1},
        mkRow dtt : rs
      )
    mkRow dtt =
      RideRevenueTransactionRow
        { amount = dtt.tdsAmount,
          referenceId = dtt.referenceId,
          txnStatus = show dtt.tdsTreatment
        }

-- ---------------------------------------------------------------------------
-- Ledger adjustments (generic, config-driven)
-- ---------------------------------------------------------------------------

-- | Generic fetch for any POSTED ledger adjustment by category + referenceType.
-- Used by all entries in 'ledgerAdjustmentJVConfigs'.
fetchLedgerAdjustmentTotals ::
  (RideRevenueTotalsFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  DLA.AdjustmentCategory ->
  Text ->
  UTCTime ->
  UTCTime ->
  m (PayoutEventTotals, [RideRevenueTransactionRow])
fetchLedgerAdjustmentTotals merchantOpCityId adjustmentCategory refType fromTime toTime = do
  rows <-
    QLedgerAdjustmentRequestExtra.findPostedByMocIdAndCategoryAndReferenceTypeAndPostedAtRange
      merchantOpCityId
      adjustmentCategory
      refType
      fromTime
      toTime
  let (totals, txnRowsRev) = foldl' go (PayoutEventTotals 0 0, []) rows
  pure (totals, reverse txnRowsRev)
  where
    go (acc, rs) req =
      ( acc {totalAmount = acc.totalAmount + req.amount, txnCount = acc.txnCount + 1},
        RideRevenueTransactionRow {amount = req.amount, referenceId = req.id.getId, txnStatus = show req.status} : rs
      )

-- ---------------------------------------------------------------------------
-- Subscription revenue recognised (deferred → revenue after ride / expiry)
-- ---------------------------------------------------------------------------

-- | One SETTLED referenceType → one SAP event (ride vs expiry stay separate JVs).
fetchSubscriptionRevenueTotals ::
  (RideRevenueTotalsFlow m r) =>
  Text ->
  Id DMOC.MerchantOperatingCity ->
  UTCTime ->
  UTCTime ->
  m (SubscriptionRevenueTotals, [RideRevenueTransactionRow])
fetchSubscriptionRevenueTotals referenceType merchantOpCityId fromTime toTime = do
  rawRows <-
    QLedgerEntryExtra.findSettledByReferenceTypeAndDateRange
      referenceType
      merchantOpCityId.getId
      fromTime
      toTime
      Nothing
      Nothing
  let (totals, txnRowsRev) = foldl' go (SubscriptionRevenueTotals 0 0, []) rawRows
  pure (totals, reverse txnRowsRev)
  where
    go (acc, rs) le =
      ( acc {recognizedAmount = acc.recognizedAmount + le.amount, txnCount = acc.txnCount + 1},
        RideRevenueTransactionRow {amount = le.amount, referenceId = le.referenceId, txnStatus = show le.status} : rs
      )
