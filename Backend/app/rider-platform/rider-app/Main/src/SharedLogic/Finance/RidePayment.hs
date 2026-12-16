{-
  Finance integration for rider-side (BAP) ride payments.

  ┌────────────────────────────────────────────────────────────────────────────┐
  │ BAP ledger model.                                                          │
  │ - Online rider-obligation: BuyerAsset → OwnerLiability at create; 2-leg   │
  │   settle clears A/R via BuyerExternal and drains OwnerLiability. Standard │
  │   pass-through flow rider → BAP → BPP.                                    │
  │ - Cash rider-obligation: BuyerControl → OwnerControl (memo only). Settle  │
  │   is mark-only; Control balances persist as the record of cash that       │
  │   flowed rider → driver outside BAP's books.                              │
  │ - OwnerLiability doubles as rider-suspense (online ride) and real platform │
  │   payable (cashback). OwnerControl is strictly the cash-memo tracker on   │
  │   BAP (per-rider, never drains).                                          │
  ├──────────────────────────────────┬─────────────────────┬───────────────────┤
  │ Ref type                         │ Create              │ Settle            │
  ├──────────────────────────────────┼─────────────────────┼───────────────────┤
  │ Rider-obligation (online)        │ BuyerAsset →        │ 2-leg capture:    │
  │   RideFare, GST (net of offer    │ OwnerLiability      │   BuyerExternal → │
  │   discount), TollFare, TollVAT,  │ (Dr A/R ↑,          │     BuyerAsset    │
  │   ParkingCharge, ParkingVAT,     │  Cr suspense ↑)     │   OwnerLiability →│
  │   AirportEntryFee(Tax),          │                     │     BuyerExternal │
  │   PaymentCharge(VAT),            │                     │                   │
  │   PlatformFee, Tip               │                     │                   │
  │                                  │                     │ Net: A/R=0,       │
  │                                  │                     │ Suspense=0, Ext=0 │
  ├──────────────────────────────────┼─────────────────────┼───────────────────┤
  │ Rider-obligation (cash)          │ BuyerControl →      │ mark SETTLED      │
  │   (same refs)                    │ OwnerControl        │ (no legs — no     │
  │                                  │                     │  cash flowed      │
  │                                  │                     │  through BAP)     │
  ├──────────────────────────────────┼─────────────────────┼───────────────────┤
  │ OfferDiscount (online and cash)  │ BuyerExpense →      │ mark SETTLED      │
  │                                  │ BuyerExternal       │ (create already   │
  │                                  │ (Dr Exp ↑,          │  landed the       │
  │                                  │  Cr Ext ↑ payable)  │  payable)         │
  ├──────────────────────────────────┼─────────────────────┼───────────────────┤
  │ CashbackPayout                   │ BuyerExpense →      │ mark SETTLED      │
  │ (BAP actually owes rider)        │ OwnerLiability      │ (actual payout    │
  │                                  │                     │  is a separate    │
  │                                  │                     │  wallet flow)     │
  ├──────────────────────────────────┼─────────────────────┼───────────────────┤
  │ CancellationFee, CancellationGST │ BuyerAsset →        │ n/a (created      │
  │ (paid via payment intent)        │ OwnerControl        │ SETTLED directly) │
  │                                  │ (SETTLED)           │                   │
  └──────────────────────────────────┴─────────────────────┴───────────────────┘

  Account-role glossary:
    * 'BuyerAsset'     — Real rider A/R (Asset).
    * 'BuyerControl'   — Asset-class memo tracker for rider-side cash flow.
    * 'OwnerControl'   — Asset-class memo tracker for driver-pool obligations.
                         Credited at create, so its balance goes negative;
                         magnitude = amount tracked toward driver-pool.
                         Per-booking, Cr to OwnerControl cancels Dr on
                         BuyerAsset/BuyerControl so each booking is balance-
                         sheet neutral.
    * 'OwnerLiability' — Real "platform owes rider" liability (cashback,
                         refunds). Never used for ride-fare suspense.

  Semantics legend:
    from → to  = Dr from, Cr to (standard double-entry).
    Asset/Expense as `from` raises its balance; as `to` lowers it.
    Liability/External as `from` lowers; as `to` raises.

  Invoice creation lives in 'createRidePaymentLedger' (and
  'createFullyDiscountedRidePaymentLedger') — it's built from the same
  amounts used for the ledger entries (see 'buildRidePaymentInvoiceConfig')
  and linked to those entries via invoice_ledger_link. 'settleRidePaymentLedger'
  only posts capture-side ledger legs; it does NOT touch invoices.

  On cancel / recreate: 'voidRidePaymentLedger' voids the pending ledger
  entries AND the invoice(s) linked to them, so stale invoices don't persist
  on retry flows.
-}
module SharedLogic.Finance.RidePayment
  ( -- * Reference type constants
    ridePaymentRefRideFare,
    ridePaymentRefGST,
    ridePaymentRefPlatformFee,
    ridePaymentRefTip,
    ridePaymentRefCancellationFee,
    ridePaymentRefCancellationGST,
    ridePaymentRefPaymentCharge,
    ridePaymentRefPaymentChargeVAT,
    ridePaymentRefOfferDiscount,
    ridePaymentRefCashbackPayout,
    ridePaymentRefCashbackPayoutTransfer,
    ridePaymentRefReferralAward,
    ridePaymentRefReferralAwardPayout,
    ridePaymentRefReferralAwardPayoutSettlement,
    ridePaymentRefMetroCashback,
    ridePaymentRefMetroCashbackPayout,
    ridePaymentRefMetroCashbackPayoutSettlement,
    ridePaymentRefCashbackPayoutSettlement,
    cashbackPayoutLedgerRefs,
    referralAwardPayoutLedgerRefs,
    metroCashbackPayoutLedgerRefs,
    ridePaymentRefTollFare,
    ridePaymentRefTollVAT,
    ridePaymentRefParkingCharge,
    ridePaymentRefParkingVAT,
    ridePaymentRefAirportEntryFee,
    ridePaymentRefAirportEntryFeeTax,
    ridePaymentRefRideFareRefund,
    ridePaymentRefRideFareRefundVAT,
    ridePaymentRefTollRefund,
    ridePaymentRefTollRefundVAT,
    ridePaymentRefParkingRefund,
    ridePaymentRefParkingRefundVAT,
    ridePaymentRefCancellationFeeRefund,
    ridePaymentRefCancellationFeeRefundVAT,
    taxRegimes,
    ledgerTaxRegime,
    gstRatesFromLines,
    gstRatesFromConfig,

    -- * Settlement reason constants
    settledReasonRidePayment,
    settledReasonDebtSettlement,
    settledReasonTipPayment,

    -- * Context builder
    buildRiderFinanceCtx,
    applyBookingProviderFieldsToCtx,

    -- * Ledger operations
    createRidePaymentLedger,
    createFullyDiscountedRidePaymentLedger,
    upsertCoreRidePaymentLedger,
    UpsertCoreLedgerResult (..),
    settleRidePaymentLedger,
    createSettledCashbackPayoutLeg,
    createSettledAwardAccrualLeg,
    getWalletAccountByOwner,
    getWalletBalanceByOwner,
    getPayoutEligibilityData,
    voidRidePaymentLedger,
    voidRidePaymentEntriesAndInvoice,
    createTipLedger,
    regenerateRideTipInvoice,
    createRefundInvoice,
    createRefundRaisedLedger,
    createRefundSucceededLedger,
    refundSucceededAlreadyRecorded,
    voidRefundRaisedLedger,
    RefundComponentSplit (..),
    refundDiscountRecovery,
    refundLegRefTypes,
    getRefundLegEntries,
    getSettledRefundByComponent,
    settledRefundByComponent,
    createPendingCancellationFeeLedger,
    markCancellationFeeInvoicePaid,
    voidRideInvoice,
    markRideInvoicePaid,
    markRideInvoiceIssued,

    -- * Query helpers (replaces PaymentInvoice reads)
    findRidePaymentEntries,
    findCashbackPayoutEntries,
    findPendingRidePaymentEntries,
    findUnsettledRidePaymentEntries,
    findDueRidePaymentEntries,
    markEntriesAsDue,
    dueAmountToClear,
    dueItems,
    isRidePaymentSettled,
    coreRidePaymentRefTypes,
    allRidePaymentRefTypes,
    sumByRefType,
  )
where

import qualified BecknV2.OnDemand.FareBreakup.Core as FB
import qualified BecknV2.OnDemand.FareBreakup.Tax as Tax
import Control.Applicative ((<|>))
import qualified Data.Aeson as Aeson
import Data.Foldable.Extra (findM)
import qualified Data.List as List
import qualified Data.Text as T
import qualified Domain.Types.Booking as DRB
import qualified Domain.Types.EmailTemplate as DET
import qualified Domain.Types.FareBreakup as DFareBreakup
import Domain.Types.Invoice (InvoiceType (Ride, RideCancellation))
import qualified Domain.Types.Invoice as DInvType
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person
import qualified "this" Domain.Types.RefundRequest as DRefundRequest
import Kernel.External.Types (SchedulerFlow)
import Kernel.Prelude
import Kernel.Types.Common (Currency, HighPrecMoney)
import Kernel.Types.Id (Id (..))
import Kernel.Utils.Common (MonadFlow, logDebug, logError, logInfo)
import Lib.Finance hiding (PayoutEligibility (..), getPayoutEligibilityData)
import qualified Lib.Finance.Balance as FinanceBalance
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Domain.Types.IndirectTaxTransaction as Fields
import qualified Lib.Finance.Domain.Types.Invoice as FInvoice
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import qualified Lib.Finance.FinanceM as FinanceM (FinanceCtx (..))
import qualified Lib.Finance.Invoice.Service as FInvoiceService
import Lib.Finance.Ledger.PayoutSettlement (PayoutLedgerRefs (..))
import qualified Lib.Finance.Ledger.Service
import qualified Lib.Finance.Storage.Beam.BeamFlow as BeamFlow
import qualified Lib.Finance.Storage.Queries.IndirectTaxTransactionExtra as QIndirectTaxExtra
import qualified Lib.Finance.Storage.Queries.Invoice as QInvoice
import qualified Lib.Finance.Storage.Queries.InvoiceExtra as QInvoiceExtra
import qualified Lib.Finance.Utils.GstBreakdown as GstBreakdown
import qualified SharedLogic.InvoiceEmailSchedule as SInvoiceEmailSchedule
import qualified Tools.Fields as Fields

-- ---------------------------------------------------------------------------
-- Reference type constants (no hardcoded strings)
-- ---------------------------------------------------------------------------

ridePaymentRefRideFare :: Text
ridePaymentRefRideFare = "RideFare"

ridePaymentRefGST :: Tax.Regime -> Text
ridePaymentRefGST = \case
  Tax.GST -> "RideGST"
  Tax.VAT -> "RideVAT"

ridePaymentRefPlatformFee :: Text
ridePaymentRefPlatformFee = "PlatformFee"

ridePaymentRefTip :: Text
ridePaymentRefTip = "RideTip"

ridePaymentRefCancellationFee :: Text
ridePaymentRefCancellationFee = "CancellationFee"

ridePaymentRefCancellationGST :: Tax.Regime -> Text
ridePaymentRefCancellationGST = \case
  Tax.GST -> "CancellationGST"
  Tax.VAT -> "CancellationVAT"

-- The gateway fee levied on a capture, and its VAT. Distinct from PlatformFee:
-- that is commission, this is the payment-processing cost.
ridePaymentRefPaymentCharge :: Text
ridePaymentRefPaymentCharge = "PaymentCharge"

ridePaymentRefPaymentChargeVAT :: Tax.Regime -> Text
ridePaymentRefPaymentChargeVAT = \case
  Tax.GST -> "PaymentChargeGST"
  Tax.VAT -> "PaymentChargeVAT"

ridePaymentRefOfferDiscount :: Text
ridePaymentRefOfferDiscount = "OfferDiscount"

ridePaymentRefCashbackPayout :: Text
ridePaymentRefCashbackPayout = "CashbackPayout"

ridePaymentRefCashbackPayoutTransfer :: Text
ridePaymentRefCashbackPayoutTransfer = "CashbackPayoutTransfer"

ridePaymentRefCashbackPayoutSettlement :: Text
ridePaymentRefCashbackPayoutSettlement = "CashbackPayoutSettlement"

-- Referral / metro award payouts (Phase 5 of the finance-kernel unification): the
-- accrual leg records the platform granting the award into the rider's wallet; the
-- Payout/PayoutSettlement pair are the kernel transfer's hold and settlement legs.
ridePaymentRefReferralAward :: Text
ridePaymentRefReferralAward = "ReferralAward"

ridePaymentRefReferralAwardPayout :: Text
ridePaymentRefReferralAwardPayout = "ReferralAwardPayout"

ridePaymentRefReferralAwardPayoutSettlement :: Text
ridePaymentRefReferralAwardPayoutSettlement = "ReferralAwardPayoutSettlement"

ridePaymentRefMetroCashback :: Text
ridePaymentRefMetroCashback = "MetroCashback"

ridePaymentRefMetroCashbackPayout :: Text
ridePaymentRefMetroCashbackPayout = "MetroCashbackPayout"

ridePaymentRefMetroCashbackPayoutSettlement :: Text
ridePaymentRefMetroCashbackPayoutSettlement = "MetroCashbackPayoutSettlement"

ridePaymentRefTollFare :: Text
ridePaymentRefTollFare = "TollFare"

ridePaymentRefTollVAT :: Tax.Regime -> Text
ridePaymentRefTollVAT = \case
  Tax.GST -> "TollGST"
  Tax.VAT -> "TollVAT"

ridePaymentRefParkingCharge :: Text
ridePaymentRefParkingCharge = "ParkingCharge"

ridePaymentRefParkingVAT :: Tax.Regime -> Text
ridePaymentRefParkingVAT = \case
  Tax.GST -> "ParkingGST"
  Tax.VAT -> "ParkingVAT"

ridePaymentRefAirportEntryFee :: Text
ridePaymentRefAirportEntryFee = "AirportEntryFee"

ridePaymentRefAirportEntryFeeTax :: Tax.Regime -> Text
ridePaymentRefAirportEntryFeeTax = \case
  Tax.GST -> "AirportEntryFeeGST"
  Tax.VAT -> "AirportEntryFeeVAT"

-- Per-component refund reference types. One base + one VAT leg per refunded
-- component; all-caps VAT matches the ride-side 'TollVAT'.
ridePaymentRefRideFareRefund :: Text
ridePaymentRefRideFareRefund = "RideFareRefund"

ridePaymentRefRideFareRefundVAT :: Tax.Regime -> Text
ridePaymentRefRideFareRefundVAT = \case
  Tax.GST -> "RideFareRefundGST"
  Tax.VAT -> "RideFareRefundVAT"

ridePaymentRefTollRefund :: Text
ridePaymentRefTollRefund = "TollRefund"

ridePaymentRefTollRefundVAT :: Tax.Regime -> Text
ridePaymentRefTollRefundVAT = \case
  Tax.GST -> "TollRefundGST"
  Tax.VAT -> "TollRefundVAT"

ridePaymentRefParkingRefund :: Text
ridePaymentRefParkingRefund = "ParkingRefund"

ridePaymentRefParkingRefundVAT :: Tax.Regime -> Text
ridePaymentRefParkingRefundVAT = \case
  Tax.GST -> "ParkingRefundGST"
  Tax.VAT -> "ParkingRefundVAT"

-- Refund of a cancellation fee. Distinct from the charge-side 'CancellationFee' /
-- 'CancellationGST' — those record the fee, these record giving it back.
ridePaymentRefCancellationFeeRefund :: Text
ridePaymentRefCancellationFeeRefund = "CancellationFeeRefund"

ridePaymentRefCancellationFeeRefundVAT :: Tax.Regime -> Text
ridePaymentRefCancellationFeeRefundVAT = \case
  Tax.GST -> "CancellationFeeRefundGST"
  Tax.VAT -> "CancellationFeeRefundVAT"

taxRegimes :: [Tax.Regime]
taxRegimes = [Tax.GST, Tax.VAT]

ledgerTaxRegime :: Maybe Tax.RiderTaxRates -> [Text] -> FinanceCtx -> Tax.Regime
ledgerTaxRegime mbRiderTaxRates breakupTitles ctx = fromMaybe ctxRegime (((.regime) <$> mbRiderTaxRates) <|> titleRegime)
  where
    gstTitles = concatMap (\tags -> concatMap FB.tagTitles [tags.cgst, tags.sgst, tags.igst]) (toList FB.taxTags)
    titleRegime
      | any (`elem` gstTitles) breakupTitles = Just Tax.GST
      | any FB.isTaxTitle breakupTitles = Just Tax.VAT
      | otherwise = Nothing
    ctxRegime = if isJust ctx.merchantGstin || isJust ctx.supplierGSTIN then Tax.GST else Tax.VAT

gstRatesFromLines :: [(Text, HighPrecMoney)] -> Maybe GstBreakdown.GstRateBreakup
gstRatesFromLines ls = mkGstRates (linesOf (.cgst)) (linesOf (.sgst)) (linesOf (.igst))
  where
    linesOf field = sum [lineAmount | (lineTitle, lineAmount) <- ls, lineTitle `elem` concatMap (FB.tagTitles . field) (toList FB.taxTags)]

gstRatesFromConfig :: Maybe Tax.TaxConfig -> Maybe GstBreakdown.GstRateBreakup
gstRatesFromConfig mbConfig = mkGstRates (rateOf (.cgst)) (rateOf (.sgst)) (rateOf (.igst))
  where
    rateOf field = maybe 0 realToFrac (mbConfig >>= field)

mkGstRates :: HighPrecMoney -> HighPrecMoney -> HighPrecMoney -> Maybe GstBreakdown.GstRateBreakup
mkGstRates cgstPart sgstPart igstPart
  | igstPart > 0 = Just $ GstBreakdown.InterStateBreakup GstBreakdown.GstRateInterStateBreakup {igstRate = Just igstPart}
  | cgstPart + sgstPart > 0 = Just $ GstBreakdown.IntraStateBreakup GstBreakdown.GstRateIntraStateBreakup {cgstRate = Just cgstPart, sgstRate = Just sgstPart}
  | otherwise = Nothing

invoiceGstBreakdown :: Tax.Regime -> Maybe GstBreakdown.GstRateBreakup -> HighPrecMoney -> Maybe GstAmountBreakdown
invoiceGstBreakdown taxRegime mbGstRates totalTax
  | taxRegime == Tax.VAT = Nothing
  | otherwise = mbGstRates >>= (`GstBreakdown.computeGstBreakdownFromRates` totalTax)

-- ---------------------------------------------------------------------------
-- Settlement reason constants
-- ---------------------------------------------------------------------------

settledReasonRidePayment :: Text
settledReasonRidePayment = "RidePaymentCaptured"

settledReasonDebtSettlement :: Text
settledReasonDebtSettlement = "DebtSettlementCaptured"

settledReasonTipPayment :: Text
settledReasonTipPayment = "TipPaymentCaptured"

-- ---------------------------------------------------------------------------
-- Ledger entry results
-- ---------------------------------------------------------------------------

data RidePaymentLedgerResult = RidePaymentLedgerResult
  { invoiceId :: Maybe (Id FInvoice.Invoice),
    entryIds :: [Id LE.LedgerEntry]
  }
  deriving (Show)

-- ---------------------------------------------------------------------------
-- Build FinanceCtx for rider-side
-- ---------------------------------------------------------------------------

buildRiderFinanceCtx ::
  Text -> -- merchantId
  Text -> -- merchantOperatingCityId
  Currency ->
  Bool -> -- isOnline (True = online/card/platform-wallet, False = cash)
  Text -> -- riderId (person ID)
  Text -> -- referenceId (ride ID)
  Maybe Text -> -- merchantName
  Maybe Text -> -- merchantShortId
  Maybe Text -> -- fromLocationAddress
  FinanceCtx
buildRiderFinanceCtx merchantId merchantOpCityId currency isOnline riderId referenceId merchantName merchantShortId fromLocationAddress =
  FinanceCtx
    { merchantId = merchantId,
      merchantOpCityId = merchantOpCityId,
      currency = currency,
      isOnline = isOnline,
      counterpartyType = RIDER,
      counterpartyId = riderId,
      concernedIndividualId = Nothing,
      referenceId = referenceId,
      entityReferenceId = Nothing,
      entityReferenceType = Nothing,
      merchantName = merchantName,
      merchantShortId = merchantShortId,
      issuedByAddress = Nothing,
      supplierName = Nothing,
      supplierGSTIN = Nothing,
      merchantGstin = Nothing,
      supplierVatNumber = Nothing,
      supplierAddress = Nothing,
      merchantVatNumber = Nothing,
      supplierId = Nothing,
      panOfParty = Nothing,
      panType = Nothing,
      tdsRateReason = Nothing,
      emitLedgerEntries = True,
      fromLocationAddress = fromLocationAddress,
      issuedToName = Nothing,
      initialSettlementStatus = Nothing,
      enableWalletGatedTierCheck = False, -- driver-app-only concept; rider-app never reads this field
      buyerCounterpartyId = Nothing
    }

applyBookingProviderFieldsToCtx :: DRB.Booking -> FinanceCtx -> FinanceCtx
applyBookingProviderFieldsToCtx booking ctx =
  ctx{FinanceM.merchantId = fromMaybe ctx.merchantId booking.issuedById,
      FinanceM.merchantName = booking.issuedByName <|> ctx.merchantName,
      FinanceM.issuedByAddress = booking.issuedByAddress <|> ctx.issuedByAddress,
      FinanceM.supplierName = booking.supplierName <|> ctx.supplierName,
      FinanceM.supplierAddress = booking.supplierAddress <|> ctx.supplierAddress,
      FinanceM.supplierGSTIN = booking.supplierGSTIN <|> ctx.supplierGSTIN,
      FinanceM.supplierVatNumber = booking.supplierTaxNo <|> ctx.supplierVatNumber,
      FinanceM.supplierId = booking.supplierId <|> ctx.supplierId,
      FinanceM.merchantGstin = booking.issuedByGstin <|> ctx.merchantGstin,
      FinanceM.merchantVatNumber = booking.issuedByTaxNo <|> ctx.merchantVatNumber,
      FinanceM.fromLocationAddress =
        let addr = booking.fromLocation.address
            nonEmpty = mfilter (not . T.null)
            parts = catMaybes (nonEmpty <$> [addr.door, addr.building, addr.street, nonEmpty addr.area <|> nonEmpty addr.ward, addr.city, addr.state, addr.areaCode, addr.country])
         in (if null parts then Nothing else Just (T.intercalate ", " parts)) <|> ctx.fromLocationAddress
     }

-- ---------------------------------------------------------------------------
-- 1. Create PENDING ledger entries after payment order creation
-- ---------------------------------------------------------------------------

-- | Create PENDING ledger entries after successful payment order creation.
--   Rider-obligation entries accrue as Asset(BUYER) → Liability(RIDER),
--   i.e. Dr A/R, Cr suspense — both balances rise.
--   BAP-absorbed entries (offer discount, absorbed VAT) use
--   Expense(BUYER) → Asset(BUYER) since they represent real BAP cost, not pass-through.
--   Returns entry IDs for later settlement + invoice ID.
createRidePaymentLedger ::
  (BeamFlow.BeamFlow m r, Finance.HasActorInfo m r) =>
  FinanceCtx ->
  Tax.Regime ->
  Maybe GstBreakdown.GstRateBreakup ->
  HighPrecMoney -> -- rideFare (base, without tax)
  HighPrecMoney -> -- gstAmount (GST/VAT on ride fare)
  HighPrecMoney -> -- tollFare (toll charges, without tax)
  HighPrecMoney -> -- tollVatAmount (VAT on toll)
  HighPrecMoney -> -- parkingCharge (parking charges, without tax)
  HighPrecMoney -> -- parkingChargeVat (VAT on parking)
  (HighPrecMoney, HighPrecMoney) ->
  HighPrecMoney -> -- platformFee (application fee / commission)
  HighPrecMoney -> -- offerDiscountAmount (charge reduction, 0 for CASHBACK)
  FB.RideTaxRates (HighPrecMoney, HighPrecMoney) -> -- offerChargesDiscount (the parts of offerDiscountAmount a fixed price paid off each charge and its tax)
  HighPrecMoney -> -- cashbackPayoutAmount (amount to pay back to rider, 0 for DISCOUNT)
  (HighPrecMoney, HighPrecMoney) -> -- (payment charge, its VAT); itemised as a pair on the invoice
  (HighPrecMoney, HighPrecMoney) ->
  m (Either FinanceError RidePaymentLedgerResult)
createRidePaymentLedger ctx taxRegime gstRates rideFare gstAmount tollFare tollVatAmount parkingCharge parkingChargeVat (airportEntryFee, airportEntryFeeTax) platformFee offerDiscountAmount offerChargesDiscount cashbackPayoutAmount (paymentChargeAmount, paymentChargeVatAmount) (cancellationCharge, cancellationTax) = do
  result <- runFinance ctx $ do
    let (riderSrc, riderDst) =
          if ctx.isOnline
            then (BuyerAsset, OwnerLiability)
            else (BuyerControl, OwnerControl)
        postRiderObligation amt ref = void $ transferPending riderSrc riderDst amt ref
        rideFareGross = rideFare + gstAmount
        rideFareShare = if rideFareGross > 0 then max 0 (rideFareGross - (offerDiscountAmount - FB.chargesDiscountTotal offerChargesDiscount)) / rideFareGross else 1
    postRiderObligation (rideFare * rideFareShare) ridePaymentRefRideFare
    postRiderObligation (gstAmount * rideFareShare) (ridePaymentRefGST taxRegime)
    postRiderObligation (tollFare - fst offerChargesDiscount.toll) ridePaymentRefTollFare
    postRiderObligation (tollVatAmount - snd offerChargesDiscount.toll) (ridePaymentRefTollVAT taxRegime)
    postRiderObligation (parkingCharge - fst offerChargesDiscount.parking) ridePaymentRefParkingCharge
    postRiderObligation (parkingChargeVat - snd offerChargesDiscount.parking) (ridePaymentRefParkingVAT taxRegime)
    postRiderObligation (airportEntryFee - fst offerChargesDiscount.airportEntryFee) ridePaymentRefAirportEntryFee
    postRiderObligation (airportEntryFeeTax - snd offerChargesDiscount.airportEntryFee) (ridePaymentRefAirportEntryFeeTax taxRegime)
    postRiderObligation platformFee ridePaymentRefPlatformFee
    postRiderObligation paymentChargeAmount ridePaymentRefPaymentCharge
    postRiderObligation paymentChargeVatAmount (ridePaymentRefPaymentChargeVAT taxRegime)
    postRiderObligation (cancellationCharge - fst offerChargesDiscount.cancellationFee) ridePaymentRefCancellationFee
    postRiderObligation (cancellationTax - snd offerChargesDiscount.cancellationFee) (ridePaymentRefCancellationGST taxRegime)

    when (offerDiscountAmount > 0) $
      void $ transferPending BuyerExpense BuyerExternal offerDiscountAmount ridePaymentRefOfferDiscount

    when (cashbackPayoutAmount > 0) $
      void $ transferPending BuyerExpense OwnerLiability cashbackPayoutAmount ridePaymentRefCashbackPayout

    invoice $
      buildRidePaymentInvoiceConfig
        ctx
        taxRegime
        gstRates
        rideFare
        gstAmount
        tollFare
        tollVatAmount
        parkingCharge
        parkingChargeVat
        (airportEntryFee, airportEntryFeeTax)
        platformFee
        offerDiscountAmount
        (paymentChargeAmount, paymentChargeVatAmount)
        (cancellationCharge, cancellationTax)
  case result of
    Left err -> do
      logError $ "Failed to create ride payment ledger: " <> show err
      pure $ Left err
    Right (mbInvoiceId, entryIds) ->
      pure $ Right RidePaymentLedgerResult {invoiceId = mbInvoiceId, entryIds}

-- Invoice line item helpers. Callers pass both legacy 'description :: Text'
-- (DB back-compat, hardcoded just like before our refactor) and the new typed
-- 'descriptionType' (used by the new PDF renderer for localization).
mkLineItem :: Text -> LineItemDescription -> HighPrecMoney -> Bool -> ItemType -> Maybe Text -> Maybe InvoiceLineItem
mkLineItem desc descType amt isExt typ groupIdStr
  | amt > 0 = Just InvoiceLineItem {description = desc, descriptionType = Just descType, quantity = 1, unitPrice = amt, lineTotal = amt, isExternalCharge = isExt, groupId = groupIdStr, itemType = Just typ}
  | otherwise = Nothing

-- | Deduction line: positive input amount is rendered as a negative lineTotal
--   so the invoice shows it as a credit reducing the rider's total.
mkDeductionLineItem :: Text -> LineItemDescription -> HighPrecMoney -> Bool -> Maybe InvoiceLineItem
mkDeductionLineItem desc descType amt isExt
  | amt > 0 = Just InvoiceLineItem {description = desc, descriptionType = Just descType, quantity = 1, unitPrice = - amt, lineTotal = - amt, isExternalCharge = isExt, groupId = Nothing, itemType = Just Adjustment}
  | otherwise = Nothing

-- ---------------------------------------------------------------------------
-- 1a. Upsert core ride payment ledger on amount change
-- ---------------------------------------------------------------------------

-- | Outcome of 'upsertCoreRidePaymentLedger'. 'coreEntryIds' is the set of
--   PENDING core entries after the upsert — the caller can pass these
--   directly to 'settleRidePaymentLedger' / debt-settle flows.
data UpsertCoreLedgerResult = UpsertCoreLedgerResult
  { coreEntryIds :: [Id LE.LedgerEntry],
    invoiceId :: Maybe (Id FInvoice.Invoice),
    -- | PENDING cancellation-fee entries (a due carried into this ride's fare). Outside
    --   'coreRidePaymentRefTypes', so callers that settle an explicit id list must include these.
    cancellationEntryIds :: [Id LE.LedgerEntry],
    -- | Whether a fresh 'createRidePaymentLedger' was issued on this call.
    didCreate :: Bool,
    -- | Whether stale PENDING core entries were voided (amount-change recreate).
    didVoidStale :: Bool
  }
  deriving (Show)

-- | Idempotent create-or-recreate of the core rider-obligation ledger entries
--   (RideFare / GST / TollFare / TollVAT / ParkingCharge / ParkingVAT / PlatformFee / OfferDiscount /
--   CashbackPayout) for a ride.
--
--     * No prior core entries → create fresh.
--     * Prior PENDING core entries whose total differs from the new total
--       (rideFare + gstAmount + tollFare + tollVatAmount + platformFee) →
--       void the stale PENDING set (and their invoice, via
--       'voidRidePaymentLedger') and recreate at the new amounts.
--     * Prior core entries but totals match → no-op.
upsertCoreRidePaymentLedger ::
  (BeamFlow.BeamFlow m r, Finance.HasActorInfo m r) =>
  FinanceCtx ->
  Tax.Regime ->
  Maybe GstBreakdown.GstRateBreakup ->
  HighPrecMoney -> -- rideFare (without GST, post-discount)
  HighPrecMoney -> -- gstAmount  (post-discount)
  HighPrecMoney -> -- tollFare   (without VAT)
  HighPrecMoney -> -- tollVatAmount
  HighPrecMoney -> -- parkingCharge (without VAT)
  HighPrecMoney -> -- parkingChargeVat
  (HighPrecMoney, HighPrecMoney) ->
  HighPrecMoney -> -- platformFee
  HighPrecMoney -> -- offerDiscountAmount
  FB.RideTaxRates (HighPrecMoney, HighPrecMoney) -> -- offerChargesDiscount
  Maybe [Text] -> -- fixedPriceIncludedCharges
  HighPrecMoney -> -- cashbackPayoutAmount
  HighPrecMoney -> -- cancellationCharge (a due folded into this ride's fare; 0 when there is none)
  HighPrecMoney -> -- cancellationTax
  (HighPrecMoney, HighPrecMoney) -> -- (payment charge, its VAT)
  m UpsertCoreLedgerResult
upsertCoreRidePaymentLedger ctx taxRegime gstRates rideFare gstAmount tollFare tollVatAmount parkingCharge parkingChargeVat (airportEntryFee, airportEntryFeeTax) platformFee offerDiscountAmount offerChargesDiscount fixedPriceIncludedCharges cashbackPayoutAmount cancellationCharge cancellationTax (paymentChargeAmount, paymentChargeVatAmount) = do
  let rideId = ctx.referenceId
  existingEntries <- findRidePaymentEntries rideId
  let rideInvoiceRefTypes = coreRidePaymentRefTypes <> (ridePaymentRefCancellationFee : map ridePaymentRefCancellationGST taxRegimes)
      coreEntries = filter (\e -> e.referenceType `elem` rideInvoiceRefTypes) existingEntries
      pendingCoreEntries = filter (\e -> e.status == LE.PENDING) coreEntries
      newTotal = max 0 (rideFare + gstAmount - (offerDiscountAmount - FB.chargesDiscountTotal offerChargesDiscount)) + tollFare + tollVatAmount + parkingCharge + parkingChargeVat + airportEntryFee + airportEntryFeeTax + platformFee + paymentChargeAmount + paymentChargeVatAmount + cancellationCharge + cancellationTax - FB.chargesDiscountTotal offerChargesDiscount
      -- Exclude subsidy-absorbed entries (OfferDiscount /
      -- CashbackPayout) from the staleness total comparison: they don't
      -- participate in the rider-obligation suspense and change independently.
      pendingRiderObligationEntries =
        filter
          (\e -> e.referenceType `notElem` [ridePaymentRefOfferDiscount, ridePaymentRefCashbackPayout])
          pendingCoreEntries
      oldTotal = sum $ map (.amount) pendingRiderObligationEntries
      -- A fixed price holds the rider's total at the price whatever the final fare, so a fare change shows only in the discount.
      oldOfferDiscount = sum [e.amount | e <- pendingCoreEntries, e.referenceType == ridePaymentRefOfferDiscount]
      -- Ledger amounts pass through a Double, so the stored discount is compared to the paisa.
      fixedPriceDiscountChanged = isJust fixedPriceIncludedCharges && abs (oldOfferDiscount - offerDiscountAmount) >= 0.01
      doCreate = do
        result <-
          createRidePaymentLedger
            ctx
            taxRegime
            gstRates
            rideFare
            gstAmount
            tollFare
            tollVatAmount
            parkingCharge
            parkingChargeVat
            (airportEntryFee, airportEntryFeeTax)
            platformFee
            offerDiscountAmount
            offerChargesDiscount
            cashbackPayoutAmount
            (paymentChargeAmount, paymentChargeVatAmount)
            (cancellationCharge, cancellationTax)
        case result of
          Right res -> pure (res.entryIds, res.invoiceId)
          Left err -> do
            logError $ "Failed to create core ride payment ledger for " <> rideId <> ": " <> show err
            pure ([], Nothing)
  coreResult <-
    if null coreEntries
      then do
        if newTotal > 0
          then do
            (newIds, mbInv) <- doCreate
            logInfo $ "Created PENDING core ride payment ledger entries for ride: " <> rideId
            pure UpsertCoreLedgerResult {coreEntryIds = newIds, invoiceId = mbInv, cancellationEntryIds = [], didCreate = True, didVoidStale = False}
          else do
            logInfo $ "Core ride payment total is zero, skipping create for ride: " <> rideId
            pure UpsertCoreLedgerResult {coreEntryIds = [], invoiceId = Nothing, cancellationEntryIds = [], didCreate = False, didVoidStale = False}
      else
        if not (null pendingCoreEntries) && (newTotal /= oldTotal || fixedPriceDiscountChanged)
          then do
            let staleIds = map (.id) pendingCoreEntries
            voidRidePaymentLedger staleIds
            voidRideInvoice rideId
            logInfo $
              "Voided " <> show (length staleIds) <> " stale PENDING core entries (old="
                <> show oldTotal
                <> " new="
                <> show newTotal
                <> ") for ride: "
                <> rideId
            if newTotal > 0
              then do
                (newIds, mbInv) <- doCreate
                pure UpsertCoreLedgerResult {coreEntryIds = newIds, invoiceId = mbInv, cancellationEntryIds = [], didCreate = True, didVoidStale = True}
              else do
                logInfo $ "Core ride payment total is zero, skipping create after void for ride: " <> rideId
                pure UpsertCoreLedgerResult {coreEntryIds = [], invoiceId = Nothing, cancellationEntryIds = [], didCreate = False, didVoidStale = True}
          else do
            logInfo $ "Core ride payment ledger already up to date for ride: " <> rideId
            pure
              UpsertCoreLedgerResult
                { coreEntryIds = map (.id) pendingCoreEntries,
                  invoiceId = Nothing,
                  cancellationEntryIds = [],
                  didCreate = False,
                  didVoidStale = False
                }
  pure coreResult

-- ---------------------------------------------------------------------------
-- 1b. Create SETTLED ledger entries for fully discounted rides (amount = 0)
-- ---------------------------------------------------------------------------

-- | Create ledger entries for a fully discounted ride (100% offer covers fare).
--   Thin wrapper over 'createRidePaymentLedger' + 'settleRidePaymentLedger':
--   create PENDING entries as usual, then immediately settle them so the
--   ledger ends in the captured state with no outstanding rider obligation.
createFullyDiscountedRidePaymentLedger ::
  ( BeamFlow.BeamFlow m r,
    Finance.HasActorInfo m r,
    SchedulerFlow r,
    HasField "blackListedJobs" r [Text]
  ) =>
  FinanceCtx ->
  Tax.Regime ->
  Maybe GstBreakdown.GstRateBreakup ->
  HighPrecMoney -> -- rideFare (post-discount, from the ledger info — 0 for the fully-discounted portion)
  HighPrecMoney -> -- gstAmount (post-discount)
  HighPrecMoney -> -- tollFare
  HighPrecMoney -> -- tollVatAmount
  HighPrecMoney -> -- parkingCharge
  HighPrecMoney -> -- parkingChargeVat
  (HighPrecMoney, HighPrecMoney) ->
  HighPrecMoney -> -- platformFee
  HighPrecMoney -> -- offerDiscountAmount (the full clamped gross discount)
  (HighPrecMoney, HighPrecMoney) -> -- (payment charge, its VAT)
  (HighPrecMoney, HighPrecMoney) ->
  m (Either FinanceError RidePaymentLedgerResult)
createFullyDiscountedRidePaymentLedger ctx taxRegime gstRates rideFare gstAmount tollFare tollVatAmount parkingCharge parkingChargeVat (airportEntryFee, airportEntryFeeTax) platformFee offerDiscountAmount (paymentChargeAmount, paymentChargeVatAmount) (cancellationCharge, cancellationTax) = do
  -- The PENDING estimate entries written at assignment are the same legs at other amounts: void them (and
  -- their invoice) first, as 'upsertCoreRidePaymentLedger' does, so the final legs can be posted.
  existingEntries <- findRidePaymentEntries ctx.referenceId
  let staleIds = map (.id) $ filter (\e -> e.referenceType `elem` coreRidePaymentRefTypes && e.status == LE.PENDING) existingEntries
  unless (null staleIds) $ do
    voidRidePaymentLedger staleIds
    voidRideInvoice ctx.referenceId
    logInfo $ "Voided " <> show (length staleIds) <> " PENDING core entries before the fully discounted ledger for ride: " <> ctx.referenceId
  createResult <-
    createRidePaymentLedger
      ctx
      taxRegime
      gstRates
      rideFare
      gstAmount
      tollFare
      tollVatAmount
      parkingCharge
      parkingChargeVat
      (airportEntryFee, airportEntryFeeTax)
      platformFee
      offerDiscountAmount
      (pure (0, 0)) -- no charges outside the ride fare are discounted here
      0 -- cashback doesn't apply to fully-discounted flow
      (paymentChargeAmount, paymentChargeVatAmount)
      (cancellationCharge, cancellationTax)
  case createResult of
    Left err -> pure $ Left err
    Right res -> do
      settleResult <- settleRidePaymentLedger ctx res.entryIds settledReasonRidePayment
      case settleResult of
        Left err -> do
          logError $ "Failed to settle fully discounted ride payment ledger: " <> show err
          pure $ Left err
        Right _ -> do
          whenJust res.invoiceId $ \invoiceId -> do
            FInvoiceService.updateInvoiceStatus invoiceId FInvoice.Paid
            SInvoiceEmailSchedule.scheduleInvoiceEmail (Id ctx.merchantId) (Id ctx.merchantOpCityId) (Id ctx.referenceId) DET.RIDE_INVOICE Nothing
          logInfo "Created + settled ledger for fully discounted ride (offer covers 100%)"
          pure $ Right res

-- | Reference types that carry real rider → BPP cash movement.
--   On online settle they take a 2-leg capture pattern (clear A/R + drain
--   Control to External). On cash settle they are mark-only.
riderObligationRefTypes :: [Text]
riderObligationRefTypes =
  [ ridePaymentRefRideFare,
    ridePaymentRefTollFare,
    ridePaymentRefParkingCharge,
    ridePaymentRefAirportEntryFee,
    ridePaymentRefPlatformFee,
    ridePaymentRefPaymentCharge,
    ridePaymentRefTip,
    ridePaymentRefCancellationFee
  ]
    <> concatMap (\taxRef -> map taxRef taxRegimes) [ridePaymentRefGST, ridePaymentRefTollVAT, ridePaymentRefParkingVAT, ridePaymentRefAirportEntryFeeTax, ridePaymentRefPaymentChargeVAT, ridePaymentRefCancellationGST]

-- ---------------------------------------------------------------------------
-- 2. Settle ledger entries after payment capture success
-- ---------------------------------------------------------------------------

-- | Settle PENDING entries after payment capture success.
--   Flips each entry to SETTLED (posting its accrual balance delta), then
--   posts the capture-side legs. For rider-obligation entries
--   ('riderObligationRefTypes') the three-leg pattern applies: cash-in clears
--   A/R, then a pass-through leg clears the rider suspense to external.
--
--   Invoice is NOT created here — it is created (and linked) inside
--   'createRidePaymentLedger' and voided together with the ledger entries
--   in 'voidRidePaymentLedger'.
settleRidePaymentLedger ::
  (BeamFlow.BeamFlow m r, Finance.HasActorInfo m r) =>
  FinanceCtx ->
  [Id LE.LedgerEntry] -> -- entry IDs from createRidePaymentLedger
  Text -> -- settlement reason
  m (Either FinanceError ())
settleRidePaymentLedger ctx entryIds settledReason = do
  entryDetails <- forM entryIds $ \entryId -> do
    mbEntry <- getEntry entryId
    settleEntry entryId
    pure mbEntry
  let settledEntries = catMaybes entryDetails
      isOnline = ctx.isOnline
  logInfo $
    "Settled " <> show (length settledEntries) <> " ride payment ledger entries, reason: "
      <> settledReason
      <> ", isOnline="
      <> show isOnline
  result <- runFinance ctx $
    forM_ settledEntries $ \entry ->
      when (entry.referenceType `elem` riderObligationRefTypes && isOnline) $ do
        transfer_ BuyerExternal BuyerAsset entry.amount entry.referenceType
        transfer_ OwnerLiability BuyerExternal entry.amount entry.referenceType
  case result of
    Left err -> do
      logError $ "Failed to post settlement capture legs: " <> show err
      pure $ Left err
    Right _ -> pure $ Right ()

-- | Post and settle ONLY the cashback-payout accrual leg
--   (BuyerExpense → OwnerLiability, ref 'ridePaymentRefCashbackPayout'),
--   leaving it in the same SETTLED / settlementStatus=NULL state that ride
--   completion produces. This is the state the ExecuteCashRideCashbackPayout
--   job looks for (settled + unsettled-settlementStatus). Used by the
--   dashboard payout-offer sync to backfill the cashback entry so the payout
--   job has something to drain. No-op when the amount is non-positive.
createSettledCashbackPayoutLeg ::
  (BeamFlow.BeamFlow m r, Finance.HasActorInfo m r) =>
  FinanceCtx ->
  HighPrecMoney ->
  m ()
createSettledCashbackPayoutLeg ctx cashbackPayoutAmount =
  when (cashbackPayoutAmount > 0) $ do
    result <- runFinance ctx $ void $ transferPending BuyerExpense OwnerLiability cashbackPayoutAmount ridePaymentRefCashbackPayout
    case result of
      Left err -> logError $ "Failed to create cashback payout ledger leg for " <> ctx.referenceId <> ": " <> show err
      Right (_, entryIds) -> do
        settleResult <- settleRidePaymentLedger ctx entryIds settledReasonRidePayment
        case settleResult of
          Right () -> logInfo $ "Settled cashback payout ledger leg for ride: " <> ctx.referenceId
          Left err -> logError $ "Cashback payout ledger leg settle failed for " <> ctx.referenceId <> ": " <> show err

-- ---------------------------------------------------------------------------
-- Wallet account / payout-eligibility helpers
-- ---------------------------------------------------------------------------

getWalletAccountByOwner ::
  (BeamFlow.BeamFlow m r) =>
  CounterpartyType ->
  Text ->
  m (Maybe Account)
getWalletAccountByOwner counterpartyType ownerId =
  findAccountsByCounterparty (Just counterpartyType) (Just ownerId) Liability

getWalletBalanceByOwner ::
  (BeamFlow.BeamFlow m r) =>
  CounterpartyType ->
  Text ->
  m (Maybe HighPrecMoney)
getWalletBalanceByOwner counterpartyType ownerId = do
  mbAcc <- getWalletAccountByOwner counterpartyType ownerId
  pure $ mbAcc <&> (.balance)

-- | Returns the wallet balance and the redeemable ledger entries (see
--   Note [Redeemable payout calculation] in finance-kernel; cashback has no cut-off,
--   so everything unsettled up to now is redeemable) paired with their net effect
--   on this account's balance.
--   When the wallet balance no longer covers the unsettled net (accruals already
--   parked in OwnerPayoutLiability by an in-flight payout) no entries are returned.
getPayoutEligibilityData ::
  (BeamFlow.BeamFlow m r, MonadFlow m) =>
  CounterpartyType ->
  Id DMOC.MerchantOperatingCity -> -- the city the payout is made for: its class config applies
  Id Domain.Types.Person.Person ->
  m (HighPrecMoney, [(LE.LedgerEntry, HighPrecMoney)])
getPayoutEligibilityData counterparty merchantOperatingCityId personId = do
  mbAccount <- getWalletAccountByOwner counterparty personId.getId
  case mbAccount of
    Nothing -> pure (0, [])
    Just walletAccount -> do
      -- The kernel breakdown resolves cutoff policy internally (rider classes have
      -- none, so everything unsettled up to now is redeemable) — this wrapper only
      -- adds the per-entry net view cashback needs.
      breakdown <- FinanceBalance.getBalanceBreakdown merchantOperatingCityId.getId walletAccount []
      let unsettledEntries = breakdown.redeemableEntries
          entriesWithNet = map (\e -> (e, Lib.Finance.Ledger.Service.entryNetForAccount walletAccount.id e)) unsettledEntries
          totalNet = sum (map snd entriesWithNet)
      when (walletAccount.balance < totalNet) $ do
        logError $
          "Wallet balance less than net amount for person: " <> personId.getId
            <> " wallet balance: "
            <> show walletAccount.balance
            <> " unsettled entries net amount: "
            <> show totalNet
            <> " unsettled entries: "
            <> show (map (\e -> (e.id, e.amount)) unsettledEntries)
      pure (walletAccount.balance, entriesWithNet)

cashbackPayoutLedgerRefs :: PayoutLedgerRefs
cashbackPayoutLedgerRefs =
  PayoutLedgerRefs
    { holdReferenceType = ridePaymentRefCashbackPayoutTransfer,
      settlementReferenceType = ridePaymentRefCashbackPayoutSettlement,
      settlementToRole = BuyerExternal
    }

referralAwardPayoutLedgerRefs :: PayoutLedgerRefs
referralAwardPayoutLedgerRefs =
  PayoutLedgerRefs
    { holdReferenceType = ridePaymentRefReferralAwardPayout,
      settlementReferenceType = ridePaymentRefReferralAwardPayoutSettlement,
      settlementToRole = BuyerExternal
    }

metroCashbackPayoutLedgerRefs :: PayoutLedgerRefs
metroCashbackPayoutLedgerRefs =
  PayoutLedgerRefs
    { holdReferenceType = ridePaymentRefMetroCashbackPayout,
      settlementReferenceType = ridePaymentRefMetroCashbackPayoutSettlement,
      settlementToRole = BuyerExternal
    }

-- | Post and settle an award accrual leg (BuyerExpense → OwnerLiability under the given
--   reference type) and return its entry ids, so the caller can hand them to the kernel
--   transfer as covered entries. Generalises 'createSettledCashbackPayoutLeg' for the
--   referral / metro award flows; those awards previously moved money with no ledger at all.
createSettledAwardAccrualLeg ::
  (BeamFlow.BeamFlow m r, Finance.HasActorInfo m r) =>
  FinanceCtx ->
  HighPrecMoney ->
  Text -> -- accrual reference type
  m (Either FinanceError [Id LE.LedgerEntry])
createSettledAwardAccrualLeg ctx awardAmount accrualRefType
  | awardAmount <= 0 = pure (Right [])
  | otherwise = do
    result <- runFinance ctx $ void $ transferPending BuyerExpense OwnerLiability awardAmount accrualRefType
    case result of
      Left err -> pure (Left err)
      Right (_, entryIds) ->
        settleRidePaymentLedger ctx entryIds settledReasonRidePayment <&> \case
          Left err -> Left err
          Right () -> Right entryIds

-- | Build the canonical 'InvoiceConfig' for a rider ride-payment invoice.
--   Reuses the same line-item layout that createRidePaymentLedger used when
--   it owned invoice creation, so callers at settle time get identical output.
buildRidePaymentInvoiceConfig ::
  FinanceCtx ->
  Tax.Regime ->
  Maybe GstBreakdown.GstRateBreakup ->
  HighPrecMoney -> -- rideFare (post-discount)
  HighPrecMoney -> -- gstAmount
  HighPrecMoney -> -- tollFare
  HighPrecMoney -> -- tollVatAmount
  HighPrecMoney -> -- parkingCharge
  HighPrecMoney -> -- parkingChargeVat
  (HighPrecMoney, HighPrecMoney) ->
  HighPrecMoney -> -- platformFee
  HighPrecMoney -> -- offerDiscountAmount (rendered as its own deduction line)
  (HighPrecMoney, HighPrecMoney) -> -- (payment charge, its VAT), itemised as a pair
  (HighPrecMoney, HighPrecMoney) ->
  InvoiceConfig
buildRidePaymentInvoiceConfig ctx taxRegime gstRates rideFare taxAmount tollFare tollTaxAmount parkingCharge parkingChargeTax (airportEntryFee, airportEntryFeeTax) platformFee offerDiscountAmount (paymentChargeAmount, paymentChargeTax) (cancellationCharge, cancellationTax) =
  -- The main table shows the FULL pre-discount fare and its full VAT; the discount is a
  -- separate negative Adjustment below the total.
  let preDiscountTax = taxAmount
      preDiscountFareLine = rideFare + platformFee
   in InvoiceConfig
        { invoiceType = Ride,
          issuedToType = DInvType.RIDER,
          issuedToId = ctx.counterpartyId,
          issuedToName = ctx.issuedToName,
          issuedToAddress = ctx.fromLocationAddress,
          issuedById = Nothing,
          referenceId = Just ctx.referenceId,
          lineItems =
            catMaybes
              [ mkLineItem "Ride Fare" RideFare preDiscountFareLine False Fare (Just "g-ride"),
                mkLineItem "Ride Tax" RideTax preDiscountTax False Tax (Just "g-ride"),
                mkLineItem "Toll Charges" TollFare tollFare True Fare (Just "g-toll"),
                mkLineItem "Toll Charges Tax" TollTax tollTaxAmount True Tax (Just "g-toll"),
                mkLineItem "Parking Charges" ParkingCharges parkingCharge True Fare (Just "g-parking"),
                mkLineItem "Parking Charges Tax" ParkingChargesTax parkingChargeTax True Tax (Just "g-parking"),
                mkLineItem "Airport Entry Fee" AirportEntryFeeCharge airportEntryFee True Fare (Just "g-airport"),
                mkLineItem "Airport Entry Fee Tax" AirportEntryFeeChargeTax airportEntryFeeTax True Tax (Just "g-airport"),
                mkLineItem "Customer Cancellation Fee" CustomerCancellationFee cancellationCharge False Fare (Just "g-cancel"),
                mkLineItem "Customer Cancellation Fee Tax" (if taxRegime == Tax.VAT then CancellationFeeVat else GstOnCancellationFee) cancellationTax False Tax (Just "g-cancel"),
                mkLineItem "Payment Charge" PaymentCharge paymentChargeAmount False Fare (Just "g-payment"),
                mkLineItem "Payment Charge VAT" PaymentChargeTax paymentChargeTax False Tax (Just "g-payment"),
                mkDeductionLineItem "Discount" OfferDiscount offerDiscountAmount False
              ],
          gstBreakdown = invoiceGstBreakdown taxRegime gstRates (preDiscountTax + tollTaxAmount + parkingChargeTax + airportEntryFeeTax + cancellationTax + paymentChargeTax),
          isVat = taxRegime == Tax.VAT,
          issuedToTaxNo = Nothing,
          issuedByTaxNo = Nothing,
          paymentMode = Just $ if ctx.isOnline then "ONLINE" else "CASH",
          periodStart = Nothing,
          periodEnd = Nothing
        }

-- ---------------------------------------------------------------------------
-- 3. Void ledger entries when payment intent is cancelled
-- ---------------------------------------------------------------------------

-- | Void all PENDING ledger entries and any invoice linked to them.
--   Used when payment is cancelled or when the fare is recomputed and we
--   recreate the ledger — stale invoices from the previous attempt must
--   also be marked VOIDED so dashboards / lookups don't surface them.
voidRidePaymentLedger ::
  (BeamFlow.BeamFlow m r, MonadFlow m, Finance.HasActorInfo m r) =>
  [Id LE.LedgerEntry] ->
  m ()
voidRidePaymentLedger entryIds = do
  -- Collect linked invoice IDs BEFORE voiding the entries, in case
  -- voiding cascades or otherwise disrupts the link lookup.
  actorInfo <- asks (.actorInfo)
  mbInvoices <- forM entryIds $ \entryId -> FInvoiceService.getInvoiceForEntry entryId
  let uniqueInvoiceIds = List.nub [inv.id | Just inv <- mbInvoices]
  forM_ entryIds $ \entryId ->
    voidEntry entryId "PaymentIntentCancelled"
  forM_ uniqueInvoiceIds $ \invId ->
    QInvoice.updateStatus FInvoice.Voided (Just actorInfo.actorType) actorInfo.actorId invId
  logInfo $
    "Voided " <> show (length entryIds) <> " ride payment ledger entries and "
      <> show (length uniqueInvoiceIds)
      <> " linked invoice(s)"

-- | Void cancellation fee ledger entries + mark invoice Voided.
--   Use only when there is genuinely no debt (e.g. zero effective amount).

-- | Mark cancellation fee invoice as Paid after successful Stripe capture.
markCancellationFeeInvoicePaid ::
  (BeamFlow.BeamFlow m r, Finance.HasActorInfo m r) =>
  Maybe (Id FInvoice.Invoice) ->
  m Bool
markCancellationFeeInvoicePaid mbInvoiceId = case mbInvoiceId of
  Nothing -> pure False
  Just invoiceId -> do
    mbInvoice <- QInvoice.findById invoiceId
    FInvoiceService.updateInvoiceStatus invoiceId FInvoice.Paid
    logInfo $ "Marked cancellation fee invoice as Paid: " <> invoiceId.getId
    pure $ maybe False (\inv -> inv.status `elem` [FInvoice.Draft, FInvoice.Issued]) mbInvoice

-- | Find and cancel the Ride invoice linked to a rideId (called when ride intent is cancelled).
voidRideInvoice ::
  (BeamFlow.BeamFlow m r, Finance.HasActorInfo m r) =>
  Text -> -- rideId
  m ()
voidRideInvoice rideId = do
  rideEntries <- findRidePaymentEntries rideId
  logDebug $ "[voidRideInvoice] rideId=" <> rideId <> " found " <> show (length rideEntries) <> " entries"
  let rideFareEntry = find (\e -> e.referenceType == ridePaymentRefRideFare) rideEntries
  case rideFareEntry of
    Nothing -> logDebug $ "[voidRideInvoice] No RideFare entry found for rideId=" <> rideId
    Just entry -> do
      logDebug $ "[voidRideInvoice] Found RideFare entry id=" <> entry.id.getId <> " status=" <> show entry.status
      mbInvoice <- FInvoiceService.getInvoiceForEntry entry.id
      case mbInvoice of
        Nothing -> logDebug $ "[voidRideInvoice] No invoice link found for entry id=" <> entry.id.getId
        Just inv -> do
          FInvoiceService.updateInvoiceStatus inv.id FInvoice.Cancelled
          logInfo $ "[voidRideInvoice] Cancelled Ride invoice " <> inv.id.getId <> " for rideId=" <> rideId

-- | Void all unsettled ledger entries for a ride then cancel the ride invoice.
--   Single call-site for any cancellation path (cash or online, with or without fee).
voidRidePaymentEntriesAndInvoice ::
  (BeamFlow.BeamFlow m r, Finance.HasActorInfo m r) =>
  Text -> -- rideId
  m ()
voidRidePaymentEntriesAndInvoice rideId = do
  pendingEntries <- findUnsettledRidePaymentEntries rideId
  unless (null pendingEntries) $ do
    voidRidePaymentLedger (map (.id) pendingEntries)
    logInfo $ "Voided " <> show (length pendingEntries) <> " pending ledger entries for cancelled ride: " <> rideId
  voidRideInvoice rideId

-- | Mark the Ride invoice as Paid after successful payment capture.
markRideInvoicePaid ::
  (BeamFlow.BeamFlow m r, Finance.HasActorInfo m r) =>
  Text -> -- rideId
  m [DInvType.InvoiceType]
markRideInvoicePaid rideId = do
  rideEntries <- findRidePaymentEntries rideId
  -- Close the Ride invoice and, when a cancellation fee was also collected on this ride
  -- (its own intent, a dues payment, or a later ride's fare), the RideCancellation invoice —
  -- both settle through the same capture, so one commonised pass handles them.
  fmap catMaybes . forM [ridePaymentRefRideFare, ridePaymentRefCancellationFee] $ \refType -> do
    let settledEntry = find (\e -> e.referenceType == refType && e.status == LE.SETTLED) rideEntries
    mbInvoice <- maybe (pure Nothing) (FInvoiceService.getInvoiceForEntry . (.id)) settledEntry
    case mbInvoice of
      Nothing -> pure Nothing
      Just inv -> do
        FInvoiceService.updateInvoiceStatus inv.id FInvoice.Paid
        logInfo $ "Marked invoice " <> inv.id.getId <> " (" <> refType <> ") as Paid for rideId: " <> rideId
        pure $ if inv.status `elem` [FInvoice.Draft, FInvoice.Issued] then Just inv.invoiceType else Nothing

-- | Mark the Ride invoice as Issued when capture fails (entries now DUE for collection).
markRideInvoiceIssued ::
  (BeamFlow.BeamFlow m r, Finance.HasActorInfo m r) =>
  Text -> -- rideId
  m ()
markRideInvoiceIssued rideId = do
  rideEntries <- findRidePaymentEntries rideId
  let dueEntry = find (\e -> e.referenceType == ridePaymentRefRideFare && e.status == LE.DUE) rideEntries
  whenJust dueEntry $ \entry -> do
    mbInvoice <- FInvoiceService.getInvoiceForEntry entry.id
    whenJust mbInvoice $ \inv -> do
      FInvoiceService.updateInvoiceStatus inv.id FInvoice.Issued
      logInfo $ "Marked Ride invoice as Issued (DUE) for rideId: " <> rideId

-- ---------------------------------------------------------------------------
-- 4. Tip ledger entries
-- ---------------------------------------------------------------------------

-- | Create PENDING tip ledger entries.
--   Accrual only: Asset(BUYER) → Liability(RIDER) in PENDING state.
--   Capture-side legs happen in settleRidePaymentLedger when chargePaymentIntent
--   succeeds. Tip is a pure pass-through to the driver — no BAP commission.
createTipLedger ::
  (BeamFlow.BeamFlow m r, Finance.HasActorInfo m r) =>
  FinanceCtx ->
  HighPrecMoney -> -- tipAmount
  m (Either FinanceError [Id LE.LedgerEntry])
createTipLedger ctx tipAmount = do
  result <- runFinance ctx $ do
    transferPending BuyerAsset OwnerLiability tipAmount ridePaymentRefTip
  case result of
    Left err -> do
      logError $ "Failed to create tip ledger: " <> show err
      pure $ Left err
    Right (_, entryIds) -> pure $ Right entryIds

-- ---------------------------------------------------------------------------
-- 5. Refund ledger entries
-- ---------------------------------------------------------------------------
--
-- Per refund_request (per-component refTypes RideFareRefund/TollRefund/ParkingRefund + VAT,
-- ref = rideId, entityReference = (RefundRequest, refundRequestId)):
-- raise → pending OwnerExpense→BuyerControl legs; success → settle them + post the kernel
-- reversal (BuyerControl→OwnerExpense) so BAP nets to zero (pass-through); failure → void them.
-- VOIDED legs are ignored by dedup/guards (so a retry re-raises); "done" = a SETTLED leg.

-- | Every entry of one refund request: its legs plus the reversals that zero them out.
getRefundRequestLegsWithReversals ::
  (BeamFlow.BeamFlow m r) =>
  Id DRefundRequest.RefundRequest ->
  m [LE.LedgerEntry]
getRefundRequestLegsWithReversals refundRequestId =
  Lib.Finance.Ledger.Service.getEntriesByEntityReference LE.RefundRequest refundRequestId.getId

-- | The legs of one refund request, at whatever status they hold (PENDING when raised, SETTLED
--   on success, VOIDED on failure); the reversals that zero them out are excluded.
getRefundRequestLegs ::
  (BeamFlow.BeamFlow m r) =>
  Id DRefundRequest.RefundRequest ->
  m [LE.LedgerEntry]
getRefundRequestLegs refundRequestId =
  filter (isNothing . (.reversalOf)) <$> getRefundRequestLegsWithReversals refundRequestId

-- | Per-component refund split (BAP). One base + one VAT leg per refunded component.
data RefundComponentSplit = RefundComponentSplit
  { component :: DFareBreakup.RefundFareComponent,
    fareAmount :: HighPrecMoney,
    vatAmount :: HighPrecMoney,
    refundShare :: HighPrecMoney
  }
  deriving (Show)

refundDiscountRecovery :: [RefundComponentSplit] -> [LE.LedgerEntry] -> HighPrecMoney
refundDiscountRecovery splits rideEntries =
  platformFundedDiscount * sum [s.refundShare | s <- splits, s.component == DFareBreakup.RIDE_FARE]
  where
    riderAccounts = concat [[e.fromAccountId, e.toAccountId] | e <- rideEntries, e.referenceType `elem` riderObligationRefTypes]
    platformFundedDiscount = sum [e.amount | e <- rideEntries, e.referenceType == ridePaymentRefOfferDiscount, e.status == LE.SETTLED, e.fromAccountId `notElem` riderAccounts]

-- | (base refType, VAT refType) for a refunded component.
refundRefTypesForComponent :: Tax.Regime -> DFareBreakup.RefundFareComponent -> (Text, Text)
refundRefTypesForComponent taxRegime = \case
  DFareBreakup.RIDE_FARE -> (ridePaymentRefRideFareRefund, ridePaymentRefRideFareRefundVAT taxRegime)
  DFareBreakup.TOLL -> (ridePaymentRefTollRefund, ridePaymentRefTollRefundVAT taxRegime)
  DFareBreakup.PARKING -> (ridePaymentRefParkingRefund, ridePaymentRefParkingRefundVAT taxRegime)
  DFareBreakup.CANCELLATION_FEE -> (ridePaymentRefCancellationFeeRefund, ridePaymentRefCancellationFeeRefundVAT taxRegime)

-- | Every per-component refund leg refType (base + VAT for each 'FareComponent'). Used to find
--   every refund leg for a ride (dedup / settle / void / cap-check) — a component missing here is
--   invisible to the cap check, so it must list all of them.
refundLegRefTypes :: [Text]
refundLegRefTypes =
  [ ridePaymentRefRideFareRefund,
    ridePaymentRefTollRefund,
    ridePaymentRefParkingRefund,
    ridePaymentRefCancellationFeeRefund
  ]
    <> concatMap (\taxRef -> map taxRef taxRegimes) [ridePaymentRefRideFareRefundVAT, ridePaymentRefTollRefundVAT, ridePaymentRefParkingRefundVAT, ridePaymentRefCancellationFeeRefundVAT]

getRefundLegEntries :: (BeamFlow.BeamFlow m r) => Text -> m [LE.LedgerEntry]
getRefundLegEntries rideId = concat <$> mapM (`getEntriesByReference` rideId) refundLegRefTypes

-- | Total SETTLED refund amount for a ride for one component (base + VAT legs) — the
--   ledger-driven "already refunded" that the per-component cap check compares against.
getSettledRefundByComponent :: (BeamFlow.BeamFlow m r) => Text -> DFareBreakup.RefundFareComponent -> m HighPrecMoney
getSettledRefundByComponent rideId component = do
  entries <- getRefundLegEntries rideId
  pure $ settledRefundByComponent entries component

-- | Pure part of 'getSettledRefundByComponent' — sums the SETTLED base+VAT legs for one
--   component from pre-fetched entries, so per-component checks can share a single fetch.
--   Zero-out reversal legs (reversalOf set) share the refType and must not double the sum.
settledRefundByComponent :: [LE.LedgerEntry] -> DFareBreakup.RefundFareComponent -> HighPrecMoney
settledRefundByComponent entries component =
  let refs = concatMap (\taxRegime -> let (baseRef, vatRef) = refundRefTypesForComponent taxRegime component in [baseRef, vatRef]) taxRegimes
   in sum [e.amount | e <- entries, e.status == LE.SETTLED, e.referenceType `elem` refs, isNothing e.reversalOf]

createRefundRaisedLedger ::
  (BeamFlow.BeamFlow m r, MonadFlow m, Finance.HasActorInfo m r) =>
  FinanceCtx ->
  Tax.Regime ->
  Id DRefundRequest.RefundRequest ->
  [RefundComponentSplit] -> -- per-component split (always present; caller throws on no breakup)
  HighPrecMoney ->
  m (Either FinanceError [Id LE.LedgerEntry])
createRefundRaisedLedger ctx taxRegime refundRequestId splits discountRecovery = do
  existing <- getRefundRequestLegs refundRequestId
  -- Skip VOIDED legs so a retry re-raises a fresh pending leg; a live leg de-dups a re-fire.
  case List.find (\e -> e.status /= LE.VOIDED) existing of
    Just e -> do
      logInfo $ "Refund APPROVED ledger already written for refundRequest " <> refundRequestId.getId
      pure $ Right [e.id]
    Nothing -> do
      result <-
        runFinance ctx {FinanceM.entityReferenceId = Just refundRequestId.getId, FinanceM.entityReferenceType = Just LE.RefundRequest} $ do
          forM_ splits $ \s -> do
            let (baseRef, vatRef) = refundRefTypesForComponent taxRegime s.component
            void $ transferPending OwnerExpense BuyerControl s.fareAmount baseRef
            void $ transferPending OwnerExpense BuyerControl s.vatAmount vatRef
          when (discountRecovery > 0) $
            void $ transferPending BuyerExternal BuyerExpense discountRecovery ridePaymentRefOfferDiscount
      case result of
        Left err -> do
          logError $ "Failed to create refund APPROVED ledger: " <> show err
          pure $ Left err
        Right (_, entryIds) -> pure $ Right entryIds

createRefundSucceededLedger ::
  (BeamFlow.BeamFlow m r, MonadFlow m, Finance.HasActorInfo m r) =>
  Id DRefundRequest.RefundRequest ->
  m (Either FinanceError [Id LE.LedgerEntry])
createRefundSucceededLedger refundRequestId = do
  (reversals, legs) <- List.partition (isJust . (.reversalOf)) <$> getRefundRequestLegsWithReversals refundRequestId
  let pendingLegs = filter (\e -> e.status == LE.PENDING) legs
      hasReversal e = any (\r -> r.reversalOf == Just e.id) reversals
  -- BAP is a pass-through, so each settled leg is zeroed out by a reversal (BuyerControl →
  -- OwnerExpense, same refType). Runs on every REFUNDED delivery — the hooks re-deliver, and a crash
  -- between the settle and the reversal must heal — so both halves have to tolerate a re-run:
  -- pendingLegs is PENDING-only, and hasReversal is what stops a re-run from reversing a leg twice
  -- (as createReversal writes a fresh row on every call; it does not dedup, so doing it this way).
  forM_ pendingLegs $ \e -> Lib.Finance.Ledger.Service.settleEntry e.id
  forM_ (filter (\e -> e.status /= LE.VOIDED && e.referenceType `elem` refundLegRefTypes && not (hasReversal e)) legs) $ \e ->
    Lib.Finance.Ledger.Service.createReversal e.id "RefundSucceededZeroOut" >>= \case
      Left err -> logError $ "Refund zero-out reversal failed for leg " <> e.id.getId <> ": " <> show err
      Right _ -> pure ()
  pure $ Right (map (\e -> e.id) legs)

-- | True once this refund's APPROVED leg is SETTLED — the "success already done" signal that
--   gates the one-shot REFUNDED side-effects (invoice, BPP call) against hook re-fires. The
--   settle+zero-out itself is NOT gated on this (it self-heals in case of mid crash before reversal; see createRefundSucceededLedger).
refundSucceededAlreadyRecorded ::
  (BeamFlow.BeamFlow m r) =>
  Id DRefundRequest.RefundRequest ->
  m Bool
refundSucceededAlreadyRecorded refundRequestId = do
  existing <- getRefundRequestLegs refundRequestId
  pure $ any (\e -> e.status == LE.SETTLED) existing

-- | On FAILED, void this refund's pending APPROVED leg(s) — the raised obligation never
--   materialized. Only PENDING legs → idempotent.
voidRefundRaisedLedger ::
  (BeamFlow.BeamFlow m r, Finance.HasActorInfo m r) =>
  Id DRefundRequest.RefundRequest ->
  m ()
voidRefundRaisedLedger refundRequestId = do
  existing <- getRefundRequestLegs refundRequestId
  let pendingApproved = filter (\e -> e.status == LE.PENDING) existing
  forM_ pendingApproved $ \e -> Lib.Finance.Ledger.Service.voidEntry e.id "RefundFailed"

-- | Create PENDING Leg-1 ledger entries + RideCancellation invoice for a
--   cancellation fee. Call 'markCancellationFeeInvoicePaid' on success or
--   'voidCancellationFeeLedger' / 'markDueCancellationFeeLedger' on failure.
createPendingCancellationFeeLedger ::
  (BeamFlow.BeamFlow m r, Finance.HasActorInfo m r) =>
  FinanceCtx ->
  Tax.Regime ->
  Maybe GstBreakdown.GstRateBreakup ->
  HighPrecMoney -> -- cancellationFee (without GST)
  HighPrecMoney -> -- cancellationGST
  (HighPrecMoney, HighPrecMoney) -> -- (payment charge on the fee, its VAT); (0,0) when the fee is not captured through the gateway
  m (Either FinanceError (Maybe (Id FInvoice.Invoice), [Id LE.LedgerEntry]))
createPendingCancellationFeeLedger ctx taxRegime gstRates cancellationFee cancellationGST (paymentCharge, paymentChargeVat) = do
  result <- runFinance ctx $ do
    -- Leg 1 only (PENDING): Asset(BUYER) → Liability(OWNER) — matches createRidePaymentLedger direction
    _ <- transferPending BuyerAsset OwnerLiability cancellationFee ridePaymentRefCancellationFee
    _ <- transferPending BuyerAsset OwnerLiability cancellationGST (ridePaymentRefCancellationGST taxRegime)
    _ <- transferPending BuyerAsset OwnerLiability paymentCharge ridePaymentRefPaymentCharge
    _ <- transferPending BuyerAsset OwnerLiability paymentChargeVat (ridePaymentRefPaymentChargeVAT taxRegime)
    -- Invoice (same config as createCancellationFeeLedger)
    invoice
      InvoiceConfig
        { invoiceType = RideCancellation,
          issuedToType = DInvType.RIDER,
          issuedToId = ctx.counterpartyId,
          issuedToName = ctx.issuedToName,
          issuedToAddress = ctx.fromLocationAddress,
          issuedById = Nothing,
          lineItems =
            filter
              (\li -> li.lineTotal > 0)
              [ InvoiceLineItem
                  { description = "Cancellation Fee",
                    descriptionType = Just CancellationFee,
                    quantity = 1,
                    unitPrice = cancellationFee,
                    lineTotal = cancellationFee,
                    isExternalCharge = False,
                    groupId = Just "g-cancel",
                    itemType = Just Fare
                  },
                InvoiceLineItem
                  { description = "Cancellation Fee VAT",
                    descriptionType = Just CancellationFeeVat,
                    quantity = 1,
                    unitPrice = cancellationGST,
                    lineTotal = cancellationGST,
                    isExternalCharge = False,
                    groupId = Just "g-cancel",
                    itemType = Just Tax
                  },
                InvoiceLineItem
                  { description = "Payment Charge",
                    descriptionType = Just PaymentCharge,
                    quantity = 1,
                    unitPrice = paymentCharge,
                    lineTotal = paymentCharge,
                    isExternalCharge = False,
                    groupId = Just "g-payment",
                    itemType = Just Fare
                  },
                InvoiceLineItem
                  { description = "Payment Charge VAT",
                    descriptionType = Just PaymentChargeTax,
                    quantity = 1,
                    unitPrice = paymentChargeVat,
                    lineTotal = paymentChargeVat,
                    isExternalCharge = False,
                    groupId = Just "g-payment",
                    itemType = Just Tax
                  }
              ],
          referenceId = Just ctx.referenceId,
          gstBreakdown = invoiceGstBreakdown taxRegime gstRates (cancellationGST + paymentChargeVat),
          isVat = taxRegime == Tax.VAT,
          issuedToTaxNo = Nothing,
          issuedByTaxNo = Nothing,
          paymentMode = Nothing,
          periodStart = Nothing,
          periodEnd = Nothing
        }
  case result of
    Left err -> do
      logError $ "Failed to create pending cancellation fee ledger: " <> show err
      pure $ Left err
    Right (mbInvoiceId, entryIds) -> pure $ Right (mbInvoiceId, entryIds)

-- ---------------------------------------------------------------------------
-- 6. Query helpers (replaces PaymentInvoice reads)
-- ---------------------------------------------------------------------------

-- | Core ride fare reference types (excludes tip and cancellation).
coreRidePaymentRefTypes :: [Text]
coreRidePaymentRefTypes =
  [ ridePaymentRefRideFare,
    ridePaymentRefTollFare,
    ridePaymentRefParkingCharge,
    ridePaymentRefAirportEntryFee,
    ridePaymentRefPaymentCharge,
    ridePaymentRefPlatformFee,
    ridePaymentRefOfferDiscount,
    ridePaymentRefCashbackPayout
  ]
    <> concatMap (\taxRef -> map taxRef taxRegimes) [ridePaymentRefGST, ridePaymentRefTollVAT, ridePaymentRefParkingVAT, ridePaymentRefAirportEntryFeeTax, ridePaymentRefPaymentChargeVAT]

-- | All ride payment reference types.
allRidePaymentRefTypes :: [Text]
allRidePaymentRefTypes =
  coreRidePaymentRefTypes
    <> [ ridePaymentRefTip,
         ridePaymentRefCancellationFee
       ]
    <> map ridePaymentRefCancellationGST taxRegimes

-- | Sum ledger entry amounts for a given reference type.
sumByRefType :: Text -> [LE.LedgerEntry] -> HighPrecMoney
sumByRefType refType entries = sum [e.amount | e <- entries, e.referenceType == refType]

dueAmountToClear :: [LE.LedgerEntry] -> HighPrecMoney
dueAmountToClear entries = sum [e.amount | e <- entries, e.referenceType `elem` riderObligationRefTypes]

dueItems :: [LE.LedgerEntry] -> [(Text, HighPrecMoney)]
dueItems entries = [(ref, sumByRefType ref entries) | ref <- List.nub [e.referenceType | e <- entries, e.referenceType `elem` riderObligationRefTypes]]

-- | Find all ledger entries for a ride (all reference types).
--   Replaces: QPaymentInvoice.findAllByRideId
findRidePaymentEntries ::
  (BeamFlow.BeamFlow m r) =>
  Text -> -- rideId
  m [LE.LedgerEntry]
findRidePaymentEntries rideId = do
  entries <- concat <$> mapM (\refType -> getEntriesByReference refType rideId) allRidePaymentRefTypes
  pure entries

findCashbackPayoutEntries ::
  (BeamFlow.BeamFlow m r) =>
  Text -> -- rideId
  m [LE.LedgerEntry]
findCashbackPayoutEntries = getEntriesByReference ridePaymentRefCashbackPayout

-- | Find PENDING ledger entries for a ride (unpaid).
--   Replaces: QPaymentInvoiceExtra.findByRideIdAndTypeAndPurpose rideId PAYMENT RIDE
--             where paymentStatus == PENDING
findPendingRidePaymentEntries ::
  (BeamFlow.BeamFlow m r) =>
  Text -> -- rideId
  m [LE.LedgerEntry]
findPendingRidePaymentEntries rideId = do
  entries <- findRidePaymentEntries rideId
  pure $ filter (\e -> e.status == LE.PENDING) entries

-- | Find unsettled ledger entries for a ride (PENDING or DUE — anything not yet settled).
findUnsettledRidePaymentEntries ::
  (BeamFlow.BeamFlow m r) =>
  Text -> -- rideId
  m [LE.LedgerEntry]
findUnsettledRidePaymentEntries rideId = do
  entries <- findRidePaymentEntries rideId
  pure $ filter (\e -> (e.status == LE.PENDING || e.status == LE.DUE)) entries

-- | Find DUE ledger entries for a ride (capture was attempted and failed).
findDueRidePaymentEntries ::
  (BeamFlow.BeamFlow m r) =>
  Text -> -- rideId
  m [LE.LedgerEntry]
findDueRidePaymentEntries rideId = do
  entries <- findRidePaymentEntries rideId
  pure $ filter (\e -> e.status == LE.DUE) entries

-- | Mark ledger entries as DUE (capture was attempted and failed).
markEntriesAsDue ::
  (BeamFlow.BeamFlow m r, Finance.HasActorInfo m r) =>
  [Id LE.LedgerEntry] ->
  m ()
markEntriesAsDue entryIds = do
  forM_ entryIds $ \entryId -> updateEntryStatus entryId LE.DUE
  -- Mark linked invoices as Issued
  mbInvoices <- forM entryIds $ \entryId -> FInvoiceService.getInvoiceForEntry entryId
  let uniqueInvoiceIds = List.nub [inv.id | Just inv <- mbInvoices]
  forM_ uniqueInvoiceIds $ \invId ->
    FInvoiceService.updateInvoiceStatus invId FInvoice.Issued

-- | Check if ride payment is settled (captured).
--   Replaces: checking PaymentInvoice.paymentStatus == CAPTURED
isRidePaymentSettled ::
  (BeamFlow.BeamFlow m r) =>
  Text -> -- rideId
  m Bool
isRidePaymentSettled rideId = do
  rideEntries <- getEntriesByReference ridePaymentRefRideFare rideId
  let settledEntries = filter (\e -> e.status == LE.SETTLED) rideEntries
  pure $ not (null settledEntries)

-- ---------------------------------------------------------------------------
-- 6. Ride+Tip invoice regeneration (both tip cases)
-- ---------------------------------------------------------------------------

-- | Void the existing Ride invoice and mint a new RideTip invoice that
--   includes all original line items plus a Tip line item.
--   Called after chargePaymentIntent succeeds when tip was folded into the
--   existing PI (paymentStatus was not Completed when tip was added).
regenerateRideTipInvoice ::
  (BeamFlow.BeamFlow m r, MonadFlow m, Finance.HasActorInfo m r) =>
  Text -> -- rideId
  HighPrecMoney -> -- tipAmount
  m ()
regenerateRideTipInvoice rideId tipAmount = do
  rideEntries <- findRidePaymentEntries rideId
  let rideFareEntries = List.filter (\e -> e.referenceType == ridePaymentRefRideFare) rideEntries
  -- Find the RideFare entry linked to an active (Paid/Issued/Draft) invoice.
  -- There may be stale entries from earlier recreate attempts linked to Voided invoices.
  mbActiveEntry <-
    findM
      ( \entry -> do
          mbInv <- FInvoiceService.getInvoiceForEntry entry.id
          pure $ case mbInv of
            Nothing -> False
            Just inv -> inv.status `elem` [FInvoice.Paid, FInvoice.Issued, FInvoice.Draft]
      )
      rideFareEntries
  case mbActiveEntry of
    Nothing -> logInfo $ "regenerateRideTipInvoice: no active RideFare invoice found for ride " <> rideId
    Just entry -> do
      mbInv <- FInvoiceService.getInvoiceForEntry entry.id
      case mbInv of
        Nothing -> logInfo $ "regenerateRideTipInvoice: no invoice linked to RideFare entry for ride " <> rideId
        Just priorInv -> do
          -- Step 1: collect all entries linked to the prior invoice
          allEntries <- FInvoiceService.getEntriesForInvoice priorInv.id
          -- Step 2: find tip entry IDs
          tipEntries <- getEntriesByReference ridePaymentRefTip rideId
          let priorEntryIds = map (.id) $ List.filter (\e -> e.referenceType /= ridePaymentRefTip) allEntries
              tipEntryIds = map (.id) tipEntries
          -- Step 3: parse existing line items, drop any prior Tip rows, append new one
          let priorLineItems = case Aeson.fromJSON priorInv.lineItems of
                Aeson.Success xs -> List.filter (\li -> li.descriptionType /= Just Tip) xs
                Aeson.Error _ -> []
              tipLineItem =
                InvoiceLineItem
                  { description = "Tip",
                    descriptionType = Just Tip,
                    quantity = 1,
                    unitPrice = tipAmount,
                    lineTotal = tipAmount,
                    isExternalCharge = False,
                    groupId = Nothing,
                    itemType = Just Adjustment
                  }
              newLineItems = priorLineItems <> [tipLineItem]
          priorTaxTxn <- listToMaybe <$> QIndirectTaxExtra.findByInvoiceNumbers [priorInv.invoiceNumber]
          let priorIsVat = maybe False (\txn -> txn.totalGstAmount == 0 && fromMaybe 0 txn.totalTaxAmount > 0) priorTaxTxn
              priorGstBreakdown = (\txn -> GstAmountBreakdown {cgstAmount = Just txn.cgstAmount, sgstAmount = Just txn.sgstAmount, igstAmount = Just txn.igstAmount}) <$> mfilter (const (not priorIsVat)) priorTaxTxn
          -- Step 4: create the new invoice first — only void old one after success
          createRes <-
            FInvoiceService.createInvoice
              InvoiceInput
                { invoiceType = priorInv.invoiceType,
                  entityReferenceId = priorInv.entityReferenceId,
                  referenceInvoiceNumber = Nothing,
                  issuedToType = priorInv.issuedToType,
                  issuedToId = priorInv.issuedToId,
                  issuedToName = priorInv.issuedToName,
                  issuedToAddress = priorInv.issuedToAddress,
                  issuedByType = priorInv.issuedByType,
                  issuedById = priorInv.issuedById,
                  issuedByName = priorInv.issuedByName,
                  issuedByAddress = priorInv.issuedByAddress,
                  supplierName = priorInv.supplierName,
                  supplierAddress = priorInv.supplierAddress,
                  supplierGSTIN = priorInv.supplierGSTIN,
                  supplierTaxNo = priorInv.supplierTaxNo,
                  supplierId = priorInv.supplierId,
                  merchantGstin = priorInv.merchantGstin,
                  referenceId = priorInv.referenceId,
                  gstinOfParty = Nothing,
                  panOfParty = Nothing,
                  panType = Nothing,
                  counterpartyId = priorInv.issuedToId,
                  tdsRateReason = Nothing,
                  tanOfDeductee = Nothing,
                  lineItems = newLineItems,
                  gstBreakdown = priorGstBreakdown,
                  currency = priorInv.currency,
                  dueAt = priorInv.dueAt,
                  merchantId = priorInv.merchantId,
                  merchantOperatingCityId = priorInv.merchantOperatingCityId,
                  merchantShortId = priorInv.merchantId,
                  isVat = priorIsVat,
                  issuedToTaxNo = Nothing,
                  issuedByTaxNo = Nothing,
                  paymentMode = priorInv.paymentMode,
                  periodStart = priorInv.periodStart,
                  periodEnd = priorInv.periodEnd
                }
              (priorEntryIds <> tipEntryIds)
          case createRes of
            Left err -> logError $ "regenerateRideTipInvoice: failed to create RideTip invoice for ride " <> rideId <> ": " <> show err
            Right newInv -> do
              -- Step 5: void old invoice only after new one is persisted
              FInvoiceService.updateInvoiceStatus priorInv.id FInvoice.Voided
              FInvoiceService.updateInvoiceStatus newInv.id FInvoice.Paid
              logInfo $ "regenerateRideTipInvoice: created RideTip invoice " <> newInv.id.getId <> " (replacing " <> priorInv.id.getId <> ") for ride " <> rideId

-- | One Refund invoice per refund request — no void-prior, no cumulation. Per-component
--   negative line items (Fare + inline Tax via a shared groupId so 'attachTaxToFares' renders
--   the VAT inline); referenceInvoiceNumber = the parent ride invoice number.
createRefundInvoice ::
  (BeamFlow.BeamFlow m r, MonadFlow m, Finance.HasActorInfo m r) =>
  Text -> -- rideId
  Text -> -- refundsRequestId
  [RefundComponentSplit] -> -- per-component split (always present; caller throws on no breakup)
  m Bool
createRefundInvoice rideId refundsRequestId splits = do
  let activeStatuses = [FInvoice.Draft, FInvoice.Issued, FInvoice.Paid]
  -- Parent invoice: header source (customer/merchant/currency) + referenceInvoiceNumber. Prefer the
  -- Ride invoice; fall back to RideCancellation, since a cancelled ride's Ride invoice was voided and
  -- the fee (the only thing a cancelled ride refunds) lives on its RideCancellation invoice instead.
  mbRideInvoice <- listToMaybe <$> QInvoiceExtra.findByReferenceIdWithOptions rideId (Just DInvType.Ride) Nothing activeStatuses (Just 1) (Just 0)
  mbSource <- case mbRideInvoice of
    Just inv -> pure (Just inv)
    Nothing -> listToMaybe <$> QInvoiceExtra.findByReferenceIdWithOptions rideId (Just DInvType.RideCancellation) Nothing activeStatuses (Just 1) (Just 0)
  case mbSource of
    Nothing -> do
      logInfo $ "createRefundInvoice: no ride or cancellation invoice for ride " <> rideId <> "; skipping refund invoice"
      pure False
    Just srcInv -> do
      let lineItems = concatMap mkRefundLineItems splits
          anyVat = any (\s -> s.vatAmount > 0) splits
      createRes <-
        FInvoiceService.createInvoice
          InvoiceInput
            { invoiceType = DInvType.Refund,
              entityReferenceId = Just refundsRequestId,
              referenceInvoiceNumber = Just srcInv.invoiceNumber,
              issuedToType = srcInv.issuedToType,
              issuedToId = srcInv.issuedToId,
              issuedToName = srcInv.issuedToName,
              issuedToAddress = srcInv.issuedToAddress,
              issuedByType = srcInv.issuedByType,
              issuedById = srcInv.issuedById,
              issuedByName = srcInv.issuedByName,
              issuedByAddress = srcInv.issuedByAddress,
              supplierName = srcInv.supplierName,
              supplierAddress = srcInv.supplierAddress,
              supplierGSTIN = srcInv.supplierGSTIN,
              supplierTaxNo = srcInv.supplierTaxNo,
              supplierId = srcInv.supplierId,
              merchantGstin = srcInv.merchantGstin,
              referenceId = Just rideId,
              gstinOfParty = Nothing,
              panOfParty = Nothing,
              panType = Nothing,
              counterpartyId = srcInv.issuedToId,
              tdsRateReason = Nothing,
              tanOfDeductee = Nothing,
              lineItems = lineItems,
              gstBreakdown = Nothing,
              currency = srcInv.currency,
              dueAt = srcInv.dueAt,
              merchantId = srcInv.merchantId,
              merchantOperatingCityId = srcInv.merchantOperatingCityId,
              merchantShortId = srcInv.merchantId,
              isVat = anyVat,
              issuedToTaxNo = Nothing,
              issuedByTaxNo = Nothing,
              paymentMode = srcInv.paymentMode,
              periodStart = srcInv.periodStart,
              periodEnd = srcInv.periodEnd
            }
          []
      case createRes of
        Left err -> do
          logError $ "createRefundInvoice: failed for ride " <> rideId <> ": " <> show err
          pure False
        Right newInv -> do
          FInvoiceService.updateInvoiceStatus newInv.id FInvoice.Paid
          logInfo $ "createRefundInvoice: created refund invoice " <> newInv.id.getId <> " for ride " <> rideId <> " refundRequest " <> refundsRequestId
          pure True

-- | Per-component refund invoice lines: a negative Fare + a negative inline Tax (shared
--   groupId). Ride fare and cancellation fee are regular taxable lines; toll/parking are
--   flagged external, mirroring the ride invoice.
mkRefundLineItems :: RefundComponentSplit -> [InvoiceLineItem]
mkRefundLineItems s =
  let (fareDesc, fareType, taxDesc, taxType, gId) = refundLineItemMeta s.component
      isExt = case s.component of DFareBreakup.RIDE_FARE -> False; DFareBreakup.CANCELLATION_FEE -> False; _ -> True
      mkNeg desc dtype amt typ =
        if amt > 0
          then Just InvoiceLineItem {description = desc, descriptionType = Just dtype, quantity = 1, unitPrice = negate amt, lineTotal = negate amt, isExternalCharge = isExt, groupId = Just gId, itemType = Just typ}
          else Nothing
   in catMaybes [mkNeg fareDesc fareType s.fareAmount Fare, mkNeg taxDesc taxType s.vatAmount Tax]

refundLineItemMeta :: DFareBreakup.RefundFareComponent -> (Text, LineItemDescription, Text, LineItemDescription, Text)
refundLineItemMeta = \case
  DFareBreakup.RIDE_FARE -> ("Ride Fare Refund", RideFareRefund, "Ride Fare Refund VAT", RideFareRefundTax, "g-refund-ridefare")
  DFareBreakup.TOLL -> ("Toll Refund", TollRefund, "Toll Refund VAT", TollRefundTax, "g-refund-toll")
  DFareBreakup.PARKING -> ("Parking Refund", ParkingRefund, "Parking Refund VAT", ParkingRefundTax, "g-refund-parking")
  DFareBreakup.CANCELLATION_FEE -> ("Cancellation Fee Refund", CancellationFeeRefund, "Cancellation Fee Refund VAT", CancellationFeeRefundTax, "g-refund-cancellation")
