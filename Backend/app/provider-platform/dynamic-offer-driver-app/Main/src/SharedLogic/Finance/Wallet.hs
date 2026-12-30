{-
  BPP (Seller App / Driver-side) finance — reference-type constants + helpers.
  The ledger-posting logic that consumes these refs lives in
  Backend/app/provider-platform/dynamic-offer-driver-app/Main/src/Domain/Action/UI/Ride/EndRide/Internal.hs
  (inside 'createDriverWalletTransaction').

  ┌──────────────────────────────────────────────────────────────────────────────────────┐
  │ BPP — ledger model (VAT regime). Online and cash diverge on ride-earning and         │
  │ Tips; platform-level flows (subsidy, commission, TDS) are identical.                 │
  ├──────────────────────────────────┬────────────────────────┬──────────────────────────┤
  │ Ref type                         │ Online                 │ Cash                     │
  ├──────────────────────────────────┼────────────────────────┼──────────────────────────┤
  │ Ride-earning                     │ 2-leg pass-through:    │ 1-leg tracking:          │
  │   (BaseRide, RideVAT,            │   BuyerAsset →         │   BuyerControl →         │
  │    TollCharges, ParkingCharges)  │     BuyerExternal      │     OwnerControl         │
  │                                  │   BuyerExternal →      │ (Dr Asset ↑,             │
  │                                  │     OwnerLiability     │  Cr Liability ↑)         │
  │                                  │ end: BuyerAsset ↑,     │ Rider paid driver        │
  │                                  │      OwnerLiability ↑  │ directly — doesn't touch │
  │                                  │ (BPP holds cash,       │ A/R or driver wallet.    │
  │                                  │  owes driver)          │                          │
  ├──────────────────────────────────┼────────────────────────┼──────────────────────────┤
  │ BAP subsidy                      │ 2-leg pass-through:    │ same as online           │
  │   (Discounts)                    │   BuyerAsset →         │ (BAP actually remits     │
  │                                  │     BuyerExternal →    │  the subsidy to BPP in   │
  │                                  │     OwnerLiability     │  both modes; driver      │
  │                                  │                        │  wallet is credited)     │
  ├──────────────────────────────────┼────────────────────────┼──────────────────────────┤
  │ Commission                       │ OwnerLiability →       │ same (driver owes        │
  │   (driver pays BPP platform fee) │   SellerRevenue        │  regardless; wallet      │
  │                                  │                        │  reduces — may go -ve    │
  │                                  │                        │  for cash when wallet    │
  │                                  │                        │  credits < deductions)   │
  ├──────────────────────────────────┼────────────────────────┼──────────────────────────┤
  │ TDS                              │ OwnerLiability →       │ same                     │
  │   (TDSDeduction)                 │   GovtDirect           │                          │
  ├──────────────────────────────────┼────────────────────────┼──────────────────────────┤
  │ Tips                             │ BuyerAsset →           │ BuyerControl →           │
  │                                  │   OwnerLiability       │   OwnerControl           │
  │                                  │ (customer paid via     │ (tip paid directly to    │
  │                                  │  platform)             │  driver)                 │
  ├──────────────────────────────────┼────────────────────────┼──────────────────────────┤
  │ Payment charge — customer-borne  │ BuyerAsset →           │ BuyerControl →           │
  │   (PaymentChargePaidByCustomer,  │   BuyerExternal →      │   OwnerControl           │
  │    + its VAT; only when the      │   OwnerLiability       │ (rider handed the driver │
  │    bearer is PAYMENT_CUSTOMER)   │                        │  the grossed-up cash)    │
  ├──────────────────────────────────┼────────────────────────┼──────────────────────────┤
  │ Payment charge — deduction       │ OwnerLiability →       │ same (driver owes the    │
  │   (PGPaymentCharges + VAT;       │   SellerLiability      │  gateway fee regardless  │
  │    levied on every payment mode) │                        │  of mode; for cash +     │
  │                                  │                        │  customer bearer the     │
  │                                  │                        │  credit lands in Control │
  │                                  │                        │  so the wallet nets -P)  │
  └──────────────────────────────────┴────────────────────────┴──────────────────────────┘

  Semantics legend:
    from → to  = Dr from, Cr to (standard double-entry).
    Asset/Expense as `from` raises its balance; as `to` lowers it.
    Liability/Revenue/External as `from` lowers; as `to` raises.

  Account-role glossary (cash side):
    * 'BuyerControl'  — Asset,  BUYER counterparty. Tracks rider-side cash-flow amounts.
    * 'OwnerControl'  — Liability, ride counterparty. Tracks driver-side cash-flow.
    * No reversal hack: cash rides post a single clean leg through Control
      accounts. Recon and earnings query Control balances directly.

  GST regime (non-VAT, legacy India): ride-earning + tip behave the same as VAT;
  only the tax-component differs. Online GST is routed via BPP (
  'BuyerAsset → BuyerExternal → GovtIndirect'); cash GST flows from the driver's
  wallet ('OwnerLiability → GovtIndirect') since the driver collected it in cash
  and owes it to govt.

  Invoice: created inside 'createDriverWalletTransaction' (EndRide/Internal.hs) using
  FinanceM's auto-collected entry IDs — analogous to BAP's model.
-}

module SharedLogic.Finance.Wallet
  ( walletReferenceBaseRide,
    walletReferenceTollCharges,
    walletReferenceParkingCharges,
    walletReferenceAirportEntryFeeCharges,
    walletReferenceTollChargesTax,
    walletReferenceParkingChargesTax,
    walletReferenceAirportEntryFeeChargesTax,
    walletReferenceTDSDeduction,
    walletReferenceTDSDeductionCancellation,
    cancellationDuesCarriedVoidReason,
    walletReferenceTDSDeductionThreshold,
    walletReferenceTopup,
    walletReferencePayout,
    walletReferencePayoutSettlement,
    walletReferencePGPaymentCharges,
    walletReferencePGPayoutCharges,
    walletReferenceConnectAccountCharges,
    walletReferencePGPaymentChargesTax,
    walletReferencePaymentChargePaidByCustomer,
    walletReferencePaymentChargeTaxPaidByCustomer,
    StripeChargeFunder (..),
    recordStripeChargeLedger,
    buildDriverChargeCtx,
    paymentBearerToFunder,
    payoutBearerToFunder,
    connectBearerToFunder,
    computeStripePayoutFee,
    walletReferenceDriverCancellationCharges,
    walletReferenceCustomerCancellationCharges,
    walletReferenceCustomerCancellationTax,
    walletReferenceWalletIncentive,
    walletReferenceMinimumGuaranteeBonus,
    walletReferenceIncentiveBonus,
    walletReferenceNudgePayout,
    walletReferenceOfferAmount,
    walletCreditRefs,
    walletRefundRefs,
    walletCancellationRefundRefs,
    isUnsettledRefund,
    alwaysRedeemableWalletRefs,
    counterpartyFromRole,
    getWalletAccountByOwner,
    getControlAccountByOwner,
    getWalletAndControlAccountsByOwner,
    getWalletBalanceByOwner,
    hasMinWalletBalance,
    getScheduledRideMinBalanceIfShort,
    validateWalletDebitAmount,
    getControlBalanceByOwner,
    createWalletEntryDelta,
    utcToLocalDay,
    walletClassConfig,
    todayRangeUTC,
    financeCtxFromRide,
    buildFinanceCtx,
    resolveIsOnlineFromBooking,
    walletReferenceCommission,
    walletReferenceCommissionTax,
    walletReferenceCancellationCommission,
    walletReferenceCancellationCommissionTax,
    walletReferenceRideTax,
    walletReferenceD2DReferral,
    walletReferenceAirportCashRecharge,
    walletReferenceAirportCashWithdrawal,
    walletReferenceAirportEntryFeeTax,
    walletReferenceAirportEntryFee,
    walletReferenceGateDriverFee,
    walletReferenceTips,
    walletReferenceDiscounts,
    walletReferenceDeductedAtPaymentByPlatform,
    walletReferenceRideFareRefund,
    walletReferenceRideFareRefundTax,
    walletReferenceTollRefund,
    walletReferenceTollRefundTax,
    walletReferenceParkingRefund,
    walletReferenceParkingRefundTax,
    walletReferenceRideFareRefundCommission,
    walletReferenceRideFareRefundCommissionTax,
    walletReferenceDiscountsRefund,
    walletReferenceCancellationFeeRefund,
    walletReferenceCancellationFeeRefundTax,
    walletReferencePaymentChargeRefund,
    walletReferencePaymentChargeRefundVAT,
    walletReferenceCancellationRefundCommission,
    walletReferenceCancellationRefundCommissionTax,
    splitGrossByTaxPct,
    getRedeemableEntryIds,
    walletPayoutLedgerRefs,
    WalletPayoutEligibility (..),
    emptyWalletPayoutEligibility,
    PayoutableBalance (..),
    computePayoutableBalance,
    getPayoutEligibilityData,
    walletTransferFromMerchantRefs,
    computeTdsRateReason,
    computeEffectiveTdsRate,
    applyThresholdBenefit,
    selectTds,
    panAadhaarLinkTdsEnabled,
    estimateWalletDeductions,
    formatStripeAddress,
    createWalletHold,
    voidWalletHoldByReference,
    getWalletAvailableBalanceByOwner,
    removePrepaidOfferHold,
    addOfferHoldsForSearchTry,
    getTotalWalletHoldBalance,
    removeOfferHolds,
    getWalletOfferHoldTotalExcluding,
    getWalletOfferHoldTotal,
    getWalletHoldBalanceByOwner,
    getPrepaidOfferHoldTotalExcluding,
    estimateOfferDeductions,
    reserveWalletForCashRide,
    cashWalletCheckEnabled,
    shouldCheckCashWallet,
    settlementWalletFinanceEnabled,
    driverInvoiceParty,
  )
where

import qualified BecknV2.OnDemand.FareBreakup.Tax as Tax
import Control.Applicative ((<|>))
import Data.IORef (newIORef, readIORef, writeIORef)
import qualified Data.Text as T
import qualified Data.Time as Time
import qualified Domain.Types.Booking as SRB
import qualified Domain.Types.DriverIdentityInfo as Fields
import qualified Domain.Types.DriverInformation as DDI
import qualified Domain.Types.DriverPanCard as DPanCard
import qualified Domain.Types.Extra.MerchantPaymentMethod as DMPM
import qualified Domain.Types.FleetOwnerInformation as Fields
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.MerchantPaymentMethod as Fields
import Domain.Types.PaymentChargeBearer (PaymentChargeBearer (..))
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.TransporterConfig as DTC
import Kernel.External.Encryption (decrypt)
import qualified Kernel.External.Payment.Stripe.Types as Stripe
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Common
import qualified Kernel.Types.Documents as Documents
import Kernel.Types.Error (GenericError (..))
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getOneConfig)
import Lib.Finance hiding (PayoutEligibility (..), getPayoutEligibilityData, runFinance)
import qualified Lib.Finance.Balance as FinanceBalance
import qualified Lib.Finance.Core.Types as Finance
import qualified Lib.Finance.Domain.Types.LedgerEntry
import qualified Lib.Finance.FinanceM as FinanceCtx (FinanceCtx (..))
import Lib.Finance.Ledger.PayoutSettlement (PayoutLedgerRefs (..))
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import Lib.Finance.TempBalanceHold (addOfferHoldAtKey, getOfferHoldTotalAtKey, removeOfferHoldAtKey)
import SharedLogic.DriverPool (isScheduledOpenToAll)
import qualified SharedLogic.FareCalculator as Fare
import SharedLogic.Finance.PostActions (PostActionsEnv, runFinance)
import SharedLogic.Finance.Prepaid (counterpartyDriver, tdsReimbursementReferenceType)
import SharedLogic.Finance.RideInvoice (resolveInvoiceIssuedToAddress)
import SharedLogic.Finance.WalletAccount (buildDriverChargeCtx, cashWalletCheckEnabled, computeTdsRateReason, estimateBufferedStatutoryDeductions, estimateOfferDeductions, estimateWalletDeductions, getControlAccountByOwner, getControlBalanceByOwner, getPrepaidOfferHoldTotalExcluding, getWalletAccountByOwner, getWalletAndControlAccountsByOwner, getWalletAvailableBalanceByOwner, getWalletBalanceByOwner, getWalletHoldBalanceByOwner, getWalletOfferHoldTotalExcluding, hasMinWalletBalance, makePrepaidOfferHoldsKey, makeWalletOfferHoldsKey, shouldCheckCashWallet, validateWalletDebitAmount, walletClassConfig, walletReferenceStatutoryHold)
import qualified Storage.CachedQueries.Merchant as CQM
import qualified Storage.CachedQueries.Merchant.MerchantOperatingCity as CQMOC
import qualified Storage.CachedQueries.Merchant.MerchantPaymentMethod as CQMPM
import Storage.ConfigPilot.Config.TransporterConfig (TransporterConfigDimensions (..))
import qualified Storage.Queries.DriverGstin as QDG
import qualified Storage.Queries.DriverIdentityInfo as QDII
import qualified Storage.Queries.FleetDriverAssociationExtra as QFDA
import Storage.Queries.FleetOwnerInformation as QFOI
import qualified Storage.Queries.Person as QPerson
import Tools.Encryption (decryptWithDefault)
import Tools.Error (MerchantPaymentMethodError (..), TransporterError (TransporterConfigNotFound))
import qualified Tools.Fields as Fields
import Utils.Common.Text (nonBlank)

-- Reference type constants (PascalCase, abbreviations in all caps)

walletReferenceBaseRide :: Text
walletReferenceBaseRide = "BaseRide"

walletReferenceTollCharges :: Text
walletReferenceTollCharges = "TollCharges"

walletReferenceParkingCharges :: Text
walletReferenceParkingCharges = "ParkingCharges"

walletReferenceAirportEntryFeeCharges :: Text
walletReferenceAirportEntryFeeCharges = "AirportEntryFeeCharges"

walletReferenceTollChargesTax :: Tax.Regime -> Text
walletReferenceTollChargesTax taxRegime = case taxRegime of
  Tax.VAT -> "TollChargesVAT"
  Tax.GST -> "TollChargesGST"

walletReferenceParkingChargesTax :: Tax.Regime -> Text
walletReferenceParkingChargesTax taxRegime = case taxRegime of
  Tax.VAT -> "ParkingChargesVAT"
  Tax.GST -> "ParkingChargesGST"

walletReferenceAirportEntryFeeChargesTax :: Tax.Regime -> Text
walletReferenceAirportEntryFeeChargesTax taxRegime = case taxRegime of
  Tax.VAT -> "AirportEntryFeeChargesVAT"
  Tax.GST -> "AirportEntryFeeChargesGST"

walletReferenceTDSDeduction :: Text
walletReferenceTDSDeduction = "TDSDeduction"

walletReferenceTopup :: Text
walletReferenceTopup = "WalletTopup"

walletReferencePayout :: Text
walletReferencePayout = "WalletPayout"

walletReferencePayoutSettlement :: Text
walletReferencePayoutSettlement = "WalletPayoutSettlement"

-- Stripe charge reference types (payment / payout / connect-account maintenance).
walletReferencePGPaymentCharges :: Text
walletReferencePGPaymentCharges = "PGPaymentCharges"

walletReferencePGPayoutCharges :: Text
walletReferencePGPayoutCharges = "PGPayoutCharges"

walletReferenceConnectAccountCharges :: Text
walletReferenceConnectAccountCharges = "ConnectAccountCharges"

walletReferencePGPaymentChargesTax :: Tax.Regime -> Text
walletReferencePGPaymentChargesTax taxRegime = case taxRegime of
  Tax.VAT -> "PGPaymentChargesVAT"
  Tax.GST -> "PGPaymentChargesGST"

walletReferencePaymentChargePaidByCustomer :: Text
walletReferencePaymentChargePaidByCustomer = "PaymentChargePaidByCustomer"

walletReferencePaymentChargeTaxPaidByCustomer :: Tax.Regime -> Text
walletReferencePaymentChargeTaxPaidByCustomer taxRegime = case taxRegime of
  Tax.VAT -> "PaymentChargeVatPaidByCustomer"
  Tax.GST -> "PaymentChargeGstPaidByCustomer"

walletReferenceDriverCancellationCharges :: Text
walletReferenceDriverCancellationCharges = "CustomerCancellationBonus"

walletReferenceCustomerCancellationCharges :: Text
walletReferenceCustomerCancellationCharges = "CustomerCancellationCharges"

walletReferenceCustomerCancellationTax :: Tax.Regime -> Text
walletReferenceCustomerCancellationTax taxRegime = case taxRegime of
  Tax.VAT -> "CustomerCancellationVAT"
  Tax.GST -> "CustomerCancellationGST"

walletReferenceTDSDeductionCancellation :: Text
walletReferenceTDSDeductionCancellation = "TDSDeductionCancellation"

-- | Void reason on a cancellation's ledger legs once its dues are posted again on the rider's next ride.
cancellationDuesCarriedVoidReason :: Text
cancellationDuesCarriedVoidReason = "CancellationDuesPostedAtRideEnd"

walletReferenceTDSDeductionThreshold :: Text
walletReferenceTDSDeductionThreshold = "TDSDeductionThreshold"

walletReferenceCommission :: Text
walletReferenceCommission = "Commission"

walletReferenceCommissionTax :: Tax.Regime -> Text
walletReferenceCommissionTax taxRegime = case taxRegime of
  Tax.VAT -> "CommissionVAT"
  Tax.GST -> "CommissionGST"

walletReferenceCancellationCommission :: Text
walletReferenceCancellationCommission = "CancellationCommission"

walletReferenceCancellationCommissionTax :: Tax.Regime -> Text
walletReferenceCancellationCommissionTax taxRegime = case taxRegime of
  Tax.VAT -> "CancellationCommissionVAT"
  Tax.GST -> "CancellationCommissionGST"

walletReferenceDeductedAtPaymentByPlatform :: Text
walletReferenceDeductedAtPaymentByPlatform = "DeductedAtPaymentByPlatform"

walletReferenceRideTax :: Tax.Regime -> Text
walletReferenceRideTax taxRegime = case taxRegime of
  Tax.VAT -> "RideVAT"
  Tax.GST -> "RideGST"

walletReferenceTips :: Text
walletReferenceTips = "Tips"

-- | BAP-absorbed customer-visible discount (subsidy paid to driver by BAP).
walletReferenceDiscounts :: Text
walletReferenceDiscounts = "Discounts"

walletReferenceD2DReferral :: Text
walletReferenceD2DReferral = "D2DReferral"

-- | Reference type for airport booth cash recharge (idempotent by referenceId; booth operator took amount)
walletReferenceAirportCashRecharge :: Text
walletReferenceAirportCashRecharge = "AirportCashRecharge"

-- | Reference type for airport booth cash withdrawal/reversal (debit; idempotent by referenceId)
walletReferenceAirportCashWithdrawal :: Text
walletReferenceAirportCashWithdrawal = "AirportCashWithdrawal"

-- | Reference type for airport entry fee GST ledger entry at EndRide (third party GST)
walletReferenceAirportEntryFeeTax :: Tax.Regime -> Text
walletReferenceAirportEntryFeeTax taxRegime = case taxRegime of
  Tax.VAT -> "AirportEntryFeeVAT"
  Tax.GST -> "AirportEntryFeeGST"

-- | Reference type for airport entry fee (airport portion) ledger entry at EndRide (third party charges)
walletReferenceAirportEntryFee :: Text
walletReferenceAirportEntryFee = "AirportEntryFee"

-- | Reference type for the net portion of a gate DriverFeeItem deduction at EndRide
walletReferenceGateDriverFee :: Text
walletReferenceGateDriverFee = "GateDriverFee"

walletReferenceWalletIncentive :: Text
walletReferenceWalletIncentive = "WalletIncentive"

-- | NetOff / minimum-guarantee wallet credit (MG settle + streak NetOff).
walletReferenceMinimumGuaranteeBonus :: Text
walletReferenceMinimumGuaranteeBonus = "MinimumGuaranteeBonus"

-- | Incentive Journey Cash milestone / streak-end Cash wallet credit.
walletReferenceIncentiveBonus :: Text
walletReferenceIncentiveBonus = "IncentiveBonus"

walletReferenceNudgePayout :: Text
walletReferenceNudgePayout = "HotspotTravelBonus"

-- | A cash ride's manual fixed-price offer amount: pending from ride end until ops approve its payout.
walletReferenceOfferAmount :: Text
walletReferenceOfferAmount = "OfferAmount"

-- Per-component refund refTypes. Same string values as the BAP side
-- (SharedLogic.Finance.RidePayment) so cap/settlement reconcile across BAP+BPP.
-- All-caps VAT matches the ride-side 'TollVAT'.
walletReferenceRideFareRefund :: Text
walletReferenceRideFareRefund = "RideFareRefund"

walletReferenceRideFareRefundTax :: Tax.Regime -> Text
walletReferenceRideFareRefundTax taxRegime = case taxRegime of
  Tax.VAT -> "RideFareRefundVAT"
  Tax.GST -> "RideFareRefundGST"

walletReferenceTollRefund :: Text
walletReferenceTollRefund = "TollRefund"

walletReferenceTollRefundTax :: Tax.Regime -> Text
walletReferenceTollRefundTax taxRegime = case taxRegime of
  Tax.VAT -> "TollRefundVAT"
  Tax.GST -> "TollRefundGST"

walletReferenceParkingRefund :: Text
walletReferenceParkingRefund = "ParkingRefund"

walletReferenceParkingRefundTax :: Tax.Regime -> Text
walletReferenceParkingRefundTax taxRegime = case taxRegime of
  Tax.VAT -> "ParkingRefundVAT"
  Tax.GST -> "ParkingRefundGST"

-- BPP-only: the platform's commission slice on a Case-2 ride-fare refund.
walletReferenceRideFareRefundCommission :: Text
walletReferenceRideFareRefundCommission = "RideFareRefundCommission"

walletReferenceDiscountsRefund :: Text
walletReferenceDiscountsRefund = "DiscountsRefund"

walletReferenceRideFareRefundCommissionTax :: Tax.Regime -> Text
walletReferenceRideFareRefundCommissionTax taxRegime = case taxRegime of
  Tax.VAT -> "RideFareRefundCommissionVAT"
  Tax.GST -> "RideFareRefundCommissionGST"

-- Refund of a cancellation fee (driver-side legs).
walletReferenceCancellationFeeRefund :: Text
walletReferenceCancellationFeeRefund = "CancellationFeeRefund"

walletReferenceCancellationFeeRefundTax :: Tax.Regime -> Text
walletReferenceCancellationFeeRefundTax taxRegime = case taxRegime of
  Tax.VAT -> "CancellationFeeRefundVAT"
  Tax.GST -> "CancellationFeeRefundGST"

walletReferencePaymentChargeRefund :: Text
walletReferencePaymentChargeRefund = "PaymentChargeRefund"

walletReferencePaymentChargeRefundVAT :: Text
walletReferencePaymentChargeRefundVAT = "PaymentChargeRefundVAT"

-- The platform's commission slice given back on a driver-deducted cancellation-fee refund.
walletReferenceCancellationRefundCommission :: Text
walletReferenceCancellationRefundCommission = "CancellationRefundCommission"

walletReferenceCancellationRefundCommissionTax :: Tax.Regime -> Text
walletReferenceCancellationRefundCommissionTax taxRegime = case taxRegime of
  Tax.VAT -> "CancellationRefundCommissionVAT"
  Tax.GST -> "CancellationRefundCommissionGST"

-- | Single source of truth: all wallet reference types that represent
--   redeemable credit entries (i.e. entries that increase driver wallet balance
--   and should be tracked for settlement/payout).
--   Used by: getPayoutEligibilityData, getRedeemableEntryIds, classifyEntries.
walletCreditRefs :: [Text]
walletCreditRefs =
  [ walletReferenceBaseRide,
    walletReferenceRideTax Tax.GST,
    walletReferenceRideTax Tax.VAT,
    walletReferenceTollCharges,
    walletReferenceParkingCharges,
    walletReferenceAirportEntryFeeCharges,
    walletReferenceTollChargesTax Tax.VAT,
    walletReferenceTollChargesTax Tax.GST,
    walletReferenceParkingChargesTax Tax.VAT,
    walletReferenceParkingChargesTax Tax.GST,
    walletReferenceAirportEntryFeeChargesTax Tax.VAT,
    walletReferenceAirportEntryFeeChargesTax Tax.GST,
    walletReferenceTDSDeduction,
    walletReferenceTDSDeductionCancellation,
    walletReferenceTopup,
    walletReferenceAirportCashRecharge,
    walletReferenceD2DReferral,
    walletReferenceCustomerCancellationCharges,
    walletReferenceDriverCancellationCharges,
    walletReferenceCustomerCancellationTax Tax.GST,
    walletReferenceCustomerCancellationTax Tax.VAT,
    walletReferenceCommission,
    walletReferenceCommissionTax Tax.VAT,
    walletReferenceCommissionTax Tax.GST,
    walletReferenceCancellationCommission,
    walletReferenceCancellationCommissionTax Tax.VAT,
    walletReferenceCancellationCommissionTax Tax.GST,
    walletReferenceWalletIncentive,
    walletReferenceMinimumGuaranteeBonus,
    walletReferenceIncentiveBonus,
    walletReferenceNudgePayout,
    walletReferenceOfferAmount,
    walletReferenceTips,
    walletReferenceDiscounts,
    walletReferenceDeductedAtPaymentByPlatform,
    walletReferencePGPaymentCharges,
    walletReferencePGPaymentChargesTax Tax.VAT,
    walletReferencePGPaymentChargesTax Tax.GST,
    walletReferencePaymentChargePaidByCustomer,
    walletReferencePaymentChargeTaxPaidByCustomer Tax.VAT,
    walletReferencePaymentChargeTaxPaidByCustomer Tax.GST,
    walletReferencePGPayoutCharges,
    walletReferenceConnectAccountCharges
  ]

-- | The wallet legs of a refund deducted from the driver: what the driver gives back and the commission
--   returned on it. Kept out of 'walletCreditRefs', which also decides what a payout claims.
walletRefundRefs :: [Text]
walletRefundRefs =
  [ walletReferenceRideFareRefund,
    walletReferenceTollRefund,
    walletReferenceParkingRefund,
    walletReferenceCancellationFeeRefund,
    walletReferenceDiscountsRefund,
    walletReferenceRideFareRefundCommission,
    walletReferenceCancellationRefundCommission
  ]
    <> [ taxRef regime
         | taxRef <-
             [ walletReferenceRideFareRefundTax,
               walletReferenceTollRefundTax,
               walletReferenceParkingRefundTax,
               walletReferenceCancellationFeeRefundTax,
               walletReferenceRideFareRefundCommissionTax,
               walletReferenceCancellationRefundCommissionTax
             ],
           regime <- [Tax.GST, Tax.VAT]
       ]

-- | The refund legs of a cancellation fee, which belong to the cancelled ride that earned the fee.
walletCancellationRefundRefs :: [Text]
walletCancellationRefundRefs =
  [walletReferenceCancellationFeeRefund, walletReferenceCancellationRefundCommission]
    <> [taxRef regime | taxRef <- [walletReferenceCancellationFeeRefundTax, walletReferenceCancellationRefundCommissionTax], regime <- [Tax.GST, Tax.VAT]]

-- | A refund leg still waiting for the gateway, or voided because the refund failed: it moved no wallet money.
isUnsettledRefund :: Lib.Finance.Domain.Types.LedgerEntry.LedgerEntry -> Bool
isUnsettledRefund entry = entry.referenceType `elem` walletRefundRefs && entry.status /= Lib.Finance.Domain.Types.LedgerEntry.SETTLED

-- | Wallet credits that are not earnings, so they are redeemable as soon as they are posted
--   instead of waiting for the payout cut-off. A TDS reimbursement refunds tax the owner
--   already paid. Matched only among the owner's own wallet entries, so the platform-side
--   entry that shares the "TDSReimbursement" reference type (Prepaid.creditPrepaidBalance) is
--   never picked up. An offer amount settles only when ops approve its payout, which pays it at once.
alwaysRedeemableWalletRefs :: [Text]
alwaysRedeemableWalletRefs = [tdsReimbursementReferenceType, walletReferenceOfferAmount]

-- | Reference types for entries that represent merchant-to-driver transfers
--   (amounts funded by the merchant, not by the rider's payment).
--   Used to compute the correct transferAmount for payout orders.
walletTransferFromMerchantRefs :: [Text]
walletTransferFromMerchantRefs =
  [ walletReferenceDiscounts,
    walletReferenceDiscountsRefund
  ]

-- | Split a VAT-inclusive gross into (base, vat); the rate is inclusive ("25.5" ⇒ vat = gross × 25.5/125.5).
--   Neither side is rounded: renderers derive the shown VAT % from the stored pair, and rounding
--   one side skews it (25.5 prints as 25.65). Nothing / non-positive rate ⇒ (gross, 0).
splitGrossByTaxPct :: Maybe Double -> HighPrecMoney -> (HighPrecMoney, HighPrecMoney)
splitGrossByTaxPct mbPct gross = case mbPct of
  Just pct
    | pct > 0 ->
      let vat = HighPrecMoney (gross.getHighPrecMoney * (toRational pct / toRational (100 + pct)))
       in (gross - vat, vat)
  _ -> (gross, 0)

-- Time helpers (shared across getWalletTransactions, postWalletPayout, postWalletTopup)

-- | Convert a UTC time to a local Day given a timezone offset (seconds from UTC)
utcToLocalDay :: NominalDiffTime -> UTCTime -> Time.Day
utcToLocalDay timeDiff utcTime = Time.utctDay (Time.addUTCTime timeDiff utcTime)

-- | The redeemable-cutoff instant per the class config. Nothing = no cutoff configured:
--   everything is redeemable (callers that need a concrete bound use 'now', under which
--   nothing is post-cutoff — the same answer).

-- | Get the UTC time range for "today" given a timezone offset.
--   Returns (startOfDayUTC, endOfDayUTC).
todayRangeUTC :: NominalDiffTime -> UTCTime -> (UTCTime, UTCTime)
todayRangeUTC timeDiff now =
  let localDay = utcToLocalDay timeDiff now
      start = Time.addUTCTime (negate timeDiff) (Time.UTCTime localDay 0)
      end = Time.addUTCTime (negate timeDiff) (Time.UTCTime localDay 86399)
   in (start, end)

-- | Build a FinanceCtx from booking + ride data.
--   Resolves merchant name, shortId, address, supplier info, and TDS rate reason from DB.
--   This is the standard way to create a context for wallet operations.
buildFinanceCtx ::
  (BeamFlow m r, CacheFlow m r, EsqDBFlow m r, EncFlow m r) =>
  SRB.Booking ->
  DRide.Ride ->
  Maybe DP.Person ->
  Maybe DPanCard.DriverPanCard ->
  Maybe DDI.DriverInformation ->
  DTC.TransporterConfig ->
  Bool -> -- isOnline (True = online/card/platform-wallet, False = cash)
  Maybe Lib.Finance.Domain.Types.LedgerEntry.SettlementStatus ->
  m FinanceCtx
buildFinanceCtx booking ride mbDriver mbPanCard mbDriverInfo transporterConfig isOnline initialSettlementStatus = do
  mbFinanceFleetOwnerId <- QFDA.resolveFinanceFleetOwnerId ride.driverId ((.getId) <$> ride.fleetOwnerId)
  let merchantId = fromMaybe booking.providerId ride.merchantId
      mid = merchantId.getId
      mocid = booking.merchantOperatingCityId.getId
      (cType, cId) = case mbFinanceFleetOwnerId of
        Just fleetOwnerId -> (FLEET_OWNER, fleetOwnerId)
        Nothing -> (DRIVER, ride.driverId.getId)
  -- Resolve merchant info
  mbMerchant <- CQM.findById merchantId
  mbMerchantOpCity <- CQMOC.findById booking.merchantOperatingCityId
  let mName = mbMerchant <&> (.name)
      mGstin = (mbMerchantOpCity >>= (.gstin)) <|> (mbMerchant >>= (.gstin))
      mVatNumber = mbMerchant >>= (.vatNumber)
      mShortId = mbMerchant <&> (.shortId.getShortId)
      address =
        mbMerchantOpCity <&> \city ->
          fromMaybe (show city.city <> ", " <> show city.state <> ", " <> show city.country) city.address
  -- Resolve supplier info (fleet owner or driver) and detect LDC custom rate
  let configDefaultTdsRate = (.rate) <$> transporterConfig.taxConfig.defaultTdsRate
  (sName, sGSTIN, sVatNumber, sAddress, sId, hasCustomRate) <- case mbFinanceFleetOwnerId of
    Just fleetOwnerId -> do
      mbFleetInfo <- QFOI.findByPrimaryKey (Id fleetOwnerId)
      -- The GSTIN lives in the encrypted column; gstNumberDec maps to the legacy plaintext column, which is always written as NULL.
      mbFleetGstin <- decryptWithDefault (mbFleetInfo >>= (.gstNumber)) (mbFleetInfo >>= (.gstNumberDec))
      let customRate = mbFleetInfo >>= (.tdsRate) >>= \r -> if configDefaultTdsRate == Just r then Nothing else Just r
          formattedAddress = nonBlank (mbFleetInfo >>= (.stripeAddress) <&> formatStripeAddress) <|> nonBlank (mbFleetInfo >>= (.address))
      pure
        ( mbFleetInfo >>= (.fleetName),
          mbFleetGstin,
          mbFleetInfo >>= (.vatNumber),
          formattedAddress,
          Just fleetOwnerId,
          isJust customRate
        )
    Nothing -> do
      let customRate = mbDriverInfo >>= (.tdsRate) >>= \r -> if configDefaultTdsRate == Just r then Nothing else Just r
      mbIdentityInfo <- QDII.findByDriverId ride.driverId
      let driverAddress = nonBlank (mbIdentityInfo >>= (.address)) <|> nonBlank (mbDriverInfo >>= (.address))
      pure
        ( mbDriver <&> \d -> d.firstName <> maybe "" (" " <>) d.lastName,
          Nothing,
          Nothing,
          driverAddress,
          Just ride.driverId.getId,
          isJust customRate
        )
  -- Resolve PAN info from already-fetched DriverPanCard
  panDecrypted <- traverse (decrypt . (.panCardNumber)) mbPanCard
  let panTypeText = mbPanCard >>= (fmap show . (.docType))
  -- Compute TDS rate reason
  let rateReason = computeTdsRateReason mbPanCard hasCustomRate
  pure
    FinanceCtx
      { merchantId = mid,
        merchantOpCityId = mocid,
        currency = booking.currency,
        isOnline = isOnline,
        counterpartyType = cType,
        counterpartyId = cId,
        concernedIndividualId = Just ride.driverId.getId,
        referenceId = booking.id.getId,
        entityReferenceId = Nothing,
        entityReferenceType = Nothing,
        merchantName = mName,
        merchantShortId = mShortId,
        issuedByAddress = address,
        supplierName = sName,
        supplierGSTIN = sGSTIN,
        supplierVatNumber = sVatNumber,
        supplierAddress = sAddress,
        merchantGstin = mGstin,
        merchantVatNumber = mVatNumber,
        supplierId = sId,
        panOfParty = panDecrypted,
        panType = panTypeText,
        tdsRateReason = rateReason,
        emitLedgerEntries = maybe True (\DTC.InvoiceConfig {emitLedgerEntries = e} -> e) transporterConfig.invoiceConfig,
        fromLocationAddress = listToMaybe $ catMaybes [booking.fromLocation.address.area, booking.fromLocation.address.street, booking.fromLocation.address.city],
        issuedToName = Nothing,
        initialSettlementStatus = initialSettlementStatus,
        enableWalletGatedTierCheck = fromMaybe False transporterConfig.driverWalletConfig.enableWalletGatedTierCheck,
        buyerCounterpartyId = Just (normaliseBuyerCounterpartyId booking.bapId)
      }

normaliseBuyerCounterpartyId :: Text -> Text
normaliseBuyerCounterpartyId raw =
  let lowered = T.toLower (T.strip raw)
      withoutScheme = case T.stripPrefix "https://" lowered of
        Just rest -> rest
        Nothing -> fromMaybe lowered (T.stripPrefix "http://" lowered)
   in T.dropWhileEnd (== '/') withoutScheme

-- | Format a Stripe Address into a single text string for supplier_address on invoices.
formatStripeAddress :: Stripe.Address -> Text
formatStripeAddress addr =
  T.intercalate ", " $ mapMaybe nonBlank [addr.line1, addr.line2, addr.city, addr.state, addr.postal_code, addr.country]

-- | Resolve online-vs-cash for a booking from its attached payment method.
--   Cash / BoothOnline → False; any other instrument (Card / Wallet / UPI /
--   NetBanking) → True. Returns False when no payment method is attached
--   (treated as offline). Independent of the ride-end 'forceOnlineLedger'
--   override — that override lives at the ride-end call site.
resolveIsOnlineFromBooking ::
  (BeamFlow m r, CacheFlow m r, EsqDBFlow m r, MonadFlow m) =>
  SRB.Booking ->
  m Bool
resolveIsOnlineFromBooking booking = do
  mbPaymentMethod <- forM booking.paymentMethodId $ \paymentMethodId ->
    CQMPM.findByIdAndMerchantOpCityId paymentMethodId booking.merchantOperatingCityId
      >>= fromMaybeM (MerchantPaymentMethodNotFound paymentMethodId.getId)
  pure $ case mbPaymentMethod of
    Nothing -> False
    Just paymentMethod -> case paymentMethod.paymentInstrument of
      DMPM.Cash -> False
      DMPM.BoothOnline -> False
      _ -> True

-- | Build a minimal FinanceCtx without invoice fields (for callers that
--   only need transfers, not invoices).
financeCtxFromRide :: (EncFlow m r, MonadFlow m, EsqDBFlow m r, CacheFlow m r) => SRB.Booking -> DRide.Ride -> Maybe DPanCard.DriverPanCard -> Bool -> m FinanceCtx
financeCtxFromRide booking ride mbPanCard isOnline = do
  mbFinanceFleetOwnerId <- QFDA.resolveFinanceFleetOwnerId ride.driverId ((.getId) <$> ride.fleetOwnerId)
  let merchantId = fromMaybe booking.providerId ride.merchantId
      (cType, cId) = case mbFinanceFleetOwnerId of
        Just fleetOwnerId -> (FLEET_OWNER, fleetOwnerId)
        Nothing -> (DRIVER, ride.driverId.getId)
  panDecrypted <- traverse (decrypt . (.panCardNumber)) mbPanCard
  let panTypeText = mbPanCard >>= (fmap show . (.docType))
      rateReason = computeTdsRateReason mbPanCard False
  pure
    FinanceCtx
      { merchantId = merchantId.getId,
        merchantOpCityId = booking.merchantOperatingCityId.getId,
        currency = booking.currency,
        isOnline = isOnline,
        counterpartyType = cType,
        counterpartyId = cId,
        concernedIndividualId = Just ride.driverId.getId,
        referenceId = booking.id.getId,
        entityReferenceId = Nothing,
        entityReferenceType = Nothing,
        merchantName = Nothing,
        merchantShortId = Nothing,
        issuedByAddress = Nothing,
        supplierName = Nothing,
        supplierGSTIN = Nothing,
        supplierVatNumber = Nothing,
        supplierAddress = Nothing,
        merchantGstin = Nothing,
        merchantVatNumber = Nothing,
        supplierId = Nothing,
        panOfParty = panDecrypted,
        panType = panTypeText,
        tdsRateReason = rateReason,
        emitLedgerEntries = True,
        fromLocationAddress = listToMaybe $ catMaybes [booking.fromLocation.address.area, booking.fromLocation.address.street, booking.fromLocation.address.city],
        issuedToName = Nothing,
        initialSettlementStatus = Nothing,
        enableWalletGatedTierCheck = False, -- no transporterConfig in scope here; this function has no real callers today
        buyerCounterpartyId = Nothing
      }

counterpartyFromRole :: DP.Role -> CounterpartyType
counterpartyFromRole DP.FLEET_OWNER = FLEET_OWNER
counterpartyFromRole DP.FLEET_BUSINESS = FLEET_OWNER
counterpartyFromRole _ = DRIVER

-- Wallet entry delta (for topup/payout)

createWalletEntryDelta ::
  (BeamFlow m r, Lib.Finance.HasActorInfo m r, MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r, PostActionsEnv r) =>
  CounterpartyType ->
  Text -> -- Owner ID
  HighPrecMoney -> -- Delta (positive credit, negative debit)
  Currency ->
  Text -> -- Merchant ID
  Text -> -- Merchant operating city ID
  Text -> -- Reference type
  Text -> -- Reference ID
  Maybe Lib.Finance.Domain.Types.LedgerEntry.LedgerEntryMetadata ->
  m (Either FinanceError HighPrecMoney)
createWalletEntryDelta counterpartyType ownerId delta currency merchantId merchantOperatingCityId referenceType referenceId metadata =
  fmap fst <$> createWalletEntryDeltaWithEntryIds counterpartyType ownerId delta currency merchantId merchantOperatingCityId referenceType referenceId metadata

createWalletEntryDeltaWithEntryIds ::
  (BeamFlow m r, Lib.Finance.HasActorInfo m r, MonadFlow m, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r, PostActionsEnv r) =>
  CounterpartyType ->
  Text -> -- Owner ID
  HighPrecMoney -> -- Delta (positive credit, negative debit)
  Currency ->
  Text -> -- Merchant ID
  Text -> -- Merchant operating city ID
  Text -> -- Reference type
  Text -> -- Reference ID
  Maybe Lib.Finance.Domain.Types.LedgerEntry.LedgerEntryMetadata ->
  m (Either FinanceError (HighPrecMoney, [Id LedgerEntry]))
createWalletEntryDeltaWithEntryIds counterpartyType ownerId delta currency merchantId merchantOperatingCityId referenceType referenceId metadata = do
  if delta == 0
    then do
      mbBalance <- getWalletBalanceByOwner counterpartyType ownerId
      pure $ maybe (Left $ LedgerError AccountMismatch "Balance not found") (Right . (,[])) mbBalance
    else do
      -- Config read happens BEFORE the posting (its only use is ctx.enableWalletGatedTierCheck,
      -- which PostActions.runFinance dispatches on), so a missing config can no longer fail
      -- the call after the ledger write the way the old explicit dispatch could.
      transporterConfig <- getOneConfig (TransporterConfigDimensions {merchantOperatingCityId = merchantOperatingCityId}) Nothing >>= fromMaybeM (TransporterConfigNotFound merchantOperatingCityId)
      let ctx = buildDriverChargeCtx counterpartyType ownerId merchantId merchantOperatingCityId currency referenceId (fromMaybe False transporterConfig.driverWalletConfig.enableWalletGatedTierCheck)
          -- Direction + typing preserved from the historical direct posting: credit =
          -- platform funds the wallet (Expense leg), debit = wallet pays the platform
          -- (Revenue leg). Earning-ref credits stay UNSETTLED so a payout can claim them.
          mbSettlement = if delta > 0 && referenceType `elem` walletCreditRefs then Just UNSETTLED else Nothing
          post =
            if delta > 0
              then transferWithEntryType Lib.Finance.Domain.Types.LedgerEntry.Expense mbSettlement PlatformAsset OwnerLiability delta referenceType metadata
              else transferWithEntryType Lib.Finance.Domain.Types.LedgerEntry.Revenue mbSettlement OwnerLiability PlatformAsset (abs delta) referenceType metadata
      runFinance ctx (void post) >>= \case
        Left err -> pure $ Left err
        Right ((), entryIds) -> do
          mbBal <- getWalletBalanceByOwner counterpartyType ownerId
          pure $ maybe (Left $ LedgerError AccountMismatch "Balance not found") (Right . (,entryIds)) mbBal

-- Stripe charge ledger (payment / payout / connect-account) --------------------

-- | Which party funds a Stripe charge.
--   Platform → single entry BuyerAsset → SellerExpense (platform absorbs);
--   Customer → customer's grossed-up payment funds it (BuyerAsset → SellerRevenue);
--   Driver   → driver's wallet funds it (OwnerLiability → SellerRevenue).
data StripeChargeFunder = FundByPlatform | FundByCustomer | FundByDriver
  deriving (Eq, Show)

-- | Post the ledger legs for a Stripe charge, per the approved bearer model:
--     Customer/Driver: transfer_ SellerExpense SellerLiability amount  (platform expense + payable to Stripe)
--                      + funder leg: Customer → transfer BuyerAsset    SellerRevenue amount
--                                    Driver   → transfer OwnerLiability SellerRevenue amount
--     Platform:        transfer BuyerAsset SellerExpense amount        (platform absorbs; single entry)
--   The ctx MUST carry a DRIVER/FLEET_OWNER counterparty so the driver funding leg
--   hits the driver's OwnerLiability account (Seller*/Buyer* roles are hardwired).
recordStripeChargeLedger ::
  (MonadFlow m, BeamFlow m r, Lib.Finance.HasActorInfo m r, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r, PostActionsEnv r) =>
  FinanceCtx ->
  StripeChargeFunder ->
  HighPrecMoney ->
  Text ->
  m (Either FinanceError [Id LedgerEntry])
recordStripeChargeLedger ctx funder amount refType
  | amount <= 0 = pure (Right [])
  | otherwise = do
    result <- runFinance ctx $ case funder of
      FundByPlatform -> void $ transfer BuyerAsset SellerExpense amount refType Nothing
      FundByCustomer -> do
        -- owner liablity to seller liablity
        transfer_ SellerExpense SellerLiability amount refType
        void $ transfer BuyerAsset SellerRevenue amount refType Nothing
      FundByDriver -> do
        transfer_ SellerExpense SellerLiability amount refType
        void $ transfer OwnerLiability SellerRevenue amount refType Nothing
    pure (snd <$> result)

-- | Stripe payout charge Q = fixedFee + percentageRate% * amount (new model),
--   falling back to the legacy single-mode feeType/feeValue when the new fields
--   are unset. Capped at the payout amount.
computeStripePayoutFee :: DTC.PayoutFeeConfig -> HighPrecMoney -> HighPrecMoney
computeStripePayoutFee cfg amount =
  let usesNewModel = isJust cfg.fixedFee || isJust cfg.percentageRate
      fee =
        if usesNewModel
          then fromMaybe 0 cfg.fixedFee + amount * realToFrac (fromMaybe 0 cfg.percentageRate) / 100
          else case cfg.feeType of
            DTC.PERCENTAGE -> amount * cfg.feeValue / 100
            DTC.FIXED -> cfg.feeValue
   in min fee amount

-- Bearer → funder mappings (kept here so callers never touch the raw
-- constructors, which collide across the three bearer enums).

paymentBearerToFunder :: PaymentChargeBearer -> StripeChargeFunder
paymentBearerToFunder bearer = case bearer of
  PAYMENT_PLATFORM -> FundByPlatform
  PAYMENT_CUSTOMER -> FundByCustomer
  PAYMENT_DRIVER -> FundByDriver

payoutBearerToFunder :: DTC.PayoutChargeBearer -> StripeChargeFunder
payoutBearerToFunder bearer = case bearer of
  DTC.PLATFORM_BEARER -> FundByPlatform
  DTC.DRIVER_BEARER -> FundByDriver

connectBearerToFunder :: DTC.ConnectChargeBearer -> StripeChargeFunder
connectBearerToFunder bearer = case bearer of
  DTC.CONNECT_PLATFORM -> FundByPlatform
  DTC.CONNECT_DRIVER -> FundByDriver

createWalletHold ::
  (BeamFlow m r, Lib.Finance.HasActorInfo m r, EsqDBFlow m r, CacheFlow m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r, PostActionsEnv r) =>
  CounterpartyType ->
  Text -> -- Owner ID: driver or fleet owner depending on counterparty, hence untyped
  HighPrecMoney ->
  Currency ->
  Id DM.Merchant ->
  Id DMOC.MerchantOperatingCity ->
  Text -> -- Reference ID (rideId / bookingId / payoutRequestId)
  Maybe (Id DP.Person) -> -- Concerned driver: the individual the hold is for, even when the wallet is the fleet's
  Maybe Lib.Finance.Domain.Types.LedgerEntry.LedgerEntryMetadata ->
  m (Either FinanceError ())
createWalletHold counterpartyType ownerId amount currency merchantId merchantOperatingCityId referenceId mbConcernedDriverId metadata = do
  -- Idempotent per reference: an estimate already recorded as PENDING stays as-is.
  -- The hold is not a settled movement; end-ride posts the real deductions separately.
  mbExistingHold <- do
    mbAcc <- getWalletAccountByOwner counterpartyType ownerId
    maybe (pure Nothing) (\acc -> findPendingWalletHoldByReference acc.id referenceId) mbAcc
  case mbExistingHold of
    Just _ -> pure $ Right ()
    Nothing -> do
      let ctx =
            (buildDriverChargeCtx counterpartyType ownerId merchantId.getId merchantOperatingCityId.getId currency referenceId False)
              { FinanceCtx.concernedIndividualId = fmap (.getId) mbConcernedDriverId <|> (if counterpartyType == DRIVER then Just ownerId else Nothing)
              }
      result <- runFinance ctx $ void $ transferPendingWithEntryType Lib.Finance.Domain.Types.LedgerEntry.Revenue metadata OwnerLiability PlatformAsset amount walletReferenceStatutoryHold
      pure $ void result

findPendingWalletHoldByReference ::
  (BeamFlow m r) =>
  Id Account ->
  Text -> -- Reference ID
  m (Maybe LedgerEntry)
findPendingWalletHoldByReference ownerAccountId referenceId = do
  entries <- getEntriesByReference walletReferenceStatutoryHold referenceId
  pure $ find (\entry -> entry.fromAccountId == ownerAccountId && entry.status == PENDING) entries

getPendingWalletHoldAmountByReference ::
  (BeamFlow m r) =>
  CounterpartyType ->
  Text -> -- Owner ID
  Text -> -- Reference ID
  m HighPrecMoney
getPendingWalletHoldAmountByReference counterpartyType ownerId referenceId = do
  mbAcc <- getWalletAccountByOwner counterpartyType ownerId
  case mbAcc of
    Nothing -> pure 0
    Just acc -> maybe 0 (.amount) <$> findPendingWalletHoldByReference acc.id referenceId

voidWalletHoldByReference ::
  (BeamFlow m r, Finance.HasActorInfo m r) =>
  CounterpartyType ->
  Text -> -- Owner ID
  Text -> -- Reference ID
  Text -> -- Reason
  m ()
voidWalletHoldByReference counterpartyType ownerId referenceId reason = do
  mbOwnerAccount <- getWalletAccountByOwner counterpartyType ownerId
  case mbOwnerAccount of
    Nothing -> pure ()
    Just ownerAccount -> do
      entries <- getEntriesByReference walletReferenceStatutoryHold referenceId
      let pendingEntries = filter (\entry -> entry.fromAccountId == ownerAccount.id && entry.status == PENDING) entries
      forM_ pendingEntries $ \entry -> voidEntry entry.id reason

addWalletOfferHold :: (CacheFlow m r, MonadFlow m) => Text -> Text -> HighPrecMoney -> UTCTime -> m ()
addWalletOfferHold = addOfferHoldAtKey . makeWalletOfferHoldsKey

removeWalletOfferHold :: (CacheFlow m r, MonadFlow m) => Text -> Text -> m ()
removeWalletOfferHold = removeOfferHoldAtKey . makeWalletOfferHoldsKey

getWalletOfferHoldTotal :: (CacheFlow m r, MonadFlow m) => Text -> m HighPrecMoney
getWalletOfferHoldTotal = getOfferHoldTotalAtKey . makeWalletOfferHoldsKey

addPrepaidOfferHold :: (CacheFlow m r, MonadFlow m) => Text -> Text -> HighPrecMoney -> UTCTime -> m ()
addPrepaidOfferHold = addOfferHoldAtKey . makePrepaidOfferHoldsKey

removePrepaidOfferHold :: (CacheFlow m r, MonadFlow m) => Text -> Text -> m ()
removePrepaidOfferHold = removeOfferHoldAtKey . makePrepaidOfferHoldsKey

settlementWalletFinanceEnabled :: DM.Merchant -> DTC.TransporterConfig -> Bool
settlementWalletFinanceEnabled merchant transporterConfig =
  fromMaybe False merchant.prepaidSubscriptionAndWalletEnabled || transporterConfig.driverWalletConfig.enableDriverWallet

-- | Everything currently held against the wallet: PENDING ledger holds plus
--   live Redis offer holds.
getTotalWalletHoldBalance :: (BeamFlow m r, CacheFlow m r, MonadFlow m) => CounterpartyType -> Text -> m HighPrecMoney
getTotalWalletHoldBalance counterpartyType ownerId = do
  dbHoldBalance <- getWalletHoldBalanceByOwner counterpartyType ownerId
  offerHoldBalance <- getWalletOfferHoldTotal ownerId
  pure (dbHoldBalance + offerHoldBalance)

-- | Place the provisional wallet/prepaid holds for one driver's offer on a search try.
addOfferHoldsForSearchTry ::
  (CacheFlow m r, MonadFlow m) =>
  DTC.TransporterConfig ->
  Bool -> -- prepaid subscription & wallet enabled for the merchant
  Text -> -- hold owner: fleet owner when present, else driver
  Text -> -- searchTryId
  Maybe DMPM.PaymentInstrument ->
  HighPrecMoney -> -- base fare
  Maybe HighPrecMoney -> -- govt charges
  Maybe HighPrecMoney -> -- toll charges
  Maybe HighPrecMoney -> -- parking charge
  Maybe HighPrecMoney -> -- bufferedFare for this tier, from FareParameters
  UTCTime -> -- offer validTill
  m ()
addOfferHoldsForSearchTry transporterConfig isPrepaidEnabled holdOwnerId searchTryId paymentInstrument baseFare govtCharges tollCharges parkingCharge mbBufferedFare validTill = do
  when (cashWalletCheckEnabled transporterConfig.driverWalletConfig && shouldCheckCashWallet paymentInstrument) $ do
    let offerDeduction = estimateOfferDeductions transporterConfig.taxConfig (Just baseFare) mbBufferedFare govtCharges tollCharges parkingCharge
    when (offerDeduction > 0) $ addWalletOfferHold holdOwnerId searchTryId offerDeduction validTill
  when isPrepaidEnabled $ do
    let prepaidOfferHold = fromMaybe baseFare mbBufferedFare
    when (prepaidOfferHold > 0) $ addPrepaidOfferHold holdOwnerId searchTryId prepaidOfferHold validTill

-- | Release both the wallet and prepaid offer holds for a search try.
removeOfferHolds :: (CacheFlow m r, MonadFlow m) => Text -> Text -> m ()
removeOfferHolds ownerId searchTryId = do
  removeWalletOfferHold ownerId searchTryId
  removePrepaidOfferHold ownerId searchTryId

-- | The wallet a cash ride's statutory deductions are checked against, and the amount to hold:
--   Nothing when the check does not apply (online payment, or the city's cash wallet check is off).
cashRideWalletRequirement ::
  (BeamFlow m r, CacheFlow m r, EsqDBFlow m r, MonadFlow m) =>
  DTC.TransporterConfig ->
  Id DP.Person ->
  SRB.Booking ->
  Maybe Text -> -- fleet owner id, when the wallet is the fleet's
  m (Maybe (CounterpartyType, Text, HighPrecMoney))
cashRideWalletRequirement transporterConfig driverId booking mbFleetOwnerId = do
  isOnline <- resolveIsOnlineFromBooking booking
  pure $
    if isOnline || not (cashWalletCheckEnabled transporterConfig.driverWalletConfig)
      then Nothing
      else
        let (walletCounterpartyType, walletOwnerId) = case mbFleetOwnerId of
              Just fleetOwnerId -> (FLEET_OWNER, fleetOwnerId)
              Nothing -> (DRIVER, driverId.getId)
            holdAmount =
              estimateBufferedStatutoryDeductions
                transporterConfig.taxConfig
                (Just (Fare.fareSum booking.fareParams Nothing))
                booking.fareParams.bufferedFare
                booking.fareParams.govtCharges
                booking.fareParams.tollCharges
                (Just (fromMaybe 0 booking.fareParams.parkingCharge + fromMaybe 0 booking.fareParams.airportEntryFee + fromMaybe 0 booking.fareParams.airportEntryFeeTax))
         in Just (walletCounterpartyType, walletOwnerId, holdAmount)

-- | For a cash ride at assignment time: check the wallet can cover the buffered
--   statutory deductions (net of other outstanding offer holds), create the
--   authoritative PENDING ledger hold, and release this search try's offer hold.
--
--   The PENDING hold is the record that the check passed, so a booking that already
--   holds one is not checked again: an accept path that reserves before claiming the
--   booking, then calls initializeRide, checks the wallet once.
reserveWalletForCashRide ::
  (BeamFlow m r, CacheFlow m r, EsqDBFlow m r, MonadFlow m, Lib.Finance.HasActorInfo m r, Redis.HedisFlow m r, Redis.HedisLTSFlowEnv r, PostActionsEnv r) =>
  DTC.TransporterConfig ->
  DP.Person ->
  SRB.Booking ->
  Maybe Text -> -- fleet owner id, when the wallet is the fleet's
  Maybe Text -> -- searchTryId whose offer hold converts into this booking hold
  m ()
reserveWalletForCashRide transporterConfig driver booking mbFleetOwnerId mbSearchTryId = do
  mbRequirement <- cashRideWalletRequirement transporterConfig driver.id booking mbFleetOwnerId
  whenJust mbRequirement $ \(walletCounterpartyType, walletOwnerId, holdAmount) -> do
    let dwc = transporterConfig.driverWalletConfig
    -- The check must run before the booking is accepted, so a busy wallet lock fails the reservation
    -- (and the caller's cleanup releases the holds) instead of letting the cash ride through unchecked.
    checkRan <- liftIO (newIORef False)
    withOwnerLockOrSkip walletOwnerId $ do
      liftIO (writeIORef checkRan True)
      existingBookingHold <- getPendingWalletHoldAmountByReference walletCounterpartyType walletOwnerId booking.id.getId
      when (existingBookingHold <= 0) $ do
        availableBalance <- fromMaybe 0 <$> getWalletAvailableBalanceByOwner walletCounterpartyType walletOwnerId
        otherOfferHolds <- getWalletOfferHoldTotalExcluding walletOwnerId mbSearchTryId
        let minBalance = case mbFleetOwnerId of
              Just _ -> fromMaybe 0 dwc.fleetMinWalletAmountForCashRides
              Nothing -> fromMaybe 0 dwc.minWalletAmountForCashRides
        when (availableBalance - otherOfferHolds - holdAmount < minBalance) $
          throwError (InvalidRequest "Insufficient earnings balance to cover cash ride deductions.")
        when (holdAmount > 0) $ do
          _ <-
            createWalletHold walletCounterpartyType walletOwnerId holdAmount booking.currency booking.providerId booking.merchantOperatingCityId booking.id.getId (Just driver.id) Nothing
              >>= fromEitherM (\err -> InternalError ("Failed to create wallet hold: " <> show err))
          whenJust mbSearchTryId $ removeWalletOfferHold walletOwnerId
    didRun <- liftIO (readIORef checkRan)
    unless didRun $
      throwError (InvalidRequest "Wallet is busy; please try again.")

-- | Get all unsettled redeemable wallet entry IDs (credits + debits before cutoff).
--   Uses DB-level filtering for efficiency.
getRedeemableEntryIds ::
  (BeamFlow m r) =>
  Id Account ->
  UTCTime -> -- payout cutoff time
  m [Id LedgerEntry]
getRedeemableEntryIds accountId cutoff = do
  entries <- findUnsettledByAccountBeforeTime accountId cutoff
  pure $ map (.id) entries

data WalletPayoutEligibility = WalletPayoutEligibility
  { nonRedeemableBalance :: HighPrecMoney,
    redeemableBalance :: HighPrecMoney,
    processingPayoutBalance :: HighPrecMoney,
    redeemableEntryIds :: [Id LedgerEntry],
    merchantTransferAmount :: HighPrecMoney,
    -- | the cutoff instant the kernel computed this under (Nothing = no cutoff policy)
    cutoffAt :: Maybe UTCTime
  }

emptyWalletPayoutEligibility :: WalletPayoutEligibility
emptyWalletPayoutEligibility = WalletPayoutEligibility 0 0 0 [] 0 Nothing

-- | Driver wallet view over the kernel's 'FinanceBalance.BalanceBreakdown': the kernel
--   resolves policy, cutoff and eligibility; this only adds the driver-specific
--   merchant-transfer classification over the redeemable entries.
eligibilityFromBreakdown :: Id Account -> FinanceBalance.BalanceBreakdown -> WalletPayoutEligibility
eligibilityFromBreakdown accountId breakdown =
  WalletPayoutEligibility
    { nonRedeemableBalance = breakdown.nonRedeemable,
      redeemableBalance = breakdown.redeemable,
      processingPayoutBalance = breakdown.processingOut,
      redeemableEntryIds = map (.id) breakdown.redeemableEntries,
      merchantTransferAmount =
        sum
          [ entryNetForAccount accountId e
            | e <- breakdown.redeemableEntries,
              e.isOnline /= Just True || e.referenceType `elem` walletTransferFromMerchantRefs
          ],
      cutoffAt = breakdown.cutoffAt
    }

-- | Eligibility for a wallet account. Callers pass WHOSE account; everything else —
--   cutoff, policy, in-flight amounts — resolves inside the kernel. Nobody outside
--   this module computes or passes cutoffs.
--
--   Balances only: 'redeemableEntryIds' stays empty and 'merchantTransferAmount' 0, which
--   skips the read of the wallet's whole unsettled history. A payout, which has to name the
--   entries it covers, goes through 'computePayoutableBalance' instead.
getPayoutEligibilityData ::
  (BeamFlow m r) =>
  Text -> -- merchant operating city id (whose class config applies)
  Text -> -- owner id (for the legacy offer-hold key)
  Account ->
  m WalletPayoutEligibility
getPayoutEligibilityData merchantOperatingCityId ownerId walletAccount = do
  breakdown <- FinanceBalance.getBalanceAmountsWith alwaysRedeemableWalletRefs merchantOperatingCityId walletAccount [makeWalletOfferHoldsKey ownerId]
  pure $ eligibilityFromBreakdown walletAccount.id breakdown

-- | What a wallet payout may pay right now, and how it was arrived at.
data PayoutableBalance = PayoutableBalance
  { payoutableBalance :: HighPrecMoney,
    walletBalance :: HighPrecMoney,
    rideHoldBalance :: HighPrecMoney,
    offerHoldBalance :: HighPrecMoney,
    mbAccountId :: Maybe (Id Account),
    eligibility :: WalletPayoutEligibility,
    -- | the class policy this was computed under (defaults when no account exists yet)
    classConfig :: ResolvedAccountConfig,
    -- | redeemable-cutoff instant per the class config; Nothing = everything redeemable
    resolvedCutoff :: Maybe UTCTime
  }

-- | Payable amount shared by instant, adhoc and bulk payouts so they cannot drift.
--   The breakdown (redeemable cutoff, holds, minimum retained) comes from
--   'FinanceBalance.getBalanceBreakdown' under the given city's finance_account_config.
--   A class with no redeemableCutoff row reports everything redeemable, which is safe:
--   payout INITIATION in such a city is already blocked by transferOutEnabled = False
--   (the kernel's default), so this value only ever reaches displays there.
computePayoutableBalance ::
  (BeamFlow m r, CacheFlow m r) =>
  CounterpartyType ->
  Text -> -- merchant operating city id (whose class config applies)
  Text -> -- owner id
  m PayoutableBalance
computePayoutableBalance counterparty merchantOperatingCityId ownerId = do
  mbAccount <- getWalletAccountByOwner counterparty ownerId
  case mbAccount of
    Nothing ->
      pure
        PayoutableBalance
          { payoutableBalance = 0,
            walletBalance = 0,
            rideHoldBalance = 0,
            offerHoldBalance = 0,
            mbAccountId = Nothing,
            eligibility = emptyWalletPayoutEligibility,
            classConfig = defaultAccountConfig,
            resolvedCutoff = Nothing
          }
    Just walletAccount -> do
      breakdown <- FinanceBalance.getBalanceBreakdownWith alwaysRedeemableWalletRefs merchantOperatingCityId walletAccount [makeWalletOfferHoldsKey ownerId]
      when (isNothing breakdown.config.redeemableCutoff) $
        logWarning $ "finance_account_config has no redeemableCutoff for wallet account " <> walletAccount.id.getId <> " (owner " <> ownerId <> "); payouts stay gated by transferOutEnabled"
      pure
        PayoutableBalance
          { payoutableBalance = breakdown.available,
            walletBalance = breakdown.ledgerBalance,
            rideHoldBalance = breakdown.pendingHolds,
            offerHoldBalance = breakdown.offerHolds,
            mbAccountId = Just walletAccount.id,
            eligibility = eligibilityFromBreakdown walletAccount.id breakdown,
            classConfig = breakdown.config,
            resolvedCutoff = breakdown.cutoffAt
          }

walletPayoutLedgerRefs :: PayoutLedgerRefs
walletPayoutLedgerRefs =
  PayoutLedgerRefs
    { holdReferenceType = walletReferencePayout,
      settlementReferenceType = walletReferencePayoutSettlement,
      settlementToRole = PlatformAsset
    }

-- | True when the merchant has enabled PAN-Aadhaar-link based TDS (the cohort
-- model). Keyed off the cohort config being present (individualNotLinked).
panAadhaarLinkTdsEnabled :: DTC.TaxConfig -> Bool
panAadhaarLinkTdsEnabled taxConfig = isJust taxConfig.individualNotLinked

selectTds ::
  Maybe DPanCard.DriverPanCard ->
  DTC.TaxConfig ->
  Maybe DTC.TdsConfig
selectTds mbPanCard taxConfig
  | not (panAadhaarLinkTdsEnabled taxConfig) = Nothing
  | otherwise =
    let hasValidPan = maybe False (\pan -> pan.verificationStatus == Documents.VALID) mbPanCard
        isBusiness = (mbPanCard >>= (.docType)) == Just DPanCard.BUSINESS
        isPanLinkedToAadhaar =
          maybe False (\pan -> pan.panAadhaarLinkage == Just DPanCard.PAN_AADHAAR_LINKED) mbPanCard
     in if not hasValidPan
          then Just taxConfig.invalidPanTdsRate
          else
            if isBusiness
              then taxConfig.businessTds
              else
                if isPanLinkedToAadhaar
                  then taxConfig.individualLinked
                  else taxConfig.individualNotLinked

computeEffectiveTdsRate ::
  Maybe DPanCard.DriverPanCard -> -- PAN card info
  Maybe Double -> -- materialized TDS rate from driverInfo.tdsRate / fleetOwnerInfo.tdsRate
  DTC.TaxConfig -> -- merchant tax config
  Maybe Double -- effective rate
computeEffectiveTdsRate mbPanCard mbCustomRate taxConfig =
  case selectTds mbPanCard taxConfig of
    -- PAN-Aadhaar-link TDS: prefer the materialized rate, fall back to the
    -- cohort-selected rate.
    Just tds -> Just (fromMaybe tds.rate mbCustomRate)
    Nothing -> legacyTdsRate
  where
    hasValidPan = maybe False (\pan -> pan.verificationStatus == Documents.VALID) mbPanCard
    -- Legacy TDS (merchant hasn't enabled PAN-Aadhaar-link TDS): valid PAN →
    -- defaultTdsRate.rate (or custom override); invalid PAN → invalidPanTdsRate.rate.
    legacyTdsRate =
      if hasValidPan
        then mbCustomRate <|> ((.rate) <$> taxConfig.defaultTdsRate)
        else Just taxConfig.invalidPanTdsRate.rate

applyThresholdBenefit ::
  DTC.TaxConfig ->
  Maybe HighPrecMoney ->
  Maybe DPanCard.DriverPanCard ->
  HighPrecMoney ->
  HighPrecMoney ->
  HighPrecMoney
applyThresholdBenefit taxConfig mbCumulative mbPanCard currentBase rawAmount =
  case (selectTds mbPanCard taxConfig, mbCumulative) of
    (Nothing, _) -> rawAmount
    (_, Nothing) -> rawAmount
    (Just tds, Just cumulative) -> case tds.thresholdAmount of
      Nothing -> rawAmount
      Just thresh ->
        if cumulative + currentBase <= thresh
          then 0
          else rawAmount

-- | The minimum wallet balance a scheduled ride needs, when the driver's wallet is below it.
-- Nothing when the ride is not scheduled, is already open to every driver, needs no minimum, or the driver has enough.
-- The fare policy's floor wins over the city's. It is looked up only when the check applies.
getScheduledRideMinBalanceIfShort ::
  (BeamFlow m r) =>
  DTC.TransporterConfig ->
  Bool ->
  UTCTime ->
  UTCTime ->
  m (Maybe HighPrecMoney) ->
  Text ->
  m (Maybe HighPrecMoney)
getScheduledRideMinBalanceIfShort transporterConfig isScheduled pickupTime now getFarePolicyFloor driverId
  | not isScheduled || isScheduledOpenToAll transporterConfig.scheduledRideOpenToAllThresholdMinutes pickupTime now = pure Nothing
  | otherwise = do
    mbFarePolicyFloor <- getFarePolicyFloor
    let minBalance = mbFarePolicyFloor <|> transporterConfig.driverWalletConfig.minWalletAmountForScheduledRides
    walletOk <- hasMinWalletBalance counterpartyDriver minBalance driverId
    pure $ if walletOk then Nothing else minBalance

driverInvoiceParty :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DMOC.MerchantOperatingCity -> Id DP.Person -> Maybe (Id DP.Person) -> m (Maybe Text, Maybe Text)
driverInvoiceParty merchantOpCityId driverId mbFleetOwnerId = do
  let partyId = fromMaybe driverId mbFleetOwnerId
  mbPerson <- QPerson.findById partyId
  mbFleetInfo <- maybe (pure Nothing) QFOI.findByPrimaryKey mbFleetOwnerId
  mbBuyerGstinRow <- QDG.findByDriverId partyId
  mbOpCity <- CQMOC.findById merchantOpCityId
  let opCityAddress = mbOpCity <&> \opCity -> fromMaybe (show opCity.city <> ", " <> show opCity.state <> ", " <> show opCity.country) opCity.address
  pure ((mbFleetInfo >>= (.fleetName)) <|> (mbPerson <&> (.firstName)), resolveInvoiceIssuedToAddress mbBuyerGstinRow mbFleetInfo <$> opCityAddress)
