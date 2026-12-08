{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | English name of a wallet ledger reference type, shared by the wallet screens and the
--   deduction invoices (kept out of "Domain.Action.UI.DriverWallet" so finance flows that
--   DriverWallet itself imports, like payouts, can use it without an import cycle).
module SharedLogic.Finance.WalletItemName
  ( referenceTypeToItemName,
    legacyReferenceTypes,
  )
where

import qualified BecknV2.OnDemand.FareBreakup.Tax as Tax
import qualified Data.Map.Strict as Map
import Kernel.Prelude
import SharedLogic.Finance.Prepaid (tdsReimbursementReferenceType)
import SharedLogic.Finance.Wallet
import qualified SharedLogic.Finance.WalletSubscription as WalletSubscription

referenceTypeToItemName :: Bool -> Text -> Text
referenceTypeToItemName isVat storedRef
  | ref == walletReferenceBaseRide = "Ride Earnings"
  | ref == walletReferenceTollCharges = "Toll Charges"
  | ref == walletReferenceParkingCharges = "Parking Charges"
  | ref == walletReferenceAirportEntryFeeCharges = "Airport Entry Fee"
  | ref `elem` [walletReferenceTollChargesTax Tax.VAT, walletReferenceTollChargesTax Tax.GST] = "Toll Charges " <> taxLabel
  | ref `elem` [walletReferenceParkingChargesTax Tax.VAT, walletReferenceParkingChargesTax Tax.GST] = "Parking Charges " <> taxLabel
  | ref `elem` [walletReferenceAirportEntryFeeChargesTax Tax.VAT, walletReferenceAirportEntryFeeChargesTax Tax.GST] = "Airport Entry Fee " <> taxLabel
  | ref == walletReferenceTopup = "Wallet Top-up"
  | ref == walletReferenceRideTax Tax.GST = "GST"
  | ref == walletReferenceRideTax Tax.VAT = "VAT"
  | ref == walletReferenceTDSDeduction = "TDS"
  | ref == walletReferenceTDSDeductionCancellation = "TDS (Cancellation)"
  | ref == tdsReimbursementReferenceType = "TDS Reimbursement"
  | ref == walletReferencePayout = "Withdrawal"
  | ref == walletReferenceGateDriverFee = "Gate Fee"
  | ref == walletReferenceAirportCashRecharge = "Airport cash recharge (booth)"
  | ref == walletReferenceAirportCashWithdrawal = "Airport cash withdrawal (booth)"
  | ref == walletReferenceDiscounts = "Discounts Incl. " <> taxLabel
  | ref == walletReferenceMinimumGuaranteeBonus = "Minimum Guarantee Bonus"
  | ref == walletReferenceIncentiveBonus = "Incentive Bonus"
  | ref == walletReferenceCustomerCancellationCharges = "Cancellation Fee"
  | ref `elem` [walletReferenceCustomerCancellationTax Tax.GST, walletReferenceCustomerCancellationTax Tax.VAT] = "Cancellation Fee " <> taxLabel
  | ref == walletReferenceCommission = "Commission"
  | ref `elem` [walletReferenceCommissionTax Tax.VAT, walletReferenceCommissionTax Tax.GST] = "Commission " <> taxLabel
  | ref == walletReferenceCancellationCommission = "Cancellation Commission"
  | ref `elem` [walletReferenceCancellationCommissionTax Tax.VAT, walletReferenceCancellationCommissionTax Tax.GST] = "Cancellation Commission " <> taxLabel
  | ref == walletReferenceDeductedAtPaymentByPlatform = "Deducted at Payment by Platform"
  | ref == walletReferencePaymentChargePaidByCustomer = "Payment Charge Paid by Customer"
  | ref `elem` [walletReferencePaymentChargeTaxPaidByCustomer Tax.VAT, walletReferencePaymentChargeTaxPaidByCustomer Tax.GST] = "Payment Charge " <> taxLabel <> " Paid by Customer"
  | ref == walletReferencePGPaymentCharges = "Payment Charge"
  | ref `elem` [walletReferencePGPaymentChargesTax Tax.VAT, walletReferencePGPaymentChargesTax Tax.GST] = "Payment Charge " <> taxLabel
  | ref == walletReferencePGPayoutCharges = "Payout Charge"
  | ref == walletReferenceConnectAccountCharges = "Connect Account Charge"
  | ref == walletReferenceDriverCancellationCharges = "Driver Cancellation Penalty"
  | ref == walletReferenceRideFareRefundCommission = "Commission Refund"
  | ref `elem` [walletReferenceRideFareRefundCommissionTax Tax.VAT, walletReferenceRideFareRefundCommissionTax Tax.GST] = "Commission Refund " <> taxLabel
  | ref == walletReferenceCancellationRefundCommission = "Cancellation Commission Refund"
  | ref `elem` [walletReferenceCancellationRefundCommissionTax Tax.VAT, walletReferenceCancellationRefundCommissionTax Tax.GST] = "Cancellation Commission Refund " <> taxLabel
  | ref == walletReferencePaymentChargeRefund = "Payment Charge Refund"
  | ref == walletReferencePaymentChargeRefundVAT = "Payment Charge Refund VAT"
  | ref == WalletSubscription.walletReferenceSubscriptionFee = "Subscription Fee"
  | ref `elem` [WalletSubscription.walletReferenceSubscriptionTax Tax.VAT, WalletSubscription.walletReferenceSubscriptionTax Tax.GST] = "Subscription Fee " <> taxLabel
  | ref == WalletSubscription.walletReferenceSubscriptionPenalty = "Cancellation Penalty"
  | ref == WalletSubscription.walletReferenceMigratedDues = "Pending Dues"
  | ref `elem` [WalletSubscription.walletReferenceMigratedDuesTax Tax.VAT, WalletSubscription.walletReferenceMigratedDuesTax Tax.GST] = "Pending Dues " <> taxLabel
  | ref == WalletSubscription.walletReferenceMigratedDuesPenalty = "Pending Cancellation Penalty"
  | ref == WalletSubscription.walletReferenceAutopayRecharge = "Wallet Recharge (Autopay)"
  | ref == WalletSubscription.walletReferenceLatePaymentCredit = "Late Payment Credited"
  | ref == WalletSubscription.walletReferenceBehaviourPenalty = "Penalty"
  | otherwise = ref
  where
    ref = Map.findWithDefault storedRef storedRef legacyReferenceTypes
    taxLabel = if isVat then "VAT" else "GST"

legacyReferenceTypes :: Map.Map Text Text
legacyReferenceTypes =
  Map.fromList
    [ ("GSTOnline", walletReferenceRideTax Tax.GST),
      ("GSTCash", walletReferenceRideTax Tax.GST),
      ("VATOnline", walletReferenceRideTax Tax.VAT),
      ("VATCash", walletReferenceRideTax Tax.VAT),
      ("TDSDeductionOnline", walletReferenceTDSDeduction),
      ("TDSDeductionCash", walletReferenceTDSDeduction),
      ("CommissionOnline", walletReferenceCommission),
      ("CommissionCash", walletReferenceCommission),
      ("CommissionVATOnline", walletReferenceCommissionTax Tax.VAT),
      ("CommissionVATCash", walletReferenceCommissionTax Tax.VAT),
      ("DiscountsOnline", walletReferenceDiscounts),
      ("DiscountsCash", walletReferenceDiscounts)
    ]
