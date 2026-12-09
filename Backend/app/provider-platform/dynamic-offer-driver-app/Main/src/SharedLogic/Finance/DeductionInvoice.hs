{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Monthly invoices for the deductions a driver / fleet owner paid, read from the finance ledger.
--
--   A ledger entry is a deduction when it went FROM the owner's wallet TO a Bridge (seller)
--   account (wallet subscription fees included), so a new kind of charge shows up with no change
--   here. Two fixed exceptions the accounts can't tell apart:
--     * penalties go to the owner's own expense account, yet are charges;
--     * credits that undo a deduction (refunds, a waived penalty) come back through the same
--       accounts as bonuses, so they are matched by type and netted into the charge they undo.
--   Deductions are split into one invoice per type ('deductionInvoiceOf'); in each, a kind is one
--   Fare row plus one Tax row sharing a groupId, which the renderer pairs into one row with inline
--   VAT ('Lib.Finance.Invoice.RenderTemplate.attachTaxToFares').
module SharedLogic.Finance.DeductionInvoice
  ( DeductionAccounts (..),
    buildDeductionInvoices,
    ledgerGroupReferenceType,
  )
where

import qualified BecknV2.OnDemand.FareBreakup.Tax as Tax
import Control.Applicative ((<|>))
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import qualified Data.Set as Set
import qualified Data.Text as T
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney)
import Kernel.Types.Id (Id)
import Lib.Finance.Domain.Types.Account (Account)
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import qualified Lib.Finance.Invoice.Interface as InvoiceI
import SharedLogic.Finance.Wallet
import SharedLogic.Finance.WalletItemName (referenceTypeToItemName)
import qualified SharedLogic.Finance.WalletSubscription as WalletSubscription

-- | The accounts that decide whether an entry is a deduction.
data DeductionAccounts = DeductionAccounts
  { ownerWallet :: Id Account, -- the owner's OwnerLiability account
    ownerExpense :: Maybe (Id Account), -- the owner's OwnerExpense account (penalties)
    platformAccounts :: [Id Account] -- Bridge's (SELLER) revenue and liability accounts
  }

taxRegimes :: [Tax.Regime]
taxRegimes = [Tax.VAT, Tax.GST]

-- | Penalties charged by Bridge but posted to the owner's own expense account.
penaltyReferenceTypes :: [Text]
penaltyReferenceTypes =
  [ walletReferenceDriverCancellationCharges,
    WalletSubscription.walletReferenceSubscriptionPenalty,
    WalletSubscription.walletReferenceMigratedDuesPenalty,
    WalletSubscription.walletReferenceBehaviourPenalty
  ]

-- | Credits into the wallet that undo a deduction (refunds, a waived penalty, a payment charge the
--   customer paid, a subscription fee paid again another way), with the charge each one undoes; the
--   credit is netted into that charge. Matched by type, because bonuses reach the wallet through
--   the same accounts. A credit's tax nets into the charge's tax ("RideFareRefundCommissionVAT"
--   pairs with "RideFareRefundCommission", see 'taxBaseReferenceType').
creditCharges :: [(Text, Text)]
creditCharges =
  [ (walletReferenceRideFareRefundCommission, walletReferenceCommission),
    (walletReferenceCancellationRefundCommission, walletReferenceCancellationCommission),
    (walletReferencePaymentChargeRefund, walletReferencePGPaymentCharges),
    (walletReferencePaymentChargePaidByCustomer, walletReferencePGPaymentCharges),
    (walletReferenceDriverCancellationCharges, walletReferenceDriverCancellationCharges),
    (WalletSubscription.walletReferenceLatePaymentCredit, WalletSubscription.walletReferenceSubscriptionFee)
  ]

creditReferenceTypes :: [Text]
creditReferenceTypes =
  map fst creditCharges
    <> [walletReferencePaymentChargeRefundVAT]
    <> concatMap
      ( \r ->
          [ walletReferenceRideFareRefundCommissionTax r,
            walletReferenceCancellationRefundCommissionTax r,
            walletReferencePaymentChargeTaxPaidByCustomer r
          ]
      )
      taxRegimes

-- | The invoice a deduction kind is billed on: kinds of one family share an invoice, any other kind
--   (payment charge, payout charge, connect account charge, a new charge) gets its own.
--   A shared invoice is keyed by its main kind's reference type; penalties have none, hence their own key.
deductionInvoiceOf :: Text -> Text
deductionInvoiceOf kind
  | kind `elem` [walletReferenceCommission, walletReferenceCancellationCommission] = walletReferenceCommission
  | kind `elem` [WalletSubscription.walletReferenceSubscriptionFee, WalletSubscription.walletReferenceMigratedDues] = WalletSubscription.walletReferenceSubscriptionFee
  | kind `elem` penaltyReferenceTypes = penaltiesInvoiceKey
  | otherwise = kind

penaltiesInvoiceKey :: Text
penaltiesInvoiceKey = "Penalties"

-- | The charge a tax entry belongs to. Tax types are named @<Charge>VAT@ / @<Charge>GST@
--   ("CommissionVAT" -> "Commission"); the customer-paid payment charge tax and the subscription fee
--   tax ("WalletSubscriptionVAT" for "WalletSubscriptionFee") are the exceptions.
taxBaseReferenceType :: Text -> Maybe Text
taxBaseReferenceType ref
  | ref `elem` map walletReferencePaymentChargeTaxPaidByCustomer taxRegimes = Just walletReferencePaymentChargePaidByCustomer
  | ref `elem` map WalletSubscription.walletReferenceSubscriptionTax taxRegimes = Just WalletSubscription.walletReferenceSubscriptionFee
  | otherwise = T.stripSuffix "VAT" ref <|> T.stripSuffix "GST" ref

ledgerGroupPrefix :: Text
ledgerGroupPrefix = "ledger:"

-- | groupId of the rows of one deduction kind; also tells the renderer the row came from the ledger.
ledgerGroupId :: Text -> Text
ledgerGroupId baseRef = ledgerGroupPrefix <> baseRef

-- | The ledger reference type behind a row's groupId; Nothing for rows copied from per-ride invoices.
ledgerGroupReferenceType :: Maybe Text -> Maybe Text
ledgerGroupReferenceType mbGroupId = mbGroupId >>= T.stripPrefix ledgerGroupPrefix

-- | Whether an entry always counts, or only when the charge it is the tax of is on the invoice.
data Counts = Always | WithItsCharge deriving (Eq)

-- | Signed amount of an entry on the invoice: + for a deduction, - for a credit that undoes one.
deductionAmount :: DeductionAccounts -> LE.LedgerEntry -> Maybe (Counts, HighPrecMoney)
deductionAmount accounts entry
  | entry.status == LE.VOIDED || isJust entry.reversalOf || isJust entry.reversedBy = Nothing
  | fromWallet && entry.toAccountId `elem` accounts.platformAccounts = Just (Always, entry.amount)
  | fromWallet && Just entry.toAccountId == accounts.ownerExpense && ref `elem` penaltyReferenceTypes = Just (Always, entry.amount)
  | entry.toAccountId == accounts.ownerWallet && ref `elem` creditReferenceTypes = Just (Always, negate entry.amount)
  -- tax paid from the wallet elsewhere (the government): only with a charge shown here, so a cash
  -- ride's GST or the airport fee's VAT stay out
  | fromWallet && isJust (taxBaseReferenceType ref) = Just (WithItsCharge, entry.amount)
  | otherwise = Nothing
  where
    ref = entry.referenceType
    fromWallet = entry.fromAccountId == accounts.ownerWallet

-- | One invoice per deduction type, keyed by 'deductionInvoiceOf', each with one Fare row per kind
--   (+ a Tax row when it carried VAT/GST), credits already netted in. Kinds that net to nothing give
--   no row and an invoice that nets to zero or less (refunds of an earlier month) is left out; the
--   largest kind comes first.
buildDeductionInvoices :: Bool -> DeductionAccounts -> [LE.LedgerEntry] -> [(Text, [InvoiceI.InvoiceLineItem])]
buildDeductionInvoices isVat accounts entries =
  filter ((> 0) . sum . map (.lineTotal) . snd) . Map.toList $
    Map.fromListWith (flip (<>)) [(deductionInvoiceOf kind, kindRows row) | row@(kind, _) <- sortOn (\(_, (base, _, _)) -> Down base) (Map.toList totals)]
  where
    -- the charge an entry counts towards: a tax goes to its charge, a credit to the charge it undoes
    kindOf ref = let base = fromMaybe ref (taxBaseReferenceType ref) in fromMaybe base (lookup base creditCharges)
    isTax = isJust . taxBaseReferenceType
    counted = [(entry, counts, amount) | entry <- entries, Just (counts, amount) <- [deductionAmount accounts entry]]
    shownKinds = Set.fromList [kindOf entry.referenceType | (entry, Always, _) <- counted]
    kept = [(entry, amount) | (entry, counts, amount) <- counted, counts == Always || Set.member (kindOf entry.referenceType) shownKinds]
    -- per kind: base total, tax total, and the tax type naming the Tax row (the charge's own tax
    -- type when present, else a credit's)
    totals :: Map.Map Text (HighPrecMoney, HighPrecMoney, Maybe Text)
    totals =
      Map.fromListWith
        (\(b1, t1, r1) (b2, t2, r2) -> (b1 + b2, t1 + t2, preferChargeTax r1 r2))
        [ if isTax ref
            then (kindOf ref, (0, amount, Just ref))
            else (kindOf ref, (amount, 0, Nothing))
          | (entry, amount) <- kept,
            let ref = entry.referenceType
        ]
    preferChargeTax r1 r2 = case filter (not . isCreditTax) (catMaybes [r1, r2]) of
      chargeTax : _ -> Just chargeTax
      [] -> r1 <|> r2
    isCreditTax ref = maybe False (`elem` map fst creditCharges) (taxBaseReferenceType ref)
    kindRows (kind, (base, tax, mbTaxRef))
      | base == 0 && tax == 0 = []
      | otherwise =
        mkRow kind kind base InvoiceI.Fare :
          [mkRow kind taxRef tax InvoiceI.Tax | tax /= 0, Just taxRef <- [mbTaxRef]]
    mkRow kind ref amount itemType =
      InvoiceI.InvoiceLineItem
        { description = referenceTypeToItemName isVat ref,
          descriptionType = Nothing,
          quantity = 1,
          unitPrice = amount,
          lineTotal = amount,
          isExternalCharge = False,
          groupId = Just (ledgerGroupId kind),
          itemType = Just itemType
        }
