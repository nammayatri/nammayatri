{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Invoice rows for the deductions a driver / fleet owner paid, read from the finance ledger.
--
--   A ledger entry is a deduction when it went FROM the owner's wallet TO a Bridge (seller)
--   account (wallet subscription fees included), so a new kind of charge shows up with no change
--   here. Two fixed exceptions the accounts can't tell apart:
--     * the driver cancellation penalty goes to the owner's own expense account, yet is a charge;
--     * refunds of a deduction come back through the same accounts as bonuses, so they are
--       matched by type and shown as minus rows.
--   Each kind becomes one Fare row plus one Tax row sharing a groupId, which the renderer
--   pairs into one row with inline VAT ('Lib.Finance.Invoice.RenderTemplate.attachTaxToFares').
module SharedLogic.Finance.DeductionInvoice
  ( DeductionAccounts (..),
    buildDeductionLineItems,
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
--   customer paid, a subscription fee paid again another way). Matched by type, because bonuses
--   reach the wallet through the same accounts.
creditReferenceTypes :: [Text]
creditReferenceTypes =
  [ walletReferenceRideFareRefundCommission,
    walletReferenceCancellationRefundCommission,
    walletReferencePaymentChargeRefund,
    walletReferencePaymentChargeRefundVAT,
    walletReferencePaymentChargePaidByCustomer,
    walletReferenceDriverCancellationCharges,
    WalletSubscription.walletReferenceLatePaymentCredit
  ]
    <> concatMap
      ( \r ->
          [ walletReferenceRideFareRefundCommissionTax r,
            walletReferenceCancellationRefundCommissionTax r,
            walletReferencePaymentChargeTaxPaidByCustomer r
          ]
      )
      taxRegimes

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

-- | One Fare row per deduction kind (+ a Tax row when it carried VAT/GST); credits are negative rows.
--   Kinds with nothing in the period give no row; the largest kind comes first, credits last.
buildDeductionLineItems :: Bool -> DeductionAccounts -> [LE.LedgerEntry] -> [InvoiceI.InvoiceLineItem]
buildDeductionLineItems isVat accounts entries = concatMap kindRows (sortOn (\(_, (base, _, _)) -> Down base) (Map.toList totals))
  where
    kindOf ref = fromMaybe ref (taxBaseReferenceType ref)
    counted = [(entry, counts, amount) | entry <- entries, Just (counts, amount) <- [deductionAmount accounts entry]]
    shownKinds = Set.fromList [kindOf entry.referenceType | (entry, Always, _) <- counted]
    kept = [(entry, amount) | (entry, counts, amount) <- counted, counts == Always || Set.member (kindOf entry.referenceType) shownKinds]
    totals :: Map.Map Text (HighPrecMoney, HighPrecMoney, Maybe Text)
    totals =
      Map.fromListWith
        (\(b1, t1, r1) (b2, t2, r2) -> (b1 + b2, t1 + t2, r1 <|> r2))
        [ case taxBaseReferenceType entry.referenceType of
            Just baseRef -> (baseRef, (0, amount, Just entry.referenceType))
            Nothing -> (entry.referenceType, (amount, 0, Nothing))
          | (entry, amount) <- kept
        ]
    kindRows (baseRef, (base, tax, mbTaxRef))
      | base == 0 && tax == 0 = []
      | otherwise =
        mkRow baseRef baseRef base InvoiceI.Fare :
          [mkRow baseRef taxRef tax InvoiceI.Tax | tax /= 0, Just taxRef <- [mbTaxRef]]
    mkRow baseRef ref amount itemType =
      InvoiceI.InvoiceLineItem
        { description = referenceTypeToItemName isVat ref,
          descriptionType = Nothing,
          quantity = 1,
          unitPrice = amount,
          lineTotal = amount,
          isExternalCharge = False,
          groupId = Just (ledgerGroupId baseRef),
          itemType = Just itemType
        }
