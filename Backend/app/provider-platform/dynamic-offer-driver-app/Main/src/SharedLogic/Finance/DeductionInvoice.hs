{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | Monthly deduction invoices of a driver / fleet owner, read from the finance ledger.
--   A deduction is an entry from the owner's wallet to a Bridge account, so a new kind of charge needs
--   no change here. Matched by type instead: credits that undo a deduction (refunds), as the accounts
--   can't tell them from other entries, and the subscription fee's tax, which is paid to the government.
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
import qualified Data.Text as T
import Domain.Action.UI.DriverWallet (referenceTypeToItemName)
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney)
import Kernel.Types.Id (Id)
import Lib.Finance.Domain.Types.Account (Account)
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import qualified Lib.Finance.Invoice.Interface as InvoiceI
import SharedLogic.Finance.Wallet
import qualified SharedLogic.Finance.WalletSubscription as WalletSubscription

-- | What decides whether an entry is a deduction.
data DeductionAccounts = DeductionAccounts
  { ownerWallet :: Id Account,
    platformAccounts :: [Id Account], -- Bridge's revenue and liability accounts
    postpaidFeeInvoiceOn :: Bool -- the city invoices each subscription fee payment (invoiceConfig.enablePostpaidFeeInvoice)
  }

-- | Bridge charges already invoiced when they are debited: migrated dues, and the subscription fee where
--   the city issues the postpaid fee invoice. Elsewhere the subscription fee is a deduction like the others.
invoicedElsewhere :: DeductionAccounts -> [Text]
invoicedElsewhere accounts =
  WalletSubscription.walletReferenceMigratedDues : [WalletSubscription.walletReferenceSubscriptionFee | accounts.postpaidFeeInvoiceOn]

-- | The subscription fee's tax, which goes from the wallet to the government's account, not Bridge's.
subscriptionFeeTaxes :: [Text]
subscriptionFeeTaxes = map WalletSubscription.walletReferenceSubscriptionTax [Tax.VAT, Tax.GST]

-- | Credits that undo a deduction, with the charge each one is netted into (its tax into the charge's tax).
creditCharges :: [(Text, Text)]
creditCharges =
  [ (walletReferenceRideFareRefundCommission, walletReferenceCommission),
    (walletReferenceCancellationRefundCommission, walletReferenceCancellationCommission),
    (walletReferencePaymentChargeRefund, walletReferencePGPaymentCharges),
    (walletReferencePaymentChargePaidByCustomer, walletReferencePGPaymentCharges)
  ]

-- | The charge a credit is netted into; a credit's tax ("RideFareRefundCommissionVAT") counts as the credit.
creditCharge :: Text -> Maybe Text
creditCharge ref = lookup (fromMaybe ref (taxBaseReferenceType ref)) creditCharges

-- | The invoice a deduction kind is billed on: cancellation commission shares the commission one, any other kind gets its own.
deductionInvoiceOf :: Text -> Text
deductionInvoiceOf kind = if kind == walletReferenceCancellationCommission then walletReferenceCommission else kind

-- | The charge a tax entry belongs to: @<Charge>VAT@ / @<Charge>GST@, apart from one named differently.
taxBaseReferenceType :: Text -> Maybe Text
taxBaseReferenceType ref
  | ref `elem` map walletReferencePaymentChargeTaxPaidByCustomer [Tax.VAT, Tax.GST] = Just walletReferencePaymentChargePaidByCustomer
  | ref `elem` subscriptionFeeTaxes = Just WalletSubscription.walletReferenceSubscriptionFee
  | otherwise = T.stripSuffix "VAT" ref <|> T.stripSuffix "GST" ref

-- | Prefix of a ledger row's groupId (+ its kind); tells the renderer the row came from the ledger.
ledgerGroupPrefix :: Text
ledgerGroupPrefix = "ledger:"

-- | The ledger reference type behind a row's groupId; Nothing for rows copied from per-ride invoices.
ledgerGroupReferenceType :: Maybe Text -> Maybe Text
ledgerGroupReferenceType mbGroupId = mbGroupId >>= T.stripPrefix ledgerGroupPrefix

-- | Signed amount of a SETTLED entry on the invoice: + for a deduction, - for a credit that undoes one.
deductionAmount :: DeductionAccounts -> LE.LedgerEntry -> Maybe HighPrecMoney
deductionAmount accounts entry
  | entry.status /= LE.SETTLED || isJust entry.reversalOf || isJust entry.reversedBy = Nothing
  | fromWallet && entry.toAccountId `elem` accounts.platformAccounts && ref `notElem` invoicedElsewhere accounts = Just entry.amount
  | fromWallet && ref `elem` subscriptionFeeTaxes && WalletSubscription.walletReferenceSubscriptionFee `notElem` invoicedElsewhere accounts = Just entry.amount
  | entry.toAccountId == accounts.ownerWallet && isJust (creditCharge ref) = Just (negate entry.amount)
  | otherwise = Nothing
  where
    ref = entry.referenceType
    fromWallet = entry.fromAccountId == accounts.ownerWallet

-- | One invoice per deduction type, with a Fare row (+ Tax row) per kind and credits netted in. An
--   invoice that nets to zero or less (refunds of an earlier month) is left out.
buildDeductionInvoices :: Bool -> DeductionAccounts -> [LE.LedgerEntry] -> [(Text, [InvoiceI.InvoiceLineItem])]
buildDeductionInvoices isVat accounts entries =
  filter ((> 0) . sum . map (.lineTotal) . snd) . Map.toList $
    Map.fromListWith (flip (<>)) [(deductionInvoiceOf kind, kindRows row) | row@(kind, _) <- sortOn (\(_, (base, _)) -> Down base) (Map.toList totals)]
  where
    kindOf ref = fromMaybe (fromMaybe ref (taxBaseReferenceType ref)) (creditCharge ref)
    totals :: Map.Map Text (HighPrecMoney, HighPrecMoney)
    totals =
      Map.fromListWith
        (\(b1, t1) (b2, t2) -> (b1 + b2, t1 + t2))
        [ (kindOf ref, if isJust (taxBaseReferenceType ref) then (0, amount) else (amount, 0))
          | entry <- entries,
            let ref = entry.referenceType,
            Just amount <- [deductionAmount accounts entry]
        ]
    kindRows (kind, (base, tax))
      | base == 0 && tax == 0 = []
      | otherwise =
        let name = referenceTypeToItemName isVat kind
         in mkRow kind name base InvoiceI.Fare : [mkRow kind (name <> " " <> if isVat then "VAT" else "GST") tax InvoiceI.Tax | tax /= 0]
    mkRow kind name amount itemType =
      InvoiceI.InvoiceLineItem
        { description = name,
          descriptionType = Nothing,
          quantity = 1,
          unitPrice = amount,
          lineTotal = amount,
          isExternalCharge = False,
          groupId = Just (ledgerGroupPrefix <> kind),
          itemType = Just itemType
        }
