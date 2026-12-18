{-
  Finance.FinanceM

  A monad transformer that encapsulates the financial context
  (merchant, city, currency, counterparty) via ReaderT,
  automatic error lifting via ExceptT, and auto-collection
  of ledger entry IDs via StateT.

  Usage:
    runFinance ctx $ do
      transfer OwnerLiability GovtIndirect gstAmount "GSTCash" Nothing
      transfer OwnerLiability GovtDirect   tdsAmount "TDSDeductionCash" Nothing
      -- entry IDs are collected automatically

    -- or with explicit ID retrieval:
    runFinance ctx $ do
      transfer OwnerLiability GovtIndirect gstAmount "GSTCash" Nothing
      ids <- getEntryIds
      ...

  The FinanceM monad eliminates:
  - Manual threading of (merchantId, merchantOpCityId, currency)
  - Repetitive >>= fromEitherM error bridging
  - 10+ near-identical getOrCreate*Account functions
  - Manual catMaybes to collect entry IDs from transfers
-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Lib.Finance.FinanceM
  ( -- * Context
    FinanceCtx (..),

    -- * Account Roles
    AccountRole (..),
    supportRefundSubLedger,

    -- * The Monad
    FinanceM,
    FinanceState (..),
    AffectedAccount (..),
    toAffectedAccount,
    runFinance,
    runFinanceWithState,

    -- * Combinators
    account,
    transfer,
    transfer_,
    transferInProcessing,
    transferWithEntryType,
    adjustment,
    transferPending,
    transferPendingWithEntryType,
    transferAllowZero,
    transferWithoutAttribution,
    getEntryIds,
    includeEntryIds,
    liftFinance,
    liftFinanceM,
    getCtx,

    -- * Invoice
    InvoiceConfig (..),
    invoice,

    -- * Standalone Tax Entry
    IndirectTaxConfig (..),
    DirectTaxConfig (..),
    recordIndirectTax,
    recordDirectTax,

    -- * TDS Rate Reason
    TdsRateReason (..),
  )
where

import Control.Applicative ((<|>))
import Control.Monad.Except (ExceptT, MonadError, runExceptT, throwError)
import Control.Monad.State.Strict (MonadState, StateT, gets, modify', runStateT)
import Data.Map.Strict (Map)
import Domain.Types.Invoice (InvoiceType, IssuedToType)
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Common (Currency, HighPrecMoney)
import Kernel.Types.Id (Id (..))
import Kernel.Utils.Common (MonadFlow)
import Lib.Finance.Account.Interface (AccountInput (..))
import Lib.Finance.Account.Service (getOrCreateAccount)
import Lib.Finance.Core.Types (HasActorInfo)
import Lib.Finance.Domain.Types.Account
import Lib.Finance.Domain.Types.DirectTaxTransaction (DirectTaxTransaction, TdsRateReason (..))
import qualified Lib.Finance.Domain.Types.DirectTaxTransaction as DirectTax
import Lib.Finance.Domain.Types.IndirectTaxTransaction (GstCreditType, IndirectTaxTransaction)
import qualified Lib.Finance.Domain.Types.IndirectTaxTransaction as IndirectTax
import Lib.Finance.Domain.Types.Invoice (Invoice (..))
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import Lib.Finance.Error.Types (FinanceError (..))
import Lib.Finance.Invoice.Interface (DirectTaxInput (..), GstAmountBreakdown, IndirectTaxInput (..), InvoiceInput (..), InvoiceLineItem)
import Lib.Finance.Invoice.Service (createDirectTaxEntry, createIndirectTaxEntry, createInvoice)
import Lib.Finance.Ledger.Interface (LedgerEntryInput (..))
import Lib.Finance.Ledger.Service (createEntry, createEntryWithBalanceUpdate)
import qualified Lib.Finance.Storage.Beam.BeamFlow as BeamFlow

-- | The financial context for a transaction.
--   Carried implicitly via ReaderT — no more manual argument threading.
--   Invoice-related fields are pre-resolved by the caller so the
--   'invoice' combinator can create invoices without additional DB lookups.
data FinanceCtx = FinanceCtx
  { merchantId :: Text,
    merchantOpCityId :: Text,
    currency :: Currency,
    -- | True for online (card / platform wallet) payments, False for cash.
    --   Selects the account pair used by rider-app transfers; not persisted
    --   on ledger entries.
    isOnline :: Bool,
    counterpartyType :: CounterpartyType,
    counterpartyId :: Text,
    concernedIndividualId :: Maybe Text,
    referenceId :: Text,
    -- | Sub-domain entity every entry posted under this context belongs to (e.g. a refund
    --   request); Nothing when there is none.
    entityReferenceId :: Maybe Text,
    entityReferenceType :: Maybe LE.EntityReferenceType,
    -- Invoice fields (pre-resolved by caller)
    merchantName :: Maybe Text,
    merchantShortId :: Maybe Text,
    issuedByAddress :: Maybe Text,
    supplierName :: Maybe Text,
    supplierGSTIN :: Maybe Text,
    supplierVatNumber :: Maybe Text, -- fleet owner's VAT registration number
    supplierAddress :: Maybe Text, -- the supplier's own address (fleet owner or driver)
    merchantGstin :: Maybe Text, -- merchant's own GSTIN, for issued_by_tax_no (GST)
    merchantVatNumber :: Maybe Text, -- merchant's VAT number, for issued_by_tax_no (VAT)
    supplierId :: Maybe Text,
    panOfParty :: Maybe Text,
    panType :: Maybe Text,
    tdsRateReason :: Maybe TdsRateReason,
    emitLedgerEntries :: Bool,
    fromLocationAddress :: Maybe Text,
    issuedToName :: Maybe Text,
    initialSettlementStatus :: Maybe LE.SettlementStatus,
    -- | Driver-app only: caller-resolved driverWalletConfig.enableWalletGatedTierCheck, read by
    --   SharedLogic.Finance.PostActions to gate the wallet-tier recheck. Always False for rider-app.
    enableWalletGatedTierCheck :: Bool,
    buyerCounterpartyId :: Maybe Text
  }
  deriving (Eq, Show, Generic)

-- | Caller-provided invoice configuration.
--   Everything else (merchant, supplier, currency, entry IDs) comes from FinanceCtx.
data InvoiceConfig = InvoiceConfig
  { invoiceType :: InvoiceType,
    issuedToType :: IssuedToType,
    issuedToId :: Text,
    issuedToName :: Maybe Text,
    issuedToAddress :: Maybe Text,
    issuedById :: Maybe Text,
    referenceId :: Maybe Text,
    lineItems :: [InvoiceLineItem],
    gstBreakdown :: Maybe GstAmountBreakdown,
    -- Per-tax-entry taxable base, keyed by the ledger entry's referenceType
    -- (e.g. "RideGST" → BaseRide amount). See 'InvoiceInput.taxableBaseByEntryRef'.
    -- Leave empty on single-entry invoices (fallback formula is correct there).
    taxableBaseByEntryRef :: Map Text HighPrecMoney,
    -- VAT integration fields
    isVat :: Bool,
    issuedToTaxNo :: Maybe Text,
    issuedByTaxNo :: Maybe Text,
    paymentMode :: Maybe Text,
    -- Period bounds for aggregated invoices; Nothing for per-event invoices.
    periodStart :: Maybe UTCTime,
    periodEnd :: Maybe UTCTime
  }
  deriving (Eq, Show, Generic)

-- | Identity fields of an Account for a caller to dispatch on -- no balance, deliberately, so it
--   can't be mistaken for a fresh read. See docs/backend/design/post-actions-finance-plan.md.
data AffectedAccount = AffectedAccount
  { id :: Id Account,
    accountType :: AccountType,
    counterpartyType :: Maybe CounterpartyType,
    counterpartyId :: Maybe Text,
    -- | the city of the operation that moved it (FinanceCtx), as the account has no city of its own
    merchantOperatingCityId :: Text
  }
  deriving (Eq, Show, Generic)

toAffectedAccount :: Text -> Account -> AffectedAccount
toAffectedAccount merchantOperatingCityId acc =
  AffectedAccount
    { id = acc.id,
      accountType = acc.accountType,
      counterpartyType = acc.counterpartyType,
      counterpartyId = acc.counterpartyId,
      merchantOperatingCityId
    }

-- | Accumulated state within a FinanceM computation: entry IDs and touched accounts, both
--   collected automatically by 'transfer' and friends. See docs/backend/design/post-actions-finance-plan.md.
data FinanceState = FinanceState
  { collectedEntryIds :: [Id LE.LedgerEntry],
    affectedAccounts :: [AffectedAccount]
  }
  deriving (Eq, Show, Generic)

emptyState :: FinanceState
emptyState = FinanceState {collectedEntryIds = [], affectedAccounts = []}

-- | Declarative account roles.
--   Instead of calling 10+ separate getOrCreate*Account functions,
--   just say what role you need and the context fills in the details.
data AccountRole
  = -- Wallet flow accounts
    BuyerAsset
  | BuyerExternal
  | BuyerControl
  | BuyerExpense
  | OwnerLiability
  | OwnerPayoutLiability
  | OwnerExpense
  | OwnerControl
  | GovtIndirect
  | GovtDirect
  | GovtExpense
  | PlatformAsset
  | PrepaidOwner
  | SellerAsset
  | SellerLiability
  | SellerRideCredit
  | SellerRevenue
  | SellerExpense
  | GovtDirectAsset
  | GovtDirectExpense
  | ParkingFeeRecipient
  | PGPaymentExpense
  | PGPaymentLiability
  | PGPayoutExpense
  | PGPayoutLiability
  | PGGstAsset
  | -- | What the company owes the ctx party for a support refund approved by ops. Kept in its own
    --   sub-ledger ('supportRefundSubLedger'), apart from the party's wallet: every payout path
    --   looks wallets up with no sub-ledger, so nothing pays this balance out automatically.
    SupportRefundPayable
  deriving (Eq, Show, Generic)

-- | Sub-ledger of 'SupportRefundPayable' accounts. Its finance_account_config rows keep
--   transferOutEnabled off: the refund is paid by hand and only recorded here.
supportRefundSubLedger :: Text
supportRefundSubLedger = "SUPPORT_REFUND"

-- | The FinanceM monad transformer.
--   ReaderT for context threading, StateT for entry ID collection,
--   ExceptT for error short-circuiting.
newtype FinanceM m a = FinanceM
  { unFinanceM :: ReaderT FinanceCtx (StateT FinanceState (ExceptT FinanceError m)) a
  }
  deriving newtype
    ( Functor,
      Applicative,
      Monad,
      MonadIO,
      MonadReader FinanceCtx,
      MonadState FinanceState,
      MonadError FinanceError
    )

instance MonadTrans FinanceM where
  lift = FinanceM . lift . lift . lift

-- | Run a FinanceM computation, exposing the full final FinanceState instead of just the
--   collected entry IDs. Driver-app's PostActions wrapper is the intended consumer.
--   'runFinance' below stays the stable entry point for every other caller.
runFinanceWithState ::
  (MonadFlow m) =>
  FinanceCtx ->
  FinanceM m a ->
  m (Either FinanceError (a, FinanceState))
runFinanceWithState ctx action =
  runExceptT (runStateT (runReaderT (unFinanceM action) ctx) emptyState)

-- | Run a FinanceM computation.
--   Returns (Either FinanceError (a, [Id LedgerEntry])).
--   The entry IDs are all entries created by 'transfer'/'transferAllowZero'
--   during the computation, in order.
runFinance ::
  (MonadFlow m) =>
  FinanceCtx ->
  FinanceM m a ->
  m (Either FinanceError (a, [Id LE.LedgerEntry]))
runFinance ctx action =
  runFinanceWithState ctx action <&> \case
    Left err -> Left err
    Right (a, st) -> Right (a, st.collectedEntryIds)

-- | Get the current financial context.
getCtx :: (Monad m) => FinanceM m FinanceCtx
getCtx = ask

-- | Get the entry IDs collected so far in this FinanceM computation.
getEntryIds :: (Monad m) => FinanceM m [Id LE.LedgerEntry]
getEntryIds = gets (.collectedEntryIds)

includeEntryIds :: (Monad m) => [Id LE.LedgerEntry] -> FinanceM m ()
includeEntryIds entryIds = modify' (\st -> st {collectedEntryIds = st.collectedEntryIds <> entryIds})

-- | Lift an @Either FinanceError a@ value into FinanceM.
liftFinance :: (Monad m) => Either FinanceError a -> FinanceM m a
liftFinance (Left err) = throwError err
liftFinance (Right a) = pure a

-- | Lift an @m (Either FinanceError a)@ action into FinanceM.
liftFinanceM :: (Monad m) => m (Either FinanceError a) -> FinanceM m a
liftFinanceM action = do
  result <- lift action
  liftFinance result

-- | Resolve an AccountRole to a concrete Account using the FinanceCtx.
--   This single function replaces 10+ getOrCreate*Account helpers.
account :: (BeamFlow.BeamFlow m r) => AccountRole -> FinanceM m Account
account role = do
  ctx <- ask
  let input = roleToInput ctx role
  liftFinanceM (getOrCreateAccount input)

-- | Internal: map an AccountRole to an AccountInput using context.
roleToInput :: FinanceCtx -> AccountRole -> AccountInput
roleToInput ctx = \case
  BuyerAsset ->
    AccountInput
      { accountType = Asset,
        counterpartyType = Just BUYER,
        counterpartyId = Just (fromMaybe ctx.merchantId ctx.buyerCounterpartyId),
        subLedger = Nothing,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }
  BuyerExternal ->
    AccountInput
      { accountType = External,
        counterpartyType = Just BUYER,
        counterpartyId = Just (fromMaybe ctx.merchantId ctx.buyerCounterpartyId),
        subLedger = Nothing,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }
  BuyerExpense ->
    AccountInput
      { accountType = Expense,
        counterpartyType = Just BUYER,
        counterpartyId = Just (fromMaybe ctx.merchantId ctx.buyerCounterpartyId),
        subLedger = Nothing,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }
  BuyerControl ->
    AccountInput
      { accountType = Control,
        counterpartyType = Just BUYER,
        counterpartyId = Just (fromMaybe ctx.merchantId ctx.buyerCounterpartyId),
        subLedger = Nothing,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }
  OwnerLiability ->
    AccountInput
      { accountType = Liability,
        counterpartyType = Just ctx.counterpartyType,
        counterpartyId = Just ctx.counterpartyId,
        subLedger = Nothing,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }
  OwnerControl ->
    AccountInput
      { accountType = Control,
        counterpartyType = Just ctx.counterpartyType,
        counterpartyId = Just ctx.counterpartyId,
        subLedger = Nothing,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }
  OwnerExpense ->
    AccountInput
      { accountType = Expense,
        counterpartyType = Just ctx.counterpartyType,
        counterpartyId = Just ctx.counterpartyId,
        subLedger = Nothing,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }
  GovtIndirect ->
    AccountInput
      { accountType = Liability,
        counterpartyType = Just GOVERNMENT_INDIRECT,
        counterpartyId = Just ctx.merchantId,
        subLedger = Nothing,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }
  GovtDirect ->
    AccountInput
      { accountType = Liability,
        counterpartyType = Just GOVERNMENT_DIRECT,
        counterpartyId = Just ctx.merchantId,
        subLedger = Nothing,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }
  GovtExpense ->
    AccountInput
      { accountType = Expense,
        counterpartyType = Just GOVERNMENT_INDIRECT,
        counterpartyId = Just ctx.merchantId,
        subLedger = Nothing,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }
  PlatformAsset ->
    AccountInput
      { accountType = Asset,
        counterpartyType = Just SELLER,
        counterpartyId = Just ctx.merchantId,
        subLedger = Nothing,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }
  PrepaidOwner ->
    AccountInput
      { accountType = RideCredit,
        counterpartyType = Just ctx.counterpartyType,
        counterpartyId = Just ctx.counterpartyId,
        subLedger = Nothing,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }
  SellerAsset ->
    AccountInput
      { accountType = Asset,
        counterpartyType = Just SELLER,
        counterpartyId = Just ctx.merchantId,
        subLedger = Nothing,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }
  SellerLiability ->
    AccountInput
      { accountType = Liability,
        counterpartyType = Just SELLER,
        counterpartyId = Just ctx.merchantId,
        subLedger = Nothing,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }
  OwnerPayoutLiability ->
    AccountInput
      { accountType = PayoutLiability,
        counterpartyType = Just ctx.counterpartyType,
        counterpartyId = Just ctx.counterpartyId,
        subLedger = Nothing,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }
  SellerRideCredit ->
    AccountInput
      { accountType = RideCredit,
        counterpartyType = Just SELLER,
        counterpartyId = Just ctx.merchantId,
        subLedger = Nothing,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }
  SellerRevenue ->
    AccountInput
      { accountType = Revenue,
        counterpartyType = Just SELLER,
        counterpartyId = Just ctx.merchantId,
        subLedger = Nothing,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }
  SellerExpense ->
    AccountInput
      { accountType = Expense,
        counterpartyType = Just SELLER,
        counterpartyId = Just ctx.merchantId,
        subLedger = Nothing,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }
  GovtDirectAsset ->
    AccountInput
      { accountType = Asset,
        counterpartyType = Just GOVERNMENT_DIRECT,
        counterpartyId = Just ctx.merchantId,
        subLedger = Nothing,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }
  GovtDirectExpense ->
    AccountInput
      { accountType = Expense,
        counterpartyType = Just GOVERNMENT_DIRECT,
        counterpartyId = Just ctx.merchantId,
        subLedger = Nothing,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }
  ParkingFeeRecipient ->
    AccountInput
      { accountType = Liability,
        counterpartyType = Just AIRPORT,
        counterpartyId = Just ctx.merchantOpCityId,
        subLedger = Nothing,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }
  PGPaymentExpense ->
    AccountInput
      { accountType = Expense,
        counterpartyType = Just PG_PAYMENT_JUSPAY,
        counterpartyId = Just ctx.merchantId,
        subLedger = Nothing,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }
  PGPaymentLiability ->
    AccountInput
      { accountType = Liability,
        counterpartyType = Just PG_PAYMENT_JUSPAY,
        counterpartyId = Just ctx.merchantId,
        subLedger = Nothing,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }
  PGPayoutExpense ->
    AccountInput
      { accountType = Expense,
        counterpartyType = Just PG_PAYOUT_JUSPAY,
        counterpartyId = Just ctx.merchantId,
        subLedger = Nothing,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }
  PGPayoutLiability ->
    AccountInput
      { accountType = Liability,
        counterpartyType = Just PG_PAYOUT_JUSPAY,
        counterpartyId = Just ctx.merchantId,
        subLedger = Nothing,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }
  PGGstAsset ->
    AccountInput
      { accountType = Asset,
        counterpartyType = Just GOVERNMENT_INDIRECT,
        counterpartyId = Just ctx.merchantId,
        subLedger = Nothing,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }
  SupportRefundPayable ->
    AccountInput
      { accountType = Liability,
        counterpartyType = Just ctx.counterpartyType,
        counterpartyId = Just ctx.counterpartyId,
        subLedger = Just supportRefundSubLedger,
        currency = ctx.currency,
        merchantId = ctx.merchantId,
        merchantOperatingCityId = Just ctx.merchantOpCityId
      }

-- | Internal helper: append an entry ID to the collected list.
collectEntryId :: (Monad m) => Id LE.LedgerEntry -> FinanceM m ()
collectEntryId entryId =
  modify' (\st -> st {collectedEntryIds = st.collectedEntryIds <> [entryId]})

-- | Internal helper: append an account whose balance was actually moved.
collectAffectedAccount :: (Monad m) => Account -> FinanceM m ()
collectAffectedAccount acc = do
  ctx <- ask
  modify' (\st -> st {affectedAccounts = st.affectedAccounts <> [toAffectedAccount ctx.merchantOpCityId acc]})

-- | Transfer money between two account roles.
--   Skips if amount <= 0.  Automatically collects the entry ID.
--   Returns the entry ID if created (Nothing if skipped due to amount <= 0).
transfer ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  AccountRole ->
  AccountRole ->
  HighPrecMoney ->
  Text -> -- Reference type
  Maybe LE.LedgerEntryMetadata -> -- Optional typed ledger metadata (e.g. a reason)
  FinanceM m (Maybe (Id LE.LedgerEntry))
transfer = transferWithEntryType LE.Expense Nothing

-- | Like 'transfer' but the entry is stamped settlementStatus = PROCESSING: money that has left
--   the payee's wallet and is parked (e.g. in OwnerPayoutLiability) until a third party confirms it.
transferInProcessing ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  AccountRole ->
  AccountRole ->
  HighPrecMoney ->
  Text ->
  Maybe LE.LedgerEntryMetadata ->
  FinanceM m (Maybe (Id LE.LedgerEntry))
transferInProcessing = transferWithEntryType LE.Expense (Just LE.PROCESSING)

-- | Manual adjustment transfer. Positive amounts use @fromRole -> toRole@;
--   negative amounts reverse the account direction. Collects the entry ID.
adjustment ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  AccountRole ->
  AccountRole ->
  HighPrecMoney ->
  Text -> -- Reference type
  FinanceM m (Maybe (Id LE.LedgerEntry))
adjustment fromRole toRole amount refType
  | amount > 0 = transferWithEntryType LE.Adjustment Nothing fromRole toRole amount refType Nothing
  | amount < 0 = transferWithEntryType LE.Adjustment Nothing toRole fromRole (negate amount) refType Nothing
  | otherwise = pure Nothing

transferWithEntryType ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  LE.EntryType ->
  Maybe LE.SettlementStatus ->
  AccountRole ->
  AccountRole ->
  HighPrecMoney ->
  Text -> -- Reference type
  Maybe LE.LedgerEntryMetadata -> -- Optional typed ledger metadata (e.g. a reason)
  FinanceM m (Maybe (Id LE.LedgerEntry))
transferWithEntryType entryType mbSettlementStatus fromRole toRole amount refType mbMetadata = do
  ctx <- ask
  if amount <= 0 || not ctx.emitLedgerEntries
    then pure Nothing
    else do
      fromAcc <- account fromRole
      toAcc <- account toRole
      let entryInput =
            LedgerEntryInput
              { fromAccountId = fromAcc.id,
                toAccountId = toAcc.id,
                concernedIndividualId = ctx.concernedIndividualId,
                amount = amount,
                currency = ctx.currency,
                entryType,
                status = LE.SETTLED,
                referenceType = refType,
                referenceId = ctx.referenceId,
                entityReferenceId = ctx.entityReferenceId,
                entityReferenceType = ctx.entityReferenceType,
                metadata = mbMetadata,
                merchantId = ctx.merchantId,
                merchantOperatingCityId = ctx.merchantOpCityId,
                settlementStatus = mbSettlementStatus <|> ctx.initialSettlementStatus,
                isOnline = Just ctx.isOnline
              }
      result <- liftFinanceM (createEntryWithBalanceUpdate entryInput)
      collectAffectedAccount fromAcc
      collectAffectedAccount toAcc
      collectEntryId result.id
      pure (Just result.id)

transferWithoutAttribution ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  AccountRole ->
  AccountRole ->
  HighPrecMoney ->
  Text -> -- Reference type
  FinanceM m (Maybe (Id LE.LedgerEntry))
transferWithoutAttribution fromRole toRole amount refType = do
  ctx <- ask
  if amount <= 0 || not ctx.emitLedgerEntries
    then pure Nothing
    else do
      fromAcc <- account fromRole
      toAcc <- account toRole
      let entryInput =
            LedgerEntryInput
              { fromAccountId = fromAcc.id,
                toAccountId = toAcc.id,
                concernedIndividualId = Nothing,
                amount = amount,
                currency = ctx.currency,
                entryType = LE.Expense,
                status = LE.SETTLED,
                referenceType = refType,
                referenceId = ctx.referenceId,
                entityReferenceId = ctx.entityReferenceId,
                entityReferenceType = ctx.entityReferenceType,
                metadata = Nothing,
                merchantId = ctx.merchantId,
                merchantOperatingCityId = ctx.merchantOpCityId,
                settlementStatus = ctx.initialSettlementStatus,
                isOnline = Just ctx.isOnline
              }
      result <- liftFinanceM (createEntryWithBalanceUpdate entryInput)
      collectAffectedAccount fromAcc
      collectAffectedAccount toAcc
      collectEntryId result.id
      pure (Just result.id)

-- | Like 'transfer' but does NOT collect the entry ID.
--   Use for intermediate legs (e.g. BuyerAsset -> BuyerExternal)
--   that should not appear on invoices.
transfer_ ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  AccountRole ->
  AccountRole ->
  HighPrecMoney ->
  Text -> -- Reference type
  FinanceM m ()
transfer_ fromRole toRole amount refType = do
  ctx <- ask
  when (amount > 0 && ctx.emitLedgerEntries) $ do
    fromAcc <- account fromRole
    toAcc <- account toRole
    let entryInput =
          LedgerEntryInput
            { fromAccountId = fromAcc.id,
              toAccountId = toAcc.id,
              concernedIndividualId = ctx.concernedIndividualId,
              amount = amount,
              currency = ctx.currency,
              entryType = LE.Expense,
              status = LE.SETTLED,
              referenceType = refType,
              referenceId = ctx.referenceId,
              entityReferenceId = ctx.entityReferenceId,
              entityReferenceType = ctx.entityReferenceType,
              metadata = Nothing,
              merchantId = ctx.merchantId,
              merchantOperatingCityId = ctx.merchantOpCityId,
              settlementStatus = ctx.initialSettlementStatus,
              isOnline = Just ctx.isOnline
            }
    _result <- liftFinanceM (createEntryWithBalanceUpdate entryInput)
    collectAffectedAccount fromAcc
    collectAffectedAccount toAcc

-- | Like 'transfer' but creates entries with PENDING status and does NOT update
--   account balances.  Use this for entries that will be settled later
--   (e.g. rider payment obligations before payment capture).
--   Automatically collects the entry ID.
transferPending ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  AccountRole ->
  AccountRole ->
  HighPrecMoney ->
  Text -> -- Reference type
  FinanceM m (Maybe (Id LE.LedgerEntry))
transferPending = transferPendingWithEntryType LE.Expense Nothing

-- | 'transferPending' with the entry type and metadata exposed — wallet holds
--   write Revenue-typed PENDING entries, while the plain helper writes Expense.
transferPendingWithEntryType ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  LE.EntryType ->
  Maybe LE.LedgerEntryMetadata ->
  AccountRole ->
  AccountRole ->
  HighPrecMoney ->
  Text -> -- Reference type
  FinanceM m (Maybe (Id LE.LedgerEntry))
transferPendingWithEntryType entryType metadata fromRole toRole amount refType = do
  ctx <- ask
  if amount <= 0 || not ctx.emitLedgerEntries
    then pure Nothing
    else do
      fromAcc <- account fromRole
      toAcc <- account toRole
      let entryInput =
            LedgerEntryInput
              { fromAccountId = fromAcc.id,
                toAccountId = toAcc.id,
                concernedIndividualId = ctx.concernedIndividualId,
                amount = amount,
                currency = ctx.currency,
                entryType = entryType,
                status = LE.PENDING,
                referenceType = refType,
                referenceId = ctx.referenceId,
                entityReferenceId = ctx.entityReferenceId,
                entityReferenceType = ctx.entityReferenceType,
                metadata = metadata,
                merchantId = ctx.merchantId,
                merchantOperatingCityId = ctx.merchantOpCityId,
                settlementStatus = ctx.initialSettlementStatus,
                isOnline = Just ctx.isOnline
              }
      result <- liftFinanceM (createEntry entryInput)
      collectEntryId result.id
      pure (Just result.id)

-- | Like 'transfer' but allows zero-amount entries (e.g. placeholder TDS entries).
--   Skips only for negative amounts.  Automatically collects the entry ID.
transferAllowZero ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  AccountRole ->
  AccountRole ->
  HighPrecMoney ->
  Text -> -- Reference type
  FinanceM m (Maybe (Id LE.LedgerEntry))
transferAllowZero fromRole toRole amount refType = do
  ctx <- ask
  if amount < 0 || not ctx.emitLedgerEntries
    then pure Nothing
    else do
      fromAcc <- account fromRole
      toAcc <- account toRole
      let entryInput =
            LedgerEntryInput
              { fromAccountId = fromAcc.id,
                toAccountId = toAcc.id,
                concernedIndividualId = ctx.concernedIndividualId,
                amount = amount,
                currency = ctx.currency,
                entryType = LE.Expense,
                status = LE.SETTLED,
                referenceType = refType,
                referenceId = ctx.referenceId,
                entityReferenceId = ctx.entityReferenceId,
                entityReferenceType = ctx.entityReferenceType,
                metadata = Nothing,
                merchantId = ctx.merchantId,
                merchantOperatingCityId = ctx.merchantOpCityId,
                settlementStatus = ctx.initialSettlementStatus,
                isOnline = Just ctx.isOnline
              }
      result <- liftFinanceM (createEntryWithBalanceUpdate entryInput)
      collectAffectedAccount fromAcc
      collectAffectedAccount toAcc
      collectEntryId result.id
      pure (Just result.id)

-- | Create an invoice using the auto-collected entry IDs and pre-resolved
--   context from 'FinanceCtx'.  No-ops if no entries have been created.
--
--   Example:
--   @
--     runFinance ctx $ do
--       transfer OwnerLiability GovtIndirect gstAmount "GSTCash" Nothing
--       transfer OwnerLiability GovtDirect   tdsAmount "TDSCash" Nothing
--       invoice InvoiceConfig
--         { invoiceType = Ride
--         , issuedToType = "CUSTOMER"
--         , issuedToId = riderId
--         , lineItems = [...]
--         , ...
--         }
--   @
invoice ::
  ( BeamFlow.BeamFlow m r,
    Redis.HedisFlow m r,
    HasActorInfo m r
  ) =>
  InvoiceConfig ->
  FinanceM m (Maybe (Id Invoice))
invoice config = do
  ctx <- ask
  if not ctx.emitLedgerEntries
    then pure Nothing
    else invoiceInner ctx config

invoiceInner ::
  ( BeamFlow.BeamFlow m r,
    Redis.HedisFlow m r,
    HasActorInfo m r
  ) =>
  FinanceCtx ->
  InvoiceConfig ->
  FinanceM m (Maybe (Id Invoice))
invoiceInner ctx config = do
  ids <- getEntryIds
  let invoiceInput =
        InvoiceInput
          { invoiceType = config.invoiceType,
            entityReferenceId = Nothing,
            referenceInvoiceNumber = Nothing,
            issuedToType = config.issuedToType,
            issuedToId = config.issuedToId,
            issuedToName = config.issuedToName,
            issuedToAddress = config.issuedToAddress,
            issuedByType = "BUYER",
            issuedById = fromMaybe ctx.merchantId config.issuedById,
            issuedByName = ctx.merchantName,
            issuedByAddress = ctx.issuedByAddress,
            supplierName = ctx.supplierName,
            supplierAddress = if config.isVat then ctx.supplierAddress <|> ctx.issuedByAddress else ctx.supplierAddress,
            supplierGSTIN = ctx.supplierGSTIN,
            supplierTaxNo = if config.isVat then ctx.supplierVatNumber else ctx.supplierGSTIN,
            supplierId = ctx.supplierId,
            merchantGstin = ctx.merchantGstin,
            referenceId = config.referenceId,
            gstinOfParty = Nothing,
            panOfParty = ctx.panOfParty,
            panType = ctx.panType,
            counterpartyId = ctx.counterpartyId,
            tdsRateReason = ctx.tdsRateReason,
            tanOfDeductee = Nothing,
            lineItems = config.lineItems,
            gstBreakdown = config.gstBreakdown,
            taxableBaseByEntryRef = config.taxableBaseByEntryRef,
            currency = ctx.currency,
            dueAt = Nothing,
            periodStart = config.periodStart,
            periodEnd = config.periodEnd,
            merchantId = ctx.merchantId,
            merchantOperatingCityId = ctx.merchantOpCityId,
            merchantShortId = fromMaybe ctx.merchantId ctx.merchantShortId,
            -- VAT integration fields
            isVat = config.isVat,
            issuedToTaxNo = config.issuedToTaxNo,
            issuedByTaxNo = if config.isVat then ctx.merchantVatNumber else ctx.merchantGstin,
            paymentMode = config.paymentMode
          }
  inv <- liftFinanceM (createInvoice invoiceInput ids)
  pure (Just inv.id)

-- | Caller-provided config for recording a standalone indirect tax (GST/VAT) entry.
--   merchantId and merchantOperatingCityId come from FinanceCtx.
data IndirectTaxConfig = IndirectTaxConfig
  { transactionType :: IndirectTax.TransactionType,
    referenceId :: Text,
    taxableValue :: HighPrecMoney,
    totalTaxAmount :: HighPrecMoney,
    gstBreakdown :: Maybe GstAmountBreakdown,
    taxCreditType :: GstCreditType,
    counterpartyId :: Text,
    gstinOfParty :: Maybe Text,
    sacCode :: Maybe Text,
    externalCharges :: Maybe HighPrecMoney,
    isVat :: Bool,
    issuedToTaxNo :: Maybe Text,
    issuedByTaxNo :: Maybe Text
  }
  deriving (Eq, Show, Generic)

-- | Caller-provided config for recording a standalone direct tax (TDS) entry.
--   merchantId and merchantOperatingCityId come from FinanceCtx.
data DirectTaxConfig = DirectTaxConfig
  { transactionType :: DirectTax.TransactionType,
    referenceId :: Text,
    grossAmount :: HighPrecMoney,
    tdsAmount :: HighPrecMoney,
    tdsTreatment :: DirectTax.TdsTreatment,
    counterpartyId :: Text,
    panOfParty :: Maybe Text,
    panType :: Maybe Text,
    tdsRateReason :: Maybe TdsRateReason,
    tanOfDeductee :: Maybe Text,
    tdsSection :: Maybe Text,
    invoiceNumber :: Maybe Text
  }
  deriving (Eq, Show, Generic)

-- | Record a standalone indirect tax (GST) transaction without creating an invoice.
--   Uses FinanceCtx for merchantId and merchantOperatingCityId.
--
--   Example:
--   @
--     runFinance ctx $ do
--       transfer_ PGPaymentLiability PGGstAsset gstAmount "PGFeeGST"
--       recordIndirectTax IndirectTaxConfig
--         { transactionType = PGFee
--         , referenceId = orderId
--         , taxableValue = pgBaseFee
--         , totalGstAmount = gstAmount
--         , gstBreakdown = Nothing
--         , gstCreditType = Input
--         , counterpartyId = pgProviderId
--         , ...
--         }
--   @
recordIndirectTax ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  IndirectTaxConfig ->
  FinanceM m (Id IndirectTaxTransaction)
recordIndirectTax config = do
  ctx <- ask
  let input =
        IndirectTaxInput
          { transactionType = config.transactionType,
            referenceId = config.referenceId,
            taxableValue = config.taxableValue,
            totalTaxAmount = config.totalTaxAmount,
            gstBreakdown = config.gstBreakdown,
            taxCreditType = config.taxCreditType,
            counterpartyId = config.counterpartyId,
            gstinOfParty = config.gstinOfParty,
            sacCode = config.sacCode,
            externalCharges = config.externalCharges,
            invoiceNumber = Nothing,
            merchantId = ctx.merchantId,
            merchantOperatingCityId = ctx.merchantOpCityId,
            isVat = config.isVat,
            issuedToTaxNo = config.issuedToTaxNo,
            issuedByTaxNo = config.issuedByTaxNo,
            taxRateOverride = Nothing,
            referenceType = Nothing
          }
  txn <- lift (createIndirectTaxEntry input)
  pure txn.id

-- | Record a standalone direct tax (TDS) transaction without creating an invoice.
--   Uses FinanceCtx for merchantId and merchantOperatingCityId.
recordDirectTax ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  DirectTaxConfig ->
  FinanceM m (Id DirectTaxTransaction)
recordDirectTax config = do
  ctx <- ask
  let input =
        DirectTaxInput
          { transactionType = config.transactionType,
            referenceId = config.referenceId,
            grossAmount = config.grossAmount,
            tdsAmount = config.tdsAmount,
            tdsTreatment = config.tdsTreatment,
            counterpartyId = config.counterpartyId,
            panOfParty = config.panOfParty,
            panType = config.panType,
            tdsRateReason = config.tdsRateReason,
            tanOfDeductee = config.tanOfDeductee,
            tdsSection = config.tdsSection,
            invoiceNumber = config.invoiceNumber,
            merchantId = ctx.merchantId,
            merchantOperatingCityId = ctx.merchantOpCityId
          }
  txn <- lift (createDirectTaxEntry input)
  pure txn.id
