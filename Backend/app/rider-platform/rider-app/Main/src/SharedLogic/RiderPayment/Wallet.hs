{-
  SharedLogic.RiderPayment.Wallet

  THE rider wallet, read through the finance kernel. A rider has one kernel account, class
  (Liability, RIDER), created the first time money has to land on it. Its balance is what the
  platform owes the rider.

  Money ENTERS it two ways: a gateway top-up (a kernel INBOUND transfer; the credit is the two
  legs BuyerAsset -> BuyerExternal -> OwnerLiability, 'topUpCreditRecipe') or an award the platform
  grants (cashback, referral: BuyerExpense -> OwnerLiability). Money LEAVES it only through a
  Charge (Lib.Finance.Charge: PENDING holds that settle) or an OUTBOUND transfer (a refund to source,
  a payout). This module adds nothing to the kernel's mechanics; it is the rider app's view of them:

      available = ledgerBalance - PENDING holds - offer holds - minRetainedBalance   (floored at 0)
      dues      = the negative part of ledgerBalance

  A settled hold the wallet could not cover drives the balance negative. That negative balance IS
  the rider's dues: there is no other dues state anywhere. Clearing dues is a top-up.

  Locks: the kernel's account balance lock serialises every hold, release and credit of one wallet,
  across the API server and the scheduler.
-}
module SharedLogic.RiderPayment.Wallet
  ( -- * The account
    findWalletAccount,
    ensureWalletAccount,
    mkWalletCtx,

    -- * Reading it
    BalanceView (..),
    balanceView,
    availableBalance,
    dues,
    duesOf,
    duesBlock,
    DuesBreakdown (..),
    duesBreakdown,
    duesBreakdownFrom,

    -- * Holds keyed on a reference (the booking-keyed deposit and prepaid holds)
    findHolds,
    voidHolds,

    -- * Crediting it
    credit,
    topUpCreditRecipe,
    hasCreditFor,

    -- * Locks
    withRiderWalletLock,
  )
where

import qualified Data.List as List
import Data.Ord (Down (..), comparing)
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import Kernel.Prelude
import Kernel.Types.Error (GenericError (InternalError))
import Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.Finance.AccountConfig as Fields
import qualified Lib.Finance.Balance as FinanceBalance
import qualified Lib.Finance.Core.Types as Finance
import Lib.Finance.Domain.Types.Account (Account, AccountType (Liability), CounterpartyType (RIDER))
import qualified Lib.Finance.Domain.Types.Account as Fields
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import Lib.Finance.FinanceM (AccountRole (..), FinanceCtx (..), account, runFinance, transfer, transfer_)
import qualified Lib.Finance.Ledger.Service as Ledger
import qualified Lib.Finance.Storage.Beam.BeamFlow as BeamFlow
import qualified Lib.Finance.Storage.Queries.Account as QAccount
import Lib.Finance.Transfer.Inbound (AmountPortion (..), CreditLeg (..), CreditRecipe (..))
import qualified SharedLogic.Finance.RidePayment as RidePayment
import Storage.Beam.Payment ()

-- ---------------------------------------------------------------------------
-- The account
-- ---------------------------------------------------------------------------

-- | The rider's wallet account with this merchant (the rider app's own, never the provider's), if one
--   exists: the same key 'ensureWalletAccount' creates it under. A rider who never loaded or earned
--   money has none.
findWalletAccount :: (BeamFlow.BeamFlow m r) => Id DM.Merchant -> Id DP.Person -> m (Maybe Account)
findWalletAccount merchantId riderId =
  QAccount.findByMerchantCounterpartyAndTypeAndSubLedger merchantId.getId (Just RIDER) (Just riderId.getId) Liability Nothing

-- | The rider's wallet account, created when missing. Nothing = the kernel could not resolve it.
ensureWalletAccount :: (BeamFlow.BeamFlow m r, Finance.HasActorInfo m r) => FinanceCtx -> m (Maybe Account)
ensureWalletAccount ctx =
  runFinance ctx (account OwnerLiability) >>= \case
    Left err -> do
      logError $ "rider wallet: account unavailable for " <> ctx.counterpartyId <> ": " <> show err
      pure Nothing
    Right (acc, _) -> pure (Just acc)

-- | The finance context every wallet posting runs under. The reference id is what the entries are
--   keyed on (a booking id for a deposit hold, a payment order id for a top-up, a ride id for fare).
mkWalletCtx :: Id DP.Person -> Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Currency -> Text -> FinanceCtx
mkWalletCtx riderId merchantId merchantOpCityId currency referenceId =
  RidePayment.buildRiderFinanceCtx merchantId.getId merchantOpCityId.getId currency True riderId.getId referenceId Nothing Nothing Nothing

-- ---------------------------------------------------------------------------
-- Reading it
-- ---------------------------------------------------------------------------

data BalanceView = BalanceView
  { -- | account.balance; negative means the rider owes the platform
    ledgerBalance :: HighPrecMoney,
    -- | PENDING holds debiting the wallet (Charges, refunds to source in flight)
    pendingHolds :: HighPrecMoney,
    -- | what a new hold may take right now
    available :: HighPrecMoney,
    -- | the negative part of the balance, what the rider has to top up before riding again
    owed :: HighPrecMoney,
    -- | the wallet class enforces its minimum (finance_account_config.enforceMinBalance; the rider
    --   wallet's minimum is zero), so dues block the rider from booking
    enforcesMinimum :: Bool
  }
  deriving (Show, Generic)

-- | The wallet as the kernel sees it in the given city (the city's class config applies). A rider
--   with no account has an all-zero view.
balanceView :: (BeamFlow.BeamFlow m r) => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Id DP.Person -> m BalanceView
balanceView merchantId merchantOpCityId riderId =
  findWalletAccount merchantId riderId >>= \case
    Nothing -> pure (BalanceView 0 0 0 0 False)
    Just acc -> do
      breakdown <- FinanceBalance.getBalanceAmountsWith [] merchantOpCityId.getId acc []
      pure
        BalanceView
          { ledgerBalance = breakdown.ledgerBalance,
            pendingHolds = breakdown.pendingHolds,
            available = breakdown.available,
            owed = duesOf breakdown.ledgerBalance,
            enforcesMinimum = breakdown.config.enforceMinBalance
          }

availableBalance :: (BeamFlow.BeamFlow m r) => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Id DP.Person -> m HighPrecMoney
availableBalance merchantId merchantOpCityId riderId = (.available) <$> balanceView merchantId merchantOpCityId riderId

-- | The rider's dues: the negative part of the wallet balance, nothing else.
dues :: (BeamFlow.BeamFlow m r) => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Id DP.Person -> m HighPrecMoney
dues merchantId merchantOpCityId riderId = (.owed) <$> balanceView merchantId merchantOpCityId riderId

-- | A balance below zero by less than half a cent is not dues: the ledger sums fractional lines
--   (a 6.2 fee cleared by a 6.2 top-up can leave 1.8e-16 behind) and nothing can collect it.
duesOf :: HighPrecMoney -> HighPrecMoney
duesOf ledgerBalance =
  let owed = negate (min 0 ledgerBalance)
   in if owed < 0.005 then 0 else owed

-- | The dues that stop the rider from booking, when the wallet class enforces its minimum. Nothing =
--   the rider may book (no dues, or a city whose rider wallet may stay negative between rides).
duesBlock :: (BeamFlow.BeamFlow m r) => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Id DP.Person -> m (Maybe HighPrecMoney)
duesBlock merchantId merchantOpCityId riderId = do
  view <- balanceView merchantId merchantOpCityId riderId
  pure $ if view.enforcesMinimum && view.owed > 0 then Just view.owed else Nothing

-- | What the dues are made of: the most recent settled debits whose sum covers the negative balance,
--   grouped by reference type, with the rides (reference ids) they came from.
data DuesBreakdown = DuesBreakdown
  { total :: HighPrecMoney,
    currency :: Maybe Currency,
    byReferenceType :: [(Text, HighPrecMoney)],
    referenceIds :: [Text],
    -- | (reference type, amount owed, reference id) per covering debit
    items :: [(Text, HighPrecMoney, Text)]
  }
  deriving (Show, Generic)

duesBreakdown :: (BeamFlow.BeamFlow m r) => Id DM.Merchant -> Id DMOC.MerchantOperatingCity -> Id DP.Person -> m DuesBreakdown
duesBreakdown merchantId merchantOpCityId riderId =
  findWalletAccount merchantId riderId >>= \case
    Nothing -> pure (duesBreakdownFrom 0 [])
    Just acc -> do
      view <- balanceView merchantId merchantOpCityId riderId
      if view.owed <= 0
        then pure (duesBreakdownFrom 0 [])
        else do
          entries <- Ledger.getEntriesByAccount acc.id
          let debits = [e | e <- entries, e.fromAccountId == acc.id, e.status == LE.SETTLED, isNothing e.reversalOf]
          pure (duesBreakdownFrom view.owed debits)

-- | Pure part of 'duesBreakdown': walk the settled debits newest first until they cover the dues; the
--   debit that crosses the line is counted only for the part still owed.
duesBreakdownFrom :: HighPrecMoney -> [LE.LedgerEntry] -> DuesBreakdown
duesBreakdownFrom owed debits
  | owed <= 0 = DuesBreakdown 0 Nothing [] [] []
  | otherwise =
    let newestFirst = List.sortBy (comparing (Down . (.settledAt))) debits
        covering = takeCovering owed newestFirst
        byRef = [(refType, sum [amt | (r, amt, _) <- covering, r == refType]) | refType <- List.nub [r | (r, _, _) <- covering]]
     in DuesBreakdown
          { total = owed,
            currency = (.currency) <$> listToMaybe newestFirst,
            byReferenceType = byRef,
            referenceIds = List.nub [refId | (_, _, refId) <- covering],
            items = covering
          }
  where
    takeCovering :: HighPrecMoney -> [LE.LedgerEntry] -> [(Text, HighPrecMoney, Text)]
    takeCovering _ [] = []
    takeCovering remaining (e : rest)
      | remaining <= 0 = []
      | otherwise = (e.referenceType, min remaining e.amount, e.referenceId) : takeCovering (remaining - e.amount) rest

-- ---------------------------------------------------------------------------
-- Holds keyed on a reference
-- ---------------------------------------------------------------------------

-- | The live (PENDING) holds under a reference (the deposit or prepaid hold of a booking).
findHolds :: (BeamFlow.BeamFlow m r) => Text -> Text -> m [LE.LedgerEntry]
findHolds refType refId = filter ((== LE.PENDING) . (.status)) <$> Ledger.getEntriesByReference refType refId

-- | The money is spendable again. Only PENDING entries are voided.
voidHolds :: (BeamFlow.BeamFlow m r, Finance.HasActorInfo m r) => Text -> [LE.LedgerEntry] -> m ()
voidHolds reason entries =
  forM_ (filter ((== LE.PENDING) . (.status)) entries) $ \e -> Ledger.voidEntry e.id reason

-- ---------------------------------------------------------------------------
-- Crediting it
-- ---------------------------------------------------------------------------

-- | The two legs every gateway top-up posts: cash arrives (BuyerAsset -> BuyerExternal) and is
--   allocated to the rider (BuyerExternal -> OwnerLiability). The first leg's reference type is the
--   kernel's idempotency anchor under the transfer's reference id (the payment order id).
topUpCreditRecipe :: Text -> CreditRecipe
topUpCreditRecipe refType =
  CreditRecipe
    { legs =
        CreditLeg {fromRole = BuyerAsset, toRole = BuyerExternal, portion = FullAmount, referenceType = refType}
          :| [CreditLeg {fromRole = BuyerExternal, toRole = OwnerLiability, portion = FullAmount, referenceType = refType}],
      invoiceConfig = Nothing
    }

-- | Credit a top-up directly, for an order the kernel did not mint a transfer row for. Idempotent on
--   (reference type, reference id). The caller holds the rider wallet lock.
credit ::
  (BeamFlow.BeamFlow m r, Finance.HasActorInfo m r) =>
  FinanceCtx ->
  Text -> -- reference type
  HighPrecMoney ->
  m ()
credit ctx refType amount = do
  existing <- Ledger.getEntriesByReference refType ctx.referenceId
  case existing of
    [] -> do
      result <- runFinance ctx $ do
        transfer_ BuyerAsset BuyerExternal amount refType
        void $ transfer BuyerExternal OwnerLiability amount refType Nothing
      case result of
        Left err -> throwError $ InternalError $ "rider wallet credit failed for " <> ctx.referenceId <> ": " <> show err
        Right _ -> logInfo $ "rider wallet: credited " <> show amount <> " to " <> ctx.counterpartyId <> " (" <> refType <> " " <> ctx.referenceId <> ")"
    [_] -> logError $ "rider wallet: credit " <> ctx.referenceId <> " has one leg; ledger is unbalanced"
    _ -> logInfo $ "rider wallet: credit " <> ctx.referenceId <> " already posted; skipping"

-- | Whether a top-up under this reference ever reached the wallet.
hasCreditFor :: (BeamFlow.BeamFlow m r) => Text -> Text -> m Bool
hasCreditFor refType refId = not . null <$> Ledger.getEntriesByReference refType refId

-- ---------------------------------------------------------------------------
-- Locks
-- ---------------------------------------------------------------------------

-- | The kernel's balance lock on the rider's wallet account: every hold, release and credit of one
--   rider runs under it, across the API server and the scheduler. A rider with no account yet has
--   nothing to serialise.
withRiderWalletLock :: (BeamFlow.BeamFlow m r, CacheFlow m r, MonadFlow m) => Id DM.Merchant -> Id DP.Person -> m a -> m a
withRiderWalletLock merchantId riderId action =
  findWalletAccount merchantId riderId >>= \case
    Nothing -> action
    Just acc -> FinanceBalance.withAccountBalanceLock acc.id 10 action
