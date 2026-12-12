{-
  SharedLogic.RiderPayment.Wallet

  THE rider wallet. Every read and write of a rider's balance goes through this module; nothing
  else in the rider app touches the (Liability, RIDER) account directly.

  The model in one paragraph. A rider has one finance-kernel account, class (Liability, RIDER),
  created the first time money has to land on it. Its balance is what the platform owes the rider.
  Money ENTERS it only two ways: a gateway top-up ('credit', always the two legs
  BuyerAsset -> BuyerExternal -> OwnerLiability) or an award the platform grants (cashback,
  referral: BuyerExpense -> OwnerLiability, posted by SharedLogic.Finance.CashbackPayout / Rails).
  Money LEAVES it only through a hold: a PENDING ledger entry debiting the account ('hold'), later
  'settleHolds' (the money is gone) or 'voidHolds' (it is spendable again). Settling moves the
  balance; a hold on its own does not, it only shrinks what is spendable.

      available = ledgerBalance - PENDING holds - offer holds - minRetainedBalance   (floored at 0)
      dues      = the negative part of ledgerBalance

  A settled hold the wallet could not cover drives the balance negative. That negative balance IS
  the rider's dues: there is no other dues state anywhere. Clearing dues is a top-up.

  Loaded money leaves the platform only through 'refundToSourceLegs', back to the instrument it came
  from; the award payout rail (SharedLogic.Finance.CashbackPayout) covers only award entries. That
  is what keeps the wallet closed-loop.

  Locks: the rider wallet lock serialises every hold / release / credit of one rider across the API
  server and the scheduler (cross-app Redis). The key strings are kept from the deposit era so a
  rolling deploy keeps excluding older pods.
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
    availableBalanceExcluding,
    dues,
    DuesBreakdown (..),
    duesBreakdown,
    duesBreakdownFrom,
    payoutEligibility,

    -- * Debiting it: hold, then settle or void
    hold,
    findHolds,
    holdState,
    settleHolds,
    voidHolds,

    -- * Crediting it
    credit,
    topUpCreditRecipe,
    hasCreditFor,

    -- * Sending loaded money back to its source
    refundToSourceLegs,
    resolveRefundToSourceLegs,
    unknownRefundOutcome,

    -- * Locks
    withRiderWalletLock,
    withRefundToSourceLock,
    withRefundToSourceCallLock,
    claimRefundToSourceCall,
  )
where

import qualified Data.List as List
import Data.Ord (Down (..), comparing)
import qualified Domain.Types.Merchant as DM
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Kernel.External.Payment.Interface as Payment
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Common (Currency, HighPrecMoney)
import Kernel.Types.Error (GenericError (InternalError))
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Finance.Account.Service (findAccountsByCounterparty)
import qualified Lib.Finance.AccountConfig as Fields
import qualified Lib.Finance.Balance as FinanceBalance
import qualified Lib.Finance.Core.Types as Finance
import Lib.Finance.Domain.Types.Account (Account, AccountType (Liability), CounterpartyType (RIDER))
import qualified Lib.Finance.Domain.Types.Account as Fields
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import Lib.Finance.Error.Types (FinanceError)
import Lib.Finance.FinanceM (AccountRole (..), FinanceCtx (..), account, runFinance, transfer, transferPending, transfer_)
import qualified Lib.Finance.Ledger.Service as Ledger
import qualified Lib.Finance.Storage.Beam.BeamFlow as BeamFlow
import Lib.Finance.Transfer.Inbound (AmountPortion (..), CreditLeg (..), CreditRecipe (..))
import qualified Lib.Payment.Domain.Types.PaymentOrder as DOrder
import qualified Lib.Payment.Domain.Types.Refunds as DRefunds
import qualified SharedLogic.Finance.RidePayment as RidePayment
import Storage.Beam.Payment ()

-- ---------------------------------------------------------------------------
-- The account
-- ---------------------------------------------------------------------------

-- | The rider's wallet account, if one exists. A rider who never loaded or earned money has none.
findWalletAccount :: (BeamFlow.BeamFlow m r) => Id DP.Person -> m (Maybe Account)
findWalletAccount riderId = findAccountsByCounterparty (Just RIDER) (Just riderId.getId) Liability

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
    -- | PENDING holds debiting the wallet (deposit holds, fare holds, refund-to-source legs in flight)
    pendingHolds :: HighPrecMoney,
    -- | what a new hold may take right now
    available :: HighPrecMoney,
    -- | the negative part of the balance, what the rider has to top up before riding again
    dues :: HighPrecMoney
  }
  deriving (Show, Generic)

-- | The wallet as the kernel sees it in the given city (the city's class config applies: minimum
--   retained balance, cutoff). A rider with no account has an all-zero view.
balanceView :: (BeamFlow.BeamFlow m r) => Id DMOC.MerchantOperatingCity -> Id DP.Person -> m BalanceView
balanceView merchantOpCityId riderId =
  findWalletAccount riderId >>= \case
    Nothing -> pure (BalanceView 0 0 0 0)
    Just acc -> do
      breakdown <- FinanceBalance.getBalanceAmountsWith [] merchantOpCityId.getId acc []
      pure
        BalanceView
          { ledgerBalance = breakdown.ledgerBalance,
            pendingHolds = breakdown.pendingHolds,
            available = breakdown.available,
            dues = duesOf breakdown.ledgerBalance
          }

availableBalance :: (BeamFlow.BeamFlow m r) => Id DMOC.MerchantOperatingCity -> Id DP.Person -> m HighPrecMoney
availableBalance merchantOpCityId riderId = (.available) <$> balanceView merchantOpCityId riderId

-- | What is available to a Charge that already holds some of the wallet: its own PENDING holds are
--   not counted against it, so re-deciding a shortfall after the hold is placed gives the same answer.
availableBalanceExcluding :: (BeamFlow.BeamFlow m r) => Id DMOC.MerchantOperatingCity -> Id DP.Person -> [LE.LedgerEntry] -> m HighPrecMoney
availableBalanceExcluding merchantOpCityId riderId ownHolds =
  findWalletAccount riderId >>= \case
    Nothing -> pure 0
    Just acc -> do
      breakdown <- FinanceBalance.getBalanceAmountsWith [] merchantOpCityId.getId acc []
      let ownPending = sum [e.amount | e <- ownHolds, e.status == LE.PENDING, e.fromAccountId == acc.id]
      pure $ max 0 (breakdown.redeemable - (breakdown.pendingHolds - ownPending) - breakdown.offerHolds - breakdown.config.minRetainedBalance)

-- | The rider's dues: the negative part of the wallet balance, nothing else.
dues :: (BeamFlow.BeamFlow m r) => Id DMOC.MerchantOperatingCity -> Id DP.Person -> m HighPrecMoney
dues merchantOpCityId riderId = (.dues) <$> balanceView merchantOpCityId riderId

duesOf :: HighPrecMoney -> HighPrecMoney
duesOf ledgerBalance = negate (min 0 ledgerBalance)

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

duesBreakdown :: (BeamFlow.BeamFlow m r) => Id DMOC.MerchantOperatingCity -> Id DP.Person -> m DuesBreakdown
duesBreakdown merchantOpCityId riderId =
  findWalletAccount riderId >>= \case
    Nothing -> pure (duesBreakdownFrom 0 [])
    Just acc -> do
      view <- balanceView merchantOpCityId riderId
      if view.dues <= 0
        then pure (duesBreakdownFrom 0 [])
        else do
          entries <- Ledger.getEntriesByAccount acc.id
          let debits = [e | e <- entries, e.fromAccountId == acc.id, e.status == LE.SETTLED, isNothing e.reversalOf]
          pure (duesBreakdownFrom view.dues debits)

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

-- | The wallet balance and the unsettled entries a payout may cover, each with its net effect on
--   the balance (rider classes have no redeemable cutoff, so everything unsettled is payable).
payoutEligibility ::
  (BeamFlow.BeamFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  Id DP.Person ->
  m (HighPrecMoney, [(LE.LedgerEntry, HighPrecMoney)])
payoutEligibility merchantOpCityId riderId =
  findWalletAccount riderId >>= \case
    Nothing -> pure (0, [])
    Just acc -> do
      breakdown <- FinanceBalance.getBalanceBreakdown merchantOpCityId.getId acc []
      let entriesWithNet = map (\e -> (e, Ledger.entryNetForAccount acc.id e)) breakdown.redeemableEntries
          totalNet = sum (map snd entriesWithNet)
      when (acc.balance < totalNet) $
        logError $ "rider wallet: balance " <> show acc.balance <> " below unsettled net " <> show totalNet <> " for rider " <> riderId.getId
      pure (acc.balance, entriesWithNet)

-- ---------------------------------------------------------------------------
-- Debiting it
-- ---------------------------------------------------------------------------

-- | Reserve money against a Charge: a PENDING entry from the wallet to the given role, keyed on the
--   context's reference id. The balance does not move until 'settleHolds'. The caller holds the
--   rider wallet lock and has checked the balance covers it (or means to let it go negative).
hold ::
  (BeamFlow.BeamFlow m r, Finance.HasActorInfo m r) =>
  FinanceCtx ->
  AccountRole -> -- where the money goes when the hold settles (SellerRevenue for a forfeit, BuyerExternal for pass-through)
  HighPrecMoney ->
  Text -> -- reference type
  m (Either FinanceError [Id LE.LedgerEntry])
hold ctx toRole amount refType =
  fmap snd <$> runFinance ctx (void $ transferPending OwnerLiability toRole amount refType)

-- | The live (PENDING) holds under a reference.
findHolds :: (BeamFlow.BeamFlow m r) => Text -> Text -> m [LE.LedgerEntry]
findHolds refType refId = snd <$> holdState refType refId

-- | (a hold under this reference was already settled, the PENDING holds)
holdState :: (BeamFlow.BeamFlow m r) => Text -> Text -> m (Bool, [LE.LedgerEntry])
holdState refType refId = do
  entries <- Ledger.getEntriesByReference refType refId
  pure (any ((== LE.SETTLED) . (.status)) entries, filter ((== LE.PENDING) . (.status)) entries)

-- | The money leaves the wallet. Returns what was settled now plus what was settled before, so a
--   repeat call reports the same figure.
settleHolds :: (BeamFlow.BeamFlow m r, Finance.HasActorInfo m r) => [LE.LedgerEntry] -> m HighPrecMoney
settleHolds entries = do
  let pending = filter ((== LE.PENDING) . (.status)) entries
      settled = filter ((== LE.SETTLED) . (.status)) entries
  forM_ pending $ \e -> Ledger.settleEntry e.id
  pure $ sum (map (.amount) (pending <> settled))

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

-- | Credit a top-up directly, for an order that has no kernel transfer row (minted before the rail
--   existed). Idempotent on (reference type, reference id). The caller holds the rider wallet lock.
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
-- Sending loaded money back to its source
-- ---------------------------------------------------------------------------

-- | Reserve a refund to source: two PENDING legs, wallet -> external -> cash out, keyed on the top-up
--   order they give back. 'resolveRefundToSourceLegs' settles or voids them on the gateway's answer.
--   Only money that entered through that order may leave through it; the caller checks the credit.
refundToSourceLegs ::
  (BeamFlow.BeamFlow m r, Finance.HasActorInfo m r) =>
  FinanceCtx ->
  Text -> -- reference type
  HighPrecMoney ->
  m (Either FinanceError [Id LE.LedgerEntry])
refundToSourceLegs ctx refType amount =
  fmap snd
    <$> runFinance
      ctx
      ( do
          void $ transferPending OwnerLiability BuyerExternal amount refType
          void $ transferPending BuyerExternal BuyerAsset amount refType
      )

-- | PENDING legs only: a SETTLED leg is history.
resolveRefundToSourceLegs ::
  (BeamFlow.BeamFlow m r, Finance.HasActorInfo m r, MonadMask m) =>
  Id DP.Person ->
  Text -> -- reference type
  Id DOrder.PaymentOrder ->
  Payment.RefundStatus ->
  m ()
resolveRefundToSourceLegs riderId refType orderId refundStatus =
  withRiderWalletLock riderId $ do
    pending <- findHolds refType orderId.getId
    case refundStatus of
      Payment.REFUND_SUCCESS -> forM_ pending $ \e -> Ledger.settleEntry e.id
      s
        | s `elem` [Payment.REFUND_FAILURE, Payment.REFUND_CANCELED] ->
          voidHolds "refund to source failed at gateway" pending
      _ -> pure ()

-- | A refund row whose API call threw: recorded FAILURE, but the gateway may still have taken it.
unknownRefundOutcome :: DRefunds.Refunds -> Bool
unknownRefundOutcome r =
  r.status == Payment.REFUND_FAILURE && r.isApiCallSuccess == Just False && r.idAssignedByServiceProvider == Nothing

-- ---------------------------------------------------------------------------
-- Locks
-- ---------------------------------------------------------------------------

walletLockTtlSeconds :: Int
walletLockTtlSeconds = 10

-- | Serialises every hold, release and credit of one rider across the API server and the scheduler.
withRiderWalletLock :: (Redis.HedisFlow m r, MonadMask m, MonadFlow m) => Id DP.Person -> m a -> m a
withRiderWalletLock riderId =
  Redis.withWaitAndLockMasterCloudCrossAppRedis "riderWallet" "waitForRiderWalletLock" ("BookingDeposit:Balance:" <> riderId.getId) walletLockTtlSeconds 10000

-- | Held while a refund to source is claimed, sent and recorded, and by refund-status updates on the
--   same order, so a status sync during the gateway call cannot see a half-written request.
withRefundToSourceLock :: (Redis.HedisFlow m r, MonadMask m, MonadFlow m) => Id DOrder.PaymentOrder -> m a -> m a
withRefundToSourceLock orderId =
  Redis.withWaitAndLockMasterCloudCrossAppRedis "riderWallet" "waitForRefundToSourceLock" ("BookingDeposit:RefundRequest:" <> orderId.getId) 60 10000

withRefundToSourceCallLock :: (Redis.HedisFlow m r, MonadMask m, MonadFlow m) => Id DOrder.PaymentOrder -> m a -> m a
withRefundToSourceCallLock orderId =
  Redis.withWaitAndLockMasterCloudCrossAppRedis "riderWallet" "waitForRefundToSourceCall" ("BookingDeposit:RefundCallInFlight:" <> orderId.getId) 60 10000

-- | One gateway call per refund request: True for the caller that may make it.
claimRefundToSourceCall :: (Redis.HedisFlow m r, MonadFlow m) => Text -> m Bool
claimRefundToSourceCall refundRequestId = Redis.runInMasterCloudRedisCellWithCrossAppRedis $ do
  let key = "BookingDeposit:RefundCall:" <> refundRequestId
  won <- Redis.setNxExpire key 400 ("1" :: Text)
  if won
    then pure True
    else do
      holder <- Redis.get @Text key
      when (isNothing holder) $
        throwError $ InternalError ("Could not record the refund-call claim for refund request " <> refundRequestId)
      pure False
