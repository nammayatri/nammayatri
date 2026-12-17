{-
  Lib.Finance.Charge

  A Charge is money an account OWES and will be debited for later: a ride fare, a deposit, a
  cancellation fee, a subscription fee. It is an INTERNAL transfer row that, unlike
  'Lib.Finance.Transfer.Internal.transferInternal', does not settle at once: it is planned, then
  HELD (PENDING ledger entries debiting the account, which shrink what is spendable without moving
  the balance), then SETTLED (the entries settle; the money leaves) or RELEASED (the entries are
  voided). The transfer row is the process record; the ledger entries are the facts.

      plan ──► hold ──► settle                 CREATED → SUBMITTED → SUCCEEDED
                 │  └──► release                           └──────► FAILED (reason)
                 └──► awaiting funds ──► hold again   IN_FLIGHT → SUBMITTED
      moveTo: the Charge follows its owner to a replacement reference (a rescheduled booking):
              a new row, the old one FAILED "MOVED:<new id>"

  What the kernel knows: the account, the amount, the reference, the holds, the schedule and the
  status. What it does not know: what the lines are. The domain supplies a 'HoldRecipe' that posts
  its own entries (a fare has toll, tax and platform-fee lines; a deposit has one) and tells the
  kernel how much of the account they need. The kernel enforces one rule on them: entries that
  debit the account are the Charge's holds, so the shortfall and the settlement are computed from
  them, never from a stored figure.

  Funding a shortfall is an INBOUND transfer (Lib.Finance.Transfer.Inbound); returning unspent
  money is an OUTBOUND one (Lib.Finance.Transfer.Outbound). A Charge references neither: the
  domain ties them through its own order records.

  Deadlines: 'scheduledFor' is the Charge's next deadline, whatever it means to the domain (the
  moment an unfunded Charge expires, the moment a held one settles). 'dueCharges' lists the open
  Charges past it; the domain's job settles or releases each by its own rules.
-}
module Lib.Finance.Charge
  ( -- * The row
    ChargeSpec (..),
    plan,
    setAmount,
    reschedule,
    findByReference,
    findByReferenceIds,
    dueCharges,

    -- * Holds
    HoldRecipe (..),
    simpleHoldRecipe,
    ShortfallMode (..),
    HoldOutcome (..),
    hold,
    holdsOf,
    shortfallOf,

    -- * Ending
    settle,
    release,
    moveTo,
    movedPrefix,

    -- * Reading it
    ChargeState (..),
    effectiveState,
    isOpen,
  )
where

import qualified Data.Text as T
import Kernel.Prelude
import Kernel.Types.Id (Id (..))
import Kernel.Utils.Common
import qualified Lib.Finance.AccountConfig as AccountConfig
import Lib.Finance.Balance (BalanceBreakdown (..), getBalanceAmountsWith, withAccountBalanceLock)
import Lib.Finance.Domain.Types.Account (Account (..))
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import qualified Lib.Finance.Domain.Types.Transfer as DT hiding (CoveredRef (..))
import Lib.Finance.Error.Types
import Lib.Finance.FinanceM (AccountRole (..), FinanceCtx (..), transferPending)
import Lib.Finance.Ledger.PayoutSettlement (RunFinance)
import Lib.Finance.Ledger.Service (settleEntry, voidEntry)
import qualified Lib.Finance.Storage.Beam.BeamFlow as BeamFlow
import qualified Lib.Finance.Storage.Queries.LedgerEntryExtra as QLE
import qualified Lib.Finance.Storage.Queries.Transfer as QT
import qualified Lib.Finance.Storage.Queries.TransferExtra as QTE

-- ---------------------------------------------------------------------------
-- The row
-- ---------------------------------------------------------------------------

data ChargeSpec = ChargeSpec
  { -- | the account that owes
    account :: Account,
    -- | the domain's purpose vocabulary ("RIDE_FARE", "BOOKING_DEPOSIT", ...); opaque here
    referenceType :: Text,
    -- | the domain's anchor (a booking, a ride, a billing period); (referenceType, referenceId) is unique
    referenceId :: Text,
    -- | what the domain expects to collect; re-planning with a new figure updates it
    amount :: HighPrecMoney,
    -- | the Charge's next deadline, if the domain has one now
    scheduledFor :: Maybe UTCTime,
    merchantOperatingCityId :: Text
  }
  deriving (Generic)

-- | The Charge for a reference: created CREATED once, found afterwards. An open Charge found with a
--   different amount is re-sized to the new one (an estimate becoming a final fare). A terminal
--   Charge is returned as it is; the caller reads its state.
plan :: (BeamFlow.BeamFlow m r) => ChargeSpec -> m DT.Transfer
plan spec =
  QT.findByReference spec.referenceType spec.referenceId >>= \case
    Just existing -> do
      when (isOpen existing && existing.amount /= spec.amount) $
        QTE.updateChargeAmountById spec.amount existing.id
      pure existing {DT.amount = if isOpen existing then spec.amount else existing.amount}
    Nothing -> do
      transferId <- Id <$> generateGUID
      now <- getCurrentTime
      let row =
            DT.Transfer
              { id = transferId,
                direction = DT.INTERNAL,
                status = DT.CREATED,
                railKey = Nothing,
                railStatus = Nothing,
                railOrderId = Nothing,
                accountId = spec.account.id,
                counterAccountId = Nothing,
                requestedAmount = Just spec.amount,
                amount = spec.amount,
                feeAmount = 0,
                currency = spec.account.currency,
                referenceType = spec.referenceType,
                referenceId = spec.referenceId,
                holdEntryId = Nothing,
                entryIds = Just [],
                coveredEntryIds = Just [],
                metadata = Just DT.emptyTransferMetadata,
                scheduledFor = spec.scheduledFor,
                attemptCount = 0,
                lastError = Nothing,
                merchantId = spec.account.merchantId,
                merchantOperatingCityId = spec.merchantOperatingCityId,
                createdAt = now,
                updatedAt = now
              }
      QT.create row
      pure row

setAmount :: (BeamFlow.BeamFlow m r) => DT.Transfer -> HighPrecMoney -> m ()
setAmount charge amount = QTE.updateChargeAmountById amount charge.id

-- | The Charge's next deadline.
reschedule :: (BeamFlow.BeamFlow m r) => DT.Transfer -> Maybe UTCTime -> m ()
reschedule charge fireAt = QTE.updateScheduledForById fireAt charge.id

findByReference :: (BeamFlow.BeamFlow m r) => Text -> Text -> m (Maybe DT.Transfer)
findByReference refType refId = mfilter ((== DT.INTERNAL) . (.direction)) <$> QT.findByReference refType refId

-- | Every Charge anchored on one of these references, whatever its purpose.
findByReferenceIds :: (BeamFlow.BeamFlow m r) => [Text] -> m [DT.Transfer]
findByReferenceIds = QTE.findInternalByReferenceIds

-- | Open Charges whose deadline has passed.
dueCharges :: (BeamFlow.BeamFlow m r) => UTCTime -> m [DT.Transfer]
dueCharges = QTE.findDueInternal

-- ---------------------------------------------------------------------------
-- Holds
-- ---------------------------------------------------------------------------

-- | How a Charge reserves its money: the domain posts its entries (under the account's balance lock,
--   which 'hold' holds) and says how much of the account they take. Posting again must replace what
--   an earlier posting left (void the stale lines, re-post): the ids returned are the Charge's holds
--   from then on.
data HoldRecipe m = HoldRecipe
  { required :: HighPrecMoney,
    post :: m (Either FinanceError [Id LE.LedgerEntry])
  }

-- | One PENDING entry from the account's liability role to the given role, under the reference type.
--   The ctx's referenceId is what the entry is keyed on.
simpleHoldRecipe :: (BeamFlow.BeamFlow m r, HasActorInfo m r) => RunFinance m -> FinanceCtx -> AccountRole -> Text -> HighPrecMoney -> HoldRecipe m
simpleHoldRecipe runFinance ctx toRole refType amount =
  HoldRecipe
    { required = amount,
      post = fmap snd <$> runFinance ctx (void $ transferPending OwnerLiability toRole amount refType)
    }

-- | What happens when the account cannot cover the hold.
data ShortfallMode
  = -- | nothing is held until the account covers it; the Charge waits for funds
    WaitForFunds
  | -- | hold now and report the shortfall; the domain funds it alongside or lets it become dues
    HoldAnyway
  deriving (Eq, Show)

data HoldOutcome
  = -- | the account covers the Charge; the holds are placed
    Held
  | -- | held, but the account is short by this much
    HeldShortBy HighPrecMoney
  | -- | WaitForFunds and short: nothing is held
    AwaitingFunds HighPrecMoney
  deriving (Eq, Show)

-- | Reserve the Charge's money. Serialised on the account, so two Charges of one account cannot both
--   reserve the same balance. Idempotent under WaitForFunds: a Charge already holding is 'Held'.
hold :: (BeamFlow.BeamFlow m r, HasActorInfo m r) => Account -> DT.Transfer -> ShortfallMode -> HoldRecipe m -> m (Either FinanceError HoldOutcome)
hold account charge mode recipe = withAccountBalanceLock account.id 10 $ do
  own <- holdsOf charge
  let ownPending = pendingDebits account own
  case mode of
    WaitForFunds
      | not (null ownPending) -> do
        QTE.updateStatusById DT.SUBMITTED Nothing Nothing charge.id
        pure (Right Held)
      | otherwise -> do
        available <- availableExcluding account charge.merchantOperatingCityId ownPending
        let shortfall = recipe.required - available
        if shortfall > 0
          then do
            QTE.updateStatusById DT.IN_FLIGHT Nothing Nothing charge.id
            pure (Right (AwaitingFunds shortfall))
          else postAndRecord >>= either (pure . Left) (const (pure (Right Held)))
    HoldAnyway ->
      postAndRecord >>= \case
        Left err -> pure (Left err)
        Right entryIds -> do
          entries <- QLE.findByIds entryIds
          let debits = pendingDebits account entries
          available <- availableExcluding account charge.merchantOperatingCityId debits
          let shortfall = max 0 (sum (map (.amount) debits) - available)
          pure $ Right $ if shortfall <= 0 then Held else HeldShortBy shortfall
  where
    postAndRecord =
      recipe.post >>= \case
        Left err -> pure (Left err)
        Right entryIds -> do
          QTE.updateLedgerLegsById ((.getId) <$> listToMaybe entryIds) (map (.getId) entryIds) charge.id
          QTE.updateStatusById DT.SUBMITTED Nothing Nothing charge.id
          pure (Right entryIds)

-- | The entries the Charge posted, live or not.
holdsOf :: (BeamFlow.BeamFlow m r) => DT.Transfer -> m [LE.LedgerEntry]
holdsOf charge = QLE.findByIds (map Id (fromMaybe [] charge.entryIds))

-- | How much of the Charge's live holds the account does not cover (its own holds are not counted
--   against it, so the answer is the same before and after they are placed).
shortfallOf :: (BeamFlow.BeamFlow m r) => Account -> DT.Transfer -> m HighPrecMoney
shortfallOf account charge = do
  own <- pendingDebits account <$> holdsOf charge
  available <- availableExcluding account charge.merchantOperatingCityId own
  pure $ max 0 (sum (map (.amount) own) - available)

pendingDebits :: Account -> [LE.LedgerEntry] -> [LE.LedgerEntry]
pendingDebits account = filter (\e -> e.status == LE.PENDING && e.fromAccountId == account.id)

-- | available = redeemable − (pending holds other than these) − offer holds − retained minimum.
availableExcluding :: (BeamFlow.BeamFlow m r) => Account -> Text -> [LE.LedgerEntry] -> m HighPrecMoney
availableExcluding account merchantOperatingCityId ownPending = do
  breakdown <- getBalanceAmountsWith [] merchantOperatingCityId account []
  let ownTotal = sum (map (.amount) ownPending)
  let cfg = breakdown.config :: AccountConfig.ResolvedAccountConfig
  pure $ max 0 (breakdown.redeemable - (breakdown.pendingHolds - ownTotal) - breakdown.offerHolds - cfg.minRetainedBalance)

-- ---------------------------------------------------------------------------
-- Ending
-- ---------------------------------------------------------------------------

-- | The money leaves the account: every live hold settles, the row is SUCCEEDED. Returns what the
--   account was debited for, now and before, so a repeat call reports the same figure.
settle :: (BeamFlow.BeamFlow m r, HasActorInfo m r) => Account -> DT.Transfer -> m HighPrecMoney
settle account charge = withAccountBalanceLock account.id 10 $ do
  entries <- holdsOf charge
  let pending = pendingDebits account entries
      settledBefore = filter (\e -> e.status == LE.SETTLED && e.fromAccountId == account.id) entries
  forM_ (filter ((== LE.PENDING) . (.status)) entries) $ \e -> settleEntry e.id
  QTE.updateStatusById DT.SUCCEEDED Nothing Nothing charge.id
  QTE.clearLastErrorById charge.id
  pure $ sum (map (.amount) (pending <> settledBefore))

-- | The money is spendable again: live holds are voided, the row is FAILED with the reason.
release :: (BeamFlow.BeamFlow m r, HasActorInfo m r) => Account -> DT.Transfer -> Text -> m ()
release account charge reason = withAccountBalanceLock account.id 10 $ do
  entries <- holdsOf charge
  forM_ (filter ((== LE.PENDING) . (.status)) entries) $ \e -> voidEntry e.id reason
  QTE.updateStatusById DT.FAILED Nothing (Just reason) charge.id

movedPrefix :: Text
movedPrefix = "MOVED:"

-- | The Charge follows its owner to a replacement reference: the recipe posts the hold under the new
--   reference first (the old hold is not counted against the balance), then the old hold is voided
--   and the old row closed as moved. Nothing is refunded and nothing is collected twice. Returns the
--   new Charge, held.
moveTo :: (BeamFlow.BeamFlow m r, HasActorInfo m r) => Account -> DT.Transfer -> Text -> Text -> HoldRecipe m -> m (Either FinanceError DT.Transfer)
moveTo account charge newReferenceId newMerchantOperatingCityId recipe = withAccountBalanceLock account.id 10 $ do
  recipe.post >>= \case
    Left err -> pure (Left err)
    Right newIds -> do
      old <- holdsOf charge
      forM_ (filter ((== LE.PENDING) . (.status)) old) $ \e -> voidEntry e.id (movedPrefix <> newReferenceId)
      transferId <- Id <$> generateGUID
      now <- getCurrentTime
      let row =
            charge
              { DT.id = transferId,
                DT.status = DT.SUBMITTED,
                DT.referenceId = newReferenceId,
                DT.holdEntryId = listToMaybe newIds,
                DT.entryIds = Just (map (.getId) newIds),
                DT.scheduledFor = Nothing,
                DT.lastError = Nothing,
                DT.merchantOperatingCityId = newMerchantOperatingCityId,
                DT.createdAt = now,
                DT.updatedAt = now
              }
      QT.create row
      QTE.updateStatusById DT.FAILED Nothing (Just (movedPrefix <> transferId.getId)) charge.id
      pure (Right row)

-- ---------------------------------------------------------------------------
-- Reading it
-- ---------------------------------------------------------------------------

data ChargeState
  = -- | planned, nothing held
    Planned
  | -- | short, waiting for a top-up
    AwaitingFundsFor HighPrecMoney
  | -- | the holds are live
    HeldState
  | -- | a hold settled: the money left
    Settled
  | -- | the holds were voided
    Released
  | -- | reversed after settling
    Refunded
  | -- | moved to a replacement reference
    Moved
  deriving (Eq, Show)

-- | The ledger first, the row second: a Charge with a settled debit is Settled whatever the row says,
--   one with a live hold is held.
effectiveState :: Account -> DT.Transfer -> [LE.LedgerEntry] -> ChargeState
effectiveState account charge entries
  | any (\e -> e.status == LE.SETTLED && e.fromAccountId == account.id) entries = Settled
  | any ((== LE.PENDING) . (.status)) entries = HeldState
  | otherwise = case charge.status of
    DT.SUCCEEDED -> Settled
    DT.REVERSED -> Refunded
    DT.FAILED | maybe False (movedPrefix `T.isPrefixOf`) charge.lastError -> Moved
    DT.FAILED -> Released
    DT.IN_FLIGHT -> AwaitingFundsFor (max 0 charge.amount)
    _ -> Planned

-- | Not yet settled, released or moved.
isOpen :: DT.Transfer -> Bool
isOpen t = t.status `elem` [DT.CREATED, DT.SUBMITTED, DT.IN_FLIGHT, DT.NEEDS_REVIEW]
