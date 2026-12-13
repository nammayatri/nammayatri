{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The One Pass points purse: stored ticket value held in the finance kernel's ledger rather than
-- in Redis.
--
-- Points are denominated 1:1 in INR, so a pass bought for 1000 grants 1000 points and a 40-fare
-- ticket costs 40. Nothing converts, and every fare comparison the pass flows already do works
-- unchanged.
--
-- __The purse belongs to the @purchased_pass@, not to one purchase of it.__ A renewal reuses the
-- same @purchased_pass@ row (@findPassByPersonIdAndPassTypeIdAndDeviceId@ has no status filter), so
-- crediting each grant into one account is what makes unused points roll over: spend 989 of 1000,
-- renew, and the purse holds 1011 with nothing transferred between accounts and therefore nothing
-- that can half-transfer.
--
-- Redemption is a hold, then a settle, keyed by __search id__ — the same key
-- 'SharedLogic.FRFSPassOverride.consumeTripOnce' meters route-pass trips by. A search exists before
-- its booking does, which is what lets every leg of a multi-leg selection be reserved up front,
-- before any ticket is issued:
--
--   * 'holdForSearches' reserves a whole selection or none of it, under one lock.
--   * 'holdForSearch' reserves one leg. Both write PENDING entries, which move no balance; the
--     kernel counts them against 'Lib.Finance.Balance.available', so a concurrent booking on
--     another device cannot spend what this selection has reserved.
--   * 'settleHold' moves the balance, once the ticket exists. A no-op on an already-settled entry,
--     so a replayed @on_confirm@ costs nothing.
--   * 'voidHold' returns a reservation when no ticket was issued. A hold moved no balance, so there
--     is nothing to compensate.
--   * 'reverseSettled' credits back a ticket that existed and then went away.
--
-- Every posting is idempotent on the kernel's leg rule: a unique index over (reference type,
-- reference id, entity reference, from account, to account) means a retried purchase webhook or a
-- retried confirm re-posts nothing.
module SharedLogic.Finance.PassPoints
  ( -- * Reference types
    onePassGrantRefType,
    onePassRedemptionRefType,
    onePassAdjustmentRefType,

    -- * Accounts
    findPointsAccount,
    getOrCreatePointsAccount,
    pointsCreditAccount,

    -- * Balance
    availablePoints,
    availablePointsForPass,
    availablePointsForTerm,
    invalidateAvailablePointsCache,

    -- * Grant
    grantPoints,

    -- * Coverage decision
    PointsCoverage (..),
    spendableStatuses,
    isTermSpendable,
    grantedStatuses,
    isTermGranted,
    coversQuote,
    coversSelection,

    -- * Redemption
    HoldError (..),
    holdForSearch,
    holdForSearches,
    findHold,
    hasReservationForSearch,
    settleHold,
    voidHold,
    reverseSettled,
  )
where

import qualified Domain.Types.FRFSSearch as DFRFSSearch
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.PurchasedPass as DPurchasedPass
import qualified Domain.Types.PurchasedPassPayment as DPPP
import Kernel.Prelude
import qualified Kernel.Storage.Hedis as Redis
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.Finance.Account.Interface (AccountInput (..))
import Lib.Finance.Account.Service (getOrCreateAccount)
import qualified Lib.Finance.AccountConfig as FinanceConfig
import qualified Lib.Finance.Balance as FinanceBalance
import qualified Lib.Finance.Core.Types as Finance
import Lib.Finance.Domain.Types.Account (Account (..), AccountType (..), CounterpartyType (..))
-- Fields in scope for record-dot, but EntryType named constructor-by-constructor: a wildcard would
-- bring in Revenue and Expense, which collide with AccountType's.
import Lib.Finance.Domain.Types.LedgerEntry (EntryStatus (PENDING, SETTLED), EntryType (LiabilityCreated, LiabilitySettled), LedgerEntry (..))
import Lib.Finance.Error.Types (AccountErrorCode (..), FinanceError (..))
import Lib.Finance.Ledger.Interface (LedgerEntryInput (..))
import qualified Lib.Finance.Ledger.Service as LedgerService
import qualified Lib.Finance.Storage.Beam.BeamFlow as BeamFlow
import qualified Lib.Finance.Storage.Queries.Account as QFAccount

-- ---------------------------------------------------------------------------
-- Reference types
-- ---------------------------------------------------------------------------

-- | A purchase crediting the purse. Reference id is the @purchased_pass_payment@ id, so each
-- purchase grants exactly once however many times its webhook is replayed, while every grant lands
-- in the same purse.
onePassGrantRefType :: Text
onePassGrantRefType = "OnePassGrant"

-- | One leg paid for out of the purse. Reference id is the __search__ id, not the booking id: the
-- search exists before the booking, so a whole selection can be reserved before any ticket is
-- issued, and @on_confirm@ still has @booking.searchId@ to settle by.
--
-- The purse is identified by the entry's @fromAccountId@ (the account /is/ the pass), not by
-- @entityReferenceId@: that field's type is a closed kernel enum and a pass is not one of its cases.
-- Listing a purse's redemptions is therefore a read by account, which needs no kernel change.
onePassRedemptionRefType :: Text
onePassRedemptionRefType = "OnePassRedemption"

-- | An ops correction to a purse. Posted as 'Adjustment', which the kernel exempts from the
-- negative-balance gate, so a correction can always be made.
onePassAdjustmentRefType :: Text
onePassAdjustmentRefType = "OnePassAdjustment"

-- ---------------------------------------------------------------------------
-- Accounts
-- ---------------------------------------------------------------------------

-- | The purse. @subLedger@ is the @purchased_pass@ id, so every term of the same pass shares one
-- balance and unused points roll into a renewal with nothing to transfer.
pointsAccountInput :: Text -> Id DP.Person -> Id DPurchasedPass.PurchasedPass -> Currency -> AccountInput
pointsAccountInput merchantId personId purchasedPassId currency =
  AccountInput
    { accountType = RideCredit,
      counterpartyType = Just RIDER,
      counterpartyId = Just personId.getId,
      subLedger = Just purchasedPassId.getId,
      currency = currency,
      merchantId = merchantId
    }

-- | The purse, read-only. Nothing when no grant has landed yet, which reads as "no points" — the
-- right answer on the search path, where creating an account would be both a write and a Redis lock
-- on a hot read.
findPointsAccount ::
  (BeamFlow.BeamFlow m r) =>
  Text ->
  Id DP.Person ->
  Id DPurchasedPass.PurchasedPass ->
  m (Maybe Account)
findPointsAccount merchantId personId purchasedPassId =
  QFAccount.findByMerchantCounterpartyAndTypeAndSubLedger
    merchantId
    (Just RIDER)
    (Just personId.getId)
    RideCredit
    (Just purchasedPassId.getId)

-- | The purse, creating it if a grant is landing now. Only the grant path may call this.
getOrCreatePointsAccount ::
  (BeamFlow.BeamFlow m r) =>
  Text ->
  Id DP.Person ->
  Id DPurchasedPass.PurchasedPass ->
  Currency ->
  m (Either FinanceError Account)
getOrCreatePointsAccount merchantId personId purchasedPassId currency =
  getOrCreateAccount (pointsAccountInput merchantId personId purchasedPassId currency)

-- | Where redeemed points go. Spending prepaid credit recognises revenue, which is the correct
-- treatment of a prepaid liability being consumed.
pointsCreditAccount ::
  (BeamFlow.BeamFlow m r) =>
  Text ->
  Currency ->
  m (Either FinanceError Account)
pointsCreditAccount merchantId currency =
  getOrCreateAccount
    AccountInput
      { accountType = Revenue,
        counterpartyType = Just SELLER,
        counterpartyId = Just merchantId,
        subLedger = Nothing,
        currency = currency,
        merchantId = merchantId
      }

-- ---------------------------------------------------------------------------
-- Balance
-- ---------------------------------------------------------------------------

-- | Cached spendable balance. Postgres stays authoritative for every posting; this only keeps the
-- search path off the database. Losing Redis makes reads slower, never wrong.
availablePointsCacheKey :: Id DPurchasedPass.PurchasedPass -> Text
availablePointsCacheKey purchasedPassId = "OnePass:Available:" <> purchasedPassId.getId

-- | Short enough that a stale read cannot mislead for long, long enough to absorb the repeated reads
-- one search makes across a journey's legs.
availablePointsCacheTtl :: Redis.ExpirationTime
availablePointsCacheTtl = 60

-- | Drop the cached balance. Called after every posting; a failure here only costs a stale read
-- until the TTL lapses, and the posting path never reads the cache.
invalidateAvailablePointsCache ::
  (MonadFlow m, Redis.HedisFlow m r) =>
  Id DPurchasedPass.PurchasedPass ->
  m ()
invalidateAvailablePointsCache purchasedPassId =
  void . withTryCatch "PassPoints:invalidateAvailablePointsCache" $
    Redis.del (availablePointsCacheKey purchasedPassId)

-- | What this purse can still spend: its ledger balance less every hold in flight against it.
--
-- Read through the cache. Callers about to post must NOT use this — the hold paths read the uncached
-- figure under the pass's lock, because a reservation decided from a cached balance is a reservation
-- decided from a balance another leg has already spent.
availablePoints ::
  (BeamFlow.BeamFlow m r, Redis.HedisFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  Id DPurchasedPass.PurchasedPass ->
  Account ->
  m HighPrecMoney
availablePoints merchantOperatingCityId purchasedPassId account = do
  cached <- withTryCatch "PassPoints:availablePoints:cacheRead" (Redis.safeGet key)
  case cached of
    Right (Just balance) -> pure balance
    _ -> do
      balance <- uncachedAvailablePoints merchantOperatingCityId account
      void . withTryCatch "PassPoints:availablePoints:cacheWrite" $
        Redis.setExp key balance availablePointsCacheTtl
      pure balance
  where
    key = availablePointsCacheKey purchasedPassId

-- | 'availablePoints' straight from the ledger. The figure a posting decision must be made on.
uncachedAvailablePoints ::
  (BeamFlow.BeamFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  Account ->
  m HighPrecMoney
uncachedAvailablePoints merchantOperatingCityId account =
  (.available) <$> FinanceBalance.getBalanceAmountsWith [] merchantOperatingCityId.getId account []

-- | 'availablePoints' for a pass whose purse may not exist yet; an ungranted pass has no points.
availablePointsForPass ::
  (BeamFlow.BeamFlow m r, Redis.HedisFlow m r) =>
  DPurchasedPass.PurchasedPass ->
  m HighPrecMoney
availablePointsForPass purchasedPass =
  findPointsAccount purchasedPass.merchantId.getId purchasedPass.personId purchasedPass.id
    >>= maybe (pure 0) (availablePoints purchasedPass.merchantOperatingCityId purchasedPass.id)

-- | 'availablePoints' reached from a term, which is what a booking's @overrideAppliedEntityId@ names.
availablePointsForTerm ::
  (BeamFlow.BeamFlow m r, Redis.HedisFlow m r) =>
  DPPP.PurchasedPassPayment ->
  m HighPrecMoney
availablePointsForTerm term =
  findPointsAccount term.merchantId.getId term.personId term.purchasedPassId
    >>= maybe (pure 0) (availablePoints term.merchantOperatingCityId term.purchasedPassId)

-- ---------------------------------------------------------------------------
-- Grant
-- ---------------------------------------------------------------------------

-- | Credit the purse with the points a purchase bought, once that purchase is paid for.
--
-- The amount is the term's own @amount@ — never a configured figure. A catalog row claiming to grant
-- more than was charged would mint value out of nothing, and the ledger would post whatever it was
-- told; deriving it here makes granted-equals-paid structural.
--
-- Idempotent on the term id, so the purchase webhook, the status poll and the hourly sweep can all
-- call it and only the first grants. A renewal is a different term id, so it grants again — into the
-- same purse, on top of whatever is left.
grantPoints ::
  (BeamFlow.BeamFlow m r, Redis.HedisFlow m r, Finance.HasActorInfo m r) =>
  DPPP.PurchasedPassPayment ->
  m (Either FinanceError LedgerEntry)
grantPoints term
  | term.amount <= 0 = pure . Left . AccountError InsufficientBalance $ "One Pass term " <> term.id.getId <> " was bought for " <> show term.amount <> ", nothing to grant"
  | otherwise =
    getOrCreatePointsAccount term.merchantId.getId term.personId term.purchasedPassId passPointsCurrency >>= \case
      Left err -> pure (Left err)
      Right pointsAcc ->
        pointsCreditAccount term.merchantId.getId passPointsCurrency >>= \case
          Left err -> pure (Left err)
          Right creditAcc -> do
            warnIfPurseConfigPermissive term pointsAcc
            -- Credit source, not destination: the purse is the "to" side, so the kernel's sign rule
            -- raises its balance.
            result <-
              LedgerService.createEntryWithBalanceUpdate
                LedgerEntryInput
                  { fromAccountId = creditAcc.id,
                    toAccountId = pointsAcc.id,
                    concernedIndividualId = Just term.personId.getId,
                    amount = term.amount,
                    currency = passPointsCurrency,
                    entryType = LiabilityCreated,
                    status = SETTLED,
                    referenceType = onePassGrantRefType,
                    referenceId = term.id.getId,
                    entityReferenceId = Nothing,
                    entityReferenceType = Nothing,
                    metadata = Nothing,
                    merchantId = term.merchantId.getId,
                    merchantOperatingCityId = term.merchantOperatingCityId.getId,
                    settlementStatus = Nothing,
                    isOnline = Just True
                  }
            invalidateAvailablePointsCache term.purchasedPassId
            case result of
              Left err -> logError $ "PassPoints:grantPoints refused termId=" <> term.id.getId <> " amount=" <> show term.amount <> " err=" <> show err
              Right entry -> logInfo $ "PassPoints:grantPoints termId=" <> term.id.getId <> " passId=" <> term.purchasedPassId.getId <> " amount=" <> show term.amount <> " entryId=" <> entry.id.getId
            pure result

-- ---------------------------------------------------------------------------
-- Coverage decision
-- ---------------------------------------------------------------------------

-- | Whether a term's points can be spent at all. A term outside these is either not paid for yet,
-- refunded, or over — none of which may fund a ticket.
spendableStatuses :: [DPurchasedPass.StatusType]
spendableStatuses = [DPurchasedPass.Active, DPurchasedPass.PreBooked]

isTermSpendable :: DPurchasedPass.StatusType -> Bool
isTermSpendable = (`elem` spendableStatuses)

-- | Whether a term's own grant has landed. Deliberately narrower than 'isTermSpendable': a
-- PreBooked term may spend a purse an earlier term funded, but its own points are credited only
-- when DailyPassStatusUpdate activates it, so counting it as granted overstates what was ever
-- credited. Expired counts because such a term was Active, and its grant is still in the ledger.
--
-- The refund statuses are excluded, which is right only while a refund reverses the grant: revisit
-- this list together with that decision, because a term refunded after use was credited.
grantedStatuses :: [DPurchasedPass.StatusType]
grantedStatuses = [DPurchasedPass.Active, DPurchasedPass.Expired]

isTermGranted :: DPurchasedPass.StatusType -> Bool
isTermGranted = (`elem` grantedStatuses)

-- | Whether a purse covers a whole quote, and if not, why.
data PointsCoverage
  = -- | Covered. Carries the total to hold, so the caller never re-derives it.
    CoversFully HighPrecMoney
  | -- | The balance is short. Temporary — more points, or fewer legs, would fix it.
    ShortOfPoints {available :: HighPrecMoney, required :: HighPrecMoney}
  | -- | A single ticket costs more than this pass may cover. Permanent for this trip.
    TicketOverFareCap {unitPrice :: HighPrecMoney, fareCap :: HighPrecMoney}
  | -- | More tickets than this pass covers in one booking. Permanent for this booking size.
    TooManyTickets {requested :: Int, ticketCap :: Int}
  | -- | Nothing priced to cover.
    NothingToCover
  deriving (Eq, Show, Generic)

-- | Decide whether a purse covers a quote outright.
--
-- Pure, and the single place the decision is made: the search path calls it to decide whether to
-- offer the pass, and confirm calls it again before reserving. Two code paths asking the same
-- question must not be able to answer it differently.
--
-- @priceItems@ is (unit price, quantity) per category — the shape 'passOptionsForQuote' already
-- receives, so no reshaping at the call site.
--
-- The cap failures are reported before the balance failure on purpose. A ticket over the fare cap, or
-- a booking over the ticket cap, is a permanent "this pass cannot do this"; being short of points is
-- a temporary "not right now". Telling a rider to top up when the real answer is that the pass will
-- never cover this trip is the worse of the two mistakes.
coversQuote ::
  -- | spendable points
  HighPrecMoney ->
  -- | max fare of any one ticket, Nothing for no cap
  Maybe HighPrecMoney ->
  -- | max tickets in one booking, Nothing for no cap
  Maybe Int ->
  -- | (unit price, quantity) per category
  [(HighPrecMoney, Int)] ->
  PointsCoverage
coversQuote spendable mbFareCap mbTicketCap priceItems
  | null priced = NothingToCover
  | Just cap <- mbTicketCap, totalQuantity > cap = TooManyTickets {requested = totalQuantity, ticketCap = cap}
  | Just cap <- mbFareCap,
    Just (overCap, _) <- find (\(itemPrice, _) -> itemPrice > cap) priced =
    TicketOverFareCap {unitPrice = overCap, fareCap = cap}
  | total > spendable = ShortOfPoints {available = spendable, required = total}
  | otherwise = CoversFully total
  where
    -- A zero-quantity category is a category the rider did not take; it neither costs points nor
    -- counts against the ticket cap, and its unit price must not trip the fare cap.
    priced = filter (\(_, quantity) -> quantity > 0) priceItems
    totalQuantity = sum (map snd priced)
    total = sum [itemPrice * fromIntegral quantity | (itemPrice, quantity) <- priced]

-- | Whether a purse covers a whole multi-leg selection, where each leg carries its own priced
-- categories.
--
-- All of it or none of it: a selection the purse cannot cover is refused outright rather than
-- trimmed to the legs that fit, because a rider mid-journey with tickets for legs 1 and 3 is worse
-- off than a rider told to pick fewer legs. The per-leg caps are applied per leg (they bound one
-- booking), and only the total is weighed against the balance.
coversSelection ::
  -- | spendable points
  HighPrecMoney ->
  -- | max fare of any one ticket, Nothing for no cap
  Maybe HighPrecMoney ->
  -- | max tickets in one booking, Nothing for no cap
  Maybe Int ->
  -- | one entry per leg: that leg's (unit price, quantity) per category
  [[(HighPrecMoney, Int)]] ->
  PointsCoverage
coversSelection spendable mbFareCap mbTicketCap legs =
  -- Each leg is first judged with an unlimited balance, so a cap breach is reported as the cap
  -- breach it is rather than being masked by a shortfall on the total.
  case mapM perLeg legs of
    Left failure -> failure
    Right legTotals
      | null priced -> NothingToCover
      | total > spendable -> ShortOfPoints {available = spendable, required = total}
      | otherwise -> CoversFully total
      where
        priced = filter (> 0) legTotals
        total = sum legTotals
  where
    perLeg items = case coversQuote unlimited mbFareCap mbTicketCap items of
      CoversFully legTotal -> Right legTotal
      NothingToCover -> Right 0
      failure -> Left failure
    -- Stands in for "do not weigh this leg against the balance yet"; the real balance check is on
    -- the total below.
    unlimited = HighPrecMoney (toRational (maxBound :: Int))

-- ---------------------------------------------------------------------------
-- Redemption
-- ---------------------------------------------------------------------------

-- | Why a reservation was refused. 'HoldShortOfPoints' is the rider's own situation and belongs in a
-- message to them; everything else is ours and must not be shown as "not enough points".
--
-- Positional rather than named, and deliberately not sharing 'PointsCoverage''s field names: the two
-- answer different questions. 'coversQuote' decides at offer time; this is the re-check under the
-- lock, so a shortfall here means another leg or device spent the points in between.
data HoldError
  = -- | available, then required
    HoldShortOfPoints HighPrecMoney HighPrecMoney
  | PointsPurseMissing
  | TermNotSpendable DPurchasedPass.StatusType
  | HoldRejected FinanceError
  deriving (Show, Generic)

-- | The lock every balance decision on one purse is made under. Keyed by the pass, because the purse
-- is the pass: two terms of the same pass share a balance and must queue behind each other, while
-- two different passes are independent.
passOwnerLockKey :: Id DPurchasedPass.PurchasedPass -> Text
passOwnerLockKey purchasedPassId = "OnePass:" <> purchasedPassId.getId

-- | Reserve points for one leg. See 'holdForSearches'.
holdForSearch ::
  (BeamFlow.BeamFlow m r, CacheFlow m r, Redis.HedisFlow m r, Finance.HasActorInfo m r) =>
  DPPP.PurchasedPassPayment ->
  Id DFRFSSearch.FRFSSearch ->
  HighPrecMoney ->
  m (Either HoldError LedgerEntry)
holdForSearch term searchId amount =
  holdForSearches term [(searchId, amount)] <&> \case
    Left err -> Left err
    Right entries -> maybe (Left PointsPurseMissing) Right (listToMaybe entries)

-- | Reserve points for a whole selection of legs, as PENDING entries — all of them or none.
--
-- No balance moves here. The kernel counts a PENDING entry against the purse's available figure, so
-- the reservation is visible to every other booking without anything coordinating them, and the
-- whole check-then-post runs inside the pass's lock, so the figure cannot be spent between reading
-- it and acting on it.
--
-- Reserving before any ticket is issued is what makes the selection atomic: the shortfall is found
-- while nothing has been booked, and no concurrent spend can strand a rider between legs.
--
-- A leg already holding points keeps that hold, so a client retrying the call reserves once. A
-- failure partway through releases only what this call placed.
holdForSearches ::
  (BeamFlow.BeamFlow m r, CacheFlow m r, Redis.HedisFlow m r, Finance.HasActorInfo m r) =>
  DPPP.PurchasedPassPayment ->
  [(Id DFRFSSearch.FRFSSearch, HighPrecMoney)] ->
  m (Either HoldError [LedgerEntry])
holdForSearches term legs
  | not (isTermSpendable term.status) = pure . Left $ TermNotSpendable term.status
  | null legs = pure (Right [])
  | any ((<= 0) . snd) legs =
    pure . Left $ HoldRejected (AccountError InsufficientBalance "a One Pass reservation must be for a positive amount")
  | otherwise =
    findPointsAccount term.merchantId.getId term.personId term.purchasedPassId >>= \case
      Nothing -> do
        logError $ "PassPoints:holdForSearches no purse for passId=" <> term.purchasedPassId.getId <> " termId=" <> term.id.getId
        pure (Left PointsPurseMissing)
      Just pointsAcc ->
        pointsCreditAccount term.merchantId.getId passPointsCurrency >>= \case
          Left err -> pure (Left (HoldRejected err))
          Right creditAcc -> FinanceBalance.withOwnerLock (passOwnerLockKey term.purchasedPassId) $ do
            existing <- forM legs $ \(searchId, amount) -> (searchId,amount,) <$> findHold pointsAcc.id searchId
            let needed = [(searchId, amount) | (searchId, amount, Nothing) <- existing]
                alreadyHeld = [entry | (_, _, Just entry) <- existing]
                required = sum (map snd needed)
            if null needed
              then do
                logInfo $ "PassPoints:holdForSearches every leg already reserved passId=" <> term.purchasedPassId.getId
                pure (Right alreadyHeld)
              else do
                -- Uncached and inside the lock: a cached figure may already have been spent by a leg
                -- that posted while this one was waiting.
                spendable <- uncachedAvailablePoints term.merchantOperatingCityId pointsAcc
                if spendable < required
                  then do
                    logInfo $ "PassPoints:holdForSearches insufficient passId=" <> term.purchasedPassId.getId <> " available=" <> show spendable <> " required=" <> show required
                    pure . Left $ HoldShortOfPoints spendable required
                  else do
                    placed <- placeHolds pointsAcc creditAcc needed
                    invalidateAvailablePointsCache term.purchasedPassId
                    case placed of
                      Left err -> pure (Left err)
                      Right entries -> do
                        logInfo $ "PassPoints:holdForSearches passId=" <> term.purchasedPassId.getId <> " legs=" <> show (length entries) <> " amount=" <> show required
                        pure . Right $ alreadyHeld <> entries
  where
    -- Places every reservation or none. The rollback only has to void what this call wrote, and it
    -- runs under the same lock, so nothing can spend the released points before it finishes.
    placeHolds pointsAcc creditAcc needed = go [] needed
      where
        go placed [] = pure (Right (reverse placed))
        go placed ((searchId, amount) : rest) =
          LedgerService.createEntry (redemptionInput pointsAcc creditAcc searchId amount) >>= \case
            Right entry -> go (entry : placed) rest
            Left err -> do
              logError $ "PassPoints:holdForSearches refused, releasing " <> show (length placed) <> " already placed passId=" <> term.purchasedPassId.getId <> " searchId=" <> searchId.getId <> " err=" <> show err
              forM_ placed $ \entry ->
                void . withTryCatch "PassPoints:holdForSearches:rollback" $
                  LedgerService.voidEntry entry.id "One Pass selection could not be reserved in full"
              pure (Left (HoldRejected err))

    redemptionInput pointsAcc creditAcc searchId amount =
      LedgerEntryInput
        { fromAccountId = pointsAcc.id,
          toAccountId = creditAcc.id,
          concernedIndividualId = Just term.personId.getId,
          amount = amount,
          currency = passPointsCurrency,
          entryType = LiabilitySettled,
          status = PENDING,
          referenceType = onePassRedemptionRefType,
          referenceId = searchId.getId,
          entityReferenceId = Nothing,
          entityReferenceType = Nothing,
          metadata = Nothing,
          merchantId = term.merchantId.getId,
          merchantOperatingCityId = term.merchantOperatingCityId.getId,
          settlementStatus = Nothing,
          isOnline = Just True
        }

-- | A search's live reservation or settled redemption against this purse, if it has one. Voided
-- entries are already excluded by the kernel's by-reference read.
-- | Whether this term has already reserved points for this search.
--
-- The reservation, not the balance, is what authorises a purse to pay. Only the One Pass booking
-- flow places one, so a confirm arriving without it is not a One Pass booking -- and because
-- 'settleHold' has nothing to settle, issuing against it would hand out a fully covered ticket for
-- free.
hasReservationForSearch ::
  (BeamFlow.BeamFlow m r) =>
  DPPP.PurchasedPassPayment ->
  Id DFRFSSearch.FRFSSearch ->
  m Bool
hasReservationForSearch term searchId =
  findPointsAccount term.merchantId.getId term.personId term.purchasedPassId >>= \case
    Nothing -> pure False
    Just pointsAcc -> isJust <$> findHold pointsAcc.id searchId

findHold ::
  (BeamFlow.BeamFlow m r) =>
  Id Account ->
  Id DFRFSSearch.FRFSSearch ->
  m (Maybe LedgerEntry)
findHold pointsAccountId searchId = do
  entries <- LedgerService.getEntriesByReference onePassRedemptionRefType searchId.getId
  pure $ find (\entry -> entry.fromAccountId == pointsAccountId && isNothing entry.reversalOf) entries

-- | Commit a leg's reservation, now that its ticket exists. This is where the balance moves.
--
-- A no-op on an entry already settled, voided or absent, so a replayed @on_confirm@ — or the sweep
-- settling a reservation whose booking confirmed while the pod died — costs nothing.
settleHold ::
  (BeamFlow.BeamFlow m r, Redis.HedisFlow m r, Finance.HasActorInfo m r) =>
  DPPP.PurchasedPassPayment ->
  Id DFRFSSearch.FRFSSearch ->
  m ()
settleHold term searchId =
  findPointsAccount term.merchantId.getId term.personId term.purchasedPassId >>= \case
    Nothing -> logError $ "PassPoints:settleHold no purse for passId=" <> term.purchasedPassId.getId <> " searchId=" <> searchId.getId
    Just pointsAcc ->
      findHold pointsAcc.id searchId >>= \case
        Nothing -> logError $ "PassPoints:settleHold nothing reserved passId=" <> term.purchasedPassId.getId <> " searchId=" <> searchId.getId
        Just entry
          | entry.status == SETTLED -> logInfo $ "PassPoints:settleHold already settled searchId=" <> searchId.getId <> " entryId=" <> entry.id.getId
          | otherwise -> do
            -- The reservation was checked against the available figure, which nets every other
            -- reservation, so this cannot legitimately cross zero. settleEntry writes balances
            -- without re-running the negative-balance gate, so say so loudly rather than let it pass
            -- unnoticed.
            when (pointsAcc.balance < entry.amount) $
              logError $
                "PassPoints:settleHold settling past the purse balance passId=" <> term.purchasedPassId.getId
                  <> " balance="
                  <> show pointsAcc.balance
                  <> " amount="
                  <> show entry.amount
                  <> " entryId="
                  <> entry.id.getId
            LedgerService.settleEntry entry.id
            invalidateAvailablePointsCache term.purchasedPassId
            logInfo $ "PassPoints:settleHold passId=" <> term.purchasedPassId.getId <> " searchId=" <> searchId.getId <> " amount=" <> show entry.amount <> " entryId=" <> entry.id.getId

-- | Return a leg's reservation, because no ticket was issued. The reservation moved no balance, so
-- voiding it is the whole release — there is nothing to compensate and no entry to reverse.
--
-- A settled redemption is left alone: that one needs 'reverseSettled'.
voidHold ::
  (BeamFlow.BeamFlow m r, Redis.HedisFlow m r, Finance.HasActorInfo m r) =>
  DPPP.PurchasedPassPayment ->
  Id DFRFSSearch.FRFSSearch ->
  Text ->
  m ()
voidHold term searchId reason =
  findPointsAccount term.merchantId.getId term.personId term.purchasedPassId >>= \case
    Nothing -> logError $ "PassPoints:voidHold no purse for passId=" <> term.purchasedPassId.getId <> " searchId=" <> searchId.getId
    Just pointsAcc ->
      findHold pointsAcc.id searchId >>= \case
        Nothing -> logInfo $ "PassPoints:voidHold nothing reserved searchId=" <> searchId.getId
        Just entry
          | entry.status == SETTLED ->
            logError $ "PassPoints:voidHold redemption is settled, needs a reversal instead searchId=" <> searchId.getId <> " entryId=" <> entry.id.getId
          | otherwise -> do
            LedgerService.voidEntry entry.id reason
            invalidateAvailablePointsCache term.purchasedPassId
            logInfo $ "PassPoints:voidHold passId=" <> term.purchasedPassId.getId <> " searchId=" <> searchId.getId <> " amount=" <> show entry.amount <> " reason=" <> reason

-- | Credit a settled redemption back, because the ticket it paid for went away. Posts a reversing
-- entry rather than editing the original, so the history still shows that the points were spent and
-- then returned.
--
-- Idempotent: the kernel's leg rule treats a reversal as its own leg keyed to the entry reversed, so
-- a second call finds it and posts nothing.
reverseSettled ::
  (BeamFlow.BeamFlow m r, Redis.HedisFlow m r, Finance.HasActorInfo m r) =>
  DPPP.PurchasedPassPayment ->
  Id DFRFSSearch.FRFSSearch ->
  Text ->
  m ()
reverseSettled term searchId reason =
  findPointsAccount term.merchantId.getId term.personId term.purchasedPassId >>= \case
    Nothing -> logError $ "PassPoints:reverseSettled no purse for passId=" <> term.purchasedPassId.getId <> " searchId=" <> searchId.getId
    Just pointsAcc ->
      findHold pointsAcc.id searchId >>= \case
        Nothing -> logInfo $ "PassPoints:reverseSettled nothing to reverse searchId=" <> searchId.getId
        Just entry
          | entry.status /= SETTLED -> do
            -- Never settled, so the points were only ever reserved: releasing the reservation is the
            -- correct and cheaper undo.
            logInfo $ "PassPoints:reverseSettled redemption was only reserved, voiding instead searchId=" <> searchId.getId
            voidHold term searchId reason
          | otherwise -> do
            result <- LedgerService.createReversal entry.id reason
            invalidateAvailablePointsCache term.purchasedPassId
            case result of
              Left err -> logError $ "PassPoints:reverseSettled refused passId=" <> term.purchasedPassId.getId <> " searchId=" <> searchId.getId <> " err=" <> show err
              Right reversal -> logInfo $ "PassPoints:reverseSettled passId=" <> term.purchasedPassId.getId <> " searchId=" <> searchId.getId <> " amount=" <> show entry.amount <> " reversalId=" <> reversal.id.getId

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

-- | Says so when a purse resolves to a config that would let its balance go negative, i.e. the
-- (RideCredit, RIDER) seed row is missing for this merchant or city.
--
-- Logged, not enforced: the hold paths decide every redemption from the purse's available figure
-- under its lock and do not consult this config at all, so a permissive row cannot by itself let a
-- rider redeem past zero. What it does leave unguarded is a direct 'Adjustment' and any future path
-- that debits without reserving. Refusing the grant instead would take points from a rider who has
-- already paid, to fix a problem their redemptions are not exposed to — so this warns and carries on.
warnIfPurseConfigPermissive ::
  (BeamFlow.BeamFlow m r) =>
  DPPP.PurchasedPassPayment ->
  Account ->
  m ()
warnIfPurseConfigPermissive term pointsAcc = do
  cfg <- FinanceConfig.getAccountConfigForAccount term.merchantOperatingCityId.getId pointsAcc
  when cfg.allowNegativeBalance $
    logError $
      "PassPoints: One Pass purse resolves to allowNegativeBalance=True — the (RideCredit, RIDER) finance_account_config row is missing"
        <> " merchantId="
        <> term.merchantId.getId
        <> " merchantOperatingCityId="
        <> term.merchantOperatingCityId.getId
        <> " passId="
        <> term.purchasedPassId.getId
        <> " resolvedFrom="
        <> show (cfg.resolvedFrom <&> (.getId))

-- | The currency a purse is denominated in.
--
-- Not a placeholder: the whole pass domain is currency-free (@pass.amount@, @passAmount@ and
-- @purchased_pass_payment.amount@ are bare 'HighPrecMoney'), and every FRFS payment order is opened
-- in INR by @FRFSUtils.createPaymentOrder@. The purse must match the orders that funded it, so it
-- takes the same constant from the same reason rather than inventing a second source of truth.
passPointsCurrency :: Currency
passPointsCurrency = INR
