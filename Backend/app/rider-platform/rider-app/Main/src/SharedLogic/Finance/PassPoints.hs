{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | The One Pass points purse: prepaid ticket value held in the finance kernel's ledger, 1 point = 1 INR.
--
-- One purse per @purchased_pass@ (its @subLedger@), so a renewal credits the same account and unused
-- points roll over. Redemption is keyed by booking id: 'holdForBookings' reserves (PENDING), 'settleHold'
-- spends once the ticket exists, 'voidHold' releases when no ticket was issued, 'reverseSettled' credits
-- back a ticket that went away. Postings are idempotent on the kernel's leg rule.
module SharedLogic.Finance.PassPoints
  ( findPointsAccount,
    purseAvailable,
    grantPoints,
    grantedPointsTotal,
    spendableStatuses,
    isTermSpendable,
    grantedStatuses,
    isTermGranted,
    HoldError (..),
    holdForBookings,
    hasReservationForBooking,
    heldAmountForBookings,
    liveRedemption,
    settleHold,
    voidHold,
    reverseSettled,
    reverseGrant,
    grantUnspent,
  )
where

import qualified Domain.Types.FRFSTicketBooking as DFRFSTicketBooking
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
-- EntryType named constructor-by-constructor: a wildcard would bring in Revenue and Expense, which
-- collide with AccountType's. 'LE.Expense' (qualified) is used instead of adding it to this list.
import Lib.Finance.Domain.Types.LedgerEntry (EntryStatus (PENDING, SETTLED, VOIDED), EntryType (LiabilityCreated, LiabilitySettled), LedgerEntry (..))
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import Lib.Finance.Error.Types (AccountErrorCode (..), FinanceError (..))
import Lib.Finance.Ledger.Interface (LedgerEntryInput (..))
import qualified Lib.Finance.Ledger.Service as LedgerService
import qualified Lib.Finance.Storage.Beam.BeamFlow as BeamFlow
import qualified Lib.Finance.Storage.Queries.Account as QFAccount

-- | Reference id is the @purchased_pass_payment@ id, so each purchase grants once however often its
-- webhook replays.
onePassGrantRefType :: Text
onePassGrantRefType = "OnePassGrant"

-- | Reference id is the FRFS ticket booking id, so a hold exists only once its booking does.
onePassRedemptionRefType :: Text
onePassRedemptionRefType = "OnePassRedemption"

-- | Same term id as 'onePassGrantRefType' -- the subsidy leg and the grant it explains always key
-- off the same purchase/top-up event.
onePassSubsidyRefType :: Text
onePassSubsidyRefType = "OnePassSubsidy"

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

-- | Read-only: the search path must not create an account (a write and a lock on a hot read).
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

-- | Only the grant path may create the purse.
getOrCreatePointsAccount ::
  (BeamFlow.BeamFlow m r) =>
  Text ->
  Id DP.Person ->
  Id DPurchasedPass.PurchasedPass ->
  Currency ->
  m (Either FinanceError Account)
getOrCreatePointsAccount merchantId personId purchasedPassId currency =
  getOrCreateAccount (pointsAccountInput merchantId personId purchasedPassId currency)

-- | Redeemed points recognise revenue: a prepaid liability being consumed.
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

-- | The merchant's own subsidy book, not a separate entity: same merchantId/counterpartyId as
-- 'pointsCreditAccount', but 'Expense'-typed, so the two can never collide on the same account.
subsidyAccount ::
  (BeamFlow.BeamFlow m r) =>
  Text ->
  Currency ->
  m (Either FinanceError Account)
subsidyAccount merchantId currency =
  getOrCreateAccount
    AccountInput
      { accountType = Expense,
        counterpartyType = Just SELLER,
        counterpartyId = Just merchantId,
        subLedger = Nothing,
        currency = currency,
        merchantId = merchantId
      }

availablePointsCacheKey :: Id DPurchasedPass.PurchasedPass -> Text
availablePointsCacheKey purchasedPassId = "OnePass:Available:" <> purchasedPassId.getId

availablePointsCacheTtl :: Redis.ExpirationTime
availablePointsCacheTtl = 60

-- | Called after every posting. A failure only costs a stale read until the TTL; postings never read
-- the cache.
invalidateAvailablePointsCache ::
  (MonadFlow m, Redis.HedisFlow m r) =>
  Id DPurchasedPass.PurchasedPass ->
  m ()
invalidateAvailablePointsCache purchasedPassId =
  void . withTryCatch "PassPoints:invalidateAvailablePointsCache" $
    Redis.del (availablePointsCacheKey purchasedPassId)

-- | Balance less every hold in flight, read through the cache. Never decide a posting on this: the hold
-- path reads 'uncachedAvailablePoints' under the pass's lock.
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

uncachedAvailablePoints ::
  (BeamFlow.BeamFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  Account ->
  m HighPrecMoney
uncachedAvailablePoints merchantOperatingCityId account =
  (.available) <$> FinanceBalance.getBalanceAmountsWith [] merchantOperatingCityId.getId account []

-- | Spendable points of a pass's purse; 'Nothing' until its first grant lands.
purseAvailable ::
  (BeamFlow.BeamFlow m r, Redis.HedisFlow m r) =>
  Text ->
  Id DP.Person ->
  Id DMOC.MerchantOperatingCity ->
  Id DPurchasedPass.PurchasedPass ->
  m (Maybe HighPrecMoney)
purseAvailable merchantId personId merchantOperatingCityId purchasedPassId =
  findPointsAccount merchantId personId purchasedPassId
    >>= traverse (availablePoints merchantOperatingCityId purchasedPassId)

-- | Credit the purse with the term's own @amount@ plus the pass's own bonus, so a grant is
-- always a function of what was actually paid -- never an independently-settable figure. Idempotent
-- on the term id; a renewal or top-up is a new term and grants again into the same purse.
--
-- When the bonus grants more than was paid, a second leg (below) traces that extra amount to a
-- subsidy account instead of leaving the merchant's Revenue account mysteriously short.
grantPoints ::
  (BeamFlow.BeamFlow m r, Redis.HedisFlow m r, Finance.HasActorInfo m r) =>
  DPPP.PurchasedPassPayment ->
  -- | The row's @bonus_percentage@; 'Nothing' or <= -100 defaults to 0, granting what was paid.
  Maybe HighPrecMoney ->
  m (Either FinanceError LedgerEntry)
grantPoints term mbBonusPercentage
  | granted <= 0 = pure . Left . AccountError InsufficientBalance $ "One Pass term " <> term.id.getId <> " resolves to " <> show granted <> " points, nothing to grant"
  | otherwise =
    getOrCreatePointsAccount term.merchantId.getId term.personId term.purchasedPassId passPointsCurrency >>= \case
      Left err -> pure (Left err)
      Right pointsAcc ->
        -- Checked before resolving the shared Revenue account below, so the common case (already
        -- granted, no bonus owed) costs only this one lock-free read, same as before bonuses existed.
        findGrant pointsAcc.id term.id >>= \case
          Just existing -> do
            -- Backfill, best-effort, sized off the entry that actually landed (not today's config,
            -- in case the bonus has since changed) -- without re-querying Revenue when it's 0.
            let actualSubsidyAmount = max 0 (existing.amount - term.amount)
            when (actualSubsidyAmount > 0) $
              pointsCreditAccount term.merchantId.getId passPointsCurrency >>= \case
                Left err -> logError $ "PassPoints:grantPoints could not resolve the Revenue account for a subsidy backfill termId=" <> term.id.getId <> " err=" <> show err
                Right creditAcc -> grantSubsidy term creditAcc actualSubsidyAmount
            pure (Right existing)
          Nothing ->
            pointsCreditAccount term.merchantId.getId passPointsCurrency >>= \case
              Left err -> pure (Left err)
              Right creditAcc -> do
                warnIfPurseConfigPermissive term pointsAcc
                posted <-
                  LedgerService.createEntryWithBalanceUpdate
                    LedgerEntryInput
                      { fromAccountId = creditAcc.id,
                        toAccountId = pointsAcc.id,
                        concernedIndividualId = Just term.personId.getId,
                        amount = granted,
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
                invalidateGrantedPointsCache term.purchasedPassId
                case posted of
                  Left err -> logError $ "PassPoints:grantPoints refused termId=" <> term.id.getId <> " granted=" <> show granted <> " paid=" <> show term.amount <> " err=" <> show err
                  Right entry -> do
                    logInfo $ "PassPoints:grantPoints termId=" <> term.id.getId <> " passId=" <> term.purchasedPassId.getId <> " granted=" <> show granted <> " paid=" <> show term.amount <> " entryId=" <> entry.id.getId
                    let actualSubsidyAmount = max 0 (entry.amount - term.amount)
                    when (actualSubsidyAmount > 0) $ grantSubsidy term creditAcc actualSubsidyAmount
                pure posted
  where
    granted = term.amount * (1 + bonusPercentage / 100)
    bonusPercentage = case mbBonusPercentage of
      Just p | p > -100 -> p
      _ -> 0

-- | Second leg, best-effort: the subsidy account funds the bonus's extra into the merchant's
-- Revenue account. Never propagates a failure -- the grant already landed, which is what matters.
grantSubsidy ::
  (BeamFlow.BeamFlow m r, Finance.HasActorInfo m r) =>
  DPPP.PurchasedPassPayment ->
  Account ->
  HighPrecMoney ->
  m ()
grantSubsidy term creditAcc subsidyAmount =
  subsidyAccount term.merchantId.getId passPointsCurrency >>= \case
    Left err -> logError $ "PassPoints:grantSubsidy could not resolve the subsidy account termId=" <> term.id.getId <> " err=" <> show err
    Right subsidyAcc ->
      findSubsidy subsidyAcc.id term.id >>= \case
        Just _ -> pure ()
        Nothing -> do
          result <-
            LedgerService.createEntryWithBalanceUpdate
              LedgerEntryInput
                { fromAccountId = subsidyAcc.id,
                  toAccountId = creditAcc.id,
                  concernedIndividualId = Just term.personId.getId,
                  amount = subsidyAmount,
                  currency = passPointsCurrency,
                  entryType = LE.Expense,
                  status = SETTLED,
                  referenceType = onePassSubsidyRefType,
                  referenceId = term.id.getId,
                  entityReferenceId = Nothing,
                  entityReferenceType = Nothing,
                  metadata = Nothing,
                  merchantId = term.merchantId.getId,
                  merchantOperatingCityId = term.merchantOperatingCityId.getId,
                  settlementStatus = Nothing,
                  isOnline = Just True
                }
          case result of
            Left err -> logError $ "PassPoints:grantSubsidy refused termId=" <> term.id.getId <> " amount=" <> show subsidyAmount <> " err=" <> show err
            Right entry -> logInfo $ "PassPoints:grantSubsidy termId=" <> term.id.getId <> " amount=" <> show subsidyAmount <> " entryId=" <> entry.id.getId

spendableStatuses :: [DPurchasedPass.StatusType]
spendableStatuses = [DPurchasedPass.Active, DPurchasedPass.PreBooked]

isTermSpendable :: DPurchasedPass.StatusType -> Bool
isTermSpendable = (`elem` spendableStatuses)

-- | Narrower than 'isTermSpendable': a PreBooked term is credited only when DailyPassStatusUpdate
-- activates it. Refund statuses are excluded, which is right only while a refund reverses the grant.
grantedStatuses :: [DPurchasedPass.StatusType]
grantedStatuses = [DPurchasedPass.Active, DPurchasedPass.Expired]

isTermGranted :: DPurchasedPass.StatusType -> Bool
isTermGranted = (`elem` grantedStatuses)

-- | 'HoldShortOfPoints' (available, then required) is the rider's own situation; the rest are ours and
-- must not be shown as "not enough points".
data HoldError
  = HoldShortOfPoints HighPrecMoney HighPrecMoney
  | PointsPurseMissing
  | TermNotSpendable DPurchasedPass.StatusType
  | HoldRejected FinanceError
  deriving (Show, Generic)

-- | Keyed by the pass, because the purse is the pass: two terms of one pass share a balance.
passOwnerLockKey :: Id DPurchasedPass.PurchasedPass -> Text
passOwnerLockKey purchasedPassId = "OnePass:" <> purchasedPassId.getId

-- | Reserve points for a set of bookings as PENDING entries, all or none, under the pass's
-- lock and against the uncached available figure. A booking that already holds points keeps its hold, so a
-- retried call reserves once; a failure partway voids only what this call placed.
holdForBookings ::
  (BeamFlow.BeamFlow m r, CacheFlow m r, Redis.HedisFlow m r, Finance.HasActorInfo m r) =>
  DPPP.PurchasedPassPayment ->
  [(Id DFRFSTicketBooking.FRFSTicketBooking, HighPrecMoney)] ->
  m (Either HoldError [LedgerEntry])
holdForBookings term legs
  | not (isTermSpendable term.status) = pure . Left $ TermNotSpendable term.status
  | null legs = pure (Right [])
  | any ((<= 0) . snd) legs =
    pure . Left $ HoldRejected (AccountError InsufficientBalance "a One Pass reservation must be for a positive amount")
  | otherwise =
    findPointsAccount term.merchantId.getId term.personId term.purchasedPassId >>= \case
      Nothing -> do
        logError $ "PassPoints:holdForBookings no purse for passId=" <> term.purchasedPassId.getId <> " termId=" <> term.id.getId
        pure (Left PointsPurseMissing)
      Just pointsAcc ->
        pointsCreditAccount term.merchantId.getId passPointsCurrency >>= \case
          Left err -> pure (Left (HoldRejected err))
          Right creditAcc -> FinanceBalance.withOwnerLock (passOwnerLockKey term.purchasedPassId) $ do
            existing <- forM legs $ \(bookingId, amount) -> (bookingId,amount,) <$> findHold pointsAcc.id bookingId
            let needed = [(bookingId, amount) | (bookingId, amount, Nothing) <- existing]
                alreadyHeld = [entry | (_, _, Just entry) <- existing]
                required = sum (map snd needed)
            if null needed
              then do
                logInfo $ "PassPoints:holdForBookings every leg already reserved passId=" <> term.purchasedPassId.getId
                pure (Right alreadyHeld)
              else
                QFAccount.findById pointsAcc.id >>= \case
                  Nothing -> pure (Left (HoldRejected (AccountError AccountNotFound pointsAcc.id.getId)))
                  Just currentPointsAcc -> do
                    spendable <- uncachedAvailablePoints term.merchantOperatingCityId currentPointsAcc
                    if spendable < required
                      then do
                        logInfo $ "PassPoints:holdForBookings insufficient passId=" <> term.purchasedPassId.getId <> " available=" <> show spendable <> " required=" <> show required
                        pure . Left $ HoldShortOfPoints spendable required
                      else do
                        placed <- placeHolds pointsAcc creditAcc needed
                        invalidateAvailablePointsCache term.purchasedPassId
                        case placed of
                          Left err -> pure (Left err)
                          Right entries -> do
                            logInfo $ "PassPoints:holdForBookings passId=" <> term.purchasedPassId.getId <> " legs=" <> show (length entries) <> " amount=" <> show required
                            pure . Right $ alreadyHeld <> entries
  where
    placeHolds pointsAcc creditAcc needed = go [] needed
      where
        go placed [] = pure (Right (reverse placed))
        go placed ((bookingId, amount) : rest) =
          try @_ @SomeException (LedgerService.createEntry (redemptionInput pointsAcc creditAcc bookingId amount)) >>= \case
            Right (Right entry) -> go (entry : placed) rest
            Right (Left err) -> do
              logError $ "PassPoints:holdForBookings refused, releasing " <> show (length placed) <> " already placed passId=" <> term.purchasedPassId.getId <> " bookingId=" <> bookingId.getId <> " err=" <> show err
              rollback placed
              pure (Left (HoldRejected err))
            Left exc -> do
              logError $ "PassPoints:holdForBookings threw, releasing " <> show (length placed) <> " already placed passId=" <> term.purchasedPassId.getId <> " bookingId=" <> bookingId.getId <> " err=" <> show exc
              rollback placed
              throwM exc

        rollback placed = forM_ placed $ \entry ->
          void . withTryCatch "PassPoints:holdForBookings:rollback" $
            LedgerService.voidEntry entry.id "One Pass selection could not be reserved in full"

    redemptionInput pointsAcc creditAcc bookingId amount =
      LedgerEntryInput
        { fromAccountId = pointsAcc.id,
          toAccountId = creditAcc.id,
          concernedIndividualId = Just term.personId.getId,
          amount = amount,
          currency = passPointsCurrency,
          entryType = LiabilitySettled,
          status = PENDING,
          referenceType = onePassRedemptionRefType,
          referenceId = bookingId.getId,
          entityReferenceId = Nothing,
          entityReferenceType = Nothing,
          metadata = Nothing,
          merchantId = term.merchantId.getId,
          merchantOperatingCityId = term.merchantOperatingCityId.getId,
          settlementStatus = Nothing,
          isOnline = Just True
        }

-- | The purse's redemption among one booking's entries that is neither voided nor reversed: the kernel's
-- own posted-leg rule ('LedgerService.findPostedLeg'). @getEntriesByReference@ still returns voided
-- entries and reversed originals (which stay SETTLED), so counting those would let a cancelled booking
-- confirm again and settle nothing.
liveRedemption :: Id Account -> [LedgerEntry] -> Maybe LedgerEntry
liveRedemption pointsAccountId entries =
  find (\entry -> entry.fromAccountId == pointsAccountId && entry.status /= VOIDED && isNothing entry.reversalOf && entry.id `notElem` reversed) entries
  where
    reversed = [originalId | entry <- entries, entry.status /= VOIDED, Just originalId <- [entry.reversalOf]]

findHold ::
  (BeamFlow.BeamFlow m r) =>
  Id Account ->
  Id DFRFSTicketBooking.FRFSTicketBooking ->
  m (Maybe LedgerEntry)
findHold pointsAccountId bookingId =
  liveRedemption pointsAccountId <$> LedgerService.getEntriesByReference onePassRedemptionRefType bookingId.getId

liveHold ::
  (BeamFlow.BeamFlow m r) =>
  DPPP.PurchasedPassPayment ->
  Id DFRFSTicketBooking.FRFSTicketBooking ->
  m (Maybe (Account, LedgerEntry))
liveHold term bookingId =
  findPointsAccount term.merchantId.getId term.personId term.purchasedPassId
    >>= maybe (pure Nothing) (\pointsAcc -> fmap (pointsAcc,) <$> findHold pointsAcc.id bookingId)

-- | Whether this booking holds a live redemption on the term's purse. The reservation, not the
-- balance, authorises a purse to pay: without it 'settleHold' has nothing to settle and the ticket
-- would be free. A settled one still counts, so re-confirming an already-paid booking passes.
hasReservationForBooking ::
  (BeamFlow.BeamFlow m r) =>
  DPPP.PurchasedPassPayment ->
  Id DFRFSTicketBooking.FRFSTicketBooking ->
  m Bool
hasReservationForBooking term bookingId = isJust <$> liveHold term bookingId

heldAmountForBookings ::
  (BeamFlow.BeamFlow m r) =>
  DPPP.PurchasedPassPayment ->
  [Id DFRFSTicketBooking.FRFSTicketBooking] ->
  m HighPrecMoney
heldAmountForBookings term bookingIds =
  findPointsAccount term.merchantId.getId term.personId term.purchasedPassId >>= \case
    Nothing -> pure 0
    Just pointsAcc -> sum <$> mapM (fmap (maybe 0 (.amount)) . findHold pointsAcc.id) bookingIds

-- | Spend a leg's reservation now that its ticket exists. A no-op once settled, so a replayed
-- @on_confirm@ costs nothing.
settleHold ::
  (BeamFlow.BeamFlow m r, CacheFlow m r, Redis.HedisFlow m r, Finance.HasActorInfo m r) =>
  DPPP.PurchasedPassPayment ->
  Id DFRFSTicketBooking.FRFSTicketBooking ->
  m ()
settleHold term bookingId =
  FinanceBalance.withOwnerLock (passOwnerLockKey term.purchasedPassId) $
    liveHold term bookingId >>= \case
      Nothing -> logError $ "PassPoints:settleHold nothing live to settle, ticket issued without points passId=" <> term.purchasedPassId.getId <> " bookingId=" <> bookingId.getId
      Just (_, entry)
        | entry.status == SETTLED -> logInfo $ "PassPoints:settleHold already settled bookingId=" <> bookingId.getId <> " entryId=" <> entry.id.getId
      Just (pointsAcc, entry) -> do
        -- settleEntry does not re-run the negative-balance gate; the hold was checked against the
        -- available figure, so this should never fire.
        when (pointsAcc.balance < entry.amount) $
          logError $ "PassPoints:settleHold settling past the purse balance passId=" <> term.purchasedPassId.getId <> " balance=" <> show pointsAcc.balance <> " amount=" <> show entry.amount <> " entryId=" <> entry.id.getId
        LedgerService.settleEntry entry.id
        invalidateAvailablePointsCache term.purchasedPassId
        logInfo $ "PassPoints:settleHold passId=" <> term.purchasedPassId.getId <> " bookingId=" <> bookingId.getId <> " amount=" <> show entry.amount <> " entryId=" <> entry.id.getId

-- | Release a leg's reservation; a settled one needs 'reverseSettled'. Takes the same owner lock as
-- 'settleHold' so a concurrent settle can't land in the gap and get overwritten to VOIDED.
voidHold ::
  (BeamFlow.BeamFlow m r, CacheFlow m r, Redis.HedisFlow m r, Finance.HasActorInfo m r) =>
  DPPP.PurchasedPassPayment ->
  Id DFRFSTicketBooking.FRFSTicketBooking ->
  Text ->
  m ()
voidHold term bookingId reason =
  FinanceBalance.withOwnerLock (passOwnerLockKey term.purchasedPassId) $
    voidHoldLocked term bookingId reason

-- | 'voidHold''s body, for callers that already hold the owner lock (namely 'reverseSettled').
voidHoldLocked ::
  (BeamFlow.BeamFlow m r, Redis.HedisFlow m r, Finance.HasActorInfo m r) =>
  DPPP.PurchasedPassPayment ->
  Id DFRFSTicketBooking.FRFSTicketBooking ->
  Text ->
  m ()
voidHoldLocked term bookingId reason =
  liveHold term bookingId >>= \case
    Nothing -> logInfo $ "PassPoints:voidHold nothing reserved bookingId=" <> bookingId.getId
    Just (_, entry)
      | entry.status == SETTLED -> logError $ "PassPoints:voidHold redemption is settled, needs a reversal instead bookingId=" <> bookingId.getId <> " entryId=" <> entry.id.getId
    Just (_, entry) -> do
      LedgerService.voidEntry entry.id reason
      invalidateAvailablePointsCache term.purchasedPassId
      logInfo $ "PassPoints:voidHold passId=" <> term.purchasedPassId.getId <> " bookingId=" <> bookingId.getId <> " amount=" <> show entry.amount <> " reason=" <> reason

-- | Credit back a settled redemption whose ticket went away, as a reversing entry so the history shows
-- both. Only reserved, it is voided instead. Idempotent on the kernel's leg rule.
--
-- Returns the ledger's own refusal rather than swallowing it, so a caller with retry state (a
-- pending-refund marker) knows not to clear it on a failed reversal.
reverseSettled ::
  (BeamFlow.BeamFlow m r, CacheFlow m r, Redis.HedisFlow m r, Finance.HasActorInfo m r) =>
  DPPP.PurchasedPassPayment ->
  Id DFRFSTicketBooking.FRFSTicketBooking ->
  Text ->
  m (Either FinanceError ())
reverseSettled term bookingId reason =
  FinanceBalance.withOwnerLock (passOwnerLockKey term.purchasedPassId) $
    liveHold term bookingId >>= \case
      Nothing -> do
        logInfo $ "PassPoints:reverseSettled nothing to reverse bookingId=" <> bookingId.getId
        pure (Right ())
      Just (_, entry)
        | entry.status /= SETTLED -> Right <$> voidHoldLocked term bookingId reason
      Just (_, entry) -> do
        result <- LedgerService.createReversal entry.id reason
        invalidateAvailablePointsCache term.purchasedPassId
        case result of
          Left err -> do
            logError $ "PassPoints:reverseSettled refused passId=" <> term.purchasedPassId.getId <> " bookingId=" <> bookingId.getId <> " err=" <> show err
            pure (Left err)
          Right reversal -> do
            logInfo $ "PassPoints:reverseSettled passId=" <> term.purchasedPassId.getId <> " bookingId=" <> bookingId.getId <> " amount=" <> show entry.amount <> " reversalId=" <> reversal.id.getId
            pure (Right ())

-- | The purse's grant among one term's entries that is neither voided nor reversed -- mirrors
-- 'liveRedemption', but a grant moves money INTO the purse, so it's the 'toAccountId' side.
liveGrant :: Id Account -> [LedgerEntry] -> Maybe LedgerEntry
liveGrant pointsAccountId entries =
  find (\entry -> entry.toAccountId == pointsAccountId && entry.status /= VOIDED && isNothing entry.reversalOf && entry.id `notElem` reversed) entries
  where
    reversed = [originalId | entry <- entries, entry.status /= VOIDED, Just originalId <- [entry.reversalOf]]

findGrant ::
  (BeamFlow.BeamFlow m r) =>
  Id Account ->
  Id DPPP.PurchasedPassPayment ->
  m (Maybe LedgerEntry)
findGrant pointsAccountId termId =
  liveGrant pointsAccountId <$> LedgerService.getEntriesByReference onePassGrantRefType termId.getId

-- | True total ever credited to this purse, summed off the ledger's own posted grants -- not
-- recomputed from today's bonus config, which can disagree with what a term actually posted once
-- the config has since changed (a backfill, an edited bonus, ...). Bounded by the term count: one
-- grant entry per term, unlike the purse's redemption history, which is unbounded.
--
-- Read through a cache: a miss costs one primary read per term, and this sits on the pass list.
grantedPointsTotal ::
  (BeamFlow.BeamFlow m r, Redis.HedisFlow m r) =>
  Text ->
  Id DP.Person ->
  Id DPurchasedPass.PurchasedPass ->
  [Id DPPP.PurchasedPassPayment] ->
  m HighPrecMoney
grantedPointsTotal merchantId personId purchasedPassId termIds = do
  cached <- withTryCatch "PassPoints:grantedPointsTotal:cacheRead" (Redis.safeGet key)
  case cached of
    Right (Just total) -> pure total
    _ -> do
      total <-
        findPointsAccount merchantId personId purchasedPassId >>= \case
          Nothing -> pure 0
          Just pointsAcc -> sum <$> mapM (fmap (maybe 0 (.amount)) . findGrant pointsAcc.id) termIds
      void . withTryCatch "PassPoints:grantedPointsTotal:cacheWrite" $
        Redis.setExp key total availablePointsCacheTtl
      pure total
  where
    key = grantedPointsCacheKey purchasedPassId

grantedPointsCacheKey :: Id DPurchasedPass.PurchasedPass -> Text
grantedPointsCacheKey purchasedPassId = "OnePass:Granted:" <> purchasedPassId.getId

-- | Called after a grant is posted or reversed, the only postings that change the total.
invalidateGrantedPointsCache ::
  (MonadFlow m, Redis.HedisFlow m r) =>
  Id DPurchasedPass.PurchasedPass ->
  m ()
invalidateGrantedPointsCache purchasedPassId =
  void . withTryCatch "PassPoints:invalidateGrantedPointsCache" $
    Redis.del (grantedPointsCacheKey purchasedPassId)

-- | The subsidy account is on the 'fromAccountId' side (money flows out of it), the same shape
-- 'liveRedemption' already checks, so it's reused here rather than duplicated.
findSubsidy ::
  (BeamFlow.BeamFlow m r) =>
  Id Account ->
  Id DPPP.PurchasedPassPayment ->
  m (Maybe LedgerEntry)
findSubsidy subsidyAccountId termId =
  liveRedemption subsidyAccountId <$> LedgerService.getEntriesByReference onePassSubsidyRefType termId.getId

-- | Whether the purse still covers everything this term granted. Points on hold count as spent, and a
-- term with no purse or no live grant has nothing spent.
grantUnspent ::
  (BeamFlow.BeamFlow m r) =>
  DPPP.PurchasedPassPayment ->
  m Bool
grantUnspent term =
  findPointsAccount term.merchantId.getId term.personId term.purchasedPassId >>= \case
    Nothing -> pure True
    Just pointsAcc ->
      findGrant pointsAcc.id term.id >>= \case
        Nothing -> pure True
        Just grant -> (>= grant.amount) <$> uncachedAvailablePoints term.merchantOperatingCityId pointsAcc

-- | Credit a refunded term's grant back out of the purse, unconditionally: a grant already spent
-- takes the purse negative rather than being left unreversed and silently kept by the rider.
reverseGrant ::
  (BeamFlow.BeamFlow m r, CacheFlow m r, Redis.HedisFlow m r, Finance.HasActorInfo m r) =>
  DPPP.PurchasedPassPayment ->
  Text ->
  m (Either FinanceError ())
reverseGrant term reason =
  FinanceBalance.withOwnerLock (passOwnerLockKey term.purchasedPassId) $
    findPointsAccount term.merchantId.getId term.personId term.purchasedPassId >>= \case
      Nothing -> do
        logInfo $ "PassPoints:reverseGrant no purse, nothing to reverse termId=" <> term.id.getId
        pure (Right ())
      Just pointsAcc -> do
        result <-
          findGrant pointsAcc.id term.id >>= \case
            Nothing -> do
              logInfo $ "PassPoints:reverseGrant nothing to reverse termId=" <> term.id.getId
              pure (Right ())
            Just entry -> do
              when (pointsAcc.balance < entry.amount) $
                logError $
                  "PassPoints:reverseGrant purse balance " <> show pointsAcc.balance <> " is short of the grant amount " <> show entry.amount
                    <> " being reversed, the purse will go negative termId="
                    <> term.id.getId
              reversed <- LedgerService.createReversal entry.id reason
              invalidateAvailablePointsCache term.purchasedPassId
              invalidateGrantedPointsCache term.purchasedPassId
              case reversed of
                Left err -> do
                  logError $ "PassPoints:reverseGrant refused termId=" <> term.id.getId <> " err=" <> show err
                  pure (Left err)
                Right reversal -> do
                  logInfo $ "PassPoints:reverseGrant termId=" <> term.id.getId <> " amount=" <> show entry.amount <> " reversalId=" <> reversal.id.getId
                  pure (Right ())
        -- Attempted whether the grant above was just reversed or already was: gating this behind
        -- "just reversed" would strand a subsidy reversal that failed on an earlier call forever,
        -- since a retry would then find the grant already gone and skip straight past it.
        case result of
          Left _ -> pure ()
          Right () -> reverseSubsidy term reason
        pure result

-- | Mirrors 'reverseGrant' for the subsidy leg, best-effort: never propagates a failure, since the
-- grant reversal that matters to the rider's purse already succeeded by the time this runs.
reverseSubsidy ::
  (BeamFlow.BeamFlow m r, Finance.HasActorInfo m r) =>
  DPPP.PurchasedPassPayment ->
  Text ->
  m ()
reverseSubsidy term reason =
  subsidyAccount term.merchantId.getId passPointsCurrency >>= \case
    Left err -> logError $ "PassPoints:reverseSubsidy could not resolve the subsidy account termId=" <> term.id.getId <> " err=" <> show err
    Right subsidyAcc ->
      findSubsidy subsidyAcc.id term.id >>= \case
        Nothing -> pure ()
        Just entry -> do
          result <- LedgerService.createReversal entry.id reason
          case result of
            Left err -> logError $ "PassPoints:reverseSubsidy refused termId=" <> term.id.getId <> " err=" <> show err
            Right reversal -> logInfo $ "PassPoints:reverseSubsidy termId=" <> term.id.getId <> " amount=" <> show entry.amount <> " reversalId=" <> reversal.id.getId

-- | Logs when the (RideCredit, RIDER) finance_account_config seed row is missing for this city, which
-- would let a direct adjustment take the purse negative. Holds never consult this config.
warnIfPurseConfigPermissive ::
  (BeamFlow.BeamFlow m r) =>
  DPPP.PurchasedPassPayment ->
  Account ->
  m ()
warnIfPurseConfigPermissive term pointsAcc = do
  cfg <- FinanceConfig.getAccountConfigForAccount term.merchantOperatingCityId.getId pointsAcc
  when cfg.allowNegativeBalance $
    logError $
      "PassPoints: One Pass purse resolves to allowNegativeBalance=True, the (RideCredit, RIDER) finance_account_config row is missing"
        <> " merchantId="
        <> term.merchantId.getId
        <> " merchantOperatingCityId="
        <> term.merchantOperatingCityId.getId
        <> " passId="
        <> term.purchasedPassId.getId
        <> " resolvedFrom="
        <> show (cfg.resolvedFrom <&> (.getId))

-- | The pass domain is currency-free and every FRFS payment order is opened in INR
-- (@FRFSUtils.createPaymentOrder@), so the purse matches the orders that funded it.
passPointsCurrency :: Currency
passPointsCurrency = INR
