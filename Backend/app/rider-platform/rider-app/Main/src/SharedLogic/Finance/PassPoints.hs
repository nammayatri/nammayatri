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
-- One purse per rider (the kernel's 'PrepaidOwner' account), so a renewal credits the same account and unused
-- points roll over. Redemption is a kernel Charge keyed by booking id: 'holdForBooking' reserves (PENDING),
-- 'settleHold' spends once the ticket exists, 'voidHold' releases when no ticket was issued, 'reverseSettled'
-- credits back a ticket that went away. Postings are idempotent on the kernel's leg rule.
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
    holdForBooking,
    hasReservationForBooking,
    heldAmountForBookings,
    liveRedemption,
    settleHold,
    voidHold,
    reverseSettled,
    reverseGrant,
    grantUnspent,
    grantLive,
    movePurse,
  )
where

import qualified Data.Map.Strict as Map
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
import Lib.Finance.Account.Service (getOrCreateAccount, withAccountWriteLock, withMasterReads)
import qualified Lib.Finance.AccountConfig as FinanceConfig
import qualified Lib.Finance.Balance as FinanceBalance
import qualified Lib.Finance.Charge as Charge
import qualified Lib.Finance.Core.Types as Finance
import Lib.Finance.Domain.Types.Account (Account (..), AccountType (..), CounterpartyType (..))
import qualified Lib.Finance.Domain.Types.Account as FAccount
import Lib.Finance.Domain.Types.LedgerEntry (EntryStatus (SETTLED, VOIDED), EntryType (LiabilityCreated, LiabilitySettled), LedgerEntry (..))
import qualified Lib.Finance.Domain.Types.LedgerEntry as LE
import qualified Lib.Finance.Domain.Types.Transfer as DT hiding (CoveredRef (..))
import Lib.Finance.Error.Types (AccountErrorCode (..), FinanceError (..), LedgerErrorCode (DuplicateEntry))
import Lib.Finance.FinanceM (AccountRole (PrepaidOwner, SellerExpense, SellerRevenue), FinanceCtx, runFinance, transfer, transferPendingWithEntryType, transferWithEntryType)
import qualified Lib.Finance.FinanceM as FinanceM
import qualified Lib.Finance.Ledger.Service as LedgerService
import qualified Lib.Finance.Storage.Beam.BeamFlow as BeamFlow
import qualified Lib.Finance.Storage.Queries.Account as QFAccount
import qualified Lib.Finance.Storage.Queries.LedgerEntryExtra as QLedgerExtra
import qualified SharedLogic.Finance.RidePayment as RidePayment

-- | Reference id is the @purchased_pass_payment@ id, so each purchase grants once however often its
-- webhook replays.
onePassGrantRefType :: Text
onePassGrantRefType = "OnePassGrant"

-- | Reference id is the FRFS ticket booking id, so a hold exists only once its booking does.
onePassRedemptionRefType :: Text
onePassRedemptionRefType = "OnePassRedemption"

-- | Reference id is the FRFS ticket booking id, like the redemption the charge is taken from.
onePassCancellationChargeRefType :: Text
onePassCancellationChargeRefType = "OnePassCancellationCharge"

-- | Same term id as 'onePassGrantRefType' -- the subsidy leg and the grant it explains always key
-- off the same purchase/top-up event.
onePassSubsidyRefType :: Text
onePassSubsidyRefType = "OnePassSubsidy"

-- | One purse per rider, the account the kernel's 'PrepaidOwner' role resolves to.
pointsAccountInput :: Text -> Id DP.Person -> Currency -> AccountInput
pointsAccountInput merchantId personId currency =
  AccountInput
    { accountType = RideCredit,
      counterpartyType = Just RIDER,
      counterpartyId = Just personId.getId,
      subLedger = Nothing,
      currency = currency,
      merchantId = merchantId
    }

-- | Read-only: the search path must not create an account (a write and a lock on a hot read).
findPointsAccount ::
  (BeamFlow.BeamFlow m r) =>
  Text ->
  Id DP.Person ->
  m (Maybe Account)
findPointsAccount merchantId personId =
  QFAccount.findByMerchantCounterpartyAndTypeAndSubLedger
    merchantId
    (Just RIDER)
    (Just personId.getId)
    RideCredit
    Nothing

-- | Only the grant path may create the purse.
getOrCreatePointsAccount ::
  (BeamFlow.BeamFlow m r) =>
  Text ->
  Id DP.Person ->
  Currency ->
  m (Either FinanceError Account)
getOrCreatePointsAccount merchantId personId currency =
  getOrCreateAccount (pointsAccountInput merchantId personId currency)

-- | The merchant's own subsidy book: the account the kernel's 'SellerExpense' role resolves to.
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
-- path reads 'uncachedAvailablePoints' under the purse's lock.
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
  findPointsAccount merchantId personId
    >>= traverse (availablePoints merchantOperatingCityId purchasedPassId)

-- | The rider is the counterparty, so the 'PrepaidOwner' role is the purse.
purseCtx :: DPPP.PurchasedPassPayment -> Text -> FinanceCtx
purseCtx term referenceId =
  (RidePayment.buildRiderFinanceCtx term.merchantId.getId term.merchantOperatingCityId.getId passPointsCurrency True term.personId.getId referenceId Nothing Nothing Nothing)
    { FinanceM.concernedIndividualId = Just term.personId.getId
    }

-- | Credit the purse with the term's own @amount@ plus the pass's own bonus, so a grant is
-- always a function of what was actually paid -- never an independently-settable figure. Idempotent
-- on the term id; a renewal or top-up is a new term and grants again into the same purse.
--
-- When the bonus grants more than was paid, a second leg (below) traces that extra amount to a
-- subsidy account instead of leaving the merchant's Revenue account mysteriously short.
grantPoints ::
  (BeamFlow.BeamFlow m r, Redis.HedisFlow m r, Finance.HasActorInfo m r) =>
  DPPP.PurchasedPassPayment ->
  -- | The bonus to grant on top of what was paid; 'Nothing' or a negative one grants what was paid.
  Maybe HighPrecMoney ->
  m (Either FinanceError ())
grantPoints term mbBonusPercentage
  | granted <= 0 = pure . Left . AccountError InsufficientBalance $ "One Pass term " <> term.id.getId <> " resolves to " <> show granted <> " points, nothing to grant"
  | otherwise =
    getOrCreatePointsAccount term.merchantId.getId term.personId passPointsCurrency >>= \case
      Left err -> pure (Left err)
      Right pointsAcc -> do
        termGrants <- liveGrants <$> LedgerService.getEntriesByReference onePassGrantRefType term.id.getId
        case (find ((== pointsAcc.id) . (.toAccountId)) termGrants, find ((/= pointsAcc.id) . (.toAccountId)) termGrants) of
          (Just existing, _) -> do
            -- Backfill, best-effort, sized off the entry that landed, not today's bonus config.
            grantSubsidy term (existing.amount - term.amount)
            pure (Right ())
          -- A term grants once whichever purse received it: the kernel's own leg rule is per account,
          -- so a term whose pass changed owner would otherwise be granted again into the new purse.
          (Nothing, Just elsewhere) -> do
            logError $ "PassPoints:grantPoints term already granted into another purse, not granting again termId=" <> term.id.getId <> " passId=" <> term.purchasedPassId.getId <> " entryId=" <> elsewhere.id.getId
            pure . Left . LedgerError DuplicateEntry $ "One Pass term " <> term.id.getId <> " is already granted into another purse"
          (Nothing, Nothing) -> do
            warnIfPurseConfigPermissive term pointsAcc
            posted <-
              runFinance (purseCtx term term.id.getId) $
                transferWithEntryType LiabilityCreated Nothing SellerRevenue PrepaidOwner granted onePassGrantRefType Nothing
            invalidateAvailablePointsCache term.purchasedPassId
            invalidateGrantedPointsCache term.purchasedPassId
            case posted of
              Left err -> do
                logError $ "PassPoints:grantPoints refused termId=" <> term.id.getId <> " granted=" <> show granted <> " paid=" <> show term.amount <> " err=" <> show err
                pure (Left err)
              Right (mbEntryId, _) -> do
                logInfo $ "PassPoints:grantPoints termId=" <> term.id.getId <> " passId=" <> term.purchasedPassId.getId <> " granted=" <> show granted <> " paid=" <> show term.amount <> " entryId=" <> show (mbEntryId <&> (.getId))
                grantSubsidy term (granted - term.amount)
                pure (Right ())
  where
    granted = term.amount * (1 + bonusPercentage / 100)
    bonusPercentage = max 0 (fromMaybe 0 mbBonusPercentage)

-- | Second leg, best-effort: the subsidy account funds the bonus's extra into the merchant's
-- Revenue account. Never propagates a failure -- the grant already landed, which is what matters.
grantSubsidy ::
  (BeamFlow.BeamFlow m r, Finance.HasActorInfo m r) =>
  DPPP.PurchasedPassPayment ->
  HighPrecMoney ->
  m ()
grantSubsidy term subsidyAmount =
  when (subsidyAmount > 0) $
    subsidyAccount term.merchantId.getId passPointsCurrency >>= \case
      Left err -> logError $ "PassPoints:grantSubsidy could not resolve the subsidy account termId=" <> term.id.getId <> " err=" <> show err
      Right subsidyAcc ->
        -- Checked first so a replayed grant does not take the shared Revenue account's write lock.
        findSubsidy subsidyAcc.id term.id >>= \case
          Just _ -> pure ()
          Nothing ->
            runFinance (purseCtx term term.id.getId) (transfer SellerExpense SellerRevenue subsidyAmount onePassSubsidyRefType Nothing) >>= \case
              Left err -> logError $ "PassPoints:grantSubsidy refused termId=" <> term.id.getId <> " amount=" <> show subsidyAmount <> " err=" <> show err
              Right (mbEntryId, _) -> logInfo $ "PassPoints:grantSubsidy termId=" <> term.id.getId <> " amount=" <> show subsidyAmount <> " entryId=" <> show (mbEntryId <&> (.getId))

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

-- | Keyed by the rider, like the purse.
purseLockKey :: Id DP.Person -> Text
purseLockKey personId = "OnePass:" <> personId.getId

-- | Reserve points for a booking as a kernel Charge, under the purse's lock. A booking that already
-- holds points keeps its hold, so a retried call reserves once.
holdForBooking ::
  (BeamFlow.BeamFlow m r, CacheFlow m r, Redis.HedisFlow m r, Finance.HasActorInfo m r) =>
  DPPP.PurchasedPassPayment ->
  Id DFRFSTicketBooking.FRFSTicketBooking ->
  HighPrecMoney ->
  m (Either HoldError ())
holdForBooking term bookingId amount
  | not (isTermSpendable term.status) = pure . Left $ TermNotSpendable term.status
  | amount <= 0 =
    pure . Left $ HoldRejected (AccountError InsufficientBalance "a One Pass reservation must be for a positive amount")
  | otherwise =
    findPointsAccount term.merchantId.getId term.personId >>= \case
      Nothing -> do
        logError $ "PassPoints:holdForBooking no purse for passId=" <> term.purchasedPassId.getId <> " termId=" <> term.id.getId
        pure (Left PointsPurseMissing)
      Just pointsAcc ->
        FinanceBalance.withOwnerLock (purseLockKey term.personId) $
          findHold pointsAcc.id bookingId >>= \case
            Just _ -> do
              logInfo $ "PassPoints:holdForBooking already reserved passId=" <> term.purchasedPassId.getId <> " bookingId=" <> bookingId.getId
              pure (Right ())
            Nothing -> do
              charge <-
                Charge.plan
                  Charge.ChargeSpec
                    { account = pointsAcc,
                      referenceType = onePassRedemptionRefType,
                      referenceId = bookingId.getId,
                      amount,
                      scheduledFor = Nothing,
                      merchantOperatingCityId = term.merchantOperatingCityId.getId
                    }
              -- Planning writes, which ends the lock's master reads; the balance the hold is sized against must be fresh.
              held <-
                withMasterReads $
                  QFAccount.findById pointsAcc.id >>= \case
                    Nothing -> pure (Left (AccountError AccountNotFound pointsAcc.id.getId))
                    Just currentPointsAcc ->
                      Charge.hold currentPointsAcc charge Charge.WaitForFunds $
                        Charge.HoldRecipe
                          { required = amount,
                            post = fmap snd <$> runFinance (purseCtx term bookingId.getId) (void $ transferPendingWithEntryType LiabilitySettled Nothing PrepaidOwner SellerRevenue amount onePassRedemptionRefType)
                          }
              invalidateAvailablePointsCache term.purchasedPassId
              case held of
                Left err -> do
                  logError $ "PassPoints:holdForBooking refused passId=" <> term.purchasedPassId.getId <> " bookingId=" <> bookingId.getId <> " err=" <> show err
                  pure (Left (HoldRejected err))
                Right (Charge.AwaitingFunds shortfall) -> do
                  -- Nothing retries a One Pass hold, so the Charge is closed instead of left awaiting funds.
                  Charge.release pointsAcc charge "insufficient One Pass points"
                  logInfo $ "PassPoints:holdForBooking insufficient passId=" <> term.purchasedPassId.getId <> " required=" <> show amount <> " shortfall=" <> show shortfall
                  pure . Left $ HoldShortOfPoints (amount - shortfall) amount
                Right _ -> do
                  logInfo $ "PassPoints:holdForBooking passId=" <> term.purchasedPassId.getId <> " bookingId=" <> bookingId.getId <> " amount=" <> show amount
                  pure (Right ())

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

-- | The booking's Charge when it lists this hold; one placed before Charges were used has none.
chargeTracking ::
  (BeamFlow.BeamFlow m r) =>
  Id DFRFSTicketBooking.FRFSTicketBooking ->
  LedgerEntry ->
  m (Maybe DT.Transfer)
chargeTracking bookingId entry =
  mfilter (elem entry.id.getId . fromMaybe [] . (.entryIds))
    <$> Charge.findByReference onePassRedemptionRefType bookingId.getId

liveHold ::
  (BeamFlow.BeamFlow m r) =>
  DPPP.PurchasedPassPayment ->
  Id DFRFSTicketBooking.FRFSTicketBooking ->
  m (Maybe (Account, LedgerEntry))
liveHold term bookingId =
  findPointsAccount term.merchantId.getId term.personId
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
  findPointsAccount term.merchantId.getId term.personId >>= \case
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
  FinanceBalance.withOwnerLock (purseLockKey term.personId) $
    liveHold term bookingId >>= \case
      Nothing -> logError $ "PassPoints:settleHold nothing live to settle, ticket issued without points passId=" <> term.purchasedPassId.getId <> " bookingId=" <> bookingId.getId
      Just (_, entry)
        | entry.status == SETTLED -> logInfo $ "PassPoints:settleHold already settled bookingId=" <> bookingId.getId <> " entryId=" <> entry.id.getId
      Just (pointsAcc, entry) -> do
        -- settleEntry does not re-run the negative-balance gate; the hold was checked against the
        -- available figure, so this should never fire.
        when (pointsAcc.balance < entry.amount) $
          logError $ "PassPoints:settleHold settling past the purse balance passId=" <> term.purchasedPassId.getId <> " balance=" <> show pointsAcc.balance <> " amount=" <> show entry.amount <> " entryId=" <> entry.id.getId
        chargeTracking bookingId entry >>= \case
          Just charge -> void $ Charge.settle pointsAcc charge
          Nothing -> LedgerService.settleEntry entry.id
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
  FinanceBalance.withOwnerLock (purseLockKey term.personId) $
    voidHoldLocked term bookingId reason

-- | 'voidHold''s body, for callers that already hold the owner lock (namely 'reverseSettled').
voidHoldLocked ::
  (BeamFlow.BeamFlow m r, CacheFlow m r, Redis.HedisFlow m r, Finance.HasActorInfo m r) =>
  DPPP.PurchasedPassPayment ->
  Id DFRFSTicketBooking.FRFSTicketBooking ->
  Text ->
  m ()
voidHoldLocked term bookingId reason =
  liveHold term bookingId >>= \case
    Nothing -> logInfo $ "PassPoints:voidHold nothing reserved bookingId=" <> bookingId.getId
    Just (_, entry)
      | entry.status == SETTLED -> logError $ "PassPoints:voidHold redemption is settled, needs a reversal instead bookingId=" <> bookingId.getId <> " entryId=" <> entry.id.getId
    Just (pointsAcc, entry) -> do
      chargeTracking bookingId entry >>= \case
        Just charge -> Charge.release pointsAcc charge reason
        Nothing -> LedgerService.voidEntry entry.id reason
      invalidateAvailablePointsCache term.purchasedPassId
      logInfo $ "PassPoints:voidHold passId=" <> term.purchasedPassId.getId <> " bookingId=" <> bookingId.getId <> " amount=" <> show entry.amount <> " reason=" <> reason

-- | Credit back a settled redemption whose ticket went away, as a reversing entry so the history shows
-- both. Only reserved, it is voided instead. Idempotent on the kernel's leg rule.
--
-- A cancellation charge is not netted off the reversal: the fare comes back whole and the charge is
-- posted as its own entry, so the ledger shows what was charged and why.
--
-- Returns the ledger's own refusal rather than swallowing it, so a caller with retry state (a
-- pending-refund marker) knows not to clear it on a failed reversal or a failed charge.
reverseSettled ::
  (BeamFlow.BeamFlow m r, CacheFlow m r, Redis.HedisFlow m r, Finance.HasActorInfo m r) =>
  DPPP.PurchasedPassPayment ->
  Id DFRFSTicketBooking.FRFSTicketBooking ->
  Text ->
  -- | Points kept as the cancellation charge; 0 returns everything.
  HighPrecMoney ->
  m (Either FinanceError ())
reverseSettled term bookingId reason cancellationCharge =
  FinanceBalance.withOwnerLock (purseLockKey term.personId) $
    findPointsAccount term.merchantId.getId term.personId >>= \case
      Nothing -> do
        logInfo $ "PassPoints:reverseSettled no purse, nothing to reverse bookingId=" <> bookingId.getId
        pure (Right ())
      Just pointsAcc -> do
        entries <- LedgerService.getEntriesByReference onePassRedemptionRefType bookingId.getId
        -- What a ticket took from the purse, returned since or not: points only held never bought one, so a booking that failed is never charged.
        let farePaid = maximum (0 : [entry.amount | entry <- entries, entry.fromAccountId == pointsAcc.id, entry.status == SETTLED, isNothing entry.reversalOf])
        returned <- case liveRedemption pointsAcc.id entries of
          Nothing -> do
            logInfo $ "PassPoints:reverseSettled nothing to reverse bookingId=" <> bookingId.getId
            pure (Right ())
          Just entry
            | entry.status /= SETTLED -> Right <$> voidHoldLocked term bookingId reason
          Just entry -> do
            result <- LedgerService.createReversal entry.id reason
            invalidateAvailablePointsCache term.purchasedPassId
            case result of
              Left err -> do
                logError $ "PassPoints:reverseSettled refused passId=" <> term.purchasedPassId.getId <> " bookingId=" <> bookingId.getId <> " err=" <> show err
                pure (Left err)
              Right reversal -> do
                logInfo $ "PassPoints:reverseSettled passId=" <> term.purchasedPassId.getId <> " bookingId=" <> bookingId.getId <> " amount=" <> show entry.amount <> " reversalId=" <> reversal.id.getId
                pure (Right ())
        case returned of
          Left err -> pure (Left err)
          Right () -> chargeCancellation term pointsAcc bookingId farePaid (min farePaid cancellationCharge)

-- | Take a cancellation charge from the purse, once per booking, for callers holding the owner lock.
chargeCancellation ::
  (BeamFlow.BeamFlow m r, CacheFlow m r, Redis.HedisFlow m r, Finance.HasActorInfo m r) =>
  DPPP.PurchasedPassPayment ->
  Account ->
  Id DFRFSTicketBooking.FRFSTicketBooking ->
  HighPrecMoney ->
  HighPrecMoney ->
  m (Either FinanceError ())
chargeCancellation term pointsAcc bookingId farePaid charge
  | charge <= 0 = pure (Right ())
  | otherwise =
    -- The reversal above wrote, which ends the lock's master reads; the charge must see what is already posted and the balance just restored.
    withMasterReads $
      (isJust . liveRedemption pointsAcc.id <$> LedgerService.getEntriesByReference onePassCancellationChargeRefType bookingId.getId) >>= \case
        True -> do
          logInfo $ "PassPoints:chargeCancellation already charged bookingId=" <> bookingId.getId
          pure (Right ())
        False -> do
          posted <-
            runFinance (purseCtx term bookingId.getId) $
              transferWithEntryType LiabilitySettled Nothing PrepaidOwner SellerRevenue charge onePassCancellationChargeRefType (Just (cancellationChargeMetadata bookingId farePaid charge))
          invalidateAvailablePointsCache term.purchasedPassId
          case posted of
            Left err -> do
              logError $ "PassPoints:chargeCancellation refused passId=" <> term.purchasedPassId.getId <> " bookingId=" <> bookingId.getId <> " charge=" <> show charge <> " err=" <> show err
              pure (Left err)
            Right (mbEntryId, _) -> do
              logInfo $ "PassPoints:chargeCancellation passId=" <> term.purchasedPassId.getId <> " bookingId=" <> bookingId.getId <> " farePaid=" <> show farePaid <> " charge=" <> show charge <> " entryId=" <> show (mbEntryId <&> (.getId))
              pure (Right ())

cancellationChargeMetadata :: Id DFRFSTicketBooking.FRFSTicketBooking -> HighPrecMoney -> HighPrecMoney -> LE.LedgerEntryMetadata
cancellationChargeMetadata bookingId farePaid charge =
  LE.LedgerEntryMetadata
    { LE.d2cReferralEarnings = Nothing,
      LE.d2dReferralEarnings = Nothing,
      LE.dailyStatsId = Nothing,
      LE.driverPayable = Nothing,
      LE.payoutOrderId = Nothing,
      LE.reason = Just $ "FRFS cancellation charge bookingId=" <> bookingId.getId <> " farePaid=" <> show farePaid <> " charge=" <> show charge <> " returned=" <> show (farePaid - charge),
      LE.subscriptionAllocations = Nothing
    }

-- | The purse's grant among one term's entries that is neither voided nor reversed -- mirrors
-- 'liveRedemption', but a grant moves money INTO the purse, so it's the 'toAccountId' side.
liveGrant :: Id Account -> [LedgerEntry] -> Maybe LedgerEntry
liveGrant pointsAccountId = find ((== pointsAccountId) . (.toAccountId)) . liveGrants

-- | One term's grants that are neither voided nor reversed, whichever purse received them.
liveGrants :: [LedgerEntry] -> [LedgerEntry]
liveGrants entries =
  filter (\entry -> entry.status /= VOIDED && isNothing entry.reversalOf && entry.id `notElem` reversed) entries
  where
    reversed = [originalId | entry <- entries, entry.status /= VOIDED, Just originalId <- [entry.reversalOf]]

-- | Re-key the rider's purse to the person their points pass is being moved to. The purse is found by
-- person, so a pass moved without it would show no balance and leave its points behind.
movePurse ::
  (BeamFlow.BeamFlow m r) =>
  Text ->
  Id DP.Person ->
  Id DP.Person ->
  Id DPurchasedPass.PurchasedPass ->
  m ()
movePurse merchantId fromPersonId toPersonId purchasedPassId =
  FinanceBalance.withOwnerLock (purseLockKey fromPersonId) $
    findPointsAccount merchantId fromPersonId >>= \case
      Nothing -> pure ()
      Just found ->
        findPointsAccount merchantId toPersonId >>= \case
          Just _ -> logError $ "PassPoints:movePurse the new owner already has a purse for this pass, not moved passId=" <> purchasedPassId.getId <> " accountId=" <> found.id.getId
          Nothing ->
            -- Re-read under the write lock: the update writes the balance column along with the owner.
            withAccountWriteLock [found.id] $
              QFAccount.findById found.id >>= \case
                Nothing -> pure ()
                Just pointsAcc -> do
                  QFAccount.updateByPrimaryKey pointsAcc {FAccount.counterpartyId = Just toPersonId.getId}
                  logInfo $ "PassPoints:movePurse passId=" <> purchasedPassId.getId <> " accountId=" <> pointsAcc.id.getId <> " from=" <> fromPersonId.getId <> " to=" <> toPersonId.getId

findGrant ::
  (BeamFlow.BeamFlow m r) =>
  Id Account ->
  Id DPPP.PurchasedPassPayment ->
  m (Maybe LedgerEntry)
findGrant pointsAccountId termId =
  liveGrant pointsAccountId <$> LedgerService.getEntriesByReference onePassGrantRefType termId.getId

-- | True total ever credited to this purse, summed off the ledger's own posted grants -- not
-- recomputed from today's bonus config, which can disagree with what a term actually posted once
-- the config has since changed (a backfill, an edited bonus, ...).
--
-- Read through a cache, and a miss is one bulk read for every term: this sits on the pass list.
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
        findPointsAccount merchantId personId >>= \case
          Nothing -> pure 0
          Just pointsAcc -> do
            entries <-
              filter LedgerService.entryMovedMoney
                <$> withMasterReads (QLedgerExtra.findByReferenceTypesAndReferenceIds [onePassGrantRefType] (map (.getId) termIds))
            let entriesByTerm = Map.fromListWith (<>) [(entry.referenceId, [entry]) | entry <- entries]
            pure . sum $ mapMaybe (fmap (.amount) . liveGrant pointsAcc.id) (Map.elems entriesByTerm)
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
  findPointsAccount term.merchantId.getId term.personId >>= \case
    Nothing -> pure True
    Just pointsAcc ->
      findGrant pointsAcc.id term.id >>= \case
        Nothing -> pure True
        Just grant -> (>= grant.amount) <$> uncachedAvailablePoints term.merchantOperatingCityId pointsAcc

-- | Whether this term's grant is still in the purse, neither reversed nor absent.
grantLive ::
  (BeamFlow.BeamFlow m r) =>
  DPPP.PurchasedPassPayment ->
  m Bool
grantLive term =
  findPointsAccount term.merchantId.getId term.personId >>= \case
    Nothing -> pure False
    Just pointsAcc -> isJust <$> findGrant pointsAcc.id term.id

-- | Credit a refunded term's grant back out of the purse, unconditionally: a grant already spent
-- takes the purse negative rather than being left unreversed and silently kept by the rider.
reverseGrant ::
  (BeamFlow.BeamFlow m r, CacheFlow m r, Redis.HedisFlow m r, Finance.HasActorInfo m r) =>
  DPPP.PurchasedPassPayment ->
  Text ->
  m (Either FinanceError ())
reverseGrant term reason =
  FinanceBalance.withOwnerLock (purseLockKey term.personId) $
    findPointsAccount term.merchantId.getId term.personId >>= \case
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
