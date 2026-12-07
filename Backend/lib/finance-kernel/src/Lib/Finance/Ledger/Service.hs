{-
  Finance.Ledger.Service

  Concrete ledger entry operations for domain use.
  Implements double-entry bookkeeping (LAW 1: Conservation of Money).
  Uses generated Beam queries internally.

  Domain code only needs to:
  1. Decide what type of entry to create
  2. Calculate amounts
  3. Pick the right accounts

  All generic operations (status, voiding, querying, summing) are here.
-}

module Lib.Finance.Ledger.Service
  ( -- * Create operations
    createEntry,
    createEntryWithBalanceUpdate,
    balanceUpdateFailedVoidReason,
    entryMovedMoney,
    createReversal,
    createReversalWith,

    -- * Status management
    updateEntryStatus,
    settleEntry,
    settleEntryWithBalancesAndAmount,
    voidEntry,
    markEntriesAsPaidOut,
    markEntriesAsClaimed,
    markEntriesAsForfeited,
    mergeEntryMetadata,

    -- * Query by ID/reference
    getEntry,
    getEntriesByReference,
    getEntriesByReferenceId,
    getEntriesByEntityReference,
    getEntriesByReferenceAndToAccount,
    getEntriesByReferenceAndFromAccount,
    getEntriesByFromAccountStatusAndReferenceType,
    getEntriesByAccount,
    getLatestEntryByAccount,
    getEntriesBetween,

    -- * Query by account (the main way domain queries)
    findByAccountAndStatus,
    findByAccountWithFilters,
    findByAccountWithFiltersAndConcernedIndividual,

    -- * Aggregations (common for domain use)
    sumByAccountAndStatus,
    countByAccountAndStatus,

    -- * Payout-specific queries (efficient DB-level filtering)
    findCreditsByAccountAfterTime,
    findUnsettledByAccountAfterTime,
    findUnsettledByAccountBeforeTime,
    findBySettlementId,
    findBySettlementIdWithOptions,

    -- * Payout eligibility (shared by driver wallet and rider cashback payouts)
    PayoutEligibility (..),
    getPayoutEligibilityData,
    getPayoutEligibilityDataWith,
    getPayoutEligibilityAmountsWith,
    entryNetForAccount,

    -- * Settlement reservation (Option A — DB-level in-flight guard)
    markEntriesAsProcessing,
    markEntriesAsUnsettled,
    releaseFailedPayoutEntries,
    forfeitEntry,
    cashbackForfeitReason,
    releaseExternalPendingByReferenceIds,

    -- * Input types (re-export from Interface)
    module Lib.Finance.Ledger.Interface,
  )
where

import Control.Applicative ((<|>))
import qualified Data.Aeson as Aeson
import Data.List (partition)
import qualified Data.Map as Map
import Kernel.Beam.Functions (ToTType' (..), findAllWithKV, findAllWithOptionsKV, updateWithKV)
import Kernel.Prelude
import Kernel.Types.Common ()
import Kernel.Types.Id (Id (..))
import Kernel.Utils.Common
import Lib.Finance.Account.Service (withAccountWriteLock, withMasterReads)
import qualified Lib.Finance.AccountConfig as AccountConfig
import Lib.Finance.Audit.Interface (AuditInput (..))
import qualified Lib.Finance.Audit.Service as Audit
import Lib.Finance.Core.Types (TimeRange (..))
import Lib.Finance.Domain.Types.Account (Account)
import qualified Lib.Finance.Domain.Types.Account as Account
import Lib.Finance.Domain.Types.AuditEntry (AuditAction (..))
import qualified Lib.Finance.Domain.Types.AuditEntry as AuditDomain
import Lib.Finance.Domain.Types.LedgerEntry
import Lib.Finance.Error.Types
import Lib.Finance.Ledger.Interface
import qualified Lib.Finance.Storage.Beam.BeamFlow as BeamFlow
import qualified Lib.Finance.Storage.Beam.LedgerEntry as BeamLE
import qualified Lib.Finance.Storage.Queries.Account as QAccount
import qualified Lib.Finance.Storage.Queries.LedgerEntry as QLedger
import qualified Lib.Finance.Storage.Queries.LedgerEntryExtra as QLedgerExtra
import qualified Sequelize as Se

--------------------------------------------------------------------------------
-- AUDIT HELPERS
--------------------------------------------------------------------------------

ledgerEntryToAuditValue :: LedgerEntry -> Aeson.Value
ledgerEntryToAuditValue = Aeson.toJSON . toTType' @BeamLE.LedgerEntry . hideLedgerEntrySensitiveFields
  where
    -- No sensitive fields identified in LedgerEntry as of now
    hideLedgerEntrySensitiveFields :: LedgerEntry -> LedgerEntry
    hideLedgerEntrySensitiveFields = identity

logLedgerAudit ::
  BeamFlow.BeamFlow m r =>
  ActorInfo ->
  AuditAction ->
  Maybe LedgerEntry ->
  LedgerEntry ->
  m ()
logLedgerAudit actorInfo action mbBefore afterEntry = do
  auditResult <-
    Audit.logAudit
      AuditInput
        { entityType = AuditDomain.LedgerEntry,
          entityId = afterEntry.id.getId,
          action = action,
          actorType = actorInfo.actorType,
          actorId = actorInfo.actorId,
          beforeState = ledgerEntryToAuditValue <$> mbBefore,
          afterState = Just $ ledgerEntryToAuditValue afterEntry,
          merchantId = afterEntry.merchantId,
          merchantOperatingCityId = afterEntry.merchantOperatingCityId
        }
  case auditResult of
    Left err -> logWarning $ "Failed to audit ledger entry (" <> show action <> "): " <> show err
    Right _ -> pure ()

auditLedgerCreate ::
  BeamFlow.BeamFlow m r =>
  ActorInfo ->
  LedgerEntry ->
  m ()
auditLedgerCreate actorInfo = logLedgerAudit actorInfo Created Nothing

auditLedgerReversal ::
  BeamFlow.BeamFlow m r =>
  ActorInfo ->
  LedgerEntry ->
  m ()
auditLedgerReversal actorInfo = logLedgerAudit actorInfo Reversed Nothing

auditLedgerUpdate ::
  BeamFlow.BeamFlow m r =>
  ActorInfo ->
  AuditAction ->
  LedgerEntry ->
  LedgerEntry ->
  m ()
auditLedgerUpdate actorInfo action before after =
  logLedgerAudit actorInfo action (Just before) after

settlementSnapshotChanged :: LedgerEntry -> LedgerEntry -> Bool
settlementSnapshotChanged before after =
  before.settlementStatus /= after.settlementStatus
    || before.settlementId /= after.settlementId
    || before.settlementTimestamp /= after.settlementTimestamp

settlementAuditPairs ::
  [LedgerEntry] ->
  [LedgerEntry] ->
  [(LedgerEntry, LedgerEntry)]
settlementAuditPairs beforeEntries afterEntries =
  let afterById = Map.fromList [(entry.id, entry) | entry <- afterEntries]
   in [ (before, after)
        | before <- beforeEntries,
          Just after <- [Map.lookup before.id afterById],
          settlementSnapshotChanged before after
      ]

auditBatchSettlementUpdates ::
  BeamFlow.BeamFlow m r =>
  ActorInfo ->
  AuditAction ->
  [LedgerEntry] ->
  m ()
auditBatchSettlementUpdates _ _ [] = pure ()
auditBatchSettlementUpdates actorInfo action beforeEntries = do
  afterEntries <- QLedgerExtra.findByIds (map (.id) beforeEntries)
  forM_ (settlementAuditPairs beforeEntries afterEntries) $ \(before, after) ->
    auditLedgerUpdate actorInfo action before after

--------------------------------------------------------------------------------
-- CREATE OPERATIONS
--------------------------------------------------------------------------------

-- | Create a ledger entry WITHOUT updating account balances
-- Use this for entries that don't immediately affect balances (e.g., PENDING)
createEntry ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  LedgerEntryInput ->
  m (Either FinanceError LedgerEntry)
createEntry input = do
  actorInfo <- asks (.actorInfo)
  now <- getCurrentTime
  entryId <- generateGUID
  let entry =
        LedgerEntry
          { id = Id entryId,
            fromAccountId = input.fromAccountId,
            toAccountId = input.toAccountId,
            concernedIndividualId = input.concernedIndividualId,
            amount = input.amount,
            currency = input.currency,
            entryType = input.entryType,
            status = input.status,
            referenceType = input.referenceType,
            referenceId = input.referenceId,
            entityReferenceId = input.entityReferenceId,
            entityReferenceType = input.entityReferenceType,
            reversalOf = Nothing,
            reversedBy = Nothing,
            voidReason = Nothing,
            settledAt = Nothing,
            metadataV2 = input.metadata,
            reconciliationStatus = Nothing,
            fromStartingBalance = Nothing,
            fromEndingBalance = Nothing,
            toStartingBalance = Nothing,
            toEndingBalance = Nothing,
            settlementStatus = input.settlementStatus,
            isOnline = input.isOnline,
            settlementId = Nothing,
            settlementTimestamp = Nothing,
            timestamp = now,
            merchantId = input.merchantId,
            merchantOperatingCityId = input.merchantOperatingCityId,
            createdBy = Just actorInfo.actorType,
            createdById = actorInfo.actorId,
            updatedBy = Just actorInfo.actorType,
            updatedById = actorInfo.actorId,
            createdAt = now,
            updatedAt = now
          }

  findPostedLeg input.referenceType input.referenceId input.entityReferenceId input.fromAccountId input.toAccountId Nothing >>= \case
    Just existing -> pure (alreadyPosted input.amount existing)
    Nothing ->
      insertLeg entry >>= \case
        Left err -> pure (Left err)
        Right (Just existing) -> pure (Right existing)
        Right Nothing -> auditLedgerCreate actorInfo entry >> pure (Right entry)

-- | Create a ledger entry AND update account balances atomically
-- LAW 1: Credits = Debits (fromAccount debited, toAccount credited)
-- | Negative-balance posting gate: a violation exists only when this posting would
--   DECREASE the account's balance below zero and the account's class config forbids
--   it. Restoring an already-negative balance toward zero is always allowed. The config is
--   the one of the city the entry is posted in.
balanceViolation ::
  (BeamFlow.BeamFlow m r) =>
  Text ->
  Account ->
  HighPrecMoney ->
  HighPrecMoney ->
  m (Maybe FinanceError)
balanceViolation merchantOperatingCityId account startBal endBal
  | endBal >= 0 || endBal >= startBal = pure Nothing
  | otherwise = do
    cfg <- AccountConfig.getAccountConfigForAccount merchantOperatingCityId account
    pure $
      if cfg.allowNegativeBalance
        then Nothing
        else Just $ AccountError InsufficientBalance $ "account " <> show account.id <> " balance " <> show startBal <> " -> " <> show endBal

createEntryWithBalanceUpdate ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  LedgerEntryInput ->
  m (Either FinanceError LedgerEntry)
createEntryWithBalanceUpdate input = do
  actorInfo <- asks (.actorInfo)
  result <- withAccountWriteLock [input.fromAccountId, input.toAccountId] (postEntryWithBalances actorInfo input)
  -- The audit row is written after the lock is released, keeping the locked section to the balance work;
  -- only for an entry this call created, not for a leg that was already posted.
  case result of
    Right (True, entry) -> auditLedgerCreate actorInfo entry
    _ -> pure ()
  pure (snd <$> result)

-- | The locked half of 'createEntryWithBalanceUpdate'. A leg that is already posted is returned as it is
--   (no balance change, and before the negative-balance gate, which an already-made debit must not fail);
--   otherwise the entry and balances are written. True when this call created the entry. The caller holds
--   the account write lock.
postEntryWithBalances ::
  (BeamFlow.BeamFlow m r) =>
  ActorInfo ->
  LedgerEntryInput ->
  m (Either FinanceError (Bool, LedgerEntry))
postEntryWithBalances actorInfo input =
  findPostedLeg input.referenceType input.referenceId input.entityReferenceId input.fromAccountId input.toAccountId Nothing >>= \case
    Just existing -> pure ((\e -> (False, e)) <$> alreadyPosted input.amount existing)
    Nothing -> postNewEntryWithBalances actorInfo input

-- | Reads both accounts, applies the negative-balance gate and writes the entry and balances.
postNewEntryWithBalances ::
  (BeamFlow.BeamFlow m r) =>
  ActorInfo ->
  LedgerEntryInput ->
  m (Either FinanceError (Bool, LedgerEntry))
postNewEntryWithBalances actorInfo input = do
  -- Read inside the account write lock, so the balances computed below can't be overwritten by a
  -- concurrent posting on either account.
  mbFromAccount <- QAccount.findById input.fromAccountId
  mbToAccount <- QAccount.findById input.toAccountId

  case (mbFromAccount, mbToAccount) of
    (Nothing, _) -> pure $ Left $ AccountError AccountNotFound (show input.fromAccountId)
    (_, Nothing) -> pure $ Left $ AccountError AccountNotFound (show input.toAccountId)
    (Just fromAccount, Just toAccount) -> do
      now <- getCurrentTime
      entryId <- generateGUID
      let amount = input.amount
          fromStartBal = fromAccount.balance
          toStartBal = toAccount.balance
          isAssetOrExpenseAccount acc = acc.accountType == Account.Asset || acc.accountType == Account.Expense
          fromEndBal =
            if isAssetOrExpenseAccount fromAccount
              then fromStartBal + amount
              else fromStartBal - amount
          toEndBal =
            if isAssetOrExpenseAccount toAccount
              then toStartBal - amount
              else toStartBal + amount
      -- Negative-balance posting gate (finance_account_config.allowNegativeBalance).
      -- Reversals and adjustments are exempt: compensation of a failed transfer and
      -- admin corrections must never be blocked, or money gets stuck in limbo.
      mbViolation <-
        if input.entryType `elem` [Reversal, Adjustment]
          then pure Nothing
          else
            balanceViolation input.merchantOperatingCityId fromAccount fromStartBal fromEndBal >>= \case
              Just err -> pure (Just err)
              Nothing -> balanceViolation input.merchantOperatingCityId toAccount toStartBal toEndBal
      case mbViolation of
        Just err -> pure (Left err)
        Nothing -> createEntryWithBalances actorInfo input entryId now fromStartBal fromEndBal toStartBal toEndBal

-- | The write half of 'createEntryWithBalanceUpdate', after accounts are resolved and
--   the negative-balance gate has passed.
createEntryWithBalances ::
  (BeamFlow.BeamFlow m r) =>
  ActorInfo ->
  LedgerEntryInput ->
  Text ->
  UTCTime ->
  HighPrecMoney ->
  HighPrecMoney ->
  HighPrecMoney ->
  HighPrecMoney ->
  m (Either FinanceError (Bool, LedgerEntry))
createEntryWithBalances actorInfo input entryId now fromStartBal fromEndBal toStartBal toEndBal = do
  let entry =
        LedgerEntry
          { id = Id entryId,
            fromAccountId = input.fromAccountId,
            toAccountId = input.toAccountId,
            concernedIndividualId = input.concernedIndividualId,
            amount = input.amount,
            currency = input.currency,
            entryType = input.entryType,
            status = input.status,
            referenceType = input.referenceType,
            referenceId = input.referenceId,
            entityReferenceId = input.entityReferenceId,
            entityReferenceType = input.entityReferenceType,
            reversalOf = Nothing,
            reversedBy = Nothing,
            voidReason = Nothing,
            settledAt = Nothing,
            metadataV2 = input.metadata,
            reconciliationStatus = Nothing,
            fromStartingBalance = Just fromStartBal,
            fromEndingBalance = Just fromEndBal,
            toStartingBalance = Just toStartBal,
            toEndingBalance = Just toEndBal,
            settlementStatus = input.settlementStatus,
            isOnline = input.isOnline,
            settlementId = Nothing,
            settlementTimestamp = Nothing,
            timestamp = now,
            merchantId = input.merchantId,
            merchantOperatingCityId = input.merchantOperatingCityId,
            createdBy = Just actorInfo.actorType,
            createdById = actorInfo.actorId,
            updatedBy = Just actorInfo.actorType,
            updatedById = actorInfo.actorId,
            createdAt = now,
            updatedAt = now
          }
  -- The entry is written first (a concurrent post of the same leg that won is returned instead, with no
  -- balance change), then the two balances (separate stores, so no transaction). If a balance write fails,
  -- the entry is voided as 'balanceUpdateFailedVoidReason' and both balances are put back to their starting
  -- values (safe: the caller holds the account write lock), so the leg can be posted again. A process crash
  -- between the writes is not covered.
  insertLeg entry >>= \case
    Left err -> pure (Left err)
    Right (Just existing) -> pure (Right (False, existing))
    Right Nothing -> do
      balanceWrite <- try @_ @SomeException $ do
        QAccount.updateBalance fromEndBal input.fromAccountId
        QAccount.updateBalance toEndBal input.toAccountId
      case balanceWrite of
        Left err -> do
          compensation <- try @_ @SomeException $ do
            QAccount.updateBalance fromStartBal input.fromAccountId
            QAccount.updateBalance toStartBal input.toAccountId
            QLedger.updateVoided VOIDED (Just balanceUpdateFailedVoidReason) (Just actorInfo.actorType) actorInfo.actorId entry.id
          case compensation of
            Left compErr -> logError $ "Ledger entry " <> entry.id.getId <> ": balance update failed and could not be undone: " <> show compErr
            Right () -> pure ()
          throwM err
        Right () -> pure $ Right (True, entry)

-- | Void reason of an entry whose balance update failed and was undone: the entry moved no money, so the
--   once-per-reference checks ignore it.
balanceUpdateFailedVoidReason :: Text
balanceUpdateFailedVoidReason = "BalanceUpdateFailed"

-- | Whether an entry counts for a "posted already?" check: one voided because its balance update failed
--   moved no money, so its reference may be posted again.
entryMovedMoney :: LedgerEntry -> Bool
entryMovedMoney e = not (e.status == VOIDED && e.voidReason == Just balanceUpdateFailedVoidReason)

-- | The ledger's one idempotency rule: a leg -- (reference type, reference id, entity reference, from account,
--   to account, entry reversed) -- is posted at most once among entries that aren't voided or reversed (a unique
--   index on finance_ledger_entry enforces it). Posting a leg that is already in the ledger returns that entry and moves
--   no money, so any flow can be run again safely; two different charges must differ in reference type or in
--   entity reference. Read from the master, so a posting made a moment ago is seen.
findPostedLeg ::
  (BeamFlow.BeamFlow m r) =>
  Text -> -- Reference type
  Text -> -- Reference id
  Maybe Text -> -- Entity reference id
  Id Account -> -- From account
  Id Account -> -- To account
  Maybe (Id LedgerEntry) -> -- Entry reversed (Nothing for a posting), so a reversal only matches a reversal of the same entry
  m (Maybe LedgerEntry)
findPostedLeg referenceType referenceId entityReferenceId fromAccountId toAccountId reversalOf = do
  entries <- withMasterReads (QLedger.findByReference referenceType referenceId)
  -- A reversal keeps its original's reference, so the entries reversed are known from the same rows
  -- (this also covers entries reversed before 'reversedBy' was recorded).
  let reversed = [originalId | e <- entries, e.status /= VOIDED, Just originalId <- [e.reversalOf]]
  pure $ find (\e -> sameLeg e && e.id `notElem` reversed) entries
  where
    sameLeg e =
      e.status /= VOIDED
        && e.entityReferenceId == entityReferenceId
        && e.fromAccountId == fromAccountId
        && e.toAccountId == toAccountId
        && e.reversalOf == reversalOf

-- | A leg found already posted (and not reversed): the same amount is the same posting, so its entry is returned; a different
--   amount is a different charge reusing the leg, which is refused rather than silently skipped. Amounts are compared at
--   stored precision: an amount is written through a Double, so a recomputed amount (a rate or a division) differs from
--   the stored one in its last digits.
alreadyPosted :: HighPrecMoney -> LedgerEntry -> Either FinanceError LedgerEntry
alreadyPosted amount existing
  | abs (existing.amount - amount) <= storedAmountPrecision = Right existing
  | otherwise =
    Left $
      LedgerError DuplicateEntry $
        "leg " <> existing.referenceType <> " for " <> existing.referenceId <> " is already posted with amount " <> show existing.amount <> ", not " <> show amount

-- | Two amounts this close are the same amount once stored.
storedAmountPrecision :: HighPrecMoney
storedAmountPrecision = 1e-6

-- | Inserts the entry. If the insert fails because a concurrent post of the same leg got in first (the unique
--   index), that entry is returned (Right (Just existing)); any other failure is rethrown. Right Nothing when
--   this call inserted it.
insertLeg ::
  (BeamFlow.BeamFlow m r) =>
  LedgerEntry ->
  m (Either FinanceError (Maybe LedgerEntry))
insertLeg entry =
  try @_ @SomeException (QLedger.create entry) >>= \case
    Right () -> pure (Right Nothing)
    Left err ->
      findPostedLeg entry.referenceType entry.referenceId entry.entityReferenceId entry.fromAccountId entry.toAccountId entry.reversalOf >>= \case
        -- The insert went in although the call failed: it is this call's entry.
        Just existing | existing.id == entry.id -> pure (Right Nothing)
        Just existing -> pure (Just <$> alreadyPosted entry.amount existing)
        Nothing -> throwM err

-- | Create a reversal entry for an existing entry
-- LAW 2: History is immutable - we create a new entry, not modify the old one
createReversal ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  Id LedgerEntry -> -- Entry to reverse
  Text -> -- Reason for reversal
  m (Either FinanceError LedgerEntry)
createReversal originalId reason = createReversalWith originalId reason Nothing

-- | 'createReversal' that also stamps the reversal row's settlement fields at insert, so a
--   payout never sees the reversal as unsettled money (e.g. a forfeited cashback's reversal).
--   When the reversal already exists, it is returned as it is.
createReversalWith ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  Id LedgerEntry -> -- Entry to reverse
  Text -> -- Reason for reversal
  Maybe (SettlementStatus, Text) -> -- settlement status and settlement id for the reversal row
  m (Either FinanceError LedgerEntry)
createReversalWith originalId reason mbSettlement = do
  actorInfo <- asks (.actorInfo)
  mbOriginal <- withMasterReads (QLedger.findById originalId)

  case mbOriginal of
    Nothing -> pure $ Left $ LedgerError InvalidReversal (show originalId)
    -- An entry whose balance update failed and was undone moved no money: there is nothing to reverse.
    Just original | not (entryMovedMoney original) -> pure $ Left $ LedgerError InvalidReversal (show originalId <> " moved no money")
    Just original -> do
      now <- getCurrentTime
      reversalId <- generateGUID

      let reversal =
            LedgerEntry
              { id = Id reversalId,
                fromAccountId = original.toAccountId, -- Swap
                toAccountId = original.fromAccountId,
                concernedIndividualId = original.concernedIndividualId,
                amount = original.amount,
                currency = original.currency,
                entryType = Reversal,
                status = SETTLED, -- Reversals are immediately settled
                referenceType = original.referenceType,
                referenceId = original.referenceId,
                entityReferenceId = original.entityReferenceId,
                entityReferenceType = original.entityReferenceType,
                reversalOf = Just originalId,
                isOnline = original.isOnline,
                reversedBy = Nothing,
                voidReason = Nothing,
                settledAt = Just now,
                metadataV2 =
                  Just $
                    LedgerEntryMetadata
                      { subscriptionAllocations = Nothing,
                        reason = Just reason,
                        driverPayable = Nothing,
                        payoutOrderId = Nothing,
                        d2cReferralEarnings = Nothing,
                        d2dReferralEarnings = Nothing,
                        cashbackRedeemBy = Nothing,
                        dailyStatsId = Nothing
                      },
                reconciliationStatus = original.reconciliationStatus,
                fromStartingBalance = Nothing,
                fromEndingBalance = Nothing,
                toStartingBalance = Nothing,
                toEndingBalance = Nothing,
                settlementStatus = fst <$> mbSettlement,
                settlementId = snd <$> mbSettlement,
                settlementTimestamp = now <$ mbSettlement,
                timestamp = now,
                merchantId = original.merchantId,
                merchantOperatingCityId = original.merchantOperatingCityId,
                createdBy = Just actorInfo.actorType,
                createdById = actorInfo.actorId,
                updatedBy = Just actorInfo.actorType,
                updatedById = actorInfo.actorId,
                createdAt = now,
                updatedAt = now
              }

      -- Update account balances: undo the original's type-aware delta.
      -- createEntryWithBalanceUpdate applies from +amount / to -amount for Asset|Expense
      -- accounts and the opposite for the rest, so the reversal must invert exactly that
      -- per account type (a flat from +/to - doubles Asset|Expense balances).
      -- The entry and balances are written under the account write lock; if a balance write fails, the
      -- balances are put back and the reversal is voided as 'balanceUpdateFailedVoidReason', as for a posting.
      -- Reversing the same entry again returns the reversal already made (the reversal is a leg like any other).
      -- The original is marked reversed before the reversal is inserted, so the leg unique index stops covering
      -- it and the leg can be posted again; a mark left by a failed reversal is harmless, as postings check
      -- for a live reversal row, not the mark.
      result <-
        withAccountWriteLock [original.fromAccountId, original.toAccountId] $
          findPostedLeg reversal.referenceType reversal.referenceId reversal.entityReferenceId reversal.fromAccountId reversal.toAccountId reversal.reversalOf >>= \case
            Just existing -> pure ((\e -> (False, e)) <$> alreadyPosted reversal.amount existing)
            Nothing -> do
              -- Read before the mark: a write ends the master reads 'withAccountWriteLock' set.
              mbFrom <- QAccount.findById original.fromAccountId
              mbTo <- QAccount.findById original.toAccountId
              QLedger.updateReversedBy (Just reversal.id) (Just actorInfo.actorType) actorInfo.actorId originalId
              insertLeg reversal >>= \case
                Left err -> pure (Left err)
                Right (Just existing) -> pure (Right (False, existing))
                Right Nothing -> do
                  let isAssetOrExpenseAccount acc = acc.accountType == Account.Asset || acc.accountType == Account.Expense
                  balanceWrite <- try @_ @SomeException $ do
                    forM_ mbFrom $ \a -> QAccount.updateBalance (if isAssetOrExpenseAccount a then a.balance - original.amount else a.balance + original.amount) original.fromAccountId
                    forM_ mbTo $ \a -> QAccount.updateBalance (if isAssetOrExpenseAccount a then a.balance + original.amount else a.balance - original.amount) original.toAccountId
                  case balanceWrite of
                    Left err -> do
                      compensation <- try @_ @SomeException $ do
                        forM_ mbFrom $ \a -> QAccount.updateBalance a.balance original.fromAccountId
                        forM_ mbTo $ \a -> QAccount.updateBalance a.balance original.toAccountId
                        QLedger.updateVoided VOIDED (Just balanceUpdateFailedVoidReason) (Just actorInfo.actorType) actorInfo.actorId reversal.id
                        QLedger.updateReversedBy Nothing (Just actorInfo.actorType) actorInfo.actorId originalId
                      case compensation of
                        Left compErr -> logError $ "Reversal " <> reversal.id.getId <> ": balance update failed and could not be undone: " <> show compErr
                        Right () -> pure ()
                      throwM err
                    Right () -> pure (Right (True, reversal))
      case result of
        Right (True, r) -> auditLedgerReversal actorInfo r
        _ -> pure ()
      pure (snd <$> result)

--------------------------------------------------------------------------------
-- STATUS MANAGEMENT (These are generic, domain just calls them)
--------------------------------------------------------------------------------

-- | Update entry status (generic operation)
updateEntryStatus ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  Id LedgerEntry ->
  EntryStatus ->
  m ()
updateEntryStatus entryId newStatus = do
  actorInfo <- asks (.actorInfo)
  mbBefore <- QLedger.findById entryId
  forM_ mbBefore $ \before ->
    when (before.status /= newStatus) $ do
      QLedger.updateStatus newStatus (Just actorInfo.actorType) actorInfo.actorId entryId
      mbAfter <- QLedger.findById entryId
      forM_ mbAfter $ \after ->
        auditLedgerUpdate actorInfo StatusChanged before after

-- | Settle an entry (mark as SETTLED with timestamp).
-- Idempotently posts balance deltas to from/to accounts the first time an
-- entry transitions out of PENDING/DUE, using the same Asset/Expense rule as
-- 'createEntryWithBalanceUpdate'. Writes the resulting balance snapshots onto
-- the entry. If the entry is already SETTLED (or not found / VOIDED), no-op.
settleEntry ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  Id LedgerEntry ->
  m ()
settleEntry entryId = do
  actorInfo <- asks (.actorInfo)
  mbEntry0 <- withMasterReads (QLedger.findById entryId)
  -- The entry is re-read under the account write lock, so two settles of one entry can't both apply it.
  forM_ mbEntry0 $ \entry0 -> withAccountWriteLock [entry0.fromAccountId, entry0.toAccountId] $ do
    mbEntry <- QLedger.findById entryId
    forM_ mbEntry $ \entry ->
      when (entry.status == PENDING || entry.status == DUE) $ do
        mbFrom <- QAccount.findById entry.fromAccountId
        mbTo <- QAccount.findById entry.toAccountId
        case (mbFrom, mbTo) of
          (Just fromAccount, Just toAccount) -> do
            now <- getCurrentTime
            let amount = entry.amount
                isAssetOrExpenseAccount acc = acc.accountType == Account.Asset || acc.accountType == Account.Expense
                fromStartBal = fromAccount.balance
                toStartBal = toAccount.balance
                fromEndBal =
                  if isAssetOrExpenseAccount fromAccount
                    then fromStartBal + amount
                    else fromStartBal - amount
                toEndBal =
                  if isAssetOrExpenseAccount toAccount
                    then toStartBal - amount
                    else toStartBal + amount
            _ <- QAccount.updateBalance fromEndBal entry.fromAccountId
            _ <- QAccount.updateBalance toEndBal entry.toAccountId
            let updatedEntry =
                  entry
                    { status = SETTLED,
                      settledAt = Just now,
                      fromStartingBalance = Just fromStartBal,
                      fromEndingBalance = Just fromEndBal,
                      toStartingBalance = Just toStartBal,
                      toEndingBalance = Just toEndBal,
                      updatedBy = Just actorInfo.actorType,
                      updatedById = actorInfo.actorId
                    }
            QLedger.updateByPrimaryKey updatedEntry
            auditLedgerUpdate actorInfo StatusChanged entry updatedEntry
          _ -> pure ()

-- | Field-wise merge: prefer non-Nothing from the left (new) side.
mergeLedgerEntryMetadata :: LedgerEntryMetadata -> LedgerEntryMetadata -> LedgerEntryMetadata
mergeLedgerEntryMetadata new old =
  LedgerEntryMetadata
    { subscriptionAllocations = new.subscriptionAllocations <|> old.subscriptionAllocations,
      reason = new.reason <|> old.reason,
      driverPayable = new.driverPayable <|> old.driverPayable,
      payoutOrderId = new.payoutOrderId <|> old.payoutOrderId,
      d2cReferralEarnings = new.d2cReferralEarnings <|> old.d2cReferralEarnings,
      d2dReferralEarnings = new.d2dReferralEarnings <|> old.d2dReferralEarnings,
      cashbackRedeemBy = new.cashbackRedeemBy <|> old.cashbackRedeemBy,
      dailyStatsId = new.dailyStatsId <|> old.dailyStatsId
    }

mergeMaybeLedgerEntryMetadata :: Maybe LedgerEntryMetadata -> Maybe LedgerEntryMetadata -> Maybe LedgerEntryMetadata
mergeMaybeLedgerEntryMetadata (Just new) (Just old) = Just $ mergeLedgerEntryMetadata new old
mergeMaybeLedgerEntryMetadata new old = new <|> old

-- | Settle an entry, update its amount, AND write balance snapshots.
-- Use when the final settled amount differs from the original hold amount (e.g., fare recalculation).
settleEntryWithBalancesAndAmount ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  Id LedgerEntry ->
  HighPrecMoney -> -- settledAmount (the actual/final amount)
  HighPrecMoney -> -- fromStartingBalance
  HighPrecMoney -> -- fromEndingBalance
  HighPrecMoney -> -- toStartingBalance
  HighPrecMoney -> -- toEndingBalance
  Maybe LedgerEntryMetadata ->
  m ()
settleEntryWithBalancesAndAmount entryId settledAmount fromStartBal fromEndBal toStartBal toEndBal mbMetadata = do
  actorInfo <- asks (.actorInfo)
  now <- getCurrentTime
  mbEntry <- QLedger.findById entryId
  forM_ mbEntry $ \entry -> do
    let updatedEntry =
          entry
            { amount = settledAmount,
              status = SETTLED,
              settledAt = Just now,
              fromStartingBalance = Just fromStartBal,
              fromEndingBalance = Just fromEndBal,
              toStartingBalance = Just toStartBal,
              toEndingBalance = Just toEndBal,
              metadataV2 = mergeMaybeLedgerEntryMetadata mbMetadata entry.metadataV2,
              updatedBy = Just actorInfo.actorType,
              updatedById = actorInfo.actorId
            }
    QLedger.updateByPrimaryKey updatedEntry
    auditLedgerUpdate actorInfo Updated entry updatedEntry

-- | Void an entry (mark as VOIDED with reason)
voidEntry ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  Id LedgerEntry ->
  Text -> -- Reason for voiding
  m ()
voidEntry entryId reason = do
  actorInfo <- asks (.actorInfo)
  mbBefore <- QLedger.findById entryId
  forM_ mbBefore $ \before ->
    when (before.status /= VOIDED) $ do
      QLedger.updateVoided VOIDED (Just reason) (Just actorInfo.actorType) actorInfo.actorId entryId
      mbAfter <- QLedger.findById entryId
      forM_ mbAfter $ \after ->
        auditLedgerUpdate actorInfo StatusChanged before after

--------------------------------------------------------------------------------
-- QUERY BY ID/REFERENCE
--------------------------------------------------------------------------------

-- | Get a ledger entry by ID
getEntry ::
  (BeamFlow.BeamFlow m r) =>
  Id LedgerEntry ->
  m (Maybe LedgerEntry)
getEntry = QLedger.findById

-- | Get all entries for a reference (e.g., rideId). Like every by-reference read below, it leaves out
--   entries voided because their balance update failed ('entryMovedMoney'): they moved no money, so every
--   "posted already?" check, hold lookup and reversal picker must treat them as absent. These reads go to
--   the master: they back those checks, which must see a posting made a moment ago (a replica may not).
getEntriesByReference ::
  (BeamFlow.BeamFlow m r) =>
  Text -> -- Reference type (e.g., "RIDE")
  Text -> -- Reference ID
  m [LedgerEntry]
getEntriesByReference refType refId = filter entryMovedMoney <$> withMasterReads (QLedger.findByReference refType refId)

-- | Every entry under one reference id (e.g. rideId), across all reference types
getEntriesByReferenceId ::
  (BeamFlow.BeamFlow m r) =>
  Text -> -- Reference ID
  m [LedgerEntry]
getEntriesByReferenceId refId = filter entryMovedMoney <$> withMasterReads (QLedgerExtra.findByReferenceId refId)

-- | Every entry for a sub-domain entity (e.g. one refund request), reversals included —
--   a reversal inherits the entity reference of the entry it reverses.
getEntriesByEntityReference ::
  (BeamFlow.BeamFlow m r) =>
  EntityReferenceType ->
  Text -> -- Entity reference ID (e.g. refundRequestId)
  m [LedgerEntry]
getEntriesByEntityReference entityRefType entityRefId =
  filter entryMovedMoney <$> withMasterReads (QLedger.findByEntityReference (Just entityRefType) (Just entityRefId))

-- | Entries for (refType, refId) where toAccountId matches — i.e. credits
-- landing in the given account. Use for earn-side lookups.
getEntriesByReferenceAndToAccount ::
  (BeamFlow.BeamFlow m r) =>
  Text -> -- Reference type
  Text -> -- Reference ID
  Id Account ->
  m [LedgerEntry]
getEntriesByReferenceAndToAccount refType refId accountId = filter entryMovedMoney <$> withMasterReads (QLedger.findByReferenceAndToAccount refType refId accountId)

-- | Entries for (refType, refId) where fromAccountId matches — i.e. debits
-- leaving the given account. Use for burn-side lookups.
getEntriesByReferenceAndFromAccount ::
  (BeamFlow.BeamFlow m r) =>
  Text -> -- Reference type
  Text -> -- Reference ID
  Id Account ->
  m [LedgerEntry]
getEntriesByReferenceAndFromAccount refType refId accountId = filter entryMovedMoney <$> withMasterReads (QLedger.findByReferenceAndFromAccount refType refId accountId)

getEntriesByFromAccountStatusAndReferenceType ::
  (BeamFlow.BeamFlow m r) =>
  Id Account ->
  EntryStatus ->
  Text -> -- Reference type
  m [LedgerEntry]
getEntriesByFromAccountStatusAndReferenceType = QLedger.findByFromAccountAndStatusAndReferenceType

-- | Get all entries for an account
getEntriesByAccount ::
  (BeamFlow.BeamFlow m r) =>
  Id Account ->
  m [LedgerEntry]
getEntriesByAccount accountId = do
  fromEntries <- QLedger.findByFromAccount accountId
  toEntries <- QLedger.findByToAccount accountId
  pure $ fromEntries <> toEntries

-- | Latest ledger entry for an account (by createdAt)
getLatestEntryByAccount ::
  (BeamFlow.BeamFlow m r) =>
  Id Account ->
  m (Maybe LedgerEntry)
getLatestEntryByAccount = QLedgerExtra.findLatestByAccount

-- | Get entries for an account within a time range
getEntriesBetween ::
  (BeamFlow.BeamFlow m r) =>
  Id Account ->
  TimeRange ->
  m [LedgerEntry]
getEntriesBetween accountId timeRange = do
  allEntries <- getEntriesByAccount accountId
  pure $
    filter
      ( \e ->
          e.timestamp >= timeRange.rangeFrom
            && e.timestamp <= timeRange.rangeTo
      )
      allEntries

--------------------------------------------------------------------------------
-- QUERY BY ACCOUNT (Main way domain code queries)
--------------------------------------------------------------------------------

-- | Find entries for an account with specific status
findByAccountAndStatus ::
  (BeamFlow.BeamFlow m r) =>
  Id Account ->
  EntryStatus ->
  m [LedgerEntry]
findByAccountAndStatus accountId status = do
  entries <- getEntriesByAccount accountId
  pure $ filter (\e -> e.status == status) entries

findByAccountWithFilters ::
  (BeamFlow.BeamFlow m r) =>
  Id Account ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Maybe EntryStatus ->
  Maybe [Text] ->
  m [LedgerEntry]
findByAccountWithFilters accountId mbFrom mbTo mbMin mbMax mbStatus mbReferenceTypes = do
  entries <- getEntriesByAccount accountId
  pure $
    filter
      ( \e ->
          and
            [ maybe True (\from -> e.timestamp >= from) mbFrom,
              maybe True (\to -> e.timestamp <= to) mbTo,
              maybe True (\minAmt -> e.amount >= minAmt) mbMin,
              maybe True (\maxAmt -> e.amount <= maxAmt) mbMax,
              maybe True (\status -> e.status == status) mbStatus,
              maybe True (\refs -> e.referenceType `elem` refs) mbReferenceTypes
            ]
      )
      entries

-- | Newest-first (createdAt DESC) entries touching an account, with limit/offset
--   applied by the query itself. Callers must NOT slice the result themselves:
--   the plain findAll has no ORDER BY, so slicing it hands back an arbitrary
--   window of the account's history (physical row order in practice, i.e. the
--   oldest entries) and recent entries never surface on the first page.
findByAccountWithFiltersAndConcernedIndividual ::
  (BeamFlow.BeamFlow m r) =>
  Id Account ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe HighPrecMoney ->
  Maybe HighPrecMoney ->
  Maybe EntryStatus ->
  Maybe [Text] ->
  Maybe Text ->
  Maybe Int ->
  Maybe Int ->
  m [LedgerEntry]
findByAccountWithFiltersAndConcernedIndividual accountId mbFrom mbTo mbMin mbMax mbStatus mbReferenceTypes mbConcernedIndividualId mbLimit mbOffset =
  findAllWithOptionsKV
    [ Se.And $
        [ Se.Or
            [ Se.Is BeamLE.toAccountId $ Se.Eq (getId accountId),
              Se.Is BeamLE.fromAccountId $ Se.Eq (getId accountId)
            ]
        ]
          <> [Se.Is BeamLE.timestamp $ Se.GreaterThanOrEq from | Just from <- [mbFrom]]
          <> [Se.Is BeamLE.timestamp $ Se.LessThanOrEq to | Just to <- [mbTo]]
          <> [Se.Is BeamLE.amount $ Se.GreaterThanOrEq minAmt | Just minAmt <- [mbMin]]
          <> [Se.Is BeamLE.amount $ Se.LessThanOrEq maxAmt | Just maxAmt <- [mbMax]]
          <> [Se.Is BeamLE.status $ Se.Eq status | Just status <- [mbStatus]]
          <> [Se.Is BeamLE.referenceType $ Se.In refs | Just refs <- [mbReferenceTypes]]
          <> [Se.Is BeamLE.concernedIndividualId $ Se.Eq (Just cid) | Just cid <- [mbConcernedIndividualId]]
    ]
    (Se.Desc BeamLE.createdAt)
    mbLimit
    mbOffset

--------------------------------------------------------------------------------
-- AGGREGATIONS (Common operations domain needs)
--------------------------------------------------------------------------------

-- | Sum amounts for an account by status
sumByAccountAndStatus ::
  (BeamFlow.BeamFlow m r) =>
  Id Account ->
  EntryStatus ->
  m HighPrecMoney
sumByAccountAndStatus accountId status = do
  entries <- findByAccountAndStatus accountId status
  pure $ sum $ map (.amount) entries

-- | Count entries for an account by status
countByAccountAndStatus ::
  (BeamFlow.BeamFlow m r) =>
  Id Account ->
  EntryStatus ->
  m Int
countByAccountAndStatus accountId status = do
  entries <- findByAccountAndStatus accountId status
  pure $ length entries

--------------------------------------------------------------------------------
-- PAYOUT-SPECIFIC QUERIES (efficient DB-level filtering)
--------------------------------------------------------------------------------

-- | Find credit entries (toAccountId = accountId) after a given time.
--   Used for computing non-redeemable balance (recent credits that can't be paid out yet).
findCreditsByAccountAfterTime ::
  (BeamFlow.BeamFlow m r) =>
  Id Account ->
  UTCTime -> -- from (cutoff)
  UTCTime -> -- to (now)
  m [LedgerEntry]
findCreditsByAccountAfterTime accountId from to =
  findAllWithKV
    [ Se.And
        [ Se.Is BeamLE.toAccountId $ Se.Eq (getId accountId),
          Se.Is BeamLE.status $ Se.Eq SETTLED,
          Se.Or
            [ Se.And
                [ Se.Is BeamLE.timestamp $ Se.GreaterThanOrEq from,
                  Se.Is BeamLE.timestamp $ Se.LessThanOrEq to,
                  Se.Or
                    [ Se.Is BeamLE.settlementStatus $ Se.Eq (Just UNSETTLED),
                      Se.Is BeamLE.settlementStatus $ Se.Eq Nothing
                    ]
                ],
              Se.Is BeamLE.settlementStatus $ Se.Eq (Just EXTERNAL_PENDING)
            ]
        ]
    ]

-- | Find held-back entries (both credits and debits) for an account: unsettled entries after
--   the cut-off, plus EXTERNAL_PENDING entries of any age (awaiting external settlement).
--   Used for computing non-redeemable balance (net movement that can't be paid out yet).
findUnsettledByAccountAfterTime ::
  (BeamFlow.BeamFlow m r) =>
  Id Account ->
  UTCTime -> -- from (cutoff)
  UTCTime -> -- to (now)
  m [LedgerEntry]
findUnsettledByAccountAfterTime accountId from to =
  findAllWithKV
    [ Se.And
        [ Se.Or
            [ Se.Is BeamLE.toAccountId $ Se.Eq (getId accountId),
              Se.Is BeamLE.fromAccountId $ Se.Eq (getId accountId)
            ],
          Se.Is BeamLE.status $ Se.Eq SETTLED,
          Se.Or
            [ Se.And
                [ Se.Is BeamLE.timestamp $ Se.GreaterThanOrEq from,
                  Se.Is BeamLE.timestamp $ Se.LessThanOrEq to,
                  Se.Or
                    [ Se.Is BeamLE.settlementStatus $ Se.Eq (Just UNSETTLED),
                      Se.Is BeamLE.settlementStatus $ Se.Eq Nothing
                    ]
                ],
              Se.Is BeamLE.settlementStatus $ Se.Eq (Just EXTERNAL_PENDING)
            ]
        ]
    ]

-- | Find unsettled entries (both credits and debits) for an account before a given time.
--   Returns entries where settlementStatus = UNSETTLED OR settlementStatus IS NULL,
--   Used for collecting redeemable entry IDs for payout settlement.
findUnsettledByAccountBeforeTime ::
  (BeamFlow.BeamFlow m r) =>
  Id Account ->
  UTCTime -> -- before (cutoff)
  m [LedgerEntry]
findUnsettledByAccountBeforeTime accountId before =
  findAllWithKV
    [ Se.And
        [ Se.Or
            [ Se.Is BeamLE.toAccountId $ Se.Eq (getId accountId),
              Se.Is BeamLE.fromAccountId $ Se.Eq (getId accountId)
            ],
          Se.Is BeamLE.timestamp $ Se.LessThan before,
          Se.Is BeamLE.status $ Se.Eq SETTLED,
          Se.Or
            [ Se.Is BeamLE.settlementStatus $ Se.Eq (Just UNSETTLED),
              Se.Is BeamLE.settlementStatus $ Se.Eq Nothing
            ]
        ]
    ]

-- | Entries stamped with a settlementId (PayoutRequest id) while reserved or paid out.
findBySettlementId ::
  (BeamFlow.BeamFlow m r) =>
  Text ->
  m [LedgerEntry]
findBySettlementId settlementId =
  findAllWithKV [Se.Is BeamLE.settlementId $ Se.Eq (Just settlementId)]

-- | One page of a settlement's entries for a reference type, newest first. Filter,
--   sort and paging all at the DB — the per-settlement set is usually small, but
--   history reads must never rely on that.
findBySettlementIdWithOptions ::
  (BeamFlow.BeamFlow m r) =>
  Text -> -- reference type
  Text -> -- settlement id
  Maybe Int -> -- limit
  Maybe Int -> -- offset
  m [LedgerEntry]
findBySettlementIdWithOptions referenceType settlementId limit offset =
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is BeamLE.settlementId $ Se.Eq (Just settlementId),
          Se.Is BeamLE.referenceType $ Se.Eq referenceType
        ]
    ]
    (Se.Desc BeamLE.timestamp)
    limit
    offset

--------------------------------------------------------------------------------
-- PAYOUT ELIGIBILITY
--------------------------------------------------------------------------------

data PayoutEligibility = PayoutEligibility
  { walletBalance :: HighPrecMoney,
    nonRedeemableBalance :: HighPrecMoney,
    redeemableBalance :: HighPrecMoney,
    redeemableEntries :: [LedgerEntry]
  }

-- | Signed impact of an entry on the given account: +amount when it credits the
--   account (to side), -amount when it debits it (from side).
entryNetForAccount :: Id Account -> LedgerEntry -> HighPrecMoney
entryNetForAccount accountId e
  | e.toAccountId == accountId = e.amount
  | e.fromAccountId == accountId = negate e.amount
  | otherwise = 0

{- Note [Redeemable payout calculation]
Only entries *below* the payout cut-off are redeemable. Anything earned after
the cut-off must stay in the wallet to fund the next cycle, so we hold it back:

    nonRedeemable = max 0 (min walletBalance (creditsAboveCutOff - debitsAboveCutOff))
                  = max 0 (min walletBalance netAbove)
    payout        = max 0 (walletBalance - nonRedeemable)

Entries stamped EXTERNAL_PENDING (e.g. ride earnings whose fare the BAP collected
but has not yet settled to us) count as "above the cut-off" whatever their age,
and are never redeemable, until they move to UNSETTLED.

Each clamp matters: `max 0` so that post-cut-off deductions exceeding
post-cut-off earnings never *add* to the payout (Scenario 2); `min walletBalance`
so that debt carried across the cut-off cannot hold back more than the wallet
holds (Scenario 4), which keeps `payout + nonRedeemable == walletBalance` for
any non-negative balance (a negative balance reports 0 / 0).

Note this consumes only the *sums* above the cut-off, so it is path-independent:
the interleaving of debits and credits inside the post-cut-off window cannot
change the result (see Scenario 3, where the running balance dips negative).
It also never sums the entries below the cut-off: rows there that lack a
settlementStatus (e.g. payout debits posted before the hold model) would
otherwise net against fresh earnings. Those rows are only used to pick which
entries a payout stamps PAID_OUT.

Scenario 1 — cash commission on top, wallet stays positive
----------------------------------------------------------
  nonRedeemable = max 0 (min 150 (200 - 150)) = 50
  payout        = max 0 (150 - 50)            = 100      (expected 100)
  wallet = 150

  above cut-off:
    debits   Online Ride 3  charge + commission   50
             Online Ride 4  charge + commission   50
             Cash   Ride 5  charge + commission   50 -> 150
    credits  Online Ride 3                       100
             Online Ride 4                       100   -> 200
    net                                                 +50   (held back)

  --- payout cut-off ---

    debits   Online Ride 1  charge + commission   50
             Online Ride 2  charge + commission   50   -> 100
    credits  Online Ride 1                       100
             Online Ride 2                       100   -> 200
    net                                                +100   (redeemable)

Scenario 2 — cash commissions exceed online earnings, netAbove negative
------------------------------------------------------------------------
  nonRedeemable = max 0 (min 50 (200 - 250)) = 0
  payout        = max 0 (50 - 0)             = 50        (expected 50)
  wallet = 50

  above cut-off:
    debits   Online Ride 3  charge + commission   50
             Online Ride 4  charge + commission   50
             Cash   Ride 5  charge + commission   50
             Cash   Ride 6  charge + commission   50
             Cash   Ride 7  charge + commission   50   -> 250
    credits  Online Ride 3                       100
             Online Ride 4                       100   -> 200
    net                                                 -50   (clamped to 0,
                                                               already eaten
                                                               into wallet)

  --- payout cut-off ---

    debits   Online Ride 1  charge + commission   50
             Online Ride 2  charge + commission   50   -> 100
    credits  Online Ride 1                       100
             Online Ride 2                       100   -> 200
    net                                                +100

Scenario 3 — cash commissions land first, wallet dips negative, then recovers
------------------------------------------------------------------------------
  nonRedeemable = max 0 (min 150 (400 - 350)) = 50
  payout        = max 0 (150 - 50)            = 100      (expected 100)
  wallet = 150

  above cut-off (running balance shown, starting from 100 below the cut-off):
    debits   Cash   Ride 3  charge + commission   50   ->   50
             Cash   Ride 4  charge + commission   50   ->    0
             Cash   Ride 5  charge + commission   50   ->  -50  NEGATIVE
             Online Ride 6  charge + commission   50
             Online Ride 7  charge + commission   50
             Online Ride 8  charge + commission   50
             Online Ride 9  charge + commission   50   -> 350
    credits  Online Ride 6                       100   ->    0
             Online Ride 7                       100   ->   50
             Online Ride 8                       100   ->  100
             Online Ride 9                       100   ->  150
                                                       -> 400
    net                                                 +50   (held back)

  --- payout cut-off ---

    debits   Online Ride 1  charge + commission   50
             Online Ride 2  charge + commission   50   -> 100
    credits  Online Ride 1                       100
             Online Ride 2                       100   -> 200
    net                                                +100

  The transient -50 never reaches the formula: it sees only the totals
  (350 debits / 400 credits), so Scenario 3 and Scenario 1 agree.

Scenario 4 — debt carried across the cut-off
---------------------------------------------
  Cash commissions charged *before* the cut-off leave the driver closing the
  previous cycle owing 50. There is nothing redeemable, but the wallet is
  positive because post-cut-off online rides funded it.

  nonRedeemable = max 0 (min 50 (200 - 100)) = 50
  payout        = max 0 (50 - 50)            = 0         (expected 0)
  wallet = 50

  above cut-off:
    debits   Online Ride 3  charge + commission   50
             Online Ride 4  charge + commission   50   -> 100
    credits  Online Ride 3                       100
             Online Ride 4                       100   -> 200
    net                                                +100   (held back)

  --- payout cut-off ---

    debits   Online Ride 1  charge + commission   50
             Online Ride 2  charge + commission   50
             Cash   Ride A  charge + commission   50
             Cash   Ride B  charge + commission   50
             Cash   Ride C  charge + commission   50   -> 250
    credits  Online Ride 1                       100
             Online Ride 2                       100   -> 200
    net                                                 -50   (debt, NOT
                                                               redeemable)

  Without `min walletBalance` the hold-back would be reported as 100 against a
  wallet of 50; with it the whole 50 is held back, the payout is 0, and the
  post-cut-off earnings become payable next cycle once they have absorbed the
  debt.

Always-redeemable entries
-------------------------
'getPayoutEligibilityDataWith' takes reference types that skip the hold: their
unsettled entries above the cut-off are left out of netAbove and are paid out
with the entries below it. This is for credits that are not earnings, such as a
refund, so there is nothing to hold back for the next cycle.
-}

-- | Payout eligibility for one wallet account, see Note [Redeemable payout calculation].
--   PROCESSING entries (in-flight payout holds and their reservations) are excluded by the
--   unsettled queries, and PAID_OUT entries never come back, so a payout in flight or already
--   settled cannot be counted again.
getPayoutEligibilityData ::
  (BeamFlow.BeamFlow m r) =>
  Id Account ->
  HighPrecMoney -> -- current wallet balance
  UTCTime -> -- payout cutoff time
  UTCTime -> -- current time (upper bound)
  m PayoutEligibility
getPayoutEligibilityData = getPayoutEligibilityDataWith []

-- | 'getPayoutEligibilityData' where entries with one of the given reference types are never held
--   back by the cut-off: one posted after it is redeemable straight away, and goes into the entries
--   the payout stamps PAID_OUT.
getPayoutEligibilityDataWith ::
  (BeamFlow.BeamFlow m r) =>
  [Text] -> -- reference types that are redeemable as soon as they are posted
  Id Account ->
  HighPrecMoney -> -- current wallet balance
  UTCTime -> -- payout cutoff time
  UTCTime -> -- current time (upper bound)
  m PayoutEligibility
getPayoutEligibilityDataWith = payoutEligibility True

-- | The amounts of 'getPayoutEligibilityDataWith' without the covered-entry list:
--   'redeemableEntries' is always empty. The entries before the cut-off are the only
--   unbounded read (a wallet that never pays out keeps them all), and they feed nothing
--   but that list: 'nonRedeemableBalance' and 'redeemableBalance' come from the entries
--   after the cut-off alone. Use this where only the numbers are needed.
getPayoutEligibilityAmountsWith ::
  (BeamFlow.BeamFlow m r) =>
  [Text] ->
  Id Account ->
  HighPrecMoney ->
  UTCTime ->
  UTCTime ->
  m PayoutEligibility
getPayoutEligibilityAmountsWith = payoutEligibility False

payoutEligibility ::
  (BeamFlow.BeamFlow m r) =>
  Bool -> -- also load the entries a payout would cover
  [Text] ->
  Id Account ->
  HighPrecMoney ->
  UTCTime ->
  UTCTime ->
  m PayoutEligibility
payoutEligibility withEntries alwaysRedeemableRefs accountId walletBalance cutoff now = do
  unsettledAbove <- findUnsettledByAccountAfterTime accountId cutoff now
  redeemableBelow <- if withEntries then findUnsettledByAccountBeforeTime accountId cutoff else pure []
  let (redeemableAbove, heldAbove) = partition (\e -> e.referenceType `elem` alwaysRedeemableRefs || (entryNetForAccount accountId e < 0 && e.settlementStatus /= Just EXTERNAL_PENDING)) unsettledAbove
      netAbove = sum (map (entryNetForAccount accountId) heldAbove)
      nonRedeemableBalance = max 0 (min walletBalance netAbove)
  pure
    PayoutEligibility
      { walletBalance,
        nonRedeemableBalance,
        redeemableBalance = max 0 (walletBalance - nonRedeemableBalance),
        redeemableEntries = if withEntries then redeemableBelow <> redeemableAbove else []
      }

--------------------------------------------------------------------------------
-- SETTLEMENT (Mark entries as paid out)
--------------------------------------------------------------------------------

-- | Mark a batch of ledger entries as paid out.
-- Uses a single batch UPDATE query for performance.
-- Used by the wallet payout webhook handler after a successful disbursement.
markEntriesAsPaidOut ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  [Id LedgerEntry] -> -- Entry IDs to mark
  Text -> -- Settlement ID (PayoutRequest ID)
  m ()
markEntriesAsPaidOut [] _ = pure ()
markEntriesAsPaidOut entryIds payoutRequestId = do
  actorInfo <- asks (.actorInfo)
  beforeEntries <- QLedgerExtra.findByIds entryIds
  now <- getCurrentTime
  updateWithKV
    [ Se.Set BeamLE.settlementStatus (Just PAID_OUT),
      Se.Set BeamLE.settlementId (Just payoutRequestId),
      Se.Set BeamLE.settlementTimestamp (Just now),
      Se.Set BeamLE.updatedAt now
    ]
    [Se.Is BeamLE.id $ Se.In (map (.getId) entryIds)]
  auditBatchSettlementUpdates actorInfo StatusChanged beforeEntries

-- | Mark entries as PAID_OUT without a settlementId: legs that move money rather than
--   accrue it (payout holds, settlements, reversals, airport cash withdrawals), so they are
--   never counted as unsettled or picked up by a later payout.
markEntriesAsClaimed ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  [Id LedgerEntry] ->
  m ()
markEntriesAsClaimed [] = pure ()
markEntriesAsClaimed entryIds = do
  actorInfo <- asks (.actorInfo)
  beforeEntries <- QLedgerExtra.findByIds entryIds
  now <- getCurrentTime
  updateWithKV
    [ Se.Set BeamLE.settlementStatus (Just PAID_OUT),
      Se.Set BeamLE.settlementTimestamp (Just now),
      Se.Set BeamLE.updatedAt now
    ]
    [Se.Is BeamLE.id $ Se.In (map (.getId) entryIds)]
  auditBatchSettlementUpdates actorInfo StatusChanged beforeEntries

-- | Mark entries as FORFEITED: money that is no longer owed and must never be paid out
--   (an offer cashback past its redeem deadline, after its reversal is posted). Only flips
--   entries that are still UNSETTLED / NULL, so an in-flight or paid-out entry is never touched.
markEntriesAsForfeited ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  [Id LedgerEntry] ->
  Text -> -- settlement id (what forfeited it)
  m ()
markEntriesAsForfeited [] _ = pure ()
markEntriesAsForfeited entryIds settlementId = do
  actorInfo <- asks (.actorInfo)
  beforeEntries <- QLedgerExtra.findByIds entryIds
  now <- getCurrentTime
  updateWithKV
    [ Se.Set BeamLE.settlementStatus (Just FORFEITED),
      Se.Set BeamLE.settlementId (Just settlementId),
      Se.Set BeamLE.settlementTimestamp (Just now),
      Se.Set BeamLE.updatedAt now
    ]
    [ Se.And
        [ Se.Is BeamLE.id $ Se.In (map (.getId) entryIds),
          Se.Or
            [ Se.Is BeamLE.settlementStatus $ Se.Eq Nothing,
              Se.Is BeamLE.settlementStatus $ Se.Eq (Just UNSETTLED)
            ]
        ]
    ]
  auditBatchSettlementUpdates actorInfo StatusChanged beforeEntries

cashbackForfeitReason :: Text
cashbackForfeitReason = "OFFER_CASHBACK_EXPIRED"

-- | Forfeit a posted cashback leg: a reversal born FORFEITED (so no payout nets it), then mark
--   the leg. Safe to repeat.
forfeitEntry ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  LedgerEntry ->
  m (Either FinanceError ())
forfeitEntry entry = do
  let settlementId = "cashback-expiry:" <> entry.referenceId
  createReversalWith entry.id cashbackForfeitReason (Just (FORFEITED, settlementId)) >>= \case
    Left err -> pure (Left err)
    Right reversal -> Right <$> markEntriesAsForfeited [entry.id, reversal.id] settlementId

-- | Release a failed payout's entries to UNSETTLED, then forfeit cashback legs past their redeem
--   deadline: no payout sends them, and the expiry job may have stopped checking.
releaseFailedPayoutEntries ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  [Id LedgerEntry] ->
  m ()
releaseFailedPayoutEntries [] = pure ()
releaseFailedPayoutEntries entryIds = do
  markEntriesAsUnsettled entryIds
  now <- getCurrentTime
  entries <- QLedgerExtra.findByIds entryIds
  forM_ (filter (isPastRedeemDeadline now) entries) $ \entry ->
    forfeitEntry entry >>= \case
      Left err -> logError $ "Could not forfeit expired cashback entry " <> entry.id.getId <> " after a failed payout: " <> show err
      Right () -> logInfo $ "Forfeited expired cashback entry " <> entry.id.getId <> " after a failed payout"
  where
    isPastRedeemDeadline now entry =
      entry.status == SETTLED
        && entry.settlementStatus == Just UNSETTLED
        && isNothing entry.reversalOf
        && maybe False (<= now) (entry.metadataV2 >>= (.cashbackRedeemBy))

-- | Merge metadata into an entry: fields set in the given metadata win, the rest are kept.
--   Writes only the metadata column, so a concurrent payout reservation is not overwritten.
mergeEntryMetadata ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  Id LedgerEntry ->
  LedgerEntryMetadata ->
  m ()
mergeEntryMetadata entryId metadata = do
  actorInfo <- asks (.actorInfo)
  mbEntry <- QLedger.findById entryId
  forM_ mbEntry $ \entry -> do
    let mergedMetadata = mergeMaybeLedgerEntryMetadata (Just metadata) entry.metadataV2
    when (mergedMetadata /= entry.metadataV2) $ do
      now <- getCurrentTime
      updateWithKV
        [ Se.Set BeamLE.metadataV2 (Aeson.toJSON <$> mergedMetadata),
          Se.Set BeamLE.updatedBy (Just actorInfo.actorType),
          Se.Set BeamLE.updatedById actorInfo.actorId,
          Se.Set BeamLE.updatedAt now
        ]
        [Se.Is BeamLE.id $ Se.Eq entryId.getId]
      mbAfter <- QLedger.findById entryId
      forM_ mbAfter $ \after -> auditLedgerUpdate actorInfo Updated entry after

-- | Reserve a batch of ledger entries for an in-flight payout.
--   Sets settlementStatus = PROCESSING (so subsequent eligibility queries
--   skip them) and stamps the optional settlementId. Only flips entries
--   that are still UNSETTLED / NULL — already-PAID_OUT or already-PROCESSING
--   entries are left untouched.
markEntriesAsProcessing ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  [Id LedgerEntry] ->
  Maybe Text -> -- optional settlementId (PayoutRequest id once known)
  m ()
markEntriesAsProcessing [] _ = pure ()
markEntriesAsProcessing entryIds mbSettlementId = do
  actorInfo <- asks (.actorInfo)
  beforeEntries <- QLedgerExtra.findByIds entryIds
  now <- getCurrentTime
  updateWithKV
    ( [ Se.Set BeamLE.settlementStatus (Just PROCESSING),
        Se.Set BeamLE.settlementTimestamp (Just now),
        Se.Set BeamLE.updatedAt now
      ]
        <> maybe [] (\sid -> [Se.Set BeamLE.settlementId (Just sid)]) mbSettlementId
    )
    [ Se.And
        [ Se.Is BeamLE.id $ Se.In (map (.getId) entryIds),
          Se.Or
            [ Se.Is BeamLE.settlementStatus $ Se.Eq Nothing,
              Se.Is BeamLE.settlementStatus $ Se.Eq (Just UNSETTLED),
              -- already-PROCESSING entries are allowed so callers can
              -- idempotently stamp the PayoutRequest id once it's known.
              Se.Is BeamLE.settlementStatus $ Se.Eq (Just PROCESSING)
            ]
        ]
    ]
  auditBatchSettlementUpdates actorInfo StatusChanged beforeEntries

-- | Revert a batch of PROCESSING ledger entries back to UNSETTLED.
--   Used when a payout submission fails (sync or via webhook) to release
--   the reservation so the entries become eligible again.
--   Only flips PROCESSING entries — PAID_OUT entries are not touched.
markEntriesAsUnsettled ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  [Id LedgerEntry] ->
  m ()
markEntriesAsUnsettled [] = pure ()
markEntriesAsUnsettled entryIds = do
  actorInfo <- asks (.actorInfo)
  beforeEntries <- QLedgerExtra.findByIds entryIds
  now <- getCurrentTime
  updateWithKV
    [ Se.Set BeamLE.settlementStatus (Just UNSETTLED),
      Se.Set BeamLE.settlementId Nothing,
      Se.Set BeamLE.settlementTimestamp Nothing,
      Se.Set BeamLE.updatedAt now
    ]
    [ Se.And
        [ Se.Is BeamLE.id $ Se.In (map (.getId) entryIds),
          Se.Or
            [ Se.Is BeamLE.settlementStatus $ Se.Eq (Just PROCESSING),
              Se.Is BeamLE.settlementStatus $ Se.Eq Nothing
            ]
        ]
    ]
  auditBatchSettlementUpdates actorInfo StatusChanged beforeEntries

-- | Release entries held as EXTERNAL_PENDING once the counterparty has confirmed settlement
--   (e.g. the RSF collector ACKed an order reported 01 Paid). First settles the PENDING legs held
--   the same way (the BuyerAsset receivable: the counterparty has now paid), then flips the
--   SETTLED entries of the given references to UNSETTLED, so they leave the non-redeemable
--   hold-back and become redeemable by their timestamp, see Note [Redeemable payout calculation].
releaseExternalPendingByReferenceIds ::
  (BeamFlow.BeamFlow m r, HasActorInfo m r) =>
  Text -> -- merchant id: only this merchant's entries are released
  [Text] -> -- reference ids (booking ids)
  m ()
releaseExternalPendingByReferenceIds _ [] = pure ()
releaseExternalPendingByReferenceIds merchantId referenceIds = do
  actorInfo <- asks (.actorInfo)
  heldEntries <-
    findAllWithKV
      [ Se.And
          [ Se.Is BeamLE.merchantId $ Se.Eq merchantId,
            Se.Is BeamLE.referenceId $ Se.In referenceIds,
            Se.Is BeamLE.status $ Se.In [PENDING, SETTLED],
            Se.Is BeamLE.settlementStatus $ Se.Eq (Just EXTERNAL_PENDING)
          ]
      ]
  unless (null heldEntries) $ do
    forM_ (filter ((== PENDING) . (.status)) heldEntries) $ \leg -> settleEntry leg.id
    now <- getCurrentTime
    updateWithKV
      [ Se.Set BeamLE.settlementStatus (Just UNSETTLED),
        Se.Set BeamLE.updatedAt now
      ]
      [Se.Is BeamLE.id $ Se.In (map (.id.getId) heldEntries)]
    auditBatchSettlementUpdates actorInfo StatusChanged heldEntries
