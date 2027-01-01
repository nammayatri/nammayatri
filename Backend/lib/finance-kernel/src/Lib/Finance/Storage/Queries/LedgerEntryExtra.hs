module Lib.Finance.Storage.Queries.LedgerEntryExtra where

import Data.List (nub)
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney)
import qualified Kernel.Types.Id
import qualified Lib.Finance.Domain.Types.Account
import qualified Lib.Finance.Domain.Types.LedgerEntry as Domain
import qualified Lib.Finance.Storage.Beam.BeamFlow
import qualified Lib.Finance.Storage.Beam.LedgerEntry as Beam
import qualified Lib.Finance.Storage.Queries.Account as QAccount
import Lib.Finance.Storage.Queries.LedgerEntry ()
import qualified Sequelize as Se

-- | Redis first: Postgres is read only for the entries with no row in Redis. id is the primary key.
findByIds ::
  (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) =>
  [Kernel.Types.Id.Id Domain.LedgerEntry] ->
  m [Domain.LedgerEntry]
findByIds [] = pure []
findByIds entryIds =
  findAllWithKVInBatch (clauseFor ids) Beam.id ids clauseFor
  where
    ids = map Kernel.Types.Id.getId entryIds
    clauseFor idTexts = [Se.Is Beam.id $ Se.In idTexts]

-- | Live ledger holds against an account: PENDING entries debiting it, EXCLUDING legs
--   whose counterpart is a GOVERNMENT account. A pending tax accrual (e.g. TDS on a
--   not-yet-collected cancellation fee) deducts from a pending INFLOW by construction
--   — never from the existing balance — so counting it as a hold double-penalizes.
--   Real holds (statutory, booking-deposit, prepaid) all point at platform-side
--   accounts and sum unchanged.
sumPendingByFromAccount ::
  (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Kernel.Types.Id.Id Lib.Finance.Domain.Types.Account.Account ->
  m HighPrecMoney
sumPendingByFromAccount accountId = do
  entries <-
    findAllWithKV
      [ Se.And
          [ Se.Is Beam.fromAccountId $ Se.Eq (Kernel.Types.Id.getId accountId),
            Se.Is Beam.status $ Se.Eq Domain.PENDING
          ]
      ]
  let toAccountIds = nub (map (.toAccountId) entries)
  govIds <- flip filterM toAccountIds $ \toAccId -> do
    mbTo <- QAccount.findById toAccId
    pure $ case mbTo >>= (.counterpartyType) of
      Just Lib.Finance.Domain.Types.Account.GOVERNMENT_DIRECT -> True
      Just Lib.Finance.Domain.Types.Account.GOVERNMENT_INDIRECT -> True
      _ -> False
  pure $ sum [e.amount | e <- entries, e.toAccountId `notElem` govIds]

-- | PENDING entries crediting an account, of the given reference types.
findPendingToAccountByReferenceTypes ::
  (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Kernel.Types.Id.Id Lib.Finance.Domain.Types.Account.Account ->
  [Text] ->
  m [Domain.LedgerEntry]
findPendingToAccountByReferenceTypes _ [] = pure []
findPendingToAccountByReferenceTypes accountId referenceTypes =
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.toAccountId $ Se.Eq (Kernel.Types.Id.getId accountId),
          Se.Is Beam.status $ Se.Eq Domain.PENDING,
          Se.Is Beam.referenceType $ Se.In referenceTypes
        ]
    ]

-- | Every ledger entry under one reference id, whatever its reference type.
findByReferenceId ::
  (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Text ->
  m [Domain.LedgerEntry]
findByReferenceId referenceId =
  findAllWithKV [Se.Is Beam.referenceId $ Se.Eq referenceId]

-- | Find ledger entries by reference type (IN list) and reference ID
findByReferenceIn ::
  (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) =>
  [Text] ->
  Text ->
  m ([Domain.LedgerEntry])
findByReferenceIn referenceTypes referenceId =
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.referenceType $ Se.In referenceTypes,
          Se.Is Beam.referenceId $ Se.Eq referenceId
        ]
    ]

-- | Bulk shape used by the reconciliation framework: many reference types AND
--   many reference ids. Single indexed query — replaces per-id
--   'findByReferenceIn' loops in every ledger-touching recipe.
findByReferenceTypesAndReferenceIds ::
  (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) =>
  [Text] -> -- reference types
  [Text] -> -- reference ids
  m [Domain.LedgerEntry]
findByReferenceTypesAndReferenceIds _ [] = pure []
findByReferenceTypesAndReferenceIds [] _ = pure []
findByReferenceTypesAndReferenceIds referenceTypes referenceIds =
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.referenceType $ Se.In referenceTypes,
          Se.Is Beam.referenceId $ Se.In referenceIds
        ]
    ]

findByReferenceTypesAndDateRange ::
  (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) =>
  [Text] ->
  Text ->
  UTCTime ->
  UTCTime ->
  m [Domain.LedgerEntry]
findByReferenceTypesAndDateRange referenceTypes merchantOperatingCityId startTime endTime =
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.referenceType $ Se.In referenceTypes,
          Se.Is Beam.merchantOperatingCityId $ Se.Eq merchantOperatingCityId,
          Se.Is Beam.timestamp $ Se.GreaterThanOrEq startTime,
          Se.Is Beam.timestamp $ Se.LessThanOrEq endTime
        ]
    ]

findSettledByReferenceTypeAndDateRange ::
  (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Text ->
  Text ->
  UTCTime ->
  UTCTime ->
  Maybe Int -> -- limit
  Maybe Int -> -- offset
  m [Domain.LedgerEntry]
findSettledByReferenceTypeAndDateRange referenceType merchantOperatingCityId startTime endTime limit offset =
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is Beam.referenceType $ Se.Eq referenceType,
          Se.Is Beam.merchantOperatingCityId $ Se.Eq merchantOperatingCityId,
          Se.Is Beam.status $ Se.Eq Domain.SETTLED,
          Se.Is Beam.timestamp $ Se.GreaterThanOrEq startTime,
          Se.Is Beam.timestamp $ Se.LessThanOrEq endTime,
          Se.Is Beam.reversalOf $ Se.Eq Nothing
        ]
    ]
    (Se.Desc Beam.timestamp)
    limit
    offset

-- | Find ALL ledger entries by referenceId (no referenceType filter)
findAllByReferenceId ::
  (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Text ->
  m ([Domain.LedgerEntry])
findAllByReferenceId refId =
  findAllWithKV [Se.Is Beam.referenceId $ Se.Eq refId]

findLatestByAccount ::
  (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Kernel.Types.Id.Id Lib.Finance.Domain.Types.Account.Account ->
  m (Maybe Domain.LedgerEntry)
findLatestByAccount accountId =
  findAllWithOptionsKV
    [ Se.And
        [ Se.Or
            [ Se.Is Beam.toAccountId $ Se.Eq (Kernel.Types.Id.getId accountId),
              Se.Is Beam.fromAccountId $ Se.Eq (Kernel.Types.Id.getId accountId)
            ]
        ]
    ]
    (Se.Desc Beam.createdAt)
    (Just 1)
    (Just 0)
    <&> listToMaybe

findByAccountsWithOptions ::
  (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) =>
  [Kernel.Types.Id.Id Lib.Finance.Domain.Types.Account.Account] ->
  [Text] -> -- referenceTypes filter (empty list = no filter)
  Maybe UTCTime -> -- from
  Maybe UTCTime -> -- to
  Maybe Int -> -- limit
  Maybe Int -> -- offset
  m [Domain.LedgerEntry]
findByAccountsWithOptions accountIds referenceTypes mbFrom mbTo limit offset =
  findByAccountsWithConcernedIndividual accountIds referenceTypes mbFrom mbTo limit offset Nothing

-- | Variant of 'findByAccountsWithOptions' that also filters by
--   'concernedIndividualId' when supplied. Used by fleet-driver views where
--   the wallet account is owned by the fleet but each driver should only see
--   their own activity.
findByAccountsWithConcernedIndividual ::
  (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) =>
  [Kernel.Types.Id.Id Lib.Finance.Domain.Types.Account.Account] ->
  [Text] -> -- referenceTypes filter (empty list = no filter)
  Maybe UTCTime -> -- from
  Maybe UTCTime -> -- to
  Maybe Int -> -- limit
  Maybe Int -> -- offset
  Maybe Text -> -- concernedIndividualId
  m [Domain.LedgerEntry]
findByAccountsWithConcernedIndividual accountIds referenceTypes mbFrom mbTo limit offset mbConcernedIndividualId = do
  let accountIdTexts = map Kernel.Types.Id.getId accountIds
  findAllWithOptionsKV
    [ Se.And
        ( [ Se.Or
              [ Se.Is Beam.toAccountId $ Se.In accountIdTexts,
                Se.Is Beam.fromAccountId $ Se.In accountIdTexts
              ]
          ]
            <> [Se.Is Beam.referenceType $ Se.In referenceTypes | not (null referenceTypes)]
            <> [Se.Is Beam.timestamp $ Se.GreaterThanOrEq (fromJust mbFrom) | isJust mbFrom]
            <> [Se.Is Beam.timestamp $ Se.LessThanOrEq (fromJust mbTo) | isJust mbTo]
            <> [Se.Is Beam.concernedIndividualId $ Se.Eq mbConcernedIndividualId | isJust mbConcernedIndividualId]
        )
    ]
    (Se.Desc Beam.timestamp)
    limit
    offset

-- | SETTLED entries of the accounts settled in [from, to]: by settledAt, else (created settled) by timestamp.
findSettledByAccountsInRange ::
  (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) =>
  [Kernel.Types.Id.Id Lib.Finance.Domain.Types.Account.Account] ->
  UTCTime -> -- from
  UTCTime -> -- to
  Maybe Int -> -- limit
  Maybe Int -> -- offset
  m [Domain.LedgerEntry]
findSettledByAccountsInRange accountIds from to = do
  let ids = map Kernel.Types.Id.getId accountIds
  findAllWithOptionsKV
    [ Se.And
        [ Se.Or [Se.Is Beam.toAccountId $ Se.In ids, Se.Is Beam.fromAccountId $ Se.In ids],
          Se.Is Beam.status $ Se.Eq Domain.SETTLED,
          Se.Or
            [ Se.And [Se.Is Beam.settledAt $ Se.GreaterThanOrEq (Just from), Se.Is Beam.settledAt $ Se.LessThanOrEq (Just to)],
              Se.And [Se.Is Beam.settledAt $ Se.Eq Nothing, Se.Is Beam.timestamp $ Se.GreaterThanOrEq from, Se.Is Beam.timestamp $ Se.LessThanOrEq to]
            ]
        ]
    ]
    (Se.Desc Beam.timestamp)

findSettledByAccountAfter ::
  (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Kernel.Types.Id.Id Lib.Finance.Domain.Types.Account.Account ->
  UTCTime ->
  m [Domain.LedgerEntry]
findSettledByAccountAfter accountId afterTime =
  findAllWithKV
    [ Se.And
        [ Se.Or
            [ Se.Is Beam.toAccountId $ Se.Eq (Kernel.Types.Id.getId accountId),
              Se.Is Beam.fromAccountId $ Se.Eq (Kernel.Types.Id.getId accountId)
            ],
          Se.Is Beam.status $ Se.Eq Domain.SETTLED,
          Se.Is Beam.timestamp $ Se.GreaterThan afterTime
        ]
    ]
