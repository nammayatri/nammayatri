{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Lib.Finance.Storage.Queries.Account where

import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Common
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Lib.Finance.Domain.Types.Account
import qualified Lib.Finance.Storage.Beam.Account as Beam
import qualified Lib.Finance.Storage.Beam.BeamFlow
import qualified Sequelize as Se

create :: (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) => Lib.Finance.Domain.Types.Account.Account -> m ()
create = createWithKV

createMany :: (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) => [Lib.Finance.Domain.Types.Account.Account] -> m ()
createMany = traverse_ create

findAllByCounterpartyIdsAndType ::
  (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) =>
  [Kernel.Prelude.Maybe Kernel.Prelude.Text] ->
  Kernel.Prelude.Maybe Lib.Finance.Domain.Types.Account.CounterpartyType ->
  Lib.Finance.Domain.Types.Account.AccountType ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  m [Lib.Finance.Domain.Types.Account.Account]
findAllByCounterpartyIdsAndType counterpartyId counterpartyType accountType subLedger = do
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.counterpartyId $ Se.In counterpartyId,
          Se.Is Beam.counterpartyType $ Se.Eq counterpartyType,
          Se.Is Beam.accountType $ Se.Eq accountType,
          Se.Is Beam.subLedger $ Se.Eq subLedger
        ]
    ]

findByCounterpartyAndTypeAndSubLedger ::
  (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Kernel.Prelude.Maybe Lib.Finance.Domain.Types.Account.CounterpartyType ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Lib.Finance.Domain.Types.Account.AccountType ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  m (Maybe Lib.Finance.Domain.Types.Account.Account)
findByCounterpartyAndTypeAndSubLedger counterpartyType counterpartyId accountType subLedger = do
  findOneWithKV
    [ Se.And
        [ Se.Is Beam.counterpartyType $ Se.Eq counterpartyType,
          Se.Is Beam.counterpartyId $ Se.Eq counterpartyId,
          Se.Is Beam.accountType $ Se.Eq accountType,
          Se.Is Beam.subLedger $ Se.Eq subLedger
        ]
    ]

findById :: (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) => Kernel.Types.Id.Id Lib.Finance.Domain.Types.Account.Account -> m (Maybe Lib.Finance.Domain.Types.Account.Account)
findById id = do findOneWithKV [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findByMerchantCounterpartyAndTypeAndSubLedger ::
  (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Lib.Finance.Domain.Types.Account.CounterpartyType ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Lib.Finance.Domain.Types.Account.AccountType ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  m (Maybe Lib.Finance.Domain.Types.Account.Account)
findByMerchantCounterpartyAndTypeAndSubLedger merchantId counterpartyType counterpartyId accountType subLedger = do
  findOneWithKV
    [ Se.And
        [ Se.Is Beam.merchantId $ Se.Eq merchantId,
          Se.Is Beam.counterpartyType $ Se.Eq counterpartyType,
          Se.Is Beam.counterpartyId $ Se.Eq counterpartyId,
          Se.Is Beam.accountType $ Se.Eq accountType,
          Se.Is Beam.subLedger $ Se.Eq subLedger
        ]
    ]

updateBalance :: (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) => Kernel.Types.Common.HighPrecMoney -> Kernel.Types.Id.Id Lib.Finance.Domain.Types.Account.Account -> m ()
updateBalance balance id = do _now <- getCurrentTime; updateWithKV [Se.Set Beam.balance balance, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateStatus :: (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) => Lib.Finance.Domain.Types.Account.AccountStatus -> Kernel.Types.Id.Id Lib.Finance.Domain.Types.Account.Account -> m ()
updateStatus status id = do _now <- getCurrentTime; updateWithKV [Se.Set Beam.status status, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findByPrimaryKey :: (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) => Kernel.Types.Id.Id Lib.Finance.Domain.Types.Account.Account -> m (Maybe Lib.Finance.Domain.Types.Account.Account)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) => Lib.Finance.Domain.Types.Account.Account -> m ()
updateByPrimaryKey (Lib.Finance.Domain.Types.Account.Account {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.accountType accountType,
      Se.Set Beam.balance balance,
      Se.Set Beam.counterpartyId counterpartyId,
      Se.Set Beam.counterpartyType counterpartyType,
      Se.Set Beam.currency currency,
      Se.Set Beam.description description,
      Se.Set Beam.merchantId merchantId,
      Se.Set Beam.merchantOperatingCityId merchantOperatingCityId,
      Se.Set Beam.status status,
      Se.Set Beam.subLedger subLedger,
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

instance FromTType' Beam.Account Lib.Finance.Domain.Types.Account.Account where
  fromTType' (Beam.AccountT {..}) = do
    pure $
      Just
        Lib.Finance.Domain.Types.Account.Account
          { accountType = accountType,
            balance = balance,
            counterpartyId = counterpartyId,
            counterpartyType = counterpartyType,
            createdAt = createdAt,
            currency = currency,
            description = description,
            id = Kernel.Types.Id.Id id,
            merchantId = merchantId,
            merchantOperatingCityId = merchantOperatingCityId,
            status = status,
            subLedger = subLedger,
            updatedAt = updatedAt
          }

instance ToTType' Beam.Account Lib.Finance.Domain.Types.Account.Account where
  toTType' (Lib.Finance.Domain.Types.Account.Account {..}) = do
    Beam.AccountT
      { Beam.accountType = accountType,
        Beam.balance = balance,
        Beam.counterpartyId = counterpartyId,
        Beam.counterpartyType = counterpartyType,
        Beam.createdAt = createdAt,
        Beam.currency = currency,
        Beam.description = description,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.merchantId = merchantId,
        Beam.merchantOperatingCityId = merchantOperatingCityId,
        Beam.status = status,
        Beam.subLedger = subLedger,
        Beam.updatedAt = updatedAt
      }
