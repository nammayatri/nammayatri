{-# OPTIONS_GHC -Wno-orphans #-}

module Lib.Finance.Storage.Queries.PgPayoutSettlementReportExtra where

import Kernel.Beam.Functions
import Kernel.Prelude
import qualified Lib.Finance.Domain.Types.PgPayoutSettlementReport as Domain
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Finance.Storage.Beam.PgPayoutSettlementReport as Beam
import Lib.Finance.Storage.Queries.OrphanInstances.PgPayoutSettlementReport ()
import qualified Sequelize as Se

findByPayoutRequestIds ::
  (BeamFlow m r) =>
  [Text] -> -- payoutRequestIds
  m [Domain.PgPayoutSettlementReport]
findByPayoutRequestIds payoutRequestIds =
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.payoutRequestId $ Se.In (map Just payoutRequestIds),
          Se.Is Beam.txnStatus $ Se.Eq Domain.SUCCESS
        ]
    ]

-- | Bulk fetch payout settlement reports by primary key. Used by
--   'PrepaidPgPayoutVsPayoutRequest' via the B2 sweep's
--   'fetchSourcesByIds' — no status filter because the sweep is
--   re-hydrating a previously-classified row, not filtering ingest.
findByIds ::
  (BeamFlow m r) =>
  [Text] ->
  m [Domain.PgPayoutSettlementReport]
findByIds [] = pure []
findByIds ids = findAllWithKV [Se.Is Beam.id $ Se.In ids]

findByTxnDateRangeAndStatus ::
  (BeamFlow m r) =>
  Text -> -- merchantId
  Text -> -- merchantOperatingCityId
  UTCTime -> -- startTime
  UTCTime -> -- endTime
  m [Domain.PgPayoutSettlementReport]
findByTxnDateRangeAndStatus merchantId merchantOpCityId startTime endTime = do
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.merchantId $ Se.Eq merchantId,
          Se.Is Beam.merchantOperatingCityId $ Se.Eq merchantOpCityId,
          Se.Is Beam.txnStatus $ Se.Eq Domain.SUCCESS,
          Se.Is Beam.txnDate $ Se.GreaterThanOrEq (Just startTime),
          Se.Is Beam.txnDate $ Se.LessThanOrEq (Just endTime)
        ]
    ]
