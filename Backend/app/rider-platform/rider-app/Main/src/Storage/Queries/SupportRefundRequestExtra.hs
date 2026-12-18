{-# OPTIONS_GHC -Wno-orphans #-}

module Storage.Queries.SupportRefundRequestExtra where

import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.SupportRefundRequest as DSR
import qualified IssueManagement.Domain.Types.MediaFile as DMF
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow)
import qualified Sequelize as Se
import qualified Storage.Beam.SupportRefundRequest as Beam
import Storage.Queries.OrphanInstances.SupportRefundRequest ()

-- | A city's requests, newest first, narrowed by whichever filters are given.
findAllInCity ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  [DSR.SupportRefundStatus] -> -- empty = any status
  Maybe Text -> -- subject (ride or ticket booking) id
  Maybe Text -> -- customer id
  Maybe Text -> -- raised by (dashboard person id)
  Int ->
  Int ->
  m [DSR.SupportRefundRequest]
findAllInCity mocId statuses mbSubjectId mbCustomerId mbRaisedById limit offset =
  findAllWithOptionsKV
    [ Se.And $
        [Se.Is Beam.merchantOperatingCityId $ Se.Eq mocId.getId]
          <> [Se.Is Beam.status $ Se.In statuses | not (null statuses)]
          <> maybe [] (\s -> [Se.Is Beam.subjectId $ Se.Eq s]) mbSubjectId
          <> maybe [] (\c -> [Se.Is Beam.customerId $ Se.Eq c]) mbCustomerId
          <> maybe [] (\r -> [Se.Is Beam.raisedById $ Se.Eq r]) mbRaisedById
    ]
    (Se.Desc Beam.createdAt)
    (Just limit)
    (Just offset)

-- | The request a UTR is already recorded on (a UTR records one payment only; also a DB index).
findByPaidUtr :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Text -> m (Maybe DSR.SupportRefundRequest)
findByPaidUtr utr = findOneWithKV [Se.Is Beam.paidUtr $ Se.Eq (Just utr)]

-- | A city's requests waiting for approval by one of the given pools (the approval queue).
findAllPendingApprovalInCity ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  [DSR.SupportRefundPool] ->
  m [DSR.SupportRefundRequest]
findAllPendingApprovalInCity mocId pools =
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq mocId.getId,
          Se.Is Beam.status $ Se.Eq DSR.PENDING_APPROVAL,
          Se.Is Beam.currentPool $ Se.In (Just <$> pools)
        ]
    ]

-- | Sets a request's proof files only if the request is still as the caller read it (same
--   updated_at): a write after the request lock ran out must not bring back an older copy.
addProofFileIfUnchanged :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => DSR.SupportRefundRequest -> [Id DMF.MediaFile] -> UTCTime -> m ()
addProofFileIfUnchanged req proofFileIds now =
  updateWithKV
    [Se.Set Beam.proofFileIds (getId <$> proofFileIds), Se.Set Beam.updatedAt now]
    [Se.And [Se.Is Beam.id $ Se.Eq req.id.getId, Se.Is Beam.updatedAt $ Se.Eq req.updatedAt]]
