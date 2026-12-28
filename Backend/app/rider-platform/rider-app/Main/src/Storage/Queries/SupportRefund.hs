-- | Support refunds in refund_request (rows of type SUPPORT). The only reader and writer of those rows.
module Storage.Queries.SupportRefund
  ( create,
    update,
    findById,
    findAllBySubjectId,
    findAllInCity,
    findAllPendingApprovalInCity,
  )
where

import Database.Beam.Postgres (Postgres)
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.RefundRequest as DRR
import qualified Domain.Types.SupportRefund as DSR
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow)
import qualified Sequelize as Se
import qualified Storage.Beam.RefundRequest as Beam
import Storage.Queries.OrphanInstances.RefundRequest ()
import qualified Storage.Queries.RefundRequest as QRefundRequest

create :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => DSR.SupportRefund -> m ()
create = QRefundRequest.create . DSR.toRefundRequest

update :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => DSR.SupportRefund -> m ()
update = QRefundRequest.updateByPrimaryKey . DSR.toRefundRequest

findById :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Id DRR.RefundRequest -> m (Maybe DSR.SupportRefund)
findById requestId = (>>= DSR.fromRefundRequest) <$> QRefundRequest.findById requestId

-- | Every support refund on a ride or ticket booking, whatever its status.
findAllBySubjectId :: (MonadFlow m, CacheFlow m r, EsqDBFlow m r) => Text -> m [DSR.SupportRefund]
findAllBySubjectId subjectId = mapMaybe DSR.fromRefundRequest <$> findAllWithKV [Se.Is Beam.subjectId $ Se.Eq (Just subjectId)]

-- | A city's requests, newest first, narrowed by whichever filters are given.
findAllInCity ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  Maybe DSR.SupportRefundStatus ->
  Maybe Text -> -- subject (ride or ticket booking) id
  Maybe Text -> -- customer id
  Maybe Text -> -- raised by (dashboard person id)
  Int ->
  Int ->
  m [DSR.SupportRefund]
findAllInCity mocId mbStatus mbSubjectId mbCustomerId mbRaisedById limit offset =
  mapMaybe DSR.fromRefundRequest
    <$> findAllWithOptionsKV
      [ Se.And $
          inCity mocId mbSubjectId mbCustomerId
            <> maybe [] inStatus mbStatus
            <> [Se.Is Beam.raisedById $ Se.Eq (Just raisedById) | raisedById <- maybeToList mbRaisedById]
      ]
      (Se.Desc Beam.createdAt)
      (Just limit)
      (Just offset)

-- | A city's requests waiting for approval by one of the given pools and not raised by the given
--   person (the approval queue), narrowed by whichever filters are given, earliest deadline first.
findAllPendingApprovalInCity ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  [DSR.SupportRefundPool] ->
  Text -> -- not raised by
  Maybe Text -> -- subject (ride or ticket booking) id
  Maybe Text -> -- customer id
  m [DSR.SupportRefund]
findAllPendingApprovalInCity mocId pools notRaisedBy mbSubjectId mbCustomerId =
  mapMaybe DSR.fromRefundRequest
    <$> findAllWithOptionsKV
      [ Se.And $
          inCity mocId mbSubjectId mbCustomerId
            <> inStatus DSR.PENDING_APPROVAL
            <> [ Se.Is Beam.currentPool $ Se.In (Just <$> pools),
                 Se.Is Beam.raisedById $ Se.Not $ Se.Eq (Just notRaisedBy)
               ]
      ]
      (Se.Asc Beam.currentDeadline)
      Nothing
      Nothing

inCity :: Id DMOC.MerchantOperatingCity -> Maybe Text -> Maybe Text -> [Se.Clause Postgres Beam.RefundRequestT]
inCity mocId mbSubjectId mbCustomerId =
  [ Se.Is Beam.merchantOperatingCityId $ Se.Eq mocId.getId,
    Se.Is Beam.requestType $ Se.Eq (Just DRR.SUPPORT)
  ]
    <> [Se.Is Beam.subjectId $ Se.Eq (Just subjectId) | subjectId <- maybeToList mbSubjectId]
    <> [Se.Is Beam.personId $ Se.Eq customerId | customerId <- maybeToList mbCustomerId]

inStatus :: DSR.SupportRefundStatus -> [Se.Clause Postgres Beam.RefundRequestT]
inStatus supportStatus = [Se.Is Beam.status $ Se.Eq status, Se.Is Beam.stage $ Se.Eq stage]
  where
    (status, stage) = DSR.rowStatus supportStatus
