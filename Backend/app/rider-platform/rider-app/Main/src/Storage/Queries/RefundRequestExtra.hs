module Storage.Queries.RefundRequestExtra where

import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified "this" Domain.Types.Person as DP
import qualified Domain.Types.RefundRequest as DRefundRequest
import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Error (GenericError (InternalError))
import Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM)
import qualified Lib.Payment.Domain.Types.PaymentOrder as DPaymentOrder
import qualified Sequelize as Se
import qualified Storage.Beam.RefundRequest as BeamRR
import Storage.Queries.OrphanInstances.RefundRequest ()

-- | The payment order a STANDARD refund is of. A support refund has none, and never gets as far as here.
orderIdOf :: MonadFlow m => DRefundRequest.RefundRequest -> m (Id DPaymentOrder.PaymentOrder)
orderIdOf refundRequest = refundRequest.orderId & fromMaybeM (InternalError $ "Refund request " <> refundRequest.id.getId <> " has no payment order")

-- | The refunds of payment orders in a city; support refunds have their own list.
findAllRefundRequestItem ::
  (MonadFlow m, CacheFlow m r, EsqDBFlow m r) =>
  Id DMOC.MerchantOperatingCity ->
  Int ->
  Int ->
  Maybe DRefundRequest.RefundRequestStatus ->
  Maybe DRefundRequest.RefundRequestCode ->
  Maybe (Id DP.Person) ->
  Maybe (Id DPaymentOrder.PaymentOrder) ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  m [DRefundRequest.RefundRequest]
findAllRefundRequestItem merchantOpCityId limit offset mbStatus mbCode mbPersonId mbOrderId mbFrom mbTo = do
  findAllWithOptionsKV
    [ Se.And $
        [ Se.Is BeamRR.merchantOperatingCityId $ Se.Eq merchantOpCityId.getId,
          Se.Or [Se.Is BeamRR.requestType $ Se.Eq Nothing, Se.Is BeamRR.requestType $ Se.Eq (Just DRefundRequest.STANDARD)]
        ]
          <> maybe [] (\status -> [Se.Is BeamRR.status $ Se.Eq status]) mbStatus
          <> maybe [] (\code -> [Se.Is BeamRR.code $ Se.Eq code]) mbCode
          <> maybe [] (\personId -> [Se.Is BeamRR.personId $ Se.Eq personId.getId]) mbPersonId
          <> maybe [] (\orderId -> [Se.Is BeamRR.orderId $ Se.Eq (Just orderId.getId)]) mbOrderId
          <> maybe [] (\from -> [Se.Is BeamRR.createdAt $ Se.GreaterThanOrEq from]) mbFrom
          <> maybe [] (\to -> [Se.Is BeamRR.createdAt $ Se.LessThanOrEq to]) mbTo
    ]
    (Se.Desc BeamRR.createdAt)
    (Just limit)
    (Just offset)
