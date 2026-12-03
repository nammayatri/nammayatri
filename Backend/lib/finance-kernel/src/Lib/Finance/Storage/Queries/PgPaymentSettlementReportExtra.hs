{-# OPTIONS_GHC -Wno-orphans #-}

module Lib.Finance.Storage.Queries.PgPaymentSettlementReportExtra where

import qualified Data.Text as T
import qualified Database.Beam as B
import Database.Beam.Postgres (Postgres)
import qualified EulerHS.Language as L
import Kernel.Beam.Functions
import Kernel.Beam.Lib.UtilsTH (HasSchemaName)
import Kernel.Prelude
import Kernel.Types.Common (HighPrecMoney (..))
import Kernel.Types.Error (GenericError (InternalError))
import Kernel.Utils.Common (EsqDBFlow, throwError)
import qualified Lib.Finance.Domain.Types.PgPaymentSettlementReport as Domain
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Finance.Storage.Beam.PgPaymentSettlementReport as Beam
import Lib.Finance.Storage.Queries.OrphanInstances.PgPaymentSettlementReport ()
import qualified Sequelize as Se

newtype PgReportDB f = PgReportDB
  { pgReports :: f (B.TableEntity Beam.PgPaymentSettlementReportT)
  }
  deriving (Generic)

instance B.Database be PgReportDB

pgReportDB :: (HasSchemaName Beam.PgPaymentSettlementReportT) => B.DatabaseSettings Postgres PgReportDB
pgReportDB = B.defaultDbSettings `B.withDbModification` B.dbModification {pgReports = Beam.pgPaymentSettlementReportTable}

createManyAtomic ::
  (BeamFlow m r, EsqDBFlow m r) =>
  [Domain.PgPaymentSettlementReport] ->
  m ()
createManyAtomic [] = pure ()
createManyAtomic rows = do
  dbConf <- getMasterBeamConfig
  result <-
    L.runTransaction dbConf $
      L.insertRows $
        B.insert (pgReports pgReportDB) (B.insertValues (map toTType' rows))
  case result of
    Right _ -> pure ()
    Left err -> throwError (InternalError $ "PgPaymentSettlementReport bulk insert failed: " <> T.pack (show err))

findByReferenceIds ::
  (BeamFlow m r) =>
  [Text] -> -- referenceIds
  m [Domain.PgPaymentSettlementReport]
findByReferenceIds referenceIds =
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.referenceId $ Se.In (map Just referenceIds),
          Se.Is Beam.txnStatus $ Se.Eq Domain.SUCCESS
        ]
    ]

-- | Bulk fetch settlement reports by their primary key. Used by the B2
--   sweep's 'fetchSourcesByIds' in 'PrepaidPgPaymentVsSubscription' to
--   rebuild 'SourceRecord's for OPEN entries — no @txnStatus@ filter
--   here because the sweep is checking the current state of a
--   previously-classified row, not filtering fresh ingest.
findByIds ::
  (BeamFlow m r) =>
  [Text] ->
  m [Domain.PgPaymentSettlementReport]
findByIds [] = pure []
findByIds ids = findAllWithKV [Se.Is Beam.id $ Se.In ids]

findByTxnDateRangeAndStatus ::
  (BeamFlow m r) =>
  Text -> -- merchantId
  Text -> -- merchantOperatingCityId
  UTCTime -> -- startTime
  UTCTime -> -- endTime
  m [Domain.PgPaymentSettlementReport]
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

findByTxnDateRangeAndTxnType ::
  (BeamFlow m r) =>
  Text ->
  Text ->
  UTCTime ->
  UTCTime ->
  Domain.TxnType ->
  Maybe Text ->
  Maybe Int ->
  Maybe Int ->
  m [Domain.PgPaymentSettlementReport]
findByTxnDateRangeAndTxnType merchantId merchantOpCityId startTime endTime txnType mbSubscriptionId mbLimit mbOffset = do
  findAllWithOptionsKV
    [ Se.And $
        [ Se.Is Beam.merchantId $ Se.Eq merchantId,
          Se.Is Beam.merchantOperatingCityId $ Se.Eq merchantOpCityId,
          Se.Is Beam.txnStatus $ Se.Eq Domain.SUCCESS,
          Se.Is Beam.txnType $ Se.Eq txnType,
          Se.Is Beam.txnDate $ Se.GreaterThanOrEq (Just startTime),
          Se.Is Beam.txnDate $ Se.LessThanOrEq (Just endTime)
        ]
          <> [Se.Is Beam.subscriptionPurchaseId $ Se.Eq (Just subId) | Just subId <- [mbSubscriptionId]]
    ]
    (Se.Desc Beam.txnDate)
    mbLimit
    mbOffset

findAllByMerchantOpCityIdWithFilters ::
  (BeamFlow m r) =>
  Text -> -- merchantId
  Text -> -- merchantOperatingCityId
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe Text -> -- subscriptionPurchaseId
  Maybe Text -> -- orderId
  Maybe Text -> -- settlementId
  Maybe Domain.TxnType -> -- transactionType
  Maybe Text -> -- pgApprovalCode
  Maybe Text -> -- utr
  Maybe UTCTime -> -- settlementFrom
  Maybe UTCTime -> -- settlementTo
  Maybe Text -> -- pgName (paymentGateway)
  Maybe HighPrecMoney -> -- settlementAmountMin
  Maybe HighPrecMoney -> -- settlementAmountMax
  Maybe HighPrecMoney -> -- txnAmountMin
  Maybe HighPrecMoney -> -- txnAmountMax
  Maybe Int ->
  Maybe Int ->
  m [Domain.PgPaymentSettlementReport]
findAllByMerchantOpCityIdWithFilters merchantId merchantOpCityId mbFrom mbTo mbSubscriptionPurchaseId mbOrderId mbSettlementId mbTxnType mbPgApprovalCode mbUtr mbSettlementFrom mbSettlementTo mbPgName mbSettlementAmountMin mbSettlementAmountMax mbTxnAmountMin mbTxnAmountMax mbLimit mbOffset =
  findAllWithOptionsKV
    [ Se.And $
        [ Se.Is Beam.merchantId $ Se.Eq merchantId,
          Se.Is Beam.merchantOperatingCityId $ Se.Eq merchantOpCityId
        ]
          <> [Se.Is Beam.txnDate $ Se.GreaterThanOrEq (Just fromTime) | Just fromTime <- [mbFrom]]
          <> [Se.Is Beam.txnDate $ Se.LessThanOrEq (Just toTime) | Just toTime <- [mbTo]]
          <> [Se.Is Beam.subscriptionPurchaseId $ Se.Eq (Just subscriptionPurchaseId) | Just subscriptionPurchaseId <- [mbSubscriptionPurchaseId]]
          <> [Se.Is Beam.orderId $ Se.Eq orderId | Just orderId <- [mbOrderId]]
          <> [Se.Is Beam.settlementId $ Se.Eq (Just settlementId) | Just settlementId <- [mbSettlementId]]
          <> [Se.Is Beam.txnType $ Se.Eq txnType | Just txnType <- [mbTxnType]]
          <> [Se.Is Beam.pgApprovalCode $ Se.Eq (Just code) | Just code <- [mbPgApprovalCode]]
          <> [Se.Is Beam.utr $ Se.Eq (Just u) | Just u <- [mbUtr]]
          <> [Se.Is Beam.settlementDate $ Se.GreaterThanOrEq (Just t) | Just t <- [mbSettlementFrom]]
          <> [Se.Is Beam.settlementDate $ Se.LessThanOrEq (Just t) | Just t <- [mbSettlementTo]]
          <> [Se.Is Beam.paymentGateway $ Se.Eq (Just name) | Just name <- [mbPgName]]
          <> [Se.Is Beam.settlementAmount $ Se.GreaterThanOrEq minAmt | Just minAmt <- [mbSettlementAmountMin]]
          <> [Se.Is Beam.settlementAmount $ Se.LessThanOrEq maxAmt | Just maxAmt <- [mbSettlementAmountMax]]
          <> [Se.Is Beam.txnAmount $ Se.GreaterThanOrEq minAmt | Just minAmt <- [mbTxnAmountMin]]
          <> [Se.Is Beam.txnAmount $ Se.LessThanOrEq maxAmt | Just maxAmt <- [mbTxnAmountMax]]
    ]
    (Se.Desc Beam.createdAt)
    mbLimit
    mbOffset

findByOrderIdAndTxnType ::
  (BeamFlow m r) =>
  Text ->
  Domain.TxnType ->
  m [Domain.PgPaymentSettlementReport]
findByOrderIdAndTxnType orderId txnType =
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.orderId $ Se.Eq orderId,
          Se.Is Beam.txnType $ Se.Eq txnType
        ]
    ]

findByTxnIdUtrRefundIdDisputeId ::
  (BeamFlow m r) =>
  Text ->
  Text ->
  Maybe Text ->
  Maybe Text ->
  m (Maybe Domain.PgPaymentSettlementReport)
findByTxnIdUtrRefundIdDisputeId txnId utr refundId disputeId =
  findOneWithKV
    [ Se.And
        [ Se.Is Beam.txnId $ Se.Eq (Just txnId),
          Se.Is Beam.utr $ Se.Eq (Just utr),
          Se.Is Beam.refundId $ Se.Eq refundId,
          Se.Is Beam.disputeId $ Se.Eq disputeId
        ]
    ]

findByTxnIdsAndUtrs ::
  (BeamFlow m r) =>
  [Text] ->
  [Text] ->
  m [Domain.PgPaymentSettlementReport]
findByTxnIdsAndUtrs [] _ = pure []
findByTxnIdsAndUtrs _ [] = pure []
findByTxnIdsAndUtrs txnIds utrs =
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.txnId $ Se.In (map Just txnIds),
          Se.Is Beam.utr $ Se.In (map Just utrs)
        ]
    ]

findOrderByTxnId ::
  (BeamFlow m r) =>
  Text ->
  m (Maybe Domain.PgPaymentSettlementReport)
findOrderByTxnId txnId =
  findOneWithKV
    [ Se.And
        [ Se.Is Beam.txnId $ Se.Eq (Just txnId),
          Se.Is Beam.txnType $ Se.Eq Domain.ORDER
        ]
    ]

findOrdersByTxnIds ::
  (BeamFlow m r) =>
  [Text] ->
  m [Domain.PgPaymentSettlementReport]
findOrdersByTxnIds [] = pure []
findOrdersByTxnIds txnIds =
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.txnId $ Se.In (map Just txnIds),
          Se.Is Beam.txnType $ Se.Eq Domain.ORDER
        ]
    ]

findByMerchantIdAndDateRange ::
  (BeamFlow m r) =>
  Text ->
  UTCTime ->
  UTCTime ->
  m [Domain.PgPaymentSettlementReport]
findByMerchantIdAndDateRange merchantId fromDate toDate =
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.merchantId $ Se.Eq merchantId,
          Se.Is Beam.createdAt $ Se.GreaterThanOrEq fromDate,
          Se.Is Beam.createdAt $ Se.LessThanOrEq toDate
        ]
    ]

findBySettlementId ::
  (BeamFlow m r) =>
  Text ->
  m [Domain.PgPaymentSettlementReport]
findBySettlementId settlementId =
  findAllWithKV [Se.Is Beam.settlementId $ Se.Eq (Just settlementId)]

findBySettlementDateRange ::
  (BeamFlow m r) =>
  Text ->
  UTCTime ->
  UTCTime ->
  Int ->
  Int ->
  m [Domain.PgPaymentSettlementReport]
findBySettlementDateRange merchantId fromDate toDate limit offset =
  findAllWithOptionsKV
    [ Se.And
        [ Se.Is Beam.merchantId $ Se.Eq merchantId,
          Se.Is Beam.settlementDate $ Se.GreaterThanOrEq (Just fromDate),
          Se.Is Beam.settlementDate $ Se.LessThanOrEq (Just toDate)
        ]
    ]
    (Se.Asc Beam.settlementId)
    (Just limit)
    (Just offset)

findPGSettlementTotalsByDateRange ::
  (BeamFlow m r) =>
  Text ->
  Text ->
  UTCTime ->
  UTCTime ->
  m [Domain.PgPaymentSettlementReport]
findPGSettlementTotalsByDateRange merchantId merchantOpCityId startTime endTime =
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.merchantId $ Se.Eq merchantId,
          Se.Is Beam.merchantOperatingCityId $ Se.Eq merchantOpCityId,
          Se.Is Beam.orderType $ Se.Eq (Just Domain.SUBSCRIPTION),
          Se.Is Beam.isValidSubscriptionPurchase $ Se.Eq (Just True),
          Se.Is Beam.settlementDate $ Se.GreaterThanOrEq (Just startTime),
          Se.Is Beam.settlementDate $ Se.LessThanOrEq (Just endTime)
        ]
    ]
