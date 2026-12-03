{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Lib.Finance.Storage.Queries.SettlementFileInfo (module Lib.Finance.Storage.Queries.SettlementFileInfo, module ReExport) where

import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Lib.Finance.Domain.Types.SettlementFileInfo
import qualified Lib.Finance.Storage.Beam.BeamFlow
import qualified Lib.Finance.Storage.Beam.SettlementFileInfo as Beam
import Lib.Finance.Storage.Queries.SettlementFileInfoExtra as ReExport
import qualified Sequelize as Se

create :: (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) => Lib.Finance.Domain.Types.SettlementFileInfo.SettlementFileInfo -> m ()
create = createWithKV

createMany :: (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) => [Lib.Finance.Domain.Types.SettlementFileInfo.SettlementFileInfo] -> m ()
createMany = traverse_ create

findAllByPaymentGatewayMerchantCityAndStatus ::
  (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Kernel.Prelude.Text ->
  (Kernel.Prelude.Text -> (Kernel.Prelude.Text -> (Lib.Finance.Domain.Types.SettlementFileInfo.SettlementFileStatus -> m [Lib.Finance.Domain.Types.SettlementFileInfo.SettlementFileInfo])))
findAllByPaymentGatewayMerchantCityAndStatus paymentGatewayName merchantId merchantOperatingCityId status = do
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.paymentGatewayName $ Se.Eq paymentGatewayName,
          Se.Is Beam.merchantId $ Se.Eq merchantId,
          Se.Is Beam.merchantOperatingCityId $ Se.Eq merchantOperatingCityId,
          Se.Is Beam.status $ Se.Eq status
        ]
    ]

findById ::
  (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Kernel.Types.Id.Id Lib.Finance.Domain.Types.SettlementFileInfo.SettlementFileInfo ->
  m (Maybe Lib.Finance.Domain.Types.SettlementFileInfo.SettlementFileInfo)
findById id = do findOneWithKV [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findByMerchantCityGatewayAndFileName ::
  (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Kernel.Prelude.Text ->
  (Kernel.Prelude.Text -> (Kernel.Prelude.Text -> (Kernel.Prelude.Text -> m (Maybe Lib.Finance.Domain.Types.SettlementFileInfo.SettlementFileInfo))))
findByMerchantCityGatewayAndFileName merchantId merchantOperatingCityId paymentGatewayName fileName = do
  findOneWithKV
    [ Se.And
        [ Se.Is Beam.merchantId $ Se.Eq merchantId,
          Se.Is Beam.merchantOperatingCityId $ Se.Eq merchantOperatingCityId,
          Se.Is Beam.paymentGatewayName $ Se.Eq paymentGatewayName,
          Se.Is Beam.fileName $ Se.Eq fileName
        ]
    ]

findByPaymentGatewayNameAndFileName ::
  (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Kernel.Prelude.Text ->
  (Kernel.Prelude.Text -> m (Maybe Lib.Finance.Domain.Types.SettlementFileInfo.SettlementFileInfo))
findByPaymentGatewayNameAndFileName paymentGatewayName fileName = do findOneWithKV [Se.And [Se.Is Beam.paymentGatewayName $ Se.Eq paymentGatewayName, Se.Is Beam.fileName $ Se.Eq fileName]]

updateProgress ::
  (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Lib.Finance.Domain.Types.SettlementFileInfo.SettlementFileStatus ->
  (Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Types.Id.Id Lib.Finance.Domain.Types.SettlementFileInfo.SettlementFileInfo -> m ())))
updateProgress status lastProcessedIndex retryCount id = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.status status,
      Se.Set Beam.lastProcessedIndex lastProcessedIndex,
      Se.Set Beam.retryCount retryCount,
      Se.Set Beam.updatedAt _now
    ]
    [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateS3Key ::
  (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  (Kernel.Types.Id.Id Lib.Finance.Domain.Types.SettlementFileInfo.SettlementFileInfo -> m ())
updateS3Key s3Key id = do _now <- getCurrentTime; updateWithKV [Se.Set Beam.s3Key s3Key, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateStatus ::
  (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Lib.Finance.Domain.Types.SettlementFileInfo.SettlementFileStatus ->
  (Kernel.Types.Id.Id Lib.Finance.Domain.Types.SettlementFileInfo.SettlementFileInfo -> m ())
updateStatus status id = do _now <- getCurrentTime; updateWithKV [Se.Set Beam.status status, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

updateStatusAndRetryCount ::
  (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Lib.Finance.Domain.Types.SettlementFileInfo.SettlementFileStatus ->
  (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Types.Id.Id Lib.Finance.Domain.Types.SettlementFileInfo.SettlementFileInfo -> m ()))
updateStatusAndRetryCount status retryCount id = do
  _now <- getCurrentTime
  updateWithKV [Se.Set Beam.status status, Se.Set Beam.retryCount retryCount, Se.Set Beam.updatedAt _now] [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]

findByPrimaryKey ::
  (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Kernel.Types.Id.Id Lib.Finance.Domain.Types.SettlementFileInfo.SettlementFileInfo ->
  m (Maybe Lib.Finance.Domain.Types.SettlementFileInfo.SettlementFileInfo)
findByPrimaryKey id = do findOneWithKV [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]

updateByPrimaryKey :: (Lib.Finance.Storage.Beam.BeamFlow.BeamFlow m r) => Lib.Finance.Domain.Types.SettlementFileInfo.SettlementFileInfo -> m ()
updateByPrimaryKey (Lib.Finance.Domain.Types.SettlementFileInfo.SettlementFileInfo {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.fileName fileName,
      Se.Set Beam.lastProcessedIndex lastProcessedIndex,
      Se.Set Beam.merchantId merchantId,
      Se.Set Beam.merchantOperatingCityId merchantOperatingCityId,
      Se.Set Beam.paymentGatewayName paymentGatewayName,
      Se.Set Beam.retryCount retryCount,
      Se.Set Beam.s3Key s3Key,
      Se.Set Beam.status status,
      Se.Set Beam.updatedAt _now
    ]
    [Se.And [Se.Is Beam.id $ Se.Eq (Kernel.Types.Id.getId id)]]
