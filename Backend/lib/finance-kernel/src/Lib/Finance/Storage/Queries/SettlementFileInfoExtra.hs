{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Lib.Finance.Storage.Queries.SettlementFileInfoExtra where

import Kernel.Beam.Functions
import Kernel.Prelude
import Kernel.Types.Error
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Lib.Finance.Domain.Types.SettlementFileInfo as Domain
import Lib.Finance.Storage.Beam.BeamFlow (BeamFlow)
import qualified Lib.Finance.Storage.Beam.SettlementFileInfo as Beam
import Lib.Finance.Storage.Queries.OrphanInstances.SettlementFileInfo ()
import qualified Sequelize as Se

findAllByPaymentGatewayMerchantCityAndStatuses ::
  (BeamFlow m r) =>
  Text ->
  Text ->
  Text ->
  [Domain.SettlementFileStatus] ->
  m [Domain.SettlementFileInfo]
findAllByPaymentGatewayMerchantCityAndStatuses paymentGatewayName merchantId merchantOperatingCityId statuses =
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.paymentGatewayName $ Se.Eq paymentGatewayName,
          Se.Is Beam.merchantId $ Se.Eq merchantId,
          Se.Is Beam.merchantOperatingCityId $ Se.Eq merchantOperatingCityId,
          Se.Is Beam.status $ Se.In statuses
        ]
    ]
