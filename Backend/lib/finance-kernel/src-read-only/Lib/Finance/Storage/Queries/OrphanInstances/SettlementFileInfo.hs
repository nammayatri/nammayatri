{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Lib.Finance.Storage.Queries.OrphanInstances.SettlementFileInfo where

import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Lib.Finance.Domain.Types.SettlementFileInfo
import qualified Lib.Finance.Storage.Beam.SettlementFileInfo as Beam

instance FromTType' Beam.SettlementFileInfo Lib.Finance.Domain.Types.SettlementFileInfo.SettlementFileInfo where
  fromTType' (Beam.SettlementFileInfoT {..}) = do
    pure $
      Just
        Lib.Finance.Domain.Types.SettlementFileInfo.SettlementFileInfo
          { createdAt = createdAt,
            fileName = fileName,
            id = Kernel.Types.Id.Id id,
            lastProcessedIndex = lastProcessedIndex,
            merchantId = merchantId,
            merchantOperatingCityId = merchantOperatingCityId,
            paymentGatewayName = paymentGatewayName,
            retryCount = retryCount,
            s3Key = s3Key,
            status = status,
            updatedAt = updatedAt
          }

instance ToTType' Beam.SettlementFileInfo Lib.Finance.Domain.Types.SettlementFileInfo.SettlementFileInfo where
  toTType' (Lib.Finance.Domain.Types.SettlementFileInfo.SettlementFileInfo {..}) = do
    Beam.SettlementFileInfoT
      { Beam.createdAt = createdAt,
        Beam.fileName = fileName,
        Beam.id = Kernel.Types.Id.getId id,
        Beam.lastProcessedIndex = lastProcessedIndex,
        Beam.merchantId = merchantId,
        Beam.merchantOperatingCityId = merchantOperatingCityId,
        Beam.paymentGatewayName = paymentGatewayName,
        Beam.retryCount = retryCount,
        Beam.s3Key = s3Key,
        Beam.status = status,
        Beam.updatedAt = updatedAt
      }
