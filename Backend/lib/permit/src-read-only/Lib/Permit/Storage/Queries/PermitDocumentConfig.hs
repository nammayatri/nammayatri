{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Lib.Permit.Storage.Queries.PermitDocumentConfig where

import Kernel.Beam.Functions
import Kernel.External.Encryption
import Kernel.Prelude
import Kernel.Types.Error
import qualified Kernel.Types.Id
import Kernel.Utils.Common (CacheFlow, EsqDBFlow, MonadFlow, fromMaybeM, getCurrentTime)
import qualified Lib.Permit.Domain.Types.Common
import qualified Lib.Permit.Domain.Types.PermitApplicationDocument
import qualified Lib.Permit.Domain.Types.PermitDocumentConfig
import qualified Lib.Permit.Storage.Beam.BeamFlow
import qualified Lib.Permit.Storage.Beam.PermitDocumentConfig as Beam
import qualified Lib.Permit.Types
import qualified Sequelize as Se

create :: (Lib.Permit.Storage.Beam.BeamFlow.BeamFlow m r) => Lib.Permit.Domain.Types.PermitDocumentConfig.PermitDocumentConfig -> m ()
create = createWithKV

createMany :: (Lib.Permit.Storage.Beam.BeamFlow.BeamFlow m r) => [Lib.Permit.Domain.Types.PermitDocumentConfig.PermitDocumentConfig] -> m ()
createMany = traverse_ create

findAllByMerchantOpCityId ::
  (Lib.Permit.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Kernel.Types.Id.Id Lib.Permit.Domain.Types.Common.MerchantOperatingCity ->
  m [Lib.Permit.Domain.Types.PermitDocumentConfig.PermitDocumentConfig]
findAllByMerchantOpCityId merchantOperatingCityId = do findAllWithKV [Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId)]

findAllByMerchantOpCityIdAndPermitType ::
  (Lib.Permit.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Kernel.Types.Id.Id Lib.Permit.Domain.Types.Common.MerchantOperatingCity ->
  (Lib.Permit.Types.PermitType -> m [Lib.Permit.Domain.Types.PermitDocumentConfig.PermitDocumentConfig])
findAllByMerchantOpCityIdAndPermitType merchantOperatingCityId permitType = do
  findAllWithKV
    [ Se.And
        [ Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId),
          Se.Is Beam.permitType $ Se.Eq permitType
        ]
    ]

findByPrimaryKey ::
  (Lib.Permit.Storage.Beam.BeamFlow.BeamFlow m r) =>
  Lib.Permit.Domain.Types.PermitApplicationDocument.PermitDocumentType ->
  (Kernel.Types.Id.Id Lib.Permit.Domain.Types.Common.MerchantOperatingCity -> (Lib.Permit.Types.PermitType -> m (Maybe Lib.Permit.Domain.Types.PermitDocumentConfig.PermitDocumentConfig)))
findByPrimaryKey documentType merchantOperatingCityId permitType = do
  findOneWithKV
    [ Se.And
        [ Se.Is Beam.documentType $ Se.Eq documentType,
          Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId),
          Se.Is Beam.permitType $ Se.Eq permitType
        ]
    ]

updateByPrimaryKey :: (Lib.Permit.Storage.Beam.BeamFlow.BeamFlow m r) => Lib.Permit.Domain.Types.PermitDocumentConfig.PermitDocumentConfig -> m ()
updateByPrimaryKey (Lib.Permit.Domain.Types.PermitDocumentConfig.PermitDocumentConfig {..}) = do
  _now <- getCurrentTime
  updateWithKV
    [ Se.Set Beam.checkExpiry checkExpiry,
      Se.Set Beam.displayOrder displayOrder,
      Se.Set Beam.isMandatory isMandatory,
      Se.Set Beam.lifetimeAllowed lifetimeAllowed,
      Se.Set Beam.merchantId (Kernel.Types.Id.getId merchantId),
      Se.Set Beam.updatedAt _now
    ]
    [ Se.And
        [ Se.Is Beam.documentType $ Se.Eq documentType,
          Se.Is Beam.merchantOperatingCityId $ Se.Eq (Kernel.Types.Id.getId merchantOperatingCityId),
          Se.Is Beam.permitType $ Se.Eq permitType
        ]
    ]

instance FromTType' Beam.PermitDocumentConfig Lib.Permit.Domain.Types.PermitDocumentConfig.PermitDocumentConfig where
  fromTType' (Beam.PermitDocumentConfigT {..}) = do
    pure $
      Just
        Lib.Permit.Domain.Types.PermitDocumentConfig.PermitDocumentConfig
          { checkExpiry = checkExpiry,
            createdAt = createdAt,
            displayOrder = displayOrder,
            documentType = documentType,
            isMandatory = isMandatory,
            lifetimeAllowed = lifetimeAllowed,
            merchantId = Kernel.Types.Id.Id merchantId,
            merchantOperatingCityId = Kernel.Types.Id.Id merchantOperatingCityId,
            permitType = permitType,
            updatedAt = updatedAt
          }

instance ToTType' Beam.PermitDocumentConfig Lib.Permit.Domain.Types.PermitDocumentConfig.PermitDocumentConfig where
  toTType' (Lib.Permit.Domain.Types.PermitDocumentConfig.PermitDocumentConfig {..}) = do
    Beam.PermitDocumentConfigT
      { Beam.checkExpiry = checkExpiry,
        Beam.createdAt = createdAt,
        Beam.displayOrder = displayOrder,
        Beam.documentType = documentType,
        Beam.isMandatory = isMandatory,
        Beam.lifetimeAllowed = lifetimeAllowed,
        Beam.merchantId = Kernel.Types.Id.getId merchantId,
        Beam.merchantOperatingCityId = Kernel.Types.Id.getId merchantOperatingCityId,
        Beam.permitType = permitType,
        Beam.updatedAt = updatedAt
      }
