{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Lib.Permit.Storage.Beam.PermitDocumentConfig where

import qualified Database.Beam as B
import Kernel.Beam.Lib.UtilsTH
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import qualified Lib.Permit.Domain.Types.PermitApplicationDocument
import qualified Lib.Permit.Types

data PermitDocumentConfigT f = PermitDocumentConfigT
  { checkExpiry :: (B.C f Kernel.Prelude.Bool),
    createdAt :: (B.C f Kernel.Prelude.UTCTime),
    displayOrder :: (B.C f Kernel.Prelude.Int),
    documentType :: (B.C f Lib.Permit.Domain.Types.PermitApplicationDocument.PermitDocumentType),
    isMandatory :: (B.C f Kernel.Prelude.Bool),
    lifetimeAllowed :: (B.C f Kernel.Prelude.Bool),
    merchantId :: (B.C f Kernel.Prelude.Text),
    merchantOperatingCityId :: (B.C f Kernel.Prelude.Text),
    permitType :: (B.C f Lib.Permit.Types.PermitType),
    updatedAt :: (B.C f Kernel.Prelude.UTCTime)
  }
  deriving (Generic, B.Beamable)

instance B.Table PermitDocumentConfigT where
  data PrimaryKey PermitDocumentConfigT f
    = PermitDocumentConfigId (B.C f Lib.Permit.Domain.Types.PermitApplicationDocument.PermitDocumentType) (B.C f Kernel.Prelude.Text) (B.C f Lib.Permit.Types.PermitType)
    deriving (Generic, B.Beamable)
  primaryKey = PermitDocumentConfigId <$> documentType <*> merchantOperatingCityId <*> permitType

type PermitDocumentConfig = PermitDocumentConfigT Identity

$(enableKVPG (''PermitDocumentConfigT) [('documentType), ('merchantOperatingCityId), ('permitType)] [])

$(mkTableInstancesGenericSchema (''PermitDocumentConfigT) "permit_document_config")
