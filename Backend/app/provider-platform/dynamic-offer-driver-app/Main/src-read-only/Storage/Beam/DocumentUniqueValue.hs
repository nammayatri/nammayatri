{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.DocumentUniqueValue where

import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.DocumentVerificationConfig
import Kernel.External.Encryption
import qualified Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Tools.Beam.UtilsTH

data DocumentUniqueValueT f = DocumentUniqueValueT
  { documentType :: (B.C f Domain.Types.DocumentVerificationConfig.DocumentType),
    fieldKey :: (B.C f Kernel.Prelude.Text),
    id :: (B.C f Kernel.Prelude.Text),
    merchantId :: (B.C f Kernel.Prelude.Text),
    merchantOperatingCityId :: (B.C f Kernel.Prelude.Text),
    ownerId :: (B.C f Kernel.Prelude.Text),
    valueHash :: (B.C f Kernel.External.Encryption.DbHash),
    createdAt :: (B.C f Kernel.Prelude.UTCTime),
    updatedAt :: (B.C f Kernel.Prelude.UTCTime)
  }
  deriving (Generic, B.Beamable)

instance B.Table DocumentUniqueValueT where
  data PrimaryKey DocumentUniqueValueT f = DocumentUniqueValueId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = DocumentUniqueValueId . id

type DocumentUniqueValue = DocumentUniqueValueT Identity

$(enableKVPG (''DocumentUniqueValueT) [('id)] [[('ownerId)], [('valueHash)]])

$(mkTableInstances (''DocumentUniqueValueT) "document_unique_value")
