{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.DisplayTag where

import qualified Data.Aeson
import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.DisplayTag
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Tools.Beam.UtilsTH

data DisplayTagT f = DisplayTagT
  { entityType :: (B.C f Domain.Types.DisplayTag.DisplayTagEntityType),
    id :: (B.C f Kernel.Prelude.Text),
    labels :: (B.C f (Kernel.Prelude.Maybe Data.Aeson.Value)),
    merchantId :: (B.C f Kernel.Prelude.Text),
    merchantOperatingCityId :: (B.C f Kernel.Prelude.Text),
    properties :: (B.C f (Kernel.Prelude.Maybe Data.Aeson.Value)),
    tag :: (B.C f Kernel.Prelude.Text),
    createdAt :: (B.C f Kernel.Prelude.UTCTime),
    updatedAt :: (B.C f Kernel.Prelude.UTCTime)
  }
  deriving (Generic, B.Beamable)

instance B.Table DisplayTagT where
  data PrimaryKey DisplayTagT f = DisplayTagId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = DisplayTagId . id

type DisplayTag = DisplayTagT Identity

$(enableKVPG (''DisplayTagT) [('id)] [])

$(mkTableInstances (''DisplayTagT) "display_tag")
