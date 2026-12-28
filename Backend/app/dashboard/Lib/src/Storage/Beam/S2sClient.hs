{-# LANGUAGE TemplateHaskell #-}

module Storage.Beam.S2sClient where

import qualified Data.Time as Time
import qualified Database.Beam as B
import qualified Domain.Types.S2sClient as Domain
import Kernel.Beam.Lib.UtilsTH
import Kernel.Prelude

data S2sClientT f = S2sClientT
  { id :: B.C f Text,
    personId :: B.C f Text,
    name :: B.C f Text,
    clientType :: B.C f Domain.S2sClientType,
    allowedIps :: B.C f [Text],
    enabled :: B.C f Bool,
    createdAt :: B.C f Time.UTCTime,
    updatedAt :: B.C f Time.UTCTime
  }
  deriving (Generic, B.Beamable)

instance B.Table S2sClientT where
  data PrimaryKey S2sClientT f
    = Id (B.C f Text)
    deriving (Generic, B.Beamable)
  primaryKey = Id . id

type S2sClient = S2sClientT Identity

$(enableKVPG ''S2sClientT ['id] [['personId]])

$(mkTableInstancesGenericSchema ''S2sClientT "s2s_client")
