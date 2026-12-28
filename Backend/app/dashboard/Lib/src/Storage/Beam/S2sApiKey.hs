{-# LANGUAGE TemplateHaskell #-}

module Storage.Beam.S2sApiKey where

import qualified Data.Time as Time
import qualified Database.Beam as B
import Kernel.Beam.Lib.UtilsTH
import Kernel.External.Encryption (DbHash)
import Kernel.Prelude

data S2sApiKeyT f = S2sApiKeyT
  { id :: B.C f Text,
    s2sClientId :: B.C f Text,
    keyHash :: B.C f DbHash,
    label :: B.C f Text,
    enabled :: B.C f Bool,
    expiresAt :: B.C f (Maybe Time.UTCTime),
    createdAt :: B.C f Time.UTCTime
  }
  deriving (Generic, B.Beamable)

instance B.Table S2sApiKeyT where
  data PrimaryKey S2sApiKeyT f
    = Id (B.C f Text)
    deriving (Generic, B.Beamable)
  primaryKey = Id . id

type S2sApiKey = S2sApiKeyT Identity

$(enableKVPG ''S2sApiKeyT ['id] [['keyHash], ['s2sClientId]])

$(mkTableInstancesGenericSchema ''S2sApiKeyT "s2s_api_key")
