{-# LANGUAGE TemplateHaskell #-}

module Storage.Beam.PasswordHistory where

import qualified Data.Time as Time
import qualified Database.Beam as B
import Kernel.Beam.Lib.UtilsTH
import Kernel.External.Encryption (DbHash)
import Kernel.Prelude

data PasswordHistoryT f = PasswordHistoryT
  { id :: B.C f Text,
    personId :: B.C f Text,
    passwordHash :: B.C f DbHash,
    createdAt :: B.C f Time.UTCTime
  }
  deriving (Generic, B.Beamable)

instance B.Table PasswordHistoryT where
  data PrimaryKey PasswordHistoryT f
    = Id (B.C f Text)
    deriving (Generic, B.Beamable)
  primaryKey = Id . id

type PasswordHistory = PasswordHistoryT Identity

$(enableKVPG ''PasswordHistoryT ['id] [['personId]])

$(mkTableInstancesGenericSchema ''PasswordHistoryT "password_history")
