{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.PermitRule where

import qualified Data.Aeson
import qualified Database.Beam as B
import Domain.Types.Common ()
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import qualified SharedLogic.Permit.Types
import Tools.Beam.UtilsTH

data PermitRuleT f = PermitRuleT
  { clause :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    code :: (B.C f Kernel.Prelude.Text),
    conditions :: (B.C f Data.Aeson.Value),
    createdAt :: (B.C f Kernel.Prelude.UTCTime),
    enabled :: (B.C f Kernel.Prelude.Bool),
    id :: (B.C f Kernel.Prelude.Text),
    merchantId :: (B.C f Kernel.Prelude.Text),
    merchantOperatingCityId :: (B.C f Kernel.Prelude.Text),
    outcome :: (B.C f SharedLogic.Permit.Types.PermitRuleOutcome),
    outcomeValue :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    permitType :: (B.C f SharedLogic.Permit.Types.PermitType),
    priority :: (B.C f Kernel.Prelude.Int),
    stages :: (B.C f [SharedLogic.Permit.Types.PermitRuleStage]),
    updatedAt :: (B.C f Kernel.Prelude.UTCTime)
  }
  deriving (Generic, B.Beamable)

instance B.Table PermitRuleT where
  data PrimaryKey PermitRuleT f = PermitRuleId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = PermitRuleId . id

type PermitRule = PermitRuleT Identity

$(enableKVPG (''PermitRuleT) [('id)] [])

$(mkTableInstances (''PermitRuleT) "permit_rule")
