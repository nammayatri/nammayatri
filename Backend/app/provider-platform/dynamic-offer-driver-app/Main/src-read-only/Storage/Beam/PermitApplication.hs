{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.PermitApplication where

import qualified Data.Time
import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.PermitApplication
import Kernel.External.Encryption
import qualified Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import qualified SharedLogic.Permit.Types
import Tools.Beam.UtilsTH

data PermitApplicationT f = PermitApplicationT
  { applicantId :: (B.C f Kernel.Prelude.Text),
    approvalLevel :: (B.C f Domain.Types.PermitApplication.ApprovalLevel),
    consentAt :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime)),
    createdAt :: (B.C f Kernel.Prelude.UTCTime),
    decidedAt :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime)),
    decidedById :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    decidedByName :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    decisionReason :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    detailsEncrypted :: (B.C f Kernel.Prelude.Text),
    detailsHash :: (B.C f Kernel.External.Encryption.DbHash),
    id :: (B.C f Kernel.Prelude.Text),
    merchantId :: (B.C f Kernel.Prelude.Text),
    merchantOperatingCityId :: (B.C f Kernel.Prelude.Text),
    permitDate :: (B.C f Data.Time.Day),
    permitType :: (B.C f SharedLogic.Permit.Types.PermitType),
    primaryConflictHash :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    qrTokenEncrypted :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    qrTokenHash :: (B.C f (Kernel.Prelude.Maybe Kernel.External.Encryption.DbHash)),
    referenceNo :: (B.C f Kernel.Prelude.Text),
    secondaryConflictHash :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    status :: (B.C f Domain.Types.PermitApplication.PermitStatus),
    submittedAt :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime)),
    updatedAt :: (B.C f Kernel.Prelude.UTCTime),
    validFrom :: (B.C f Kernel.Prelude.UTCTime),
    validTill :: (B.C f Kernel.Prelude.UTCTime)
  }
  deriving (Generic, B.Beamable)

instance B.Table PermitApplicationT where
  data PrimaryKey PermitApplicationT f = PermitApplicationId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = PermitApplicationId . id

type PermitApplication = PermitApplicationT Identity

$(enableKVPG (''PermitApplicationT) [('id)] [[('applicantId)], [('referenceNo)]])

$(mkTableInstances (''PermitApplicationT) "permit_application")
