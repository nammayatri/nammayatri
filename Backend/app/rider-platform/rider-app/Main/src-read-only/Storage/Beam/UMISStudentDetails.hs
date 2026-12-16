{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.UMISStudentDetails where

import qualified Data.Time
import qualified Database.Beam as B
import Domain.Types.Common ()
import Kernel.External.Encryption
import qualified Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Tools.Beam.UtilsTH

data UMISStudentDetailsT f = UMISStudentDetailsT
  { academicYearOfJoining :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    communicationAddressDistrict :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    communicationAddressVillage :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    communicationPostalAddress :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    createdAt :: (B.C f Data.Time.UTCTime),
    currentStatusOfStudent :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    emailIdEncrypted :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    emailIdHash :: (B.C f (Kernel.Prelude.Maybe Kernel.External.Encryption.DbHash)),
    gender :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    id :: (B.C f Kernel.Prelude.Text),
    instituteId :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    instituteName :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    lastFetchedAt :: (B.C f Data.Time.UTCTime),
    merchantId :: (B.C f Kernel.Prelude.Text),
    merchantOperatingCityId :: (B.C f Kernel.Prelude.Text),
    recordHash :: (B.C f Kernel.External.Encryption.DbHash),
    studentName :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text)),
    updatedAt :: (B.C f Data.Time.UTCTime)
  }
  deriving (Generic, B.Beamable)

instance B.Table UMISStudentDetailsT where
  data PrimaryKey UMISStudentDetailsT f = UMISStudentDetailsId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = UMISStudentDetailsId . id

type UMISStudentDetails = UMISStudentDetailsT Identity

$(enableKVPG (''UMISStudentDetailsT) [('id)] [[('recordHash)]])

$(mkTableInstances (''UMISStudentDetailsT) "umis_student_details")
