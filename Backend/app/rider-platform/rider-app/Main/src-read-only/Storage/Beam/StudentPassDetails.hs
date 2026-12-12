{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.StudentPassDetails where

import qualified Data.Aeson
import qualified Data.Time
import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.StudentPassDetails
import Kernel.External.Encryption
import qualified Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Tools.Beam.UtilsTH

data StudentPassDetailsT f = StudentPassDetailsT
  { academicYearOfJoining :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    applicableRouteIds :: B.C f (Kernel.Prelude.Maybe [Kernel.Prelude.Text]),
    communicationAddressDistrict :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    communicationAddressVillage :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    communicationPostalAddress :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    createdAt :: B.C f Data.Time.UTCTime,
    currentStatusOfStudent :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    emailIdEncrypted :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    emailIdHash :: B.C f (Kernel.Prelude.Maybe Kernel.External.Encryption.DbHash),
    gender :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    id :: B.C f Kernel.Prelude.Text,
    instituteId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    instituteName :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    lastFetchedAt :: B.C f Data.Time.UTCTime,
    lookupStatus :: B.C f Domain.Types.StudentPassDetails.StudentPassDetailsStatus,
    merchantId :: B.C f Kernel.Prelude.Text,
    merchantOperatingCityId :: B.C f Kernel.Prelude.Text,
    mobileNumberEncrypted :: B.C f Kernel.Prelude.Text,
    mobileNumberHash :: B.C f Kernel.External.Encryption.DbHash,
    numberOfStages :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int),
    personId :: B.C f Kernel.Prelude.Text,
    routePairs :: B.C f (Kernel.Prelude.Maybe Data.Aeson.Value),
    studentName :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    updatedAt :: B.C f Data.Time.UTCTime
  }
  deriving (Generic, B.Beamable)

instance B.Table StudentPassDetailsT where
  data PrimaryKey StudentPassDetailsT f = StudentPassDetailsId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = StudentPassDetailsId . id

type StudentPassDetails = StudentPassDetailsT Identity

$(enableKVPG ''StudentPassDetailsT ['id] [['mobileNumberHash], ['personId]])

$(mkTableInstances ''StudentPassDetailsT "student_pass_details")
