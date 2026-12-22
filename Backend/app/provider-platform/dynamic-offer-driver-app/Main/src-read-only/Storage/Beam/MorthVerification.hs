{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.MorthVerification where

import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.DocumentVerificationConfig
import qualified Domain.Types.IdfyVerification
import qualified Domain.Types.VehicleCategory
import Kernel.External.Encryption
import qualified Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Tools.Beam.UtilsTH

data MorthVerificationT f = MorthVerificationT
  { airConditioned :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    docType :: B.C f Domain.Types.DocumentVerificationConfig.DocumentType,
    documentImageId1 :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    documentImageId2 :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    documentNumberEncrypted :: B.C f Kernel.Prelude.Text,
    documentNumberHash :: B.C f Kernel.External.Encryption.DbHash,
    driverDateOfBirth :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime),
    driverId :: B.C f Kernel.Prelude.Text,
    id :: B.C f Kernel.Prelude.Text,
    imageExtractionValidation :: B.C f (Kernel.Prelude.Maybe Domain.Types.IdfyVerification.ImageExtractionValidation),
    issueDateOnDoc :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime),
    message :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    morthResponse :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    nameOnCard :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    oxygen :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    requestId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    retryCount :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int),
    status :: B.C f Kernel.Prelude.Text,
    statusCode :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int),
    vehicleCategory :: B.C f (Kernel.Prelude.Maybe Domain.Types.VehicleCategory.VehicleCategory),
    ventilator :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    merchantId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    merchantOperatingCityId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    createdAt :: B.C f Kernel.Prelude.UTCTime,
    updatedAt :: B.C f Kernel.Prelude.UTCTime
  }
  deriving (Generic, B.Beamable)

instance B.Table MorthVerificationT where
  data PrimaryKey MorthVerificationT f = MorthVerificationId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = MorthVerificationId . id

type MorthVerification = MorthVerificationT Identity

$(enableKVPG ''MorthVerificationT ['id] [['docType], ['documentNumberHash], ['driverId], ['requestId]])

$(mkTableInstances ''MorthVerificationT "morth_verification")
