{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.DriverGovtScheme where

import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.DriverGovtScheme
import Kernel.External.Encryption
import qualified Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Tools.Beam.UtilsTH

data DriverGovtSchemeT f = DriverGovtSchemeT
  { consentStatus :: B.C f (Kernel.Prelude.Maybe Domain.Types.DriverGovtScheme.SchemeConsentStatus),
    createdAt :: B.C f Kernel.Prelude.UTCTime,
    driverId :: B.C f Kernel.Prelude.Text,
    id :: B.C f Kernel.Prelude.Text,
    merchantId :: B.C f Kernel.Prelude.Text,
    merchantOperatingCityId :: B.C f Kernel.Prelude.Text,
    panNumberEncrypted :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    panNumberHash :: B.C f (Kernel.Prelude.Maybe Kernel.External.Encryption.DbHash),
    pranNumberEncrypted :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    pranNumberHash :: B.C f (Kernel.Prelude.Maybe Kernel.External.Encryption.DbHash),
    scheme :: B.C f Domain.Types.DriverGovtScheme.GovtScheme,
    uanNumberEncrypted :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    uanNumberHash :: B.C f (Kernel.Prelude.Maybe Kernel.External.Encryption.DbHash),
    updatedAt :: B.C f Kernel.Prelude.UTCTime
  }
  deriving (Generic, B.Beamable)

instance B.Table DriverGovtSchemeT where
  data PrimaryKey DriverGovtSchemeT f = DriverGovtSchemeId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = DriverGovtSchemeId . id

type DriverGovtScheme = DriverGovtSchemeT Identity

$(enableKVPG ''DriverGovtSchemeT ['id] [['driverId]])

$(mkTableInstances ''DriverGovtSchemeT "driver_govt_scheme")
