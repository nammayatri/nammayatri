{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.IntegratedBPPConfig where

import qualified BecknV2.OnDemand.Enums
import qualified Data.Aeson
import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.IntegratedBPPConfig
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Tools.Beam.UtilsTH

data IntegratedBPPConfigT f = IntegratedBPPConfigT
  { agencyKey :: B.C f Kernel.Prelude.Text,
    autoEnforceFRFSPass :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    dashboardOverrideConfig :: B.C f (Kernel.Prelude.Maybe Data.Aeson.Value),
    domain :: B.C f Kernel.Prelude.Text,
    feedKey :: B.C f Kernel.Prelude.Text,
    id :: B.C f Kernel.Prelude.Text,
    isTicketValidOnMultipleRoutes :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    merchantId :: B.C f Kernel.Prelude.Text,
    merchantOperatingCityId :: B.C f Kernel.Prelude.Text,
    ondcEncryptionPrivateKey :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    ondcRegistryPublicKey :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    operatorConfig :: B.C f (Kernel.Prelude.Maybe Data.Aeson.Value),
    passOverrideApplicable :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    passTicketOverlapWarningTime :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int),
    paymentGatewayReferenceId :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    platformType :: B.C f Domain.Types.IntegratedBPPConfig.PlatformType,
    configJSON :: B.C f Data.Aeson.Value,
    providerName :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    signingPrivateKey :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Text),
    sortQuotesByRouteServiceTiers :: B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool),
    vehicleCategory :: B.C f BecknV2.OnDemand.Enums.VehicleCategory,
    createdAt :: B.C f Kernel.Prelude.UTCTime,
    updatedAt :: B.C f Kernel.Prelude.UTCTime
  }
  deriving (Generic, B.Beamable)

instance B.Table IntegratedBPPConfigT where
  data PrimaryKey IntegratedBPPConfigT f = IntegratedBPPConfigId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = IntegratedBPPConfigId . id

type IntegratedBPPConfig = IntegratedBPPConfigT Identity

$(enableKVPG ''IntegratedBPPConfigT ['id] [['agencyKey]])

$(mkTableInstances ''IntegratedBPPConfigT "integrated_bpp_config")
