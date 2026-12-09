{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-dodgy-exports #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.IntegratedBPPConfig (module Domain.Types.IntegratedBPPConfig, module ReExport) where

import qualified BecknV2.OnDemand.Enums
import Data.Aeson
import Domain.Types.Extra.IntegratedBPPConfig as ReExport
import qualified Domain.Types.Extra.IntegratedBPPConfig
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Kernel.Beam.Lib.UtilsTH
import qualified Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Kernel.Utils.TH
import qualified Tools.Beam.UtilsTH

data IntegratedBPPConfig = IntegratedBPPConfig
  { agencyKey :: Kernel.Prelude.Text,
    autoEnforceFRFSPass :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    dashboardOverrideConfig :: Kernel.Prelude.Maybe Domain.Types.Extra.IntegratedBPPConfig.DashboardOverrideConfig,
    domain :: Kernel.Prelude.Text,
    feedKey :: Kernel.Prelude.Text,
    id :: Kernel.Types.Id.Id Domain.Types.IntegratedBPPConfig.IntegratedBPPConfig,
    isTicketValidOnMultipleRoutes :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    ondcEncryptionPrivateKey :: Kernel.Prelude.Maybe (Kernel.External.Encryption.EncryptedField 'Kernel.External.Encryption.AsEncrypted Kernel.Prelude.Text),
    ondcRegistryPublicKey :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    operatorConfig :: Kernel.Prelude.Maybe Domain.Types.Extra.IntegratedBPPConfig.OperatorConfig,
    passOverrideApplicable :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    passTicketOverlapWarningTime :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    paymentGatewayReferenceId :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    platformType :: Domain.Types.IntegratedBPPConfig.PlatformType,
    providerConfig :: Domain.Types.IntegratedBPPConfig.ProviderConfig,
    providerName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    signingPrivateKey :: Kernel.Prelude.Maybe (Kernel.External.Encryption.EncryptedField 'Kernel.External.Encryption.AsEncrypted Kernel.Prelude.Text),
    sortQuotesByRouteServiceTiers :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    vehicleCategory :: BecknV2.OnDemand.Enums.VehicleCategory,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON)

data PlatformType
  = MULTIMODAL
  | PARTNERORG
  | APPLICATION
  deriving (Show, Eq, Ord, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

data ProviderConfig
  = EBIX Domain.Types.Extra.IntegratedBPPConfig.EBIXConfig
  | DIRECT Domain.Types.Extra.IntegratedBPPConfig.DIRECTConfig
  | CMRL Domain.Types.Extra.IntegratedBPPConfig.CMRLConfig
  | CMRLV2 Domain.Types.Extra.IntegratedBPPConfig.CMRLV2Config
  | ONDC Domain.Types.Extra.IntegratedBPPConfig.ONDCBecknConfig
  | CRIS Domain.Types.Extra.IntegratedBPPConfig.CRISConfig
  | KMRL Domain.Types.Extra.IntegratedBPPConfig.KMRLConfig
  deriving (Generic, FromJSON, ToJSON, Show)

$(Kernel.Utils.TH.mkFromHttpInstanceForEnum ''PlatformType)

$(Kernel.Utils.TH.mkToHttpInstanceForEnum ''PlatformType)

$(Kernel.Beam.Lib.UtilsTH.mkBeamInstancesForEnumAndList ''PlatformType)
