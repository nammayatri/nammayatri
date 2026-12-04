{-# OPTIONS_GHC -Wno-deprecations #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Storage.ConfigPilot.Config.DocumentVerificationConfig (DocumentVerificationConfigDimensions (..)) where

import qualified Domain.Types.DocumentVerificationConfig
import qualified Domain.Types.DocumentVerificationConfig as DT
import qualified Domain.Types.FleetOwnership as DFO
import qualified Domain.Types.VehicleCategory
import Kernel.Prelude
import Kernel.Types.Id
import qualified Lib.ConfigPilot.Interface.Getter as LCP
import Lib.ConfigPilot.Interface.Types
import qualified Lib.Yudhishthira.Types as LYT
import Lib.Yudhishthira.Types.ConfigPilot (ConfigType (..))
import Storage.Beam.Yudhishthira ()
import qualified Storage.Queries.DocumentVerificationConfig as QDVC

data DocumentVerificationConfigDimensions = DocumentVerificationConfigDimensions
  { merchantOperatingCityId :: Text,
    documentType :: Maybe Domain.Types.DocumentVerificationConfig.DocumentType,
    vehicleCategory :: Maybe Domain.Types.VehicleCategory.VehicleCategory,
    -- | Nothing = the rows for every driver (fleet_type ALL); Just t = only the rows tagged t.
    fleetType :: Maybe DFO.FleetType
  }
  deriving (Eq, Show, Generic, ToJSON, FromJSON, ToSchema)

instance ConfigTypeInfo 'DocumentVerificationConfig where
  type DimensionsFor 'DocumentVerificationConfig = DocumentVerificationConfigDimensions
  configTypeValue = DocumentVerificationConfig
  sConfigType = SDocumentVerificationConfig

instance ConfigDimensions DocumentVerificationConfigDimensions where
  type ConfigTypeOf DocumentVerificationConfigDimensions = 'DocumentVerificationConfig
  type ConfigValueTypeOf DocumentVerificationConfigDimensions = [DT.DocumentVerificationConfig]
  getConfigType _ = DocumentVerificationConfig
  configDBFetch a = Just (QDVC.findAllByMerchantOpCityId Nothing Nothing (Id a.merchantOperatingCityId))
  getConfigList a =
    LCP.resolveConfigList
      a
      (LYT.DRIVER_CONFIG DocumentVerificationConfig)
      (Id a.merchantOperatingCityId)
      (QDVC.findAllByMerchantOpCityId Nothing Nothing (Id a.merchantOperatingCityId))
      [ LCP.DimMatcher (.documentType) (Just . (.documentType)) (==),
        LCP.DimMatcher (.vehicleCategory) (Just . (.vehicleCategory)) (==),
        LCP.DimMatcher (Just . fromMaybe DFO.ALL . (.fleetType)) (Just . (.fleetType)) (==)
      ]
      Nothing
  configFallback a = Just (QDVC.findByDimensions (Id a.merchantOperatingCityId) a.documentType a.vehicleCategory (fromMaybe DFO.ALL a.fleetType))
