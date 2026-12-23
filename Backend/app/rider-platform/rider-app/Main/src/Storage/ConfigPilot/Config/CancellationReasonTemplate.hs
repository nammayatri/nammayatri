{-# OPTIONS_GHC -Wno-orphans #-}

module Storage.ConfigPilot.Config.CancellationReasonTemplate (CancellationReasonTemplateDimensions (..)) where

import qualified Domain.Types.CancellationReasonTemplate as DT
import Domain.Types.ServiceTierType (ServiceTierType)
import Kernel.Prelude
import Kernel.Types.Id
import qualified Lib.ConfigPilot.Interface.Getter as LCP
import Lib.ConfigPilot.Interface.Types
import qualified Lib.Yudhishthira.Types as LYT
import Lib.Yudhishthira.Types.ConfigPilot (ConfigType (..))
import Storage.Beam.Yudhishthira ()
import Storage.Queries.CancellationReasonTemplateCurrent (findAllCurrent)

-- | 'Nothing' for the vehicle lists every row of the city; 'Just' resolves to that vehicle's row only.
-- There is no broader row to fall back to: a vehicle without a row gets the existing (legacy) list.
data CancellationReasonTemplateDimensions = CancellationReasonTemplateDimensions
  { merchantOperatingCityId :: Text,
    vehicleServiceTier :: Maybe ServiceTierType
  }
  deriving (Eq, Show, Generic, ToJSON, FromJSON, ToSchema)

instance ConfigTypeInfo 'CancellationReasonTemplate where
  type DimensionsFor 'CancellationReasonTemplate = CancellationReasonTemplateDimensions
  configTypeValue = CancellationReasonTemplate
  sConfigType = SCancellationReasonTemplate

instance ConfigDimensions CancellationReasonTemplateDimensions where
  type ConfigTypeOf CancellationReasonTemplateDimensions = 'CancellationReasonTemplate
  type ConfigValueTypeOf CancellationReasonTemplateDimensions = [DT.CancellationReasonTemplate]
  getConfigType _ = CancellationReasonTemplate
  configDBFetch a = Just (findAllCurrent (Id a.merchantOperatingCityId))
  getConfigList a =
    LCP.resolveConfigList
      a
      (LYT.RIDER_CONFIG CancellationReasonTemplate)
      (Id a.merchantOperatingCityId)
      (findAllCurrent (Id a.merchantOperatingCityId))
      [LCP.DimMatcher (.vehicleServiceTier) (Just . (.vehicleServiceTier)) (==)]
      Nothing
  configFallback a = Just (findAllCurrent (Id a.merchantOperatingCityId))
