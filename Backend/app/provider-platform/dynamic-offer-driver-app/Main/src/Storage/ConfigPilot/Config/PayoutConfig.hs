{-# OPTIONS_GHC -Wno-deprecations #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Storage.ConfigPilot.Config.PayoutConfig (PayoutConfigDimensions (..)) where

import qualified Domain.Types.PayoutConfig as DT
import qualified Domain.Types.VehicleCategory
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common (withTryCatch)
import qualified Lib.ConfigPilot.Interface.Getter as LCP
import Lib.ConfigPilot.Interface.Types
import qualified Lib.Payment.Payout.Alert as PayoutAlert
import qualified Lib.Yudhishthira.Types as LYT
import Lib.Yudhishthira.Types.ConfigPilot (ConfigType (..))
import Storage.Beam.Yudhishthira ()
import qualified Storage.Queries.PayoutConfig as QPC

data PayoutConfigDimensions = PayoutConfigDimensions
  { merchantOperatingCityId :: Text,
    vehicleCategory :: Maybe Domain.Types.VehicleCategory.VehicleCategory,
    isPayoutEnabled :: Maybe Kernel.Prelude.Bool
  }
  deriving (Eq, Show, Generic, ToJSON, FromJSON, ToSchema)

instance ConfigTypeInfo 'PayoutConfig where
  type DimensionsFor 'PayoutConfig = PayoutConfigDimensions
  configTypeValue = PayoutConfig
  sConfigType = SPayoutConfig

instance ConfigDimensions PayoutConfigDimensions where
  type ConfigTypeOf PayoutConfigDimensions = 'PayoutConfig
  type ConfigValueTypeOf PayoutConfigDimensions = [DT.PayoutConfig]
  getConfigType _ = PayoutConfig
  configDBFetch a = Just (QPC.findAllByMerchantOpCityId (Id a.merchantOperatingCityId))
  getConfigList a = do
    configs <- readRows a
    -- A read for enabled rows comes back empty for a missing row and for a disabled one; look again to tell them apart.
    -- That look is only for the count: if it fails, skip the count and keep the first answer.
    mbAllRows <-
      if null configs && a.isPayoutEnabled == Just True
        then either (const Nothing) Just <$> withTryCatch "payoutConfig:settingState" (readRows a {isPayoutEnabled = Nothing})
        else pure (Just configs)
    unless (a.isPayoutEnabled == Just False) $
      whenJust mbAllRows $ \allRows ->
        PayoutAlert.reportPayoutSetting "payout_config" a.merchantOperatingCityId (maybe "ANY" show a.vehicleCategory) (map (.isPayoutEnabled) allRows)
    pure configs
    where
      readRows (dims :: PayoutConfigDimensions) =
        LCP.resolveConfigList
          dims
          (LYT.DRIVER_CONFIG PayoutConfig)
          (Id dims.merchantOperatingCityId)
          (QPC.findAllByMerchantOpCityId (Id dims.merchantOperatingCityId))
          [ LCP.DimMatcher (.vehicleCategory) (Just . (.vehicleCategory)) (==),
            LCP.DimMatcher (.isPayoutEnabled) (Just . (.isPayoutEnabled)) (==)
          ]
          Nothing
  configFallback a = Just (QPC.findByDimensions (Id a.merchantOperatingCityId) a.vehicleCategory a.isPayoutEnabled)
