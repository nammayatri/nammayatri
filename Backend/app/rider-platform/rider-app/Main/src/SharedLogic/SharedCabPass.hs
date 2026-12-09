-- | The city's offset from UTC, read by the corporate shuttle's local-time rules ("SharedLogic.SharedCabPassRules").
module SharedLogic.SharedCabPass
  ( cityTimeDiff,
  )
where

import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.RiderConfig as DRC
import Environment (Flow)
import qualified Environment
import Kernel.Prelude
import Kernel.Types.Id
import Kernel.Utils.Common
import Lib.ConfigPilot.Interface.Types (getConfig)
import Storage.ConfigPilot.Config.RiderConfig (RiderConfigDimensions (..))

cityTimeDiff :: Id DMOC.MerchantOperatingCity -> Flow Seconds
cityTimeDiff cityId = do
  mbRiderConfig <- getConfig (RiderConfigDimensions {merchantOperatingCityId = cityId.getId}) Nothing
  pure $ maybe (Seconds 19800) (\(config :: DRC.RiderConfig) -> config.timeDiffFromUtc) mbRiderConfig
