{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.DocumentOnboardingFlowConfig where

import Data.Aeson
import qualified Domain.Types.FleetOwnership
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.VehicleCategory
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Tools.Beam.UtilsTH

data DocumentOnboardingFlowConfig = DocumentOnboardingFlowConfig
  { content :: Kernel.Prelude.Text,
    iconUrl :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    isHidden :: Kernel.Prelude.Bool,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    onboardingType :: Domain.Types.FleetOwnership.OnboardingType,
    order :: Kernel.Prelude.Int,
    title :: Kernel.Prelude.Text,
    vehicleCategory :: Domain.Types.VehicleCategory.VehicleCategory,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)
