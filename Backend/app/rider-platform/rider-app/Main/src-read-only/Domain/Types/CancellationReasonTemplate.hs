{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.CancellationReasonTemplate where

import Data.Aeson
import qualified Domain.Types.Extra.CancellationReasonTemplate
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.ServiceTierType
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Tools.Beam.UtilsTH

data CancellationReasonTemplate = CancellationReasonTemplate
  { id :: Kernel.Types.Id.Id Domain.Types.CancellationReasonTemplate.CancellationReasonTemplate,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    reasons :: [Domain.Types.Extra.CancellationReasonTemplate.CancellationReasonItem],
    vehicleServiceTier :: Domain.Types.ServiceTierType.ServiceTierType,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON, Eq, ToSchema)
