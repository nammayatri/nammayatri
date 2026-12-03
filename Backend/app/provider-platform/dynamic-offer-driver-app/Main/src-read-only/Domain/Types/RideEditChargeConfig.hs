{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.RideEditChargeConfig where

import Data.Aeson
import qualified Domain.Types.BookingUpdateRequest
import qualified Domain.Types.Common
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import Kernel.Utils.TH
import qualified Tools.Beam.UtilsTH

data RideEditChargeConfig = RideEditChargeConfig
  { changeTypes :: [Domain.Types.BookingUpdateRequest.BookingUpdateRequestChangeType],
    createdAt :: Kernel.Prelude.UTCTime,
    enabled :: Kernel.Prelude.Bool,
    id :: Kernel.Types.Id.Id Domain.Types.RideEditChargeConfig.RideEditChargeConfig,
    maxCharge :: Kernel.Prelude.Maybe Kernel.Types.Common.HighPrecMoney,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    slabs :: [Domain.Types.RideEditChargeConfig.RideEditChargeSlab],
    updatedAt :: Kernel.Prelude.UTCTime,
    vehicleServiceTier :: Kernel.Prelude.Maybe Domain.Types.Common.ServiceTierType
  }
  deriving (Generic, Show, ToJSON, FromJSON)

data RideEditChargeDirection
  = SHORTER
  | LONGER
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema)

data RideEditChargeSlab = RideEditChargeSlab
  { direction :: Domain.Types.RideEditChargeConfig.RideEditChargeDirection,
    maxChangeMeters :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    minChangeMeters :: Kernel.Prelude.Int,
    percentage :: Kernel.Prelude.Double
  }
  deriving (Generic, Show, Eq, ToJSON, FromJSON, ToSchema)

$(Tools.Beam.UtilsTH.mkBeamInstancesForEnumAndList ''RideEditChargeDirection)

$(mkHttpInstancesForEnum ''RideEditChargeDirection)
