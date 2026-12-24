{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.RiderChargePolicy where

import Data.Aeson
import qualified Domain.Types.Extra.MerchantPaymentMethod
import qualified Domain.Types.Extra.RiderCharge
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.VehicleCategory
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Tools.Beam.UtilsTH

data RiderChargePolicy = RiderChargePolicy
  { autoRefundUnspentTopUp :: Kernel.Prelude.Bool,
    createdAt :: Kernel.Prelude.UTCTime,
    driverCancelShortfall :: Kernel.Prelude.Maybe Domain.Types.Extra.RiderCharge.ShortfallPolicy,
    enabled :: Kernel.Prelude.Bool,
    fundingMode :: Kernel.Prelude.Maybe Domain.Types.Extra.RiderCharge.FundingMode,
    graceSeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    holdGraceSeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    id :: Kernel.Types.Id.Id Domain.Types.RiderChargePolicy.RiderChargePolicy,
    isScheduled :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    orderExpiryMinutes :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    paymentInstrument :: Kernel.Prelude.Maybe Domain.Types.Extra.MerchantPaymentMethod.PaymentInstrument,
    purpose :: Domain.Types.Extra.RiderCharge.ChargePurpose,
    refundsEnabled :: Kernel.Prelude.Bool,
    settleDelaySec :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    shortfall :: Domain.Types.Extra.RiderCharge.ShortfallPolicy,
    timing :: Domain.Types.Extra.RiderCharge.ChargeTiming,
    topUpShape :: Kernel.Prelude.Maybe Domain.Types.Extra.RiderCharge.TopUpShape,
    updatedAt :: Kernel.Prelude.UTCTime,
    vehicleCategory :: Kernel.Prelude.Maybe Domain.Types.VehicleCategory.VehicleCategory
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)
