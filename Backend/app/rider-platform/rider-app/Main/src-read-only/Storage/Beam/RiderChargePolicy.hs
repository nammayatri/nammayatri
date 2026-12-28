{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Storage.Beam.RiderChargePolicy where

import qualified Database.Beam as B
import Domain.Types.Common ()
import qualified Domain.Types.Extra.MerchantPaymentMethod
import qualified Domain.Types.Extra.RiderCharge
import qualified Domain.Types.VehicleCategory
import Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Prelude
import Tools.Beam.UtilsTH

data RiderChargePolicyT f = RiderChargePolicyT
  { autoRefundUnspentTopUp :: (B.C f Kernel.Prelude.Bool),
    createdAt :: (B.C f Kernel.Prelude.UTCTime),
    driverCancelShortfall :: (B.C f (Kernel.Prelude.Maybe Domain.Types.Extra.RiderCharge.ShortfallPolicy)),
    enabled :: (B.C f Kernel.Prelude.Bool),
    fundingMode :: (B.C f (Kernel.Prelude.Maybe Domain.Types.Extra.RiderCharge.FundingMode)),
    graceSeconds :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int)),
    holdGraceSeconds :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int)),
    id :: (B.C f Kernel.Prelude.Text),
    isScheduled :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Bool)),
    merchantId :: (B.C f Kernel.Prelude.Text),
    merchantOperatingCityId :: (B.C f Kernel.Prelude.Text),
    orderExpiryMinutes :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int)),
    paymentInstrument :: (B.C f (Kernel.Prelude.Maybe Domain.Types.Extra.MerchantPaymentMethod.PaymentInstrument)),
    purpose :: (B.C f Domain.Types.Extra.RiderCharge.ChargePurpose),
    refundsEnabled :: (B.C f Kernel.Prelude.Bool),
    settleDelaySec :: (B.C f (Kernel.Prelude.Maybe Kernel.Prelude.Int)),
    shortfall :: (B.C f Domain.Types.Extra.RiderCharge.ShortfallPolicy),
    timing :: (B.C f Domain.Types.Extra.RiderCharge.ChargeTiming),
    topUpShape :: (B.C f (Kernel.Prelude.Maybe Domain.Types.Extra.RiderCharge.TopUpShape)),
    updatedAt :: (B.C f Kernel.Prelude.UTCTime),
    vehicleCategory :: (B.C f (Kernel.Prelude.Maybe Domain.Types.VehicleCategory.VehicleCategory))
  }
  deriving (Generic, B.Beamable)

instance B.Table RiderChargePolicyT where
  data PrimaryKey RiderChargePolicyT f = RiderChargePolicyId (B.C f Kernel.Prelude.Text) deriving (Generic, B.Beamable)
  primaryKey = RiderChargePolicyId . id

type RiderChargePolicy = RiderChargePolicyT Identity

$(enableKVPG (''RiderChargePolicyT) [('id)] [])

$(mkTableInstances (''RiderChargePolicyT) "rider_charge_policy")
