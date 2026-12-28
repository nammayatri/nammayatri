{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.SupportRefundConfig where

import Data.Aeson
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.RefundRequest
import Kernel.Prelude
import qualified Kernel.Types.Common
import qualified Kernel.Types.Id
import qualified Tools.Beam.UtilsTH

data SupportRefundConfig = SupportRefundConfig
  { bands :: [Domain.Types.SupportRefundConfig.SupportRefundBandRule],
    createdAt :: Kernel.Prelude.UTCTime,
    enabled :: Kernel.Prelude.Bool,
    heldMaxDays :: Kernel.Prelude.Int,
    holdThreshold :: Kernel.Types.Common.HighPrecMoney,
    id :: Kernel.Types.Id.Id Domain.Types.SupportRefundConfig.SupportRefundConfig,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    stepTimerHours :: Kernel.Prelude.Int,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)

data SupportRefundBandRule = SupportRefundBandRule
  { band :: Domain.Types.RefundRequest.SupportRefundBand,
    proofRequired :: Kernel.Prelude.Bool,
    raisedByOpsManager :: Kernel.Prelude.Bool,
    steps :: [Domain.Types.RefundRequest.SupportRefundPool],
    upTo :: Kernel.Types.Common.HighPrecMoney
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema, Eq)
