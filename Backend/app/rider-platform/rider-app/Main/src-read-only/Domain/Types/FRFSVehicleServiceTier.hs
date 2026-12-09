{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.FRFSVehicleServiceTier where

import qualified BecknV2.FRFS.Enums
import Data.Aeson
import qualified Domain.Types.IntegratedBPPConfig
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Kernel.Types.Time
import qualified Tools.Beam.UtilsTH

data FRFSVehicleServiceTier = FRFSVehicleServiceTier
  { _type :: BecknV2.FRFS.Enums.ServiceTierType,
    cancellationDelayThresholdSeconds :: Kernel.Prelude.Maybe Kernel.Types.Time.Seconds,
    cancellationWindowSeconds :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    dashboardCancellationGraceDays :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    dashboardRescheduleGraceDays :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    description :: Kernel.Prelude.Text,
    id :: Kernel.Types.Id.Id Domain.Types.FRFSVehicleServiceTier.FRFSVehicleServiceTier,
    integratedBppConfigId :: Kernel.Types.Id.Id Domain.Types.IntegratedBPPConfig.IntegratedBPPConfig,
    isAirConditioned :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isCancellable :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    isRescheduleAllowed :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    longName :: Kernel.Prelude.Text,
    maxCancellationCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxRescheduleCount :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxRescheduleDaysAhead :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    maxRescheduleTimeAfterStart :: Kernel.Prelude.Maybe Kernel.Types.Time.Seconds,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    payOnBoard :: Kernel.Prelude.Bool,
    providerCode :: Kernel.Prelude.Text,
    shortName :: Kernel.Prelude.Text,
    trainType :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    useLiveForCancellationAndRescheduling :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)
