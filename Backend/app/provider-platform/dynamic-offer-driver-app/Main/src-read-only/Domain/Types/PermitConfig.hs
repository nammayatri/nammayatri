{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.PermitConfig where

import Data.Aeson
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified SharedLogic.Permit.Types
import qualified Tools.Beam.UtilsTH

data PermitConfig = PermitConfig
  { createdAt :: Kernel.Prelude.UTCTime,
    emergencyContacts :: [SharedLogic.Permit.Types.EmergencyContact],
    enabled :: Kernel.Prelude.Bool,
    maxResubmissions :: Kernel.Prelude.Int,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    permitType :: SharedLogic.Permit.Types.PermitType,
    recordEvents :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    referencePrefix :: Kernel.Prelude.Text,
    rejectionReasons :: [Kernel.Prelude.Text],
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show, Eq, ToJSON, FromJSON)
