{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Lib.Permit.Domain.Types.PermitConfig where

import Data.Aeson
import qualified Kernel.Beam.Lib.UtilsTH
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Lib.Permit.Domain.Types.Common
import qualified Lib.Permit.Types
import qualified Tools.Beam.UtilsTH

data PermitConfig = PermitConfig
  { createdAt :: Kernel.Prelude.UTCTime,
    emergencyContacts :: [Lib.Permit.Types.EmergencyContact],
    enabled :: Kernel.Prelude.Bool,
    maxResubmissions :: Kernel.Prelude.Int,
    merchantId :: Kernel.Types.Id.Id Lib.Permit.Domain.Types.Common.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Lib.Permit.Domain.Types.Common.MerchantOperatingCity,
    permitType :: Lib.Permit.Types.PermitType,
    referencePrefix :: Kernel.Prelude.Text,
    rejectionReasons :: [Kernel.Prelude.Text],
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show, Eq, ToJSON, FromJSON)
