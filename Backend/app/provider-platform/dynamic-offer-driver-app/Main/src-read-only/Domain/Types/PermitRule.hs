{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.PermitRule where

import Data.Aeson
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified SharedLogic.Permit.Types
import qualified Tools.Beam.UtilsTH

data PermitRule = PermitRule
  { clause :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    code :: Kernel.Prelude.Text,
    conditions :: Data.Aeson.Value,
    createdAt :: Kernel.Prelude.UTCTime,
    enabled :: Kernel.Prelude.Bool,
    id :: Kernel.Types.Id.Id Domain.Types.PermitRule.PermitRule,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    outcome :: SharedLogic.Permit.Types.PermitRuleOutcome,
    outcomeValue :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    permitType :: SharedLogic.Permit.Types.PermitType,
    priority :: Kernel.Prelude.Int,
    stages :: [SharedLogic.Permit.Types.PermitRuleStage],
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show, Eq, ToJSON, FromJSON)
