{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Lib.Permit.Domain.Types.PermitRule where

import Data.Aeson
import qualified Kernel.Beam.Lib.UtilsTH
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Lib.Permit.Domain.Types.Common
import qualified Lib.Permit.Types
import qualified Tools.Beam.UtilsTH

data PermitRule = PermitRule
  { clause :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    code :: Kernel.Prelude.Text,
    conditions :: Data.Aeson.Value,
    createdAt :: Kernel.Prelude.UTCTime,
    enabled :: Kernel.Prelude.Bool,
    id :: Kernel.Types.Id.Id Lib.Permit.Domain.Types.PermitRule.PermitRule,
    merchantId :: Kernel.Types.Id.Id Lib.Permit.Domain.Types.Common.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Lib.Permit.Domain.Types.Common.MerchantOperatingCity,
    outcome :: Lib.Permit.Types.PermitRuleOutcome,
    outcomeValue :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    permitType :: Lib.Permit.Types.PermitType,
    priority :: Kernel.Prelude.Int,
    stages :: [Lib.Permit.Types.PermitRuleStage],
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show, Eq, ToJSON, FromJSON)
