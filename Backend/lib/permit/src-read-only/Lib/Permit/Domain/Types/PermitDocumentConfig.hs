{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Lib.Permit.Domain.Types.PermitDocumentConfig where

import Data.Aeson
import qualified Kernel.Beam.Lib.UtilsTH
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Lib.Permit.Domain.Types.Common
import qualified Lib.Permit.Domain.Types.PermitApplicationDocument
import qualified Lib.Permit.Types
import qualified Tools.Beam.UtilsTH

data PermitDocumentConfig = PermitDocumentConfig
  { checkExpiry :: Kernel.Prelude.Bool,
    createdAt :: Kernel.Prelude.UTCTime,
    displayOrder :: Kernel.Prelude.Int,
    documentType :: Lib.Permit.Domain.Types.PermitApplicationDocument.PermitDocumentType,
    isMandatory :: Kernel.Prelude.Bool,
    lifetimeAllowed :: Kernel.Prelude.Bool,
    merchantId :: Kernel.Types.Id.Id Lib.Permit.Domain.Types.Common.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Lib.Permit.Domain.Types.Common.MerchantOperatingCity,
    permitType :: Lib.Permit.Types.PermitType,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show, Eq, ToJSON, FromJSON)
