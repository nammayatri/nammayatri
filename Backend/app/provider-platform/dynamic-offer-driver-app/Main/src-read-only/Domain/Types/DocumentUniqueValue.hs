{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.DocumentUniqueValue where

import Data.Aeson
import qualified Domain.Types.DocumentVerificationConfig
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Kernel.External.Encryption
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Tools.Beam.UtilsTH

data DocumentUniqueValue = DocumentUniqueValue
  { documentType :: Domain.Types.DocumentVerificationConfig.DocumentType,
    fieldKey :: Kernel.Prelude.Text,
    id :: Kernel.Types.Id.Id Domain.Types.DocumentUniqueValue.DocumentUniqueValue,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    ownerId :: Kernel.Prelude.Text,
    valueHash :: Kernel.External.Encryption.DbHash,
    createdAt :: Kernel.Prelude.UTCTime,
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show, Eq)
