{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.FRFSFleetBadge where

import Data.Aeson
import qualified Data.Text
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import Kernel.Prelude
import qualified Kernel.Types.Id
import qualified Tools.Beam.UtilsTH

data FRFSFleetBadge = FRFSFleetBadge
  { badgeCount :: Kernel.Prelude.Int,
    badgeKey :: Data.Text.Text,
    createdAt :: Kernel.Prelude.UTCTime,
    fleetNumber :: Data.Text.Text,
    gtfsId :: Data.Text.Text,
    id :: Kernel.Types.Id.Id Domain.Types.FRFSFleetBadge.FRFSFleetBadge,
    merchantId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.Merchant.Merchant),
    merchantOperatingCityId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity),
    updatedAt :: Kernel.Prelude.UTCTime
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)
