{-# LANGUAGE ApplicativeDo #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module Domain.Types.VehicleDetails where

import Data.Aeson
import qualified Data.Text
import qualified Domain.Types.FleetOwnership
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.VehicleVariant
import Kernel.Prelude
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import qualified Tools.Beam.UtilsTH

data VehicleDetails = VehicleDetails
  { acAvailable :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    capacity :: Kernel.Prelude.Maybe Kernel.Prelude.Int,
    id :: Kernel.Types.Id.Id Domain.Types.VehicleDetails.VehicleDetails,
    make :: Data.Text.Text,
    model :: Data.Text.Text,
    specificCountry :: Kernel.Prelude.Maybe Kernel.Types.Beckn.Context.Country,
    specificMerchantOperatingCityId :: Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity),
    vehicleType :: Kernel.Prelude.Maybe Domain.Types.FleetOwnership.VehicleType,
    vehicleVariant :: Domain.Types.VehicleVariant.VehicleVariant,
    year :: Kernel.Prelude.Maybe Kernel.Prelude.Int
  }
  deriving (Generic, Show, ToJSON, FromJSON, ToSchema)
