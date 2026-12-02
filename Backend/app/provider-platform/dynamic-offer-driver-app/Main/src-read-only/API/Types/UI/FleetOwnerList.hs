{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.UI.FleetOwnerList where

import Data.OpenApi (ToSchema)
import qualified Domain.Types.DriverInformation
import qualified Domain.Types.FleetOwnership
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import EulerHS.Prelude hiding (id)
import qualified Kernel.External.Payment.Stripe.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.Id
import Servant
import Tools.Auth

data FleetOwnerListItem = FleetOwnerListItem
  { fleetOwnerId :: Kernel.Types.Id.Id Domain.Types.Person.Person,
    fleetOwnerName :: Kernel.Prelude.Text,
    merchantId :: Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    merchantOperatingCityId :: Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity,
    fleetType :: Domain.Types.FleetOwnership.FleetType,
    vehicleOwnership :: Kernel.Prelude.Maybe Domain.Types.FleetOwnership.VehicleOwnership,
    enabled :: Kernel.Prelude.Bool,
    verified :: Kernel.Prelude.Bool,
    approved :: Kernel.Prelude.Maybe Kernel.Prelude.Bool,
    blocked :: Kernel.Prelude.Bool,
    isEligibleForSubscription :: Kernel.Prelude.Bool,
    address :: Kernel.Prelude.Maybe Kernel.External.Payment.Stripe.Types.Address,
    fleetName :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    email :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    mobileNumber :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    disabledReasonFlag :: Kernel.Prelude.Maybe Domain.Types.DriverInformation.DisabledReasonFlag,
    mobileCountryCode :: Kernel.Prelude.Maybe Kernel.Prelude.Text,
    createdAt :: Kernel.Prelude.Maybe Kernel.Prelude.UTCTime,
    docsVerificationStatusUpdatedAt :: Kernel.Prelude.UTCTime
  }
  deriving stock (Generic)
  deriving anyclass (ToJSON, FromJSON, ToSchema)
