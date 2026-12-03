{-# LANGUAGE TemplateHaskell #-}

-- | Fleet type and the ownership it implies for drivers attached to the fleet.
-- Lives in its own module (not in the generated FleetOwnerInformation) so that
-- DriverInformation can carry these values without an import cycle
-- (FleetOwnerInformation already imports DriverInformation).
module Domain.Types.FleetOwnership where

import Data.Aeson
import Kernel.Prelude
import qualified Kernel.Storage.ClickhouseV2 as CH
import Kernel.Utils.TH
import Tools.Beam.UtilsTH

-- | ALL is not a fleet's type: it tags document config rows that apply to every driver / fleet.
data FleetType = RENTAL_FLEET | NORMAL_FLEET | BUSINESS_FLEET | ALL
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema, Bounded, Enum)

-- | Whether the driver drives a vehicle they (or their fleet) own, or one rented from a rental fleet.
data VehicleOwnership = Owned | Rented
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema, Bounded, Enum)

-- | Who the driver's business belongs to for finance: the driver themself or the fleet.
data CompanyOwnership = NoCompany | DriverOwned | FleetOwned
  deriving (Eq, Ord, Show, Read, Generic, ToJSON, FromJSON, ToSchema, ToParamSchema, Bounded, Enum)

instance CH.ClickhouseValue FleetType

instance CH.ClickhouseValue VehicleOwnership

instance CH.ClickhouseValue CompanyOwnership

$(mkHttpInstancesForEnum ''FleetType)

$(mkHttpInstancesForEnum ''VehicleOwnership)

$(mkHttpInstancesForEnum ''CompanyOwnership)

$(mkBeamInstancesForEnumAndList ''FleetType)

$(mkBeamInstancesForEnumAndList ''VehicleOwnership)

$(mkBeamInstancesForEnumAndList ''CompanyOwnership)

-- | Ownership implied by the type of fleet a driver is attached to.
-- NORMAL / BUSINESS fleets own the vehicle and the business; a RENTAL fleet rents the
-- vehicle to the driver, who runs their own business.
fleetTypeOwnership :: FleetType -> (VehicleOwnership, CompanyOwnership)
fleetTypeOwnership = \case
  RENTAL_FLEET -> (Rented, DriverOwned)
  _ -> (Owned, FleetOwned)

vehicleOwnershipOf :: FleetType -> VehicleOwnership
vehicleOwnershipOf = fst . fleetTypeOwnership

companyOwnershipOf :: FleetType -> CompanyOwnership
companyOwnershipOf = snd . fleetTypeOwnership
