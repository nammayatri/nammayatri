{-
 Copyright 2022-23, Juspay India Pvt Ltd

 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

-- | What the judge's behaviours ('SharedLogic.BehaviourManagement.Judge.judgeRunOrder') need to know
-- about a ride to decide whether it counts for them. One value, built one way, serves the offence
-- and rating helpers and both '0' hooks, so one eligibility rule ('SharedLogic.BehaviourManagement.Packs.isEligibleRide')
-- gives every caller the same answer for the same ride.
--
-- Kept free of every behaviour module (it imports only domain types) because the packs import it
-- and the judge imports the packs.
module SharedLogic.BehaviourManagement.RideFacts
  ( RideFacts (..),
    ZeroMoment (..),
    mkRideFacts,
  )
where

import qualified Domain.Types.Common as DCommon
import qualified Domain.Types.MerchantOperatingCity as DMOC
import qualified Domain.Types.Person as DP
import qualified Domain.Types.Ride as DRide
import qualified Domain.Types.VehicleVariant as DVV
import Kernel.Prelude
import Kernel.Types.Id

-- | When a behaviour writes its '0' (an eligible ride) into its events window.
data ZeroMoment
  = -- | the ride starts ('tripStartTime' is set)
    AtStart
  | -- | the ride is assigned to the driver (the ride exists)
    AtAssign
  | -- | the rider rates the ride: written by the rating itself, not by the assign/start hooks
    OnRideRated
  deriving (Eq, Show)

data RideFacts = RideFacts
  { rideId :: Id DRide.Ride,
    driverId :: Id DP.Person,
    merchantOperatingCityId :: Id DMOC.MerchantOperatingCity,
    tripCategory :: DCommon.TripCategory,
    -- | not on the ride: the caller takes it from the booking it holds
    vehicleServiceTier :: DCommon.ServiceTierType,
    isAirConditioned :: Maybe Bool,
    vehicleServiceTierAirConditioned :: Maybe Double,
    vehicleVariant :: Maybe DVV.VehicleVariant,
    tripStartTime :: Maybe UTCTime,
    tripEndTime :: Maybe UTCTime,
    createdAt :: UTCTime
  }
  deriving (Show)

-- | The only builder. Every field but the service tier is on the ride; the tier comes from whichever
-- booking the caller holds (a full booking at assign and start, a lite one in the complaint paths).
mkRideFacts :: DRide.Ride -> DCommon.ServiceTierType -> RideFacts
mkRideFacts ride serviceTier =
  RideFacts
    { rideId = ride.id,
      driverId = ride.driverId,
      merchantOperatingCityId = ride.merchantOperatingCityId,
      tripCategory = ride.tripCategory,
      vehicleServiceTier = serviceTier,
      isAirConditioned = ride.isAirConditioned,
      vehicleServiceTierAirConditioned = ride.vehicleServiceTierAirConditioned,
      vehicleVariant = ride.vehicleVariant,
      tripStartTime = ride.tripStartTime,
      tripEndTime = ride.tripEndTime,
      createdAt = ride.createdAt
    }
