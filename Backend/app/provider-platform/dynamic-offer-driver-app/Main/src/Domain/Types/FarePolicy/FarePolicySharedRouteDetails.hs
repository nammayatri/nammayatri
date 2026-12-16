{-
 Copyright 2022-23, Juspay India Pvt Ltd
 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program
 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of
 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Domain.Types.FarePolicy.FarePolicySharedRouteDetails where

import Data.Aeson as DA
import Domain.Types.Common
import Domain.Types.FarePolicy.Common as DFPC
import Kernel.Prelude
import Kernel.Types.Common

-- | A shared-route run's fare policy: one config prices both sides of the money. The run side is the driver's fare,
-- priced on the run's distance and time as a progressive fare is, plus a charge per seat sold (the driver earns with
-- occupancy, never below 'minSeats'). The seat side is each rider's own fare, priced on their leg (by distance or by
-- stops passed), discounted by how many seats the run has sold, and capped. The calculator picks the side from the
-- 'SharedLogic.FareCalculator.SharingParams' it is given; without them it prices the run with no seats sold.
data FPSharedRouteDetailsD (s :: UsageSafety) = FPSharedRouteDetails
  { -- run side (the driver's fare)
    baseFare :: HighPrecMoney,
    perKmRate :: HighPrecMoney,
    perMinRate :: Maybe HighPrecMoney,
    perSeatCharge :: HighPrecMoney,
    minSeats :: Int,
    -- seat side (each rider's fare)
    seatBaseFare :: HighPrecMoney,
    perKmSeatRate :: Maybe HighPrecMoney,
    perStopSeatRate :: Maybe HighPrecMoney,
    maxSeatFare :: Maybe HighPrecMoney,
    seatOccupancyDiscounts :: [FPSharedRouteOccupancyDiscount],
    currency :: Currency,
    nightShiftCharge :: Maybe DFPC.NightShiftCharge,
    waitingChargeInfo :: Maybe DFPC.WaitingChargeInfo
  }
  deriving (Generic, Show, ToSchema)

-- | A seat is this much cheaper (percent of its gross fare) once the run has sold at least this many seats; the row
-- with the highest reached threshold applies.
data FPSharedRouteOccupancyDiscount = FPSharedRouteOccupancyDiscount
  { minSeatsSold :: Int,
    discountPercentage :: Double
  }
  deriving (Generic, Show, Eq, ToSchema, FromJSON, ToJSON)

type FPSharedRouteDetails = FPSharedRouteDetailsD 'Safe

instance FromJSON (FPSharedRouteDetailsD 'Unsafe)

instance ToJSON (FPSharedRouteDetailsD 'Unsafe)

instance FromJSON (FPSharedRouteDetailsD 'Safe)

instance ToJSON (FPSharedRouteDetailsD 'Safe)

-- | The discount a seat gets at this occupancy: the steepest row whose threshold the seats sold reach, else none.
seatOccupancyDiscountPercentage :: [FPSharedRouteOccupancyDiscount] -> Int -> Double
seatOccupancyDiscountPercentage discounts seatsSold =
  case [d.discountPercentage | d <- discounts, d.minSeatsSold <= seatsSold] of
    [] -> 0
    reached -> maximum reached
