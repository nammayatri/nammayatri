{-
 Copyright 2022-23, Juspay India Pvt Ltd
 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program
 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of
 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Storage.Beam.FarePolicy.FarePolicySharedRouteDetails where

import qualified Database.Beam as B
import qualified Domain.Types.FarePolicy as Domain
import Domain.Types.UtilsTH
import Kernel.Prelude
import Kernel.Types.Common hiding (id)
import qualified Kernel.Types.Id as KTI
import Tools.Beam.UtilsTH

data FarePolicySharedRouteDetailsT f = FarePolicySharedRouteDetailsT
  { farePolicyId :: B.C f Text,
    baseFare :: B.C f HighPrecMoney,
    perKmRate :: B.C f HighPrecMoney,
    perMinRate :: B.C f (Maybe HighPrecMoney),
    perSeatCharge :: B.C f HighPrecMoney,
    minSeats :: B.C f Int,
    seatBaseFare :: B.C f HighPrecMoney,
    perKmSeatRate :: B.C f (Maybe HighPrecMoney),
    perStopSeatRate :: B.C f (Maybe HighPrecMoney),
    maxSeatFare :: B.C f (Maybe HighPrecMoney),
    seatOccupancyDiscounts :: B.C f (Maybe Value),
    currency :: B.C f (Maybe Currency),
    nightShiftCharge :: B.C f (Maybe Domain.NightShiftCharge),
    freeWaitingTime :: B.C f (Maybe Minutes),
    waitingCharge :: B.C f (Maybe Domain.WaitingCharge)
  }
  deriving (Generic, B.Beamable)

instance B.Table FarePolicySharedRouteDetailsT where
  data PrimaryKey FarePolicySharedRouteDetailsT f
    = Id (B.C f Text)
    deriving (Generic, B.Beamable)
  primaryKey = Id . farePolicyId

type FarePolicySharedRouteDetails = FarePolicySharedRouteDetailsT Identity

type FullFarePolicySharedRouteDetails = (KTI.Id Domain.FarePolicy, Domain.FPSharedRouteDetails)

$(enableKVPG ''FarePolicySharedRouteDetailsT ['farePolicyId] [])

$(mkTableInstances ''FarePolicySharedRouteDetailsT "fare_policy_shared_route_details")

$(mkCacParseInstance ''FarePolicySharedRouteDetailsT)
