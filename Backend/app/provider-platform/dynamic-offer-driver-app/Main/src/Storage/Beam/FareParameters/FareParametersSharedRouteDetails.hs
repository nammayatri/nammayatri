{-
 Copyright 2022-23, Juspay India Pvt Ltd
 This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License
 as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program
 is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
 or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of
 the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}

module Storage.Beam.FareParameters.FareParametersSharedRouteDetails where

import qualified Database.Beam as B
import Database.Beam.Backend ()
import Kernel.Prelude
import Kernel.Types.Common
import Tools.Beam.UtilsTH

data FareParametersSharedRouteDetailsT f = FareParametersSharedRouteDetailsT
  { fareParametersId :: B.C f Text,
    distanceFare :: B.C f HighPrecMoney,
    timeFare :: B.C f HighPrecMoney,
    seatsFare :: B.C f HighPrecMoney,
    seatsCharged :: B.C f Int,
    occupancyDiscount :: B.C f HighPrecMoney,
    pricedForSeat :: B.C f Bool,
    currency :: B.C f (Maybe Currency)
  }
  deriving (Generic, B.Beamable)

instance B.Table FareParametersSharedRouteDetailsT where
  data PrimaryKey FareParametersSharedRouteDetailsT f
    = Id (B.C f Text)
    deriving (Generic, B.Beamable)
  primaryKey = Id . fareParametersId

type FareParametersSharedRouteDetails = FareParametersSharedRouteDetailsT Identity

$(enableKVPG ''FareParametersSharedRouteDetailsT ['fareParametersId] [])

$(mkTableInstances ''FareParametersSharedRouteDetailsT "fare_parameters_shared_route_details")
