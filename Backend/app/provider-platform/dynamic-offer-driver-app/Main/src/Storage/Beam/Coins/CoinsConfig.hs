{-
  Copyright 2022-23, Juspay India Pvt Ltd

  This program is free software: you can redistribute it and/or modify it under the terms of the GNU Affero General Public License

  as published by the Free Software Foundation, either version 3 of the License, or (at your option) any later version. This program

  is distributed in the hope that it will be useful, but WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY

  or FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more details. You should have received a copy of

  the GNU Affero General Public License along with this program. If not, see <https://www.gnu.org/licenses/>.
-}
{-# LANGUAGE InstanceSigs #-}

module Storage.Beam.Coins.CoinsConfig where

import qualified Database.Beam as B
import qualified Domain.Types.Common as DTC
import Domain.Types.VehicleCategory as DTV
import Kernel.Beam.Lib.UtilsTH
import Kernel.Prelude
import Kernel.Types.Common ()
import qualified Kernel.Types.TimeBound as TB
import Lib.DriverCoins.Types as DCT

data CoinsConfigT f = CoinsConfigT
  { id :: B.C f Text,
    eventFunction :: B.C f DCT.DriverCoinsFunctionType,
    eventName :: B.C f Text,
    displayName :: B.C f (Maybe Text),
    merchantId :: B.C f Text,
    merchantOptCityId :: B.C f Text,
    coins :: B.C f Int,
    expirationAt :: B.C f (Maybe Int),
    active :: B.C f Bool,
    vehicleCategory :: B.C f (Maybe DTV.VehicleCategory),
    tripCategoryType :: B.C f (Maybe DCT.TripCategoryType),
    serviceTierType :: B.C f (Maybe DTC.ServiceTierType),
    timeBounds :: B.C f (Maybe TB.TimeBound)
  }
  deriving (Generic, B.Beamable)

instance B.Table CoinsConfigT where
  data PrimaryKey CoinsConfigT f
    = Id (B.C f Text)
    deriving (Generic, B.Beamable)
  primaryKey = Id . id

type CoinsConfig = CoinsConfigT Identity

$(enableKVPG ''CoinsConfigT ['id] [['merchantId]])

$(mkTableInstances ''CoinsConfigT "coin_config" "atlas_driver_offer_bpp")
