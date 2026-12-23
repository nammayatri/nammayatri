module Domain.Types.ParkingRole
  ( ParkingRole (..),
    roleName,
    parkingRoleOf,
  )
where

import Kernel.Prelude

-- | The parking dashboard roles code has rules for. Roles are rows (Domain.Types.Role) matched by name; the names live only here.
data ParkingRole = CityManager | AreaManager | Marshal | TrafficPolice | TowingAgency | TowingAgent
  deriving (Eq, Show, Enum, Bounded)

roleName :: ParkingRole -> Text
roleName = \case
  CityManager -> "PARKING_CITY_MANAGER"
  AreaManager -> "PARKING_AREA_MANAGER"
  Marshal -> "PARKING_MARSHAL"
  TrafficPolice -> "TRAFFIC_POLICE"
  TowingAgency -> "TOWING_AGENCY"
  TowingAgent -> "TOWING_AGENT"

parkingRoleOf :: Text -> Maybe ParkingRole
parkingRoleOf name = find ((== name) . roleName) [minBound .. maxBound]
