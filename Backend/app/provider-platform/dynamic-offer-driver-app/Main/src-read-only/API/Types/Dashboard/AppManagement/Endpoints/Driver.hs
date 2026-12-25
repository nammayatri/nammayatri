{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.Dashboard.AppManagement.Endpoints.Driver where

import qualified Data.Aeson
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified Data.Time.Calendar
import qualified "this" Domain.Action.UI.Ride
import qualified "this" Domain.Types.Person
import qualified "this" Domain.Types.Ride
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.Prelude
import Kernel.Types.Common
import qualified Kernel.Types.Id
import Servant

type GetDriverFleetListRides =
  "fleet" :> "listRides" :> Capture "driverId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> QueryParam "limit" Kernel.Prelude.Integer
    :> QueryParam
         "offset"
         Kernel.Prelude.Integer
    :> QueryParam "onlyActive" Kernel.Prelude.Bool
    :> QueryParam
         "status"
         Domain.Types.Ride.RideStatus
    :> QueryParam
         "day"
         Data.Time.Calendar.Day
    :> QueryParam
         "fleetOwnerId"
         Kernel.Prelude.Text
    :> QueryParam
         "numOfDays"
         Kernel.Prelude.Int
    :> QueryParam
         "financeData"
         Kernel.Prelude.Bool
    :> Get
         ('[JSON])
         Domain.Action.UI.Ride.DriverRideListRes

data DriverUserActionType
  = GET_DRIVER_FLEET_LIST_RIDES
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToSchema)

instance ToJSON DriverUserActionType where
  toJSON (GET_DRIVER_FLEET_LIST_RIDES) = Data.Aeson.String "GET_DRIVER_FLEET_LIST_RIDES"

instance FromJSON DriverUserActionType where
  parseJSON (Data.Aeson.String "GET_DRIVER_FLEET_LIST_RIDES") = pure GET_DRIVER_FLEET_LIST_RIDES
  parseJSON _ = fail "GET_DRIVER_FLEET_LIST_RIDES expected"

$(Data.Singletons.TH.genSingletons [(''DriverUserActionType)])
