{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.AppManagement.Driver
  ( API,
    handler,
  )
where

import qualified API.Types.Dashboard.AppManagement.Driver
import qualified Control.Lens
import qualified Data.Time.Calendar
import qualified Domain.Action.Dashboard.AppManagement.Driver
import qualified Domain.Action.DashboardAuth.AppManagement.Driver
import qualified "this" Domain.Action.UI.Ride
import qualified Domain.Types.Merchant
import qualified "this" Domain.Types.Person
import qualified "this" Domain.Types.Ride
import qualified Environment
import EulerHS.Prelude hiding (sortBy, sortOn)
import qualified Kernel.Prelude
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "driver" :> (GetDriverFleetListRides)

type GetDriverFleetListRides =
  DashboardUserAuth
    ('DRIVER_OFFER_BPP_MANAGEMENT)
    "PROVIDER_APP_MANAGEMENT/DRIVER/GET_DRIVER_FLEET_LIST_RIDES"
    :> API.Types.Dashboard.AppManagement.Driver.GetDriverFleetListRides

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Environment.FlowServer API
handler merchantId city = getDriverFleetListRides merchantId city

getDriverFleetListRides :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.Person.Person -> Kernel.Prelude.Maybe Kernel.Prelude.Integer -> Kernel.Prelude.Maybe Kernel.Prelude.Integer -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Prelude.Maybe Domain.Types.Ride.RideStatus -> Kernel.Prelude.Maybe Data.Time.Calendar.Day -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Environment.FlowHandler Domain.Action.UI.Ride.DriverRideListRes
getDriverFleetListRides merchantShortId opCity dashboardUser driverId limit offset onlyActive status day fleetOwnerId numOfDays financeData =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.AppManagement.Driver.getDriverFleetListRides merchantShortId opCity dashboardUser driverId limit offset onlyActive status day fleetOwnerId numOfDays financeData
    )
