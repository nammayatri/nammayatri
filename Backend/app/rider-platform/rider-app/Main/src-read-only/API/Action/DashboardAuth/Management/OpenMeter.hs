{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Management.OpenMeter
  ( API,
    handler,
  )
where

import qualified API.Types.RiderPlatform.Management.OpenMeter
import qualified Control.Lens
import qualified Dashboard.Common
import qualified Domain.Action.Dashboard.OpenMeter
import qualified Domain.Types.Merchant
import qualified Domain.Types.OpenMeterRide
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (sortOn)
import qualified Kernel.Prelude
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "openMeter" :> (GetOpenMeterRideList :<|> GetOpenMeterRideInfo)

type GetOpenMeterRideList = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/OPEN_METER/GET_OPEN_METER_RIDE_LIST" :> API.Types.RiderPlatform.Management.OpenMeter.GetOpenMeterRideList

type GetOpenMeterRideInfo = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/OPEN_METER/GET_OPEN_METER_RIDE_INFO" :> API.Types.RiderPlatform.Management.OpenMeter.GetOpenMeterRideInfo

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = getOpenMeterRideList merchantId city :<|> getOpenMeterRideInfo merchantId city

getOpenMeterRideList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Dashboard.Common.Customer) -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Domain.Types.OpenMeterRide.OpenMeterRideStatus -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Environment.FlowHandler API.Types.RiderPlatform.Management.OpenMeter.OpenMeterRideListRes))))))))
getOpenMeterRideList merchantShortId opCity dashboardUser customerId from limit offset status to =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.OpenMeter.getOpenMeterRideList merchantShortId opCity customerId from limit offset status to
    )

getOpenMeterRideInfo :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.OpenMeterRide.OpenMeterRide -> Environment.FlowHandler API.Types.RiderPlatform.Management.OpenMeter.OpenMeterRideInfoRes)))
getOpenMeterRideInfo merchantShortId opCity dashboardUser rideId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.OpenMeter.getOpenMeterRideInfo merchantShortId opCity rideId
    )
