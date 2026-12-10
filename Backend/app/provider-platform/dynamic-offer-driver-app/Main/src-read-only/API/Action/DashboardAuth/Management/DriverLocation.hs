{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Management.DriverLocation
  ( API,
    handler,
  )
where

import qualified API.Types.ProviderPlatform.Management.DriverLocation
import qualified API.Types.ProviderPlatform.Management.Endpoints.Driver
import qualified Control.Lens
import qualified Dashboard.Common.Driver
import qualified Domain.Action.Dashboard.Management.DriverLocation
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "driverLocation" :> (PostDriverLocationList)

type PostDriverLocationList =
  DashboardUserAuth
    ('DRIVER_OFFER_BPP_MANAGEMENT)
    "PROVIDER_MANAGEMENT/DRIVER_LOCATION/POST_DRIVER_LOCATION_LIST"
    :> API.Types.ProviderPlatform.Management.DriverLocation.PostDriverLocationList

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = postDriverLocationList merchantId city

postDriverLocationList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Kernel.Prelude.Maybe (Kernel.Prelude.Int) -> (Dashboard.Common.Driver.DriverIds -> Environment.FlowHandler API.Types.ProviderPlatform.Management.Endpoints.Driver.DriverLocationRes)))))
postDriverLocationList a6 a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a4 a6 a5
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/DRIVER_LOCATION/POST_DRIVER_LOCATION_LIST" a4 (Kernel.Prelude.Just a1)
        Tools.ActorInfo.withDashboardUserActorInfo a4 $ Domain.Action.Dashboard.Management.DriverLocation.postDriverLocationList a6 a5 a3 a2 a1
    )
