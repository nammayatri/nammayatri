{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Management.DriverOnlineTime
  ( API,
    handler,
  )
where

import qualified API.Types.ProviderPlatform.Management.DriverOnlineTime
import qualified Control.Lens
import qualified Domain.Action.Dashboard.Management.DriverOnlineTime
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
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

type API = "driverOnlineTime" :> (PostDriverOnlineTimeDriverOnlineTime :<|> PostDriverOnlineTimeDriverOnlineTimeSingle)

type PostDriverOnlineTimeDriverOnlineTime =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/DRIVER_ONLINE_TIME/POST_DRIVER_ONLINE_TIME_DRIVER_ONLINE_TIME"
    :> API.Types.ProviderPlatform.Management.DriverOnlineTime.PostDriverOnlineTimeDriverOnlineTime

type PostDriverOnlineTimeDriverOnlineTimeSingle =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/DRIVER_ONLINE_TIME/POST_DRIVER_ONLINE_TIME_DRIVER_ONLINE_TIME_SINGLE"
    :> API.Types.ProviderPlatform.Management.DriverOnlineTime.PostDriverOnlineTimeDriverOnlineTimeSingle

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Environment.FlowServer API
handler merchantId city = postDriverOnlineTimeDriverOnlineTime merchantId city :<|> postDriverOnlineTimeDriverOnlineTimeSingle merchantId city

postDriverOnlineTimeDriverOnlineTime :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.ProviderPlatform.Management.DriverOnlineTime.DriverOnlineTimeReq -> Environment.FlowHandler API.Types.ProviderPlatform.Management.DriverOnlineTime.DriverOnlineTimeResp
postDriverOnlineTimeDriverOnlineTime merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/DRIVER_ONLINE_TIME/POST_DRIVER_ONLINE_TIME_DRIVER_ONLINE_TIME" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.DriverOnlineTime.postDriverOnlineTimeDriverOnlineTime merchantShortId opCity req
    )

postDriverOnlineTimeDriverOnlineTimeSingle :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.ProviderPlatform.Management.DriverOnlineTime.DriverOnlineTimeSingleReq -> Environment.FlowHandler API.Types.ProviderPlatform.Management.DriverOnlineTime.DriverOnlineTimeItem
postDriverOnlineTimeDriverOnlineTimeSingle merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/DRIVER_ONLINE_TIME/POST_DRIVER_ONLINE_TIME_DRIVER_ONLINE_TIME_SINGLE" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Management.DriverOnlineTime.postDriverOnlineTimeDriverOnlineTimeSingle merchantShortId opCity req
    )
