{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}


module API.Action.DashboardAuth.Management.DriverOnlineTime 
( API,
handler )
where
import Tools.Auth.DashboardUserAuth
import Servant
import EulerHS.Prelude
import Kernel.Utils.Common
import Tools.Auth
import qualified Domain.Action.Dashboard.Management.DriverOnlineTime
import qualified Domain.Types.Person
import qualified Kernel.Prelude
import qualified Control.Lens
import qualified Domain.Types.Merchant
import qualified Environment
import qualified Kernel.Types.Id
import qualified Kernel.Types.Beckn.Context
import qualified API.Types.ProviderPlatform.Management.DriverOnlineTime
import qualified Tools.ActorInfo



type API = "driverOnlineTime" :> (PostDriverOnlineTimeDriverOnlineTime :<|> PostDriverOnlineTimeDriverOnlineTimeSingle)
type PostDriverOnlineTimeDriverOnlineTime = DashboardUserAuth ('DRIVER_OFFER_BPP_MANAGEMENT)
                                                              "PROVIDER_MANAGEMENT/DRIVER_ONLINE_TIME/POST_DRIVER_ONLINE_TIME_DRIVER_ONLINE_TIME" :> API.Types.ProviderPlatform.Management.DriverOnlineTime.PostDriverOnlineTimeDriverOnlineTime
type PostDriverOnlineTimeDriverOnlineTimeSingle = DashboardUserAuth ('DRIVER_OFFER_BPP_MANAGEMENT)
                                                                    "PROVIDER_MANAGEMENT/DRIVER_ONLINE_TIME/POST_DRIVER_ONLINE_TIME_DRIVER_ONLINE_TIME_SINGLE" :> API.Types.ProviderPlatform.Management.DriverOnlineTime.PostDriverOnlineTimeDriverOnlineTimeSingle
handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = postDriverOnlineTimeDriverOnlineTime merchantId city :<|> postDriverOnlineTimeDriverOnlineTimeSingle merchantId city
postDriverOnlineTimeDriverOnlineTime :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Management.DriverOnlineTime.DriverOnlineTimeReq -> Environment.FlowHandler API.Types.ProviderPlatform.Management.DriverOnlineTime.DriverOnlineTimeResp)))
postDriverOnlineTimeDriverOnlineTime a4 a3 a2 a1 = withDashboardFlowHandlerAPI $ (do {Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a2 a4 a3;
                                                                                      Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/DRIVER_ONLINE_TIME/POST_DRIVER_ONLINE_TIME_DRIVER_ONLINE_TIME" a2 (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ());
                                                                                      Tools.ActorInfo.withDashboardUserActorInfo a2 $ Domain.Action.Dashboard.Management.DriverOnlineTime.postDriverOnlineTimeDriverOnlineTime a4 a3 a1})
postDriverOnlineTimeDriverOnlineTimeSingle :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.ProviderPlatform.Management.DriverOnlineTime.DriverOnlineTimeSingleReq -> Environment.FlowHandler API.Types.ProviderPlatform.Management.DriverOnlineTime.DriverOnlineTimeItem)))
postDriverOnlineTimeDriverOnlineTimeSingle a4 a3 a2 a1 = withDashboardFlowHandlerAPI $ (do {Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a2 a4 a3;
                                                                                            Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP_MANAGEMENT "PROVIDER_MANAGEMENT/DRIVER_ONLINE_TIME/POST_DRIVER_ONLINE_TIME_DRIVER_ONLINE_TIME_SINGLE" a2 (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ());
                                                                                            Tools.ActorInfo.withDashboardUserActorInfo a2 $ Domain.Action.Dashboard.Management.DriverOnlineTime.postDriverOnlineTimeDriverOnlineTimeSingle a4 a3 a1})



