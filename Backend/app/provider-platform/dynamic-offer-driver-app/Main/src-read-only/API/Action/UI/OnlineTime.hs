{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}


module API.Action.UI.OnlineTime 
( API,
handler )
where
import Storage.Beam.SystemConfigs ()
import EulerHS.Prelude
import Servant
import Tools.Auth
import Kernel.Utils.Common
import qualified Domain.Action.UI.OnlineTime
import qualified Domain.Types.Person
import qualified Kernel.Prelude
import qualified Control.Lens
import qualified Domain.Types.Merchant
import qualified Environment
import qualified Kernel.Types.Id
import qualified API.Types.UI.OnlineTime
import qualified Domain.Types.MerchantOperatingCity
import qualified Tools.ActorInfo



type API = TokenAuth :> ("driver" :> ("onlineTime" :> ("refresh" :> (ReqBody ('[JSON]) API.Types.UI.OnlineTime.RefreshDriverOnlineTimeReq :> Post ('[JSON])
                                                                                                                                                  API.Types.UI.OnlineTime.RefreshDriverOnlineTimeResp))))
handler :: Environment.FlowServer API
handler = postDriverOnlineTimeRefresh
postDriverOnlineTimeRefresh :: (Kernel.Types.Id.Id Domain.Types.Person.Person,
                                Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
                                Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity) -> (API.Types.UI.OnlineTime.RefreshDriverOnlineTimeReq -> Environment.FlowHandler API.Types.UI.OnlineTime.RefreshDriverOnlineTimeResp)
postDriverOnlineTimeRefresh a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.OnlineTime.postDriverOnlineTimeRefresh (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1



