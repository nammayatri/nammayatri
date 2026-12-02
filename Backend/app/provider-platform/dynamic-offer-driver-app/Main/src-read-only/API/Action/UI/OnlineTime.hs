{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.OnlineTime
  ( API,
    handler,
  )
where

import qualified API.Types.UI.OnlineTime
import qualified Control.Lens
import qualified Domain.Action.UI.OnlineTime
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo
import Tools.Auth

type API =
  TokenAuth
    :> ( "driver"
           :> ( "onlineTime"
                  :> ( "refresh"
                         :> ( ReqBody ('[JSON]) API.Types.UI.OnlineTime.RefreshDriverOnlineTimeReq
                                :> Post
                                     ('[JSON])
                                     API.Types.UI.OnlineTime.RefreshDriverOnlineTimeResp
                            )
                     )
              )
       )

handler :: Environment.FlowServer API
handler = postDriverOnlineTimeRefresh

postDriverOnlineTimeRefresh ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (API.Types.UI.OnlineTime.RefreshDriverOnlineTimeReq -> Environment.FlowHandler API.Types.UI.OnlineTime.RefreshDriverOnlineTimeResp)
postDriverOnlineTimeRefresh a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.OnlineTime.postDriverOnlineTimeRefresh (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1
