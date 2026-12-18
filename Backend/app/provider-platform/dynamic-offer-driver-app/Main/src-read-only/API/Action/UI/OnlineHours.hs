{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.OnlineHours
  ( API,
    handler,
  )
where

import qualified API.Types.UI.OnlineHours
import qualified Control.Lens
import qualified Domain.Action.UI.OnlineHours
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

type API = TokenAuth :> "driver" :> "onlineHours" :> ReqBody ('[JSON]) API.Types.UI.OnlineHours.DriverOnlineHoursReq :> Post ('[JSON]) API.Types.UI.OnlineHours.DriverOnlineHoursResp

handler :: Environment.FlowServer API
handler = postDriverOnlineHours

postDriverOnlineHours ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  API.Types.UI.OnlineHours.DriverOnlineHoursReq ->
  Environment.FlowHandler API.Types.UI.OnlineHours.DriverOnlineHoursResp
postDriverOnlineHours auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.OnlineHours.postDriverOnlineHours (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req
