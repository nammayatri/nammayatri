{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.DemandHotspots
  ( API,
    handler,
  )
where

import qualified API.Types.UI.DemandHotspots
import qualified Control.Lens
import qualified Domain.Action.UI.DemandHotspots
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo
import Tools.Auth

type API =
  ( TokenAuth
      :> ( "driver"
             :> ( "demandHotspots"
                    :> ( QueryParam "lat" Kernel.Prelude.Double
                           :> ( QueryParam "lon" Kernel.Prelude.Double
                                  :> ( QueryParam
                                         "routeCodes"
                                         Kernel.Prelude.Text
                                         :> ( QueryParam "sharedDemand" Kernel.Prelude.Bool
                                                :> Get
                                                     '[JSON]
                                                     API.Types.UI.DemandHotspots.GetDemandHotspotsResp
                                            )
                                     )
                              )
                       )
                )
         )
  )
    :<|> ( TokenAuth
             :> ( "driver"
                    :> ( "demandHotspot"
                           :> ( ReqBody
                                  '[JSON]
                                  API.Types.UI.DemandHotspots.DemandNudgeReq
                                  :> Post
                                       '[JSON]
                                       Kernel.Types.APISuccess.APISuccess
                              )
                       )
                )
         )

handler :: Environment.FlowServer API
handler = getDriverDemandHotspots :<|> postDriverDemandHotspot

getDriverDemandHotspots ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (Kernel.Prelude.Maybe Kernel.Prelude.Double -> (Kernel.Prelude.Maybe Kernel.Prelude.Double -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Environment.FlowHandler API.Types.UI.DemandHotspots.GetDemandHotspotsResp))))
getDriverDemandHotspots a5 a4 a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a5) $ Domain.Action.UI.DemandHotspots.getDriverDemandHotspots (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a5) a4 a3 a2 a1

postDriverDemandHotspot ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (API.Types.UI.DemandHotspots.DemandNudgeReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)
postDriverDemandHotspot a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.DemandHotspots.postDriverDemandHotspot (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1
