{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.SharedCab
  ( API,
    handler,
  )
where

import qualified API.Types.UI.SharedCab
import qualified Control.Lens
import qualified Domain.Action.UI.SharedCab
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Domain.Types.SharedCabSession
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
  ( TokenAuth
      :> ( "publicTransport"
             :> ( "data"
                    :> Get
                         '[JSON]
                         Domain.Types.SharedCabSession.SharedCabRouteDataResp
                )
         )
  )
    :<|> ( TokenAuth
             :> ( "sharedCab"
                    :> ( "routes"
                           :> ( "suggested"
                                  :> ( QueryParam "days" Kernel.Prelude.Int
                                         :> Get
                                              '[JSON]
                                              API.Types.UI.SharedCab.SharedCabSuggestedRoutesResp
                                     )
                              )
                       )
                )
         )

handler :: Environment.FlowServer API
handler = getPublicTransportData :<|> getSharedCabRoutesSuggested

getPublicTransportData ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Environment.FlowHandler Domain.Types.SharedCabSession.SharedCabRouteDataResp
getPublicTransportData a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a1) $ Domain.Action.UI.SharedCab.getPublicTransportData (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a1)

getSharedCabRoutesSuggested ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  (Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.UI.SharedCab.SharedCabSuggestedRoutesResp)
getSharedCabRoutesSuggested a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.SharedCab.getSharedCabRoutesSuggested (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1
