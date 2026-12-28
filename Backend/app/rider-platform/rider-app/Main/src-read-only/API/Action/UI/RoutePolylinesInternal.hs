{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.RoutePolylinesInternal
  ( API,
    handler,
  )
where

import qualified API.Types.UI.RoutePolylinesInternal
import qualified "beckn-spec" BecknV2.OnDemand.Enums
import qualified Domain.Action.UI.RoutePolylinesInternal
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import Kernel.Utils.Common
import Servant
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo
import Tools.Auth

type API =
  "internal" :> "routePolylines" :> MandatoryQueryParam "gtfsId" Kernel.Prelude.Text
    :> MandatoryQueryParam
         "vehicleCategory"
         BecknV2.OnDemand.Enums.VehicleCategory
    :> Header "x-internal-api-key" Kernel.Prelude.Text
    :> Get ('[JSON]) [API.Types.UI.RoutePolylinesInternal.RoutePolyline]

handler :: Environment.FlowServer API
handler = getInternalRoutePolylines

getInternalRoutePolylines :: Kernel.Prelude.Text -> BecknV2.OnDemand.Enums.VehicleCategory -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler [API.Types.UI.RoutePolylinesInternal.RoutePolyline]
getInternalRoutePolylines gtfsId vehicleCategory xInternalApiKey = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.RoutePolylinesInternal.getInternalRoutePolylines gtfsId vehicleCategory xInternalApiKey
