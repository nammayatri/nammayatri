{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.TripActualsInternal
  ( API,
    handler,
  )
where

import qualified "beckn-spec" BecknV2.OnDemand.Enums
import qualified Domain.Action.UI.TripActualsInternal
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import Kernel.Utils.Common
import Servant
import qualified SharedLogic.External.Nandi.Types
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo
import Tools.Auth

type API =
  "internal" :> "tripActuals" :> QueryParam "depotId" Kernel.Prelude.Text :> QueryParam "lateOnly" Kernel.Prelude.Bool
    :> QueryParam
         "onTimeWithinMinutes"
         Kernel.Prelude.Int
    :> QueryParam "order" Kernel.Prelude.Text
    :> QueryParam "page" Kernel.Prelude.Int
    :> QueryParam
         "pageSize"
         Kernel.Prelude.Int
    :> QueryParam
         "routeId"
         Kernel.Prelude.Text
    :> QueryParam
         "sortKey"
         Kernel.Prelude.Text
    :> QueryParam
         "status"
         Kernel.Prelude.Text
    :> MandatoryQueryParam
         "gtfsId"
         Kernel.Prelude.Text
    :> MandatoryQueryParam
         "serviceDate"
         Kernel.Prelude.Text
    :> MandatoryQueryParam
         "vehicleCategory"
         BecknV2.OnDemand.Enums.VehicleCategory
    :> Header
         "x-internal-api-key"
         Kernel.Prelude.Text
    :> Get
         ('[JSON])
         SharedLogic.External.Nandi.Types.TripActualsPage

handler :: Environment.FlowServer API
handler = getInternalTripActuals

getInternalTripActuals :: Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Text -> Kernel.Prelude.Text -> BecknV2.OnDemand.Enums.VehicleCategory -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler SharedLogic.External.Nandi.Types.TripActualsPage
getInternalTripActuals depotId lateOnly onTimeWithinMinutes order page pageSize routeId sortKey status gtfsId serviceDate vehicleCategory xInternalApiKey = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.TripActualsInternal.getInternalTripActuals depotId lateOnly onTimeWithinMinutes order page pageSize routeId sortKey status gtfsId serviceDate vehicleCategory xInternalApiKey
