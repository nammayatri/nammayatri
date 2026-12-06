module API.Internal.RideRun (API, handler) where

import qualified Domain.Action.Internal.RideRun as Domain
import Domain.Types.Ride
import Environment
import EulerHS.Prelude hiding (id)
import Kernel.Types.APISuccess
import Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import Storage.Beam.SystemConfigs ()

-- | A shared ride-hailing run (BAP -> BPP): a passenger left, so stops nobody still on the run needs are marked done.
type API =
  "rideRun"
    :> Capture "rideId" (Id Ride)
    :> "skipStops"
    :> Header "token" Text
    :> ReqBody '[JSON] Domain.SkipStopsReq
    :> Post '[JSON] APISuccess

handler :: FlowServer API
handler = skipStops

skipStops :: Id Ride -> Maybe Text -> Domain.SkipStopsReq -> FlowHandler APISuccess
skipStops rideId apiKey = withFlowHandlerAPI . Domain.skipStops rideId apiKey
