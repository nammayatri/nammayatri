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
    -- the run's passengers, sent by the BAP after every change to them (kept for the driver's ride screen)
    :<|> "rideRun"
      :> Capture "rideId" (Id Ride)
      :> "passengers"
      :> Header "token" Text
      :> ReqBody '[JSON] Domain.RideRunPassengersPush
      :> Post '[JSON] APISuccess

handler :: FlowServer API
handler = skipStops :<|> storePassengers

skipStops :: Id Ride -> Maybe Text -> Domain.SkipStopsReq -> FlowHandler APISuccess
skipStops rideId apiKey = withFlowHandlerAPI . Domain.skipStops rideId apiKey

storePassengers :: Id Ride -> Maybe Text -> Domain.RideRunPassengersPush -> FlowHandler APISuccess
storePassengers rideId apiKey = withFlowHandlerAPI . Domain.storePassengers rideId apiKey
