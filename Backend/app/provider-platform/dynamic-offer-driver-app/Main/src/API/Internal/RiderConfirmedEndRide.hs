module API.Internal.RiderConfirmedEndRide
  ( API,
    handler,
  )
where

import qualified Domain.Action.Internal.RiderConfirmedEndRide as Domain
import Domain.Types.Ride
import Environment
import EulerHS.Prelude hiding (id)
import Kernel.Types.APISuccess
import Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import Storage.Beam.SystemConfigs ()

type API =
  Capture "rideId" (Id Ride)
    :> "riderConfirmedEnd"
    :> Header "token" Text
    :> Post '[JSON] APISuccess

handler :: FlowServer API
handler = riderConfirmedEndRide

riderConfirmedEndRide :: Id Ride -> Maybe Text -> FlowHandler APISuccess
riderConfirmedEndRide rideId = withFlowHandlerAPI . Domain.riderConfirmedEndRide rideId
