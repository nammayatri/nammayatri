{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.OpenMeter
  ( API,
    handler,
  )
where

import qualified API.Types.UI.OpenMeter
import qualified Control.Lens
import qualified Domain.Action.UI.OpenMeter
import qualified Domain.Types.Merchant
import qualified Domain.Types.OpenMeterRide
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
  ( TokenAuth :> "openMeter" :> "ride" :> "start" :> ReqBody '[JSON] API.Types.UI.OpenMeter.OpenMeterRideStartReq
      :> Post
           '[JSON]
           API.Types.UI.OpenMeter.OpenMeterRideRes
  )
    :<|> TokenAuth
    :> "openMeter"
    :> "ride"
    :> Capture
         "rideId"
         (Kernel.Types.Id.Id Domain.Types.OpenMeterRide.OpenMeterRide)
    :> "heartbeat"
    :> ReqBody
         '[JSON]
         API.Types.UI.OpenMeter.OpenMeterRideHeartbeatReq
    :> Post
         '[JSON]
         API.Types.UI.OpenMeter.OpenMeterRideRes
    :<|> TokenAuth
    :> "openMeter"
    :> "ride"
    :> Capture
         "rideId"
         (Kernel.Types.Id.Id Domain.Types.OpenMeterRide.OpenMeterRide)
    :> "end"
    :> ReqBody
         '[JSON]
         API.Types.UI.OpenMeter.OpenMeterRideEndReq
    :> Post
         '[JSON]
         API.Types.UI.OpenMeter.OpenMeterRideRes
    :<|> TokenAuth
    :> "openMeter"
    :> "ride"
    :> Capture
         "rideId"
         (Kernel.Types.Id.Id Domain.Types.OpenMeterRide.OpenMeterRide)
    :> "cancel"
    :> Post
         '[JSON]
         API.Types.UI.OpenMeter.OpenMeterRideRes
    :<|> TokenAuth
    :> "openMeter"
    :> "ride"
    :> Capture
         "rideId"
         (Kernel.Types.Id.Id Domain.Types.OpenMeterRide.OpenMeterRide)
    :> Get
         '[JSON]
         API.Types.UI.OpenMeter.OpenMeterRideRes
    :<|> TokenAuth
    :> "openMeter"
    :> "rides"
    :> QueryParam
         "limit"
         Kernel.Prelude.Int
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> QueryParam
         "status"
         Domain.Types.OpenMeterRide.OpenMeterRideStatus
    :> Get
         '[JSON]
         [API.Types.UI.OpenMeter.OpenMeterRideRes]

handler :: Environment.FlowServer API
handler = postOpenMeterRideStart :<|> postOpenMeterRideHeartbeat :<|> postOpenMeterRideEnd :<|> postOpenMeterRideCancel :<|> getOpenMeterRide :<|> getOpenMeterRides

postOpenMeterRideStart ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  API.Types.UI.OpenMeter.OpenMeterRideStartReq ->
  Environment.FlowHandler API.Types.UI.OpenMeter.OpenMeterRideRes
postOpenMeterRideStart auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.OpenMeter.postOpenMeterRideStart (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

postOpenMeterRideHeartbeat ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.OpenMeterRide.OpenMeterRide ->
  API.Types.UI.OpenMeter.OpenMeterRideHeartbeatReq ->
  Environment.FlowHandler API.Types.UI.OpenMeter.OpenMeterRideRes
postOpenMeterRideHeartbeat auth rideId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.OpenMeter.postOpenMeterRideHeartbeat (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) rideId req

postOpenMeterRideEnd ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.OpenMeterRide.OpenMeterRide ->
  API.Types.UI.OpenMeter.OpenMeterRideEndReq ->
  Environment.FlowHandler API.Types.UI.OpenMeter.OpenMeterRideRes
postOpenMeterRideEnd auth rideId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.OpenMeter.postOpenMeterRideEnd (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) rideId req

postOpenMeterRideCancel ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.OpenMeterRide.OpenMeterRide ->
  Environment.FlowHandler API.Types.UI.OpenMeter.OpenMeterRideRes
postOpenMeterRideCancel auth rideId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.OpenMeter.postOpenMeterRideCancel (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) rideId

getOpenMeterRide ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.OpenMeterRide.OpenMeterRide ->
  Environment.FlowHandler API.Types.UI.OpenMeter.OpenMeterRideRes
getOpenMeterRide auth rideId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.OpenMeter.getOpenMeterRide (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) rideId

getOpenMeterRides ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Domain.Types.OpenMeterRide.OpenMeterRideStatus ->
  Environment.FlowHandler [API.Types.UI.OpenMeter.OpenMeterRideRes]
getOpenMeterRides auth limit offset status = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.OpenMeter.getOpenMeterRides (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) limit offset status
