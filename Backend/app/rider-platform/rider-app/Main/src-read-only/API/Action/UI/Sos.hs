{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.Sos
  ( API,
    handler,
  )
where

import qualified API.Types.UI.Sos
import qualified Control.Lens
import qualified Data.Text
import qualified Domain.Action.UI.Sos
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Domain.Types.Ride
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import qualified Safety.Domain.Types.Sos
import Servant
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo
import Tools.Auth

type API =
  ( TokenAuth :> "sos" :> "getDetails" :> Capture "rideId" (Kernel.Types.Id.Id Domain.Types.Ride.Ride)
      :> Get
           '[JSON]
           API.Types.UI.Sos.SosDetailsRes
  )
    :<|> "sos"
    :> "IvrOutcome"
    :> QueryParam "CallFrom" Data.Text.Text
    :> QueryParam "CallSid" Data.Text.Text
    :> QueryParam
         "CallStatus"
         Data.Text.Text
    :> QueryParam
         "digits"
         Data.Text.Text
    :> Get
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "sos"
    :> "create"
    :> ReqBody
         '[JSON]
         API.Types.UI.Sos.SosReq
    :> Post
         '[JSON]
         API.Types.UI.Sos.SosRes
    :<|> TokenAuth
    :> "sos"
    :> Capture
         "sosId"
         (Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos)
    :> "status"
    :> ReqBody
         '[JSON]
         API.Types.UI.Sos.SosUpdateReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "sos"
    :> "markRideAsSafe"
    :> Capture
         "sosId"
         (Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos)
    :> ReqBody
         '[JSON]
         API.Types.UI.Sos.MarkAsSafeReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "sos"
    :> "createMockSos"
    :> ReqBody
         '[JSON]
         API.Types.UI.Sos.MockSosReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "sos"
    :> "callPolice"
    :> ReqBody
         '[JSON]
         API.Types.UI.Sos.CallPoliceAPI
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "sos"
    :> Capture
         "sosId"
         (Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos)
    :> "updateLocation"
    :> ReqBody
         '[JSON]
         API.Types.UI.Sos.SosLocationUpdateReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> "sos"
    :> Capture
         "sosId"
         (Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos)
    :> "tracking"
    :> Get
         '[JSON]
         API.Types.UI.Sos.SosTrackingRes
    :<|> TokenAuth
    :> "sos"
    :> "startTracking"
    :> ReqBody
         '[JSON]
         API.Types.UI.Sos.StartTrackingReq
    :> Post
         '[JSON]
         API.Types.UI.Sos.StartTrackingRes
    :<|> TokenAuth
    :> "sos"
    :> "updateState"
    :> Capture
         "sosId"
         (Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos)
    :> ReqBody
         '[JSON]
         API.Types.UI.Sos.UpdateStateReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "sos"
    :> "trackingDetails"
    :> Capture
         "sosId"
         (Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos)
    :> Get
         '[JSON]
         API.Types.UI.Sos.SosTrackingDetailsRes
    :<|> TokenAuth
    :> "sos"
    :> Capture
         "sosId"
         (Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos)
    :> "updateToRide"
    :> ReqBody
         '[JSON]
         API.Types.UI.Sos.UpdateToRideReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "sos"
    :> "getDetailsByPerson"
    :> Capture
         "sosStatus"
         Safety.Domain.Types.Sos.SosStatus
    :> Get
         '[JSON]
         API.Types.UI.Sos.SosDetailsRes
    :<|> "sos"
    :> "erss"
    :> "statusUpdate"
    :> ReqBody
         '[JSON]
         API.Types.UI.Sos.ErssStatusUpdateReq
    :> Post
         '[JSON]
         API.Types.UI.Sos.ErssStatusUpdateRes

handler :: Environment.FlowServer API
handler = getSosGetDetails :<|> getSosIvrOutcome :<|> postSosCreate :<|> postSosStatus :<|> postSosMarkRideAsSafe :<|> postSosCreateMockSos :<|> postSosCallPolice :<|> postSosUpdateLocation :<|> getSosTracking :<|> postSosStartTracking :<|> postSosUpdateState :<|> getSosTrackingDetails :<|> postSosUpdateToRide :<|> getSosGetDetailsByPerson :<|> postSosErssStatusUpdate

getSosGetDetails ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  Environment.FlowHandler API.Types.UI.Sos.SosDetailsRes
getSosGetDetails auth rideId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Sos.getSosGetDetails (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) rideId

getSosIvrOutcome :: Kernel.Prelude.Maybe Data.Text.Text -> Kernel.Prelude.Maybe Data.Text.Text -> Kernel.Prelude.Maybe Data.Text.Text -> Kernel.Prelude.Maybe Data.Text.Text -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
getSosIvrOutcome callFrom callSid callStatus digits = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.Sos.getSosIvrOutcome callFrom callSid callStatus digits

postSosCreate :: (Kernel.Types.Id.Id Domain.Types.Person.Person, Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> API.Types.UI.Sos.SosReq -> Environment.FlowHandler API.Types.UI.Sos.SosRes
postSosCreate auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Sos.postSosCreate (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

postSosStatus ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos ->
  API.Types.UI.Sos.SosUpdateReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postSosStatus auth sosId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Sos.postSosStatus (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) sosId req

postSosMarkRideAsSafe ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos ->
  API.Types.UI.Sos.MarkAsSafeReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postSosMarkRideAsSafe auth sosId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Sos.postSosMarkRideAsSafe (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) sosId req

postSosCreateMockSos ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  API.Types.UI.Sos.MockSosReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postSosCreateMockSos auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Sos.postSosCreateMockSos (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

postSosCallPolice ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  API.Types.UI.Sos.CallPoliceAPI ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postSosCallPolice auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Sos.postSosCallPolice (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

postSosUpdateLocation ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos ->
  API.Types.UI.Sos.SosLocationUpdateReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postSosUpdateLocation auth sosId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Sos.postSosUpdateLocation (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) sosId req

getSosTracking :: Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos -> Environment.FlowHandler API.Types.UI.Sos.SosTrackingRes
getSosTracking sosId = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.Sos.getSosTracking sosId

postSosStartTracking ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  API.Types.UI.Sos.StartTrackingReq ->
  Environment.FlowHandler API.Types.UI.Sos.StartTrackingRes
postSosStartTracking auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Sos.postSosStartTracking (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

postSosUpdateState ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos ->
  API.Types.UI.Sos.UpdateStateReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postSosUpdateState auth sosId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Sos.postSosUpdateState (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) sosId req

getSosTrackingDetails ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos ->
  Environment.FlowHandler API.Types.UI.Sos.SosTrackingDetailsRes
getSosTrackingDetails auth sosId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Sos.getSosTrackingDetails (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) sosId

postSosUpdateToRide ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Safety.Domain.Types.Sos.Sos ->
  API.Types.UI.Sos.UpdateToRideReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postSosUpdateToRide auth sosId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Sos.postSosUpdateToRide (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) sosId req

getSosGetDetailsByPerson ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Safety.Domain.Types.Sos.SosStatus ->
  Environment.FlowHandler API.Types.UI.Sos.SosDetailsRes
getSosGetDetailsByPerson auth sosStatus = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.Sos.getSosGetDetailsByPerson (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) sosStatus

postSosErssStatusUpdate :: API.Types.UI.Sos.ErssStatusUpdateReq -> Environment.FlowHandler API.Types.UI.Sos.ErssStatusUpdateRes
postSosErssStatusUpdate req = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.Sos.postSosErssStatusUpdate req
