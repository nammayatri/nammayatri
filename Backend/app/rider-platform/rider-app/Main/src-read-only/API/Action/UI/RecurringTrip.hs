{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.RecurringTrip
  ( API,
    handler,
  )
where

import qualified API.Types.UI.RecurringTrip
import qualified Control.Lens
import qualified Domain.Action.UI.RecurringTrip
import qualified Domain.Types.Merchant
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
  ( TokenAuth :> "recurringTrip" :> ReqBody ('[JSON]) API.Types.UI.RecurringTrip.RecurringTripReq
      :> Post
           ('[JSON])
           Kernel.Types.APISuccess.APISuccess
  )
    :<|> TokenAuth
    :> "recurringTrip"
    :> Get
         ('[JSON])
         API.Types.UI.RecurringTrip.RecurringTripResp
    :<|> TokenAuth
    :> "recurringTrip"
    :> "commit"
    :> ReqBody
         ('[JSON])
         API.Types.UI.RecurringTrip.RecurringCommitReq
    :> Post
         ('[JSON])
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "recurringTrip"
    :> "pause"
    :> ReqBody
         ('[JSON])
         API.Types.UI.RecurringTrip.RecurringPauseReq
    :> Post
         ('[JSON])
         API.Types.UI.RecurringTrip.RecurringPauseResp
    :<|> TokenAuth
    :> "recurringTrip"
    :> "resume"
    :> Post
         ('[JSON])
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "recurringTrip"
    :> "ride"
    :> "reschedule"
    :> ReqBody
         ('[JSON])
         API.Types.UI.RecurringTrip.RecurringRideRescheduleReq
    :> Post
         ('[JSON])
         Kernel.Types.APISuccess.APISuccess

handler :: Environment.FlowServer API
handler = postRecurringTrip :<|> getRecurringTrip :<|> postRecurringTripCommit :<|> postRecurringTripPause :<|> postRecurringTripResume :<|> postRecurringTripRideReschedule

postRecurringTrip ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  API.Types.UI.RecurringTrip.RecurringTripReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postRecurringTrip auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.RecurringTrip.postRecurringTrip (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

getRecurringTrip :: (Kernel.Types.Id.Id Domain.Types.Person.Person, Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Environment.FlowHandler API.Types.UI.RecurringTrip.RecurringTripResp
getRecurringTrip auth = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.RecurringTrip.getRecurringTrip (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth)

postRecurringTripCommit ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  API.Types.UI.RecurringTrip.RecurringCommitReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postRecurringTripCommit auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.RecurringTrip.postRecurringTripCommit (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

postRecurringTripPause ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  API.Types.UI.RecurringTrip.RecurringPauseReq ->
  Environment.FlowHandler API.Types.UI.RecurringTrip.RecurringPauseResp
postRecurringTripPause auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.RecurringTrip.postRecurringTripPause (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

postRecurringTripResume :: (Kernel.Types.Id.Id Domain.Types.Person.Person, Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postRecurringTripResume auth = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.RecurringTrip.postRecurringTripResume (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth)

postRecurringTripRideReschedule ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  API.Types.UI.RecurringTrip.RecurringRideRescheduleReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postRecurringTripRideReschedule auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.RecurringTrip.postRecurringTripRideReschedule (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req
