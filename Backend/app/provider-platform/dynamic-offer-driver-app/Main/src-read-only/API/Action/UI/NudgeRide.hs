{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.NudgeRide
  ( API,
    handler,
  )
where

import qualified API.Types.UI.NudgeRide
import qualified Control.Lens
import qualified Domain.Action.UI.NudgeRide
import qualified Domain.Types.Merchant
import qualified Domain.Types.MerchantOperatingCity
import qualified Domain.Types.Person
import qualified Domain.Types.Ride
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
  TokenAuth :> "nudge-ride" :> Capture "nudgeRideId" (Kernel.Types.Id.Id Domain.Types.Ride.Ride) :> "nudgeEvent"
    :> ReqBody
         '[JSON]
         API.Types.UI.NudgeRide.NudgeRideEvent
    :> Post '[JSON] Kernel.Types.APISuccess.APISuccess

handler :: Environment.FlowServer API
handler = postNudgeRideNudgeRideIdNudgeEvent

postNudgeRideNudgeRideIdNudgeEvent ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  API.Types.UI.NudgeRide.NudgeRideEvent ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postNudgeRideNudgeRideIdNudgeEvent auth nudgeRideId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.NudgeRide.postNudgeRideNudgeRideIdNudgeEvent (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) nudgeRideId req
