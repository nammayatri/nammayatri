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
import qualified Domain.Action.UI.Ride.Common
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
  ( TokenAuth
      :> "nudge-ride"
      :> "respond"
      :> ReqBody '[JSON] API.Types.UI.NudgeRide.NudgeRideDecision
      :> Post '[JSON] API.Types.UI.NudgeRide.NudgeRideDecisionResult
  )
    :<|> ( TokenAuth
             :> "nudge-ride"
             :> Capture "nudgeRideId" (Kernel.Types.Id.Id Domain.Types.Ride.Ride)
             :> "nudgeEvent"
             :> ReqBody '[JSON] API.Types.UI.NudgeRide.CompleteNudgeData
             :> Post '[JSON] Kernel.Types.APISuccess.APISuccess
         )
    :<|> ( TokenAuth
             :> "nudge-ride"
             :> "active"
             :> Get '[JSON] [Domain.Action.UI.Ride.Common.DriverRideRes]
         )

handler :: Environment.FlowServer API
handler = postNudgeRideRespond :<|> postNudgeRideNudgeRideIdNudgeEvent :<|> getNudgeRideActive

postNudgeRideRespond ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  API.Types.UI.NudgeRide.NudgeRideDecision ->
  Environment.FlowHandler API.Types.UI.NudgeRide.NudgeRideDecisionResult
postNudgeRideRespond a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.NudgeRide.postNudgeRideRespond (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

postNudgeRideNudgeRideIdNudgeEvent ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  (API.Types.UI.NudgeRide.CompleteNudgeData -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)
postNudgeRideNudgeRideIdNudgeEvent a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a3) $ Domain.Action.UI.NudgeRide.postNudgeRideNudgeRideIdNudgeEvent (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a3) a2 a1

getNudgeRideActive ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant,
    Kernel.Types.Id.Id Domain.Types.MerchantOperatingCity.MerchantOperatingCity
  ) ->
  Environment.FlowHandler [Domain.Action.UI.Ride.Common.DriverRideRes]
getNudgeRideActive a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a1) $ Domain.Action.UI.NudgeRide.getNudgeRideActive (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a1)
