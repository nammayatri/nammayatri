{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.AcUpgrade
  ( API,
    handler,
  )
where

import qualified API.Types.UI.AcUpgrade
import qualified Control.Lens
import qualified Domain.Action.UI.AcUpgrade
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Domain.Types.Ride
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo
import Tools.Auth

type API = TokenAuth :> "ride" :> Capture "rideId" (Kernel.Types.Id.Id Domain.Types.Ride.Ride) :> "acUpgrade" :> Post ('[JSON]) API.Types.UI.AcUpgrade.AcUpgradeResp

handler :: Environment.FlowServer API
handler = postRideAcUpgrade

postRideAcUpgrade ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Ride.Ride ->
  Environment.FlowHandler API.Types.UI.AcUpgrade.AcUpgradeResp
postRideAcUpgrade auth rideId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.AcUpgrade.postRideAcUpgrade (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) rideId
