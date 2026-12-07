{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.RideRunOverview
  ( API,
    handler,
  )
where

import qualified API.Types.UI.RideRunOverview
import qualified Control.Lens
import qualified Domain.Action.UI.RideRunOverview
import qualified Domain.Types.Booking
import qualified Domain.Types.Merchant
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

type API = TokenAuth :> ("rideRun" :> (Capture "bookingId" (Kernel.Types.Id.Id Domain.Types.Booking.Booking) :> ("overview" :> Get ('[JSON]) API.Types.UI.RideRunOverview.RideRunOverviewRes)))

handler :: Environment.FlowServer API
handler = getRideRunOverview

getRideRunOverview ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  (Kernel.Types.Id.Id Domain.Types.Booking.Booking -> Environment.FlowHandler API.Types.UI.RideRunOverview.RideRunOverviewRes)
getRideRunOverview a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.RideRunOverview.getRideRunOverview (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1
