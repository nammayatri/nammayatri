{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.SharedCab
  ( API,
    handler,
  )
where

import qualified API.Types.UI.SharedCabInternal
import qualified Control.Lens
import qualified Domain.Action.UI.SharedCab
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

type API =
  TokenAuth
    :> ( "sharedCab"
           :> ( "booking"
                  :> ( Capture "bookingId" (Kernel.Types.Id.Id Domain.Types.Booking.Booking)
                         :> ( "fellowRiders"
                                :> Get
                                     '[JSON]
                                     [API.Types.UI.SharedCabInternal.SharedRunPassenger]
                            )
                     )
              )
       )

handler :: Environment.FlowServer API
handler = getSharedCabBookingFellowRiders

getSharedCabBookingFellowRiders ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  (Kernel.Types.Id.Id Domain.Types.Booking.Booking -> Environment.FlowHandler [API.Types.UI.SharedCabInternal.SharedRunPassenger])
getSharedCabBookingFellowRiders a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.SharedCab.getSharedCabBookingFellowRiders (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1
