{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.SharedCabInternal
  ( API,
    handler,
  )
where

import qualified API.Types.UI.SharedCabInternal
import qualified Domain.Action.UI.SharedCabInternal
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import Kernel.Utils.Common
import Servant
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo
import Tools.Auth

type API =
  "sharedCab"
    :> ( "ride"
           :> ( Capture "rideId" Kernel.Prelude.Text
                  :> ( "passengers"
                         :> ( Header "token" Kernel.Prelude.Text
                                :> Get
                                     '[JSON]
                                     [API.Types.UI.SharedCabInternal.SharedRunPassenger]
                            )
                     )
              )
       )

handler :: Environment.FlowServer API
handler = getSharedCabRidePassengers

getSharedCabRidePassengers :: Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler [API.Types.UI.SharedCabInternal.SharedRunPassenger])
getSharedCabRidePassengers a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.SharedCabInternal.getSharedCabRidePassengers a2 a1
