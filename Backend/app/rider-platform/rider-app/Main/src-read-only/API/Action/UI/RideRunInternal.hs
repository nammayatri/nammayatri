{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.RideRunInternal
  ( API,
    handler,
  )
where

import qualified API.Types.UI.RideRunInternal
import qualified Domain.Action.UI.RideRunInternal
import qualified Domain.Types.Booking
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
  ( "rideRun"
      :> ( Capture "anchorBookingId" (Kernel.Types.Id.Id Domain.Types.Booking.Booking)
             :> ( "attachPassengers"
                    :> ( Header "token" Kernel.Prelude.Text
                           :> ( ReqBody
                                  ('[JSON])
                                  API.Types.UI.RideRunInternal.AttachRunPassengersReq
                                  :> Post
                                       ('[JSON])
                                       API.Types.UI.RideRunInternal.AttachRunPassengersRes
                              )
                       )
                )
         )
  )
    :<|> ( ( "rideRun"
               :> ( Capture
                      "bppRideId"
                      Kernel.Prelude.Text
                      :> ( "passengers"
                             :> ( Header
                                    "token"
                                    Kernel.Prelude.Text
                                    :> Get
                                         ('[JSON])
                                         [API.Types.UI.RideRunInternal.RideRunPassenger]
                                )
                         )
                  )
           )
             :<|> ( ( "rideRun"
                        :> ( Capture
                               "bppRideId"
                               Kernel.Prelude.Text
                               :> ( "passenger"
                                      :> ( Capture
                                             "bookingId"
                                             (Kernel.Types.Id.Id Domain.Types.Booking.Booking)
                                             :> ( "phone"
                                                    :> ( Header
                                                           "token"
                                                           Kernel.Prelude.Text
                                                           :> Get
                                                                ('[JSON])
                                                                API.Types.UI.RideRunInternal.RideRunPassengerPhone
                                                       )
                                                )
                                         )
                                  )
                           )
                    )
                      :<|> ( ( "rideRun"
                                 :> ( "passenger"
                                        :> ( Capture
                                               "bookingId"
                                               (Kernel.Types.Id.Id Domain.Types.Booking.Booking)
                                               :> ( "leave"
                                                      :> ( Header
                                                             "token"
                                                             Kernel.Prelude.Text
                                                             :> Post
                                                                  ('[JSON])
                                                                  Kernel.Types.APISuccess.APISuccess
                                                         )
                                                  )
                                           )
                                    )
                             )
                               :<|> ( ( "rideRun"
                                          :> ( Capture
                                                 "bppRideId"
                                                 Kernel.Prelude.Text
                                                 :> ( "confirmPickup"
                                                        :> ( Header
                                                               "token"
                                                               Kernel.Prelude.Text
                                                               :> ( ReqBody
                                                                      ('[JSON])
                                                                      API.Types.UI.RideRunInternal.ConfirmRunPickupReq
                                                                      :> Post
                                                                           ('[JSON])
                                                                           Kernel.Types.APISuccess.APISuccess
                                                                  )
                                                           )
                                                    )
                                             )
                                      )
                                        :<|> ( ( "corporateShuttle"
                                                   :> ( "runAssigned"
                                                          :> ( Header
                                                                 "token"
                                                                 Kernel.Prelude.Text
                                                                 :> ( ReqBody
                                                                        ('[JSON])
                                                                        API.Types.UI.RideRunInternal.CorporateRunAssignedReq
                                                                        :> Post
                                                                             ('[JSON])
                                                                             API.Types.UI.RideRunInternal.AttachRunPassengersRes
                                                                    )
                                                             )
                                                      )
                                               )
                                                 :<|> ( "corporateShuttle"
                                                          :> ( "runEvent"
                                                                 :> ( Header
                                                                        "token"
                                                                        Kernel.Prelude.Text
                                                                        :> ( ReqBody
                                                                               ('[JSON])
                                                                               API.Types.UI.RideRunInternal.CorporateRunEventReq
                                                                               :> Post
                                                                                    ('[JSON])
                                                                                    Kernel.Types.APISuccess.APISuccess
                                                                           )
                                                                    )
                                                             )
                                                      )
                                             )
                                    )
                           )
                  )
         )

handler :: Environment.FlowServer API
handler = postRideRunAttachPassengers :<|> getRideRunPassengers :<|> getRideRunPassengerPhone :<|> postRideRunPassengerLeave :<|> postRideRunConfirmPickup :<|> postCorporateShuttleRunAssigned :<|> postCorporateShuttleRunEvent

postRideRunAttachPassengers :: Kernel.Types.Id.Id Domain.Types.Booking.Booking -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (API.Types.UI.RideRunInternal.AttachRunPassengersReq -> Environment.FlowHandler API.Types.UI.RideRunInternal.AttachRunPassengersRes))
postRideRunAttachPassengers a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.RideRunInternal.postRideRunAttachPassengers a3 a2 a1

getRideRunPassengers :: Kernel.Prelude.Text -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> Environment.FlowHandler [API.Types.UI.RideRunInternal.RideRunPassenger])
getRideRunPassengers a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.RideRunInternal.getRideRunPassengers a2 a1

getRideRunPassengerPhone :: Kernel.Prelude.Text -> (Kernel.Types.Id.Id Domain.Types.Booking.Booking -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> Environment.FlowHandler API.Types.UI.RideRunInternal.RideRunPassengerPhone))
getRideRunPassengerPhone a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.RideRunInternal.getRideRunPassengerPhone a3 a2 a1

postRideRunPassengerLeave :: Kernel.Types.Id.Id Domain.Types.Booking.Booking -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)
postRideRunPassengerLeave a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.RideRunInternal.postRideRunPassengerLeave a2 a1

postRideRunConfirmPickup :: Kernel.Prelude.Text -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (API.Types.UI.RideRunInternal.ConfirmRunPickupReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))
postRideRunConfirmPickup a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.RideRunInternal.postRideRunConfirmPickup a3 a2 a1

postCorporateShuttleRunAssigned :: Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (API.Types.UI.RideRunInternal.CorporateRunAssignedReq -> Environment.FlowHandler API.Types.UI.RideRunInternal.AttachRunPassengersRes)
postCorporateShuttleRunAssigned a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.RideRunInternal.postCorporateShuttleRunAssigned a2 a1

postCorporateShuttleRunEvent :: Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (API.Types.UI.RideRunInternal.CorporateRunEventReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)
postCorporateShuttleRunEvent a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.RideRunInternal.postCorporateShuttleRunEvent a2 a1
