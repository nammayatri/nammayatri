{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.FRFSInternal
  ( API,
    handler,
  )
where

import qualified API.Types.UI.FRFSInternal
import qualified API.Types.UI.FRFSTicketService
import qualified API.Types.UI.MultimodalConfirm
import qualified Domain.Action.UI.FRFSInternal
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import Kernel.Utils.Common
import Servant
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo
import Tools.Auth
import qualified Tools.NoOwnershipCheck

type API =
  ( "frfs"
      :> ( "trip"
             :> ( Capture "tripId" Kernel.Prelude.Text
                    :> ( "route"
                           :> ( Capture "routeId" Kernel.Prelude.Text
                                  :> ( "manifest"
                                         :> ( Header "token" Kernel.Prelude.Text
                                                :> Get
                                                     ('[JSON])
                                                     API.Types.UI.FRFSTicketService.FRFSTripPassengerManifestResp
                                            )
                                     )
                              )
                       )
                )
         )
  )
    :<|> ( ( "frfs"
               :> ( "trip"
                      :> ( Capture
                             "tripId"
                             Kernel.Prelude.Text
                             :> ( "notifyTripStarted"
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
             :<|> ( ( "frfs"
                        :> ( "trip"
                               :> ( Capture
                                      "tripId"
                                      Kernel.Prelude.Text
                                      :> ( "notifyTripEnded"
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
                      :<|> ( ( "frfs"
                                 :> ( "trip"
                                        :> ( Capture
                                               "tripId"
                                               Kernel.Prelude.Text
                                               :> ( "stop"
                                                      :> ( Capture
                                                             "stopCode"
                                                             Kernel.Prelude.Text
                                                             :> ( "notifyApproaching"
                                                                    :> ( Header
                                                                           "token"
                                                                           Kernel.Prelude.Text
                                                                           :> ( ReqBody
                                                                                  ('[JSON])
                                                                                  API.Types.UI.FRFSInternal.NotifyBusApproachingReq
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
                               :<|> ( Tools.NoOwnershipCheck.NoOwnershipCheck
                                        :> ( "multimodal"
                                               :> ( "ticket"
                                                      :> ( "verify"
                                                             :> ( MandatoryQueryParam
                                                                    "city"
                                                                    Kernel.Types.Beckn.Context.City
                                                                    :> ( MandatoryQueryParam
                                                                           "merchantId"
                                                                           Kernel.Prelude.Text
                                                                           :> ( Header
                                                                                  "token"
                                                                                  Kernel.Prelude.Text
                                                                                  :> ( ReqBody
                                                                                         ('[JSON])
                                                                                         API.Types.UI.MultimodalConfirm.MultimodalTicketVerifyReq
                                                                                         :> Post
                                                                                              ('[JSON])
                                                                                              API.Types.UI.MultimodalConfirm.MultimodalTicketVerifyResp
                                                                                     )
                                                                              )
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
handler = getFrfsTripRouteManifest :<|> postFrfsTripNotifyTripStarted :<|> postFrfsTripNotifyTripEnded :<|> postFrfsTripStopNotifyApproaching :<|> postMultimodalTicketVerify

getFrfsTripRouteManifest :: Kernel.Prelude.Text -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> Environment.FlowHandler API.Types.UI.FRFSTicketService.FRFSTripPassengerManifestResp))
getFrfsTripRouteManifest a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.FRFSInternal.getFrfsTripRouteManifest a3 a2 a1

postFrfsTripNotifyTripStarted :: Kernel.Prelude.Text -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)
postFrfsTripNotifyTripStarted a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.FRFSInternal.postFrfsTripNotifyTripStarted a2 a1

postFrfsTripNotifyTripEnded :: Kernel.Prelude.Text -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)
postFrfsTripNotifyTripEnded a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.FRFSInternal.postFrfsTripNotifyTripEnded a2 a1

postFrfsTripStopNotifyApproaching :: Kernel.Prelude.Text -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (API.Types.UI.FRFSInternal.NotifyBusApproachingReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postFrfsTripStopNotifyApproaching a4 a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.FRFSInternal.postFrfsTripStopNotifyApproaching a4 a3 a2 a1

postMultimodalTicketVerify :: Kernel.Types.Beckn.Context.City -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (API.Types.UI.MultimodalConfirm.MultimodalTicketVerifyReq -> Environment.FlowHandler API.Types.UI.MultimodalConfirm.MultimodalTicketVerifyResp)))
postMultimodalTicketVerify a4 a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.FRFSInternal.postMultimodalTicketVerify a4 a3 a2 a1
