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
                               :<|> ( ( "multimodal"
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
                                        :<|> ( ( "frfs"
                                                   :> ( "onboard"
                                                          :> ( "issueTickets"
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
                                                                                             API.Types.UI.FRFSInternal.IssueOnboardTicketsReq
                                                                                             :> Post
                                                                                                  ('[JSON])
                                                                                                  API.Types.UI.FRFSInternal.IssueOnboardTicketsResp
                                                                                         )
                                                                                  )
                                                                           )
                                                                    )
                                                             )
                                                      )
                                               )
                                                 :<|> ( ( "frfs"
                                                            :> ( "onboard"
                                                                   :> ( "voidTickets"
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
                                                                                                      API.Types.UI.FRFSInternal.VoidOnboardTicketsReq
                                                                                                      :> Post
                                                                                                           ('[JSON])
                                                                                                           API.Types.UI.FRFSInternal.VoidOnboardTicketsResp
                                                                                                  )
                                                                                           )
                                                                                    )
                                                                             )
                                                                      )
                                                               )
                                                        )
                                                          :<|> ( ( "frfs"
                                                                     :> ( "onboard"
                                                                            :> ( "dutyPack"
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
                                                                                                               API.Types.UI.FRFSInternal.OnboardDutyPackReq
                                                                                                               :> Post
                                                                                                                    ('[JSON])
                                                                                                                    API.Types.UI.FRFSInternal.OnboardDutyPackResp
                                                                                                           )
                                                                                                    )
                                                                                             )
                                                                                      )
                                                                               )
                                                                        )
                                                                 )
                                                                   :<|> ( ( "frfs"
                                                                              :> ( "onboard"
                                                                                     :> ( "createUpiSale"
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
                                                                                                                        API.Types.UI.FRFSInternal.OnboardSaleReq
                                                                                                                        :> Post
                                                                                                                             ('[JSON])
                                                                                                                             API.Types.UI.FRFSInternal.UpiSaleResp
                                                                                                                    )
                                                                                                             )
                                                                                                      )
                                                                                               )
                                                                                        )
                                                                                 )
                                                                          )
                                                                            :<|> ( "frfs"
                                                                                     :> ( "onboard"
                                                                                            :> ( "upiSaleStatus"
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
                                                                                                                               API.Types.UI.FRFSInternal.UpiSaleStatusReq
                                                                                                                               :> Post
                                                                                                                                    ('[JSON])
                                                                                                                                    API.Types.UI.FRFSInternal.UpiSaleResp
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
                                    )
                           )
                  )
         )

handler :: Environment.FlowServer API
handler = getFrfsTripRouteManifest :<|> postFrfsTripNotifyTripStarted :<|> postFrfsTripNotifyTripEnded :<|> postFrfsTripStopNotifyApproaching :<|> postMultimodalTicketVerify :<|> postFrfsOnboardIssueTickets :<|> postFrfsOnboardVoidTickets :<|> postFrfsOnboardDutyPack :<|> postFrfsOnboardCreateUpiSale :<|> postFrfsOnboardUpiSaleStatus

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

postFrfsOnboardIssueTickets :: Kernel.Types.Beckn.Context.City -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (API.Types.UI.FRFSInternal.IssueOnboardTicketsReq -> Environment.FlowHandler API.Types.UI.FRFSInternal.IssueOnboardTicketsResp)))
postFrfsOnboardIssueTickets a4 a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.FRFSInternal.postFrfsOnboardIssueTickets a4 a3 a2 a1

postFrfsOnboardVoidTickets :: Kernel.Types.Beckn.Context.City -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (API.Types.UI.FRFSInternal.VoidOnboardTicketsReq -> Environment.FlowHandler API.Types.UI.FRFSInternal.VoidOnboardTicketsResp)))
postFrfsOnboardVoidTickets a4 a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.FRFSInternal.postFrfsOnboardVoidTickets a4 a3 a2 a1

postFrfsOnboardDutyPack :: Kernel.Types.Beckn.Context.City -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (API.Types.UI.FRFSInternal.OnboardDutyPackReq -> Environment.FlowHandler API.Types.UI.FRFSInternal.OnboardDutyPackResp)))
postFrfsOnboardDutyPack a4 a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.FRFSInternal.postFrfsOnboardDutyPack a4 a3 a2 a1

postFrfsOnboardCreateUpiSale :: Kernel.Types.Beckn.Context.City -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (API.Types.UI.FRFSInternal.OnboardSaleReq -> Environment.FlowHandler API.Types.UI.FRFSInternal.UpiSaleResp)))
postFrfsOnboardCreateUpiSale a4 a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.FRFSInternal.postFrfsOnboardCreateUpiSale a4 a3 a2 a1

postFrfsOnboardUpiSaleStatus :: Kernel.Types.Beckn.Context.City -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe (Kernel.Prelude.Text) -> (API.Types.UI.FRFSInternal.UpiSaleStatusReq -> Environment.FlowHandler API.Types.UI.FRFSInternal.UpiSaleResp)))
postFrfsOnboardUpiSaleStatus a4 a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.FRFSInternal.postFrfsOnboardUpiSaleStatus a4 a3 a2 a1
