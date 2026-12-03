{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.RidePayment
  ( API,
    handler,
  )
where

import qualified API.Types.UI.RidePayment
import qualified Control.Lens
import qualified Domain.Action.UI.RidePayment
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Domain.Types.Ride
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.External.Payment.Interface.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo
import Tools.Auth

type API =
  (TokenAuth :> ("payment" :> ("methods" :> Get ('[JSON]) API.Types.UI.RidePayment.PaymentMethodsResponse)))
    :<|> ( ( TokenAuth
               :> ( "payment"
                      :> ( "methods"
                             :> ( Capture
                                    "paymentMethodId"
                                    Kernel.External.Payment.Interface.Types.PaymentMethodId
                                    :> ( "makeDefault"
                                           :> Post
                                                ('[JSON])
                                                Kernel.Types.APISuccess.APISuccess
                                       )
                                )
                         )
                  )
           )
             :<|> ( ( TokenAuth
                        :> ( "payment"
                               :> ( "intent"
                                      :> ( "setup"
                                             :> Get
                                                  ('[JSON])
                                                  API.Types.UI.RidePayment.SetupIntentResponse
                                         )
                                  )
                           )
                    )
                      :<|> ( ( TokenAuth
                                 :> ( "payment"
                                        :> ( "intent"
                                               :> ( "payment"
                                                      :> Get
                                                           ('[JSON])
                                                           API.Types.UI.RidePayment.PaymentIntentResponse
                                                  )
                                           )
                                    )
                             )
                               :<|> ( ( TokenAuth
                                          :> ( "payment"
                                                 :> ( Capture
                                                        "rideId"
                                                        (Kernel.Types.Id.Id Domain.Types.Ride.Ride)
                                                        :> ( "method"
                                                               :> ( Capture
                                                                      "paymentMethodId"
                                                                      Kernel.External.Payment.Interface.Types.PaymentMethodId
                                                                      :> ( "update"
                                                                             :> Post
                                                                                  ('[JSON])
                                                                                  Kernel.Types.APISuccess.APISuccess
                                                                         )
                                                                  )
                                                           )
                                                    )
                                             )
                                      )
                                        :<|> ( ( TokenAuth
                                                   :> ( "payment"
                                                          :> ( "methods"
                                                                 :> ( Capture
                                                                        "paymentMethodId"
                                                                        Kernel.External.Payment.Interface.Types.PaymentMethodId
                                                                        :> ( "delete"
                                                                               :> Delete
                                                                                    ('[JSON])
                                                                                    Kernel.Types.APISuccess.APISuccess
                                                                           )
                                                                    )
                                                             )
                                                      )
                                               )
                                                 :<|> ( ( TokenAuth
                                                            :> ( "payment"
                                                                   :> ( Capture
                                                                          "rideId"
                                                                          (Kernel.Types.Id.Id Domain.Types.Ride.Ride)
                                                                          :> ( "addTip"
                                                                                 :> ( ReqBody
                                                                                        ('[JSON])
                                                                                        API.Types.UI.RidePayment.AddTipRequest
                                                                                        :> Post
                                                                                             ('[JSON])
                                                                                             Kernel.Types.APISuccess.APISuccess
                                                                                    )
                                                                             )
                                                                      )
                                                               )
                                                        )
                                                          :<|> ( ( TokenAuth
                                                                     :> ( "payment"
                                                                            :> ( "customer"
                                                                                   :> Get
                                                                                        ('[JSON])
                                                                                        Kernel.External.Payment.Interface.Types.CreateCustomerResp
                                                                               )
                                                                        )
                                                                 )
                                                                   :<|> ( ( TokenAuth
                                                                              :> ( "payment"
                                                                                     :> ( Capture
                                                                                            "rideId"
                                                                                            (Kernel.Types.Id.Id Domain.Types.Ride.Ride)
                                                                                            :> ( "refundRequest"
                                                                                                   :> ( "create"
                                                                                                          :> ( ReqBody
                                                                                                                 ('[JSON])
                                                                                                                 API.Types.UI.RidePayment.RefundRequestReq
                                                                                                                 :> Post
                                                                                                                      ('[JSON])
                                                                                                                      Kernel.Types.APISuccess.APISuccess
                                                                                                             )
                                                                                                      )
                                                                                               )
                                                                                        )
                                                                                 )
                                                                          )
                                                                            :<|> ( ( TokenAuth
                                                                                       :> ( "payment"
                                                                                              :> ( Capture
                                                                                                     "rideId"
                                                                                                     (Kernel.Types.Id.Id Domain.Types.Ride.Ride)
                                                                                                     :> ( "refundRequest"
                                                                                                            :> Get
                                                                                                                 ('[JSON])
                                                                                                                 API.Types.UI.RidePayment.RefundRequestListResp
                                                                                                        )
                                                                                                 )
                                                                                          )
                                                                                   )
                                                                                     :<|> ( ( TokenAuth
                                                                                                :> ( "payment"
                                                                                                       :> ( Capture
                                                                                                              "rideId"
                                                                                                              (Kernel.Types.Id.Id Domain.Types.Ride.Ride)
                                                                                                              :> ( "fareBreakup"
                                                                                                                     :> Get
                                                                                                                          ('[JSON])
                                                                                                                          API.Types.UI.RidePayment.FareBreakupRes
                                                                                                                 )
                                                                                                          )
                                                                                                   )
                                                                                            )
                                                                                              :<|> ( ( TokenAuth
                                                                                                         :> ( "payment"
                                                                                                                :> ( "getDueAmount"
                                                                                                                       :> Get
                                                                                                                            ('[JSON])
                                                                                                                            API.Types.UI.RidePayment.GetDueAmountResp
                                                                                                                   )
                                                                                                            )
                                                                                                     )
                                                                                                       :<|> ( ( TokenAuth
                                                                                                                  :> ( "payment"
                                                                                                                         :> ( "clearDues"
                                                                                                                                :> ( ReqBody
                                                                                                                                       ('[JSON])
                                                                                                                                       API.Types.UI.RidePayment.ClearDuesReq
                                                                                                                                       :> Post
                                                                                                                                            ('[JSON])
                                                                                                                                            API.Types.UI.RidePayment.ClearDuesResp
                                                                                                                                   )
                                                                                                                            )
                                                                                                                     )
                                                                                                              )
                                                                                                                :<|> ( ( TokenAuth
                                                                                                                           :> ( "payment"
                                                                                                                                  :> ( "ride"
                                                                                                                                         :> ( Capture
                                                                                                                                                "rideId"
                                                                                                                                                (Kernel.Types.Id.Id Domain.Types.Ride.Ride)
                                                                                                                                                :> ( "capture"
                                                                                                                                                       :> Post
                                                                                                                                                            ('[JSON])
                                                                                                                                                            Kernel.Types.APISuccess.APISuccess
                                                                                                                                                   )
                                                                                                                                            )
                                                                                                                                     )
                                                                                                                              )
                                                                                                                       )
                                                                                                                         :<|> ( ( TokenAuth
                                                                                                                                    :> ( "payment"
                                                                                                                                           :> ( "verifyVpa"
                                                                                                                                                  :> ( MandatoryQueryParam
                                                                                                                                                         "vpa"
                                                                                                                                                         Kernel.Prelude.Text
                                                                                                                                                         :> Post
                                                                                                                                                              ('[JSON])
                                                                                                                                                              Kernel.Types.APISuccess.APISuccess
                                                                                                                                                     )
                                                                                                                                              )
                                                                                                                                       )
                                                                                                                                )
                                                                                                                                  :<|> ( ( TokenAuth
                                                                                                                                             :> ( "payment"
                                                                                                                                                    :> ( "vpaFromNumber"
                                                                                                                                                           :> Get
                                                                                                                                                                ('[JSON])
                                                                                                                                                                API.Types.UI.RidePayment.VpaFromNumberResp
                                                                                                                                                       )
                                                                                                                                                )
                                                                                                                                         )
                                                                                                                                           :<|> ( TokenAuth
                                                                                                                                                    :> ( "payment"
                                                                                                                                                           :> ( "stripe"
                                                                                                                                                                  :> ( "publishableKey"
                                                                                                                                                                         :> Get
                                                                                                                                                                              ('[JSON])
                                                                                                                                                                              API.Types.UI.RidePayment.StripePublishableKeyResp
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
                                    )
                           )
                  )
         )

handler :: Environment.FlowServer API
handler = getPaymentMethods :<|> postPaymentMethodsMakeDefault :<|> getPaymentIntentSetup :<|> getPaymentIntentPayment :<|> postPaymentMethodUpdate :<|> deletePaymentMethodsDelete :<|> postPaymentAddTip :<|> getPaymentCustomer :<|> postPaymentRefundRequestCreate :<|> getPaymentRefundRequest :<|> getPaymentFareBreakup :<|> getPaymentGetDueAmount :<|> postPaymentClearDues :<|> postPaymentRideCapture :<|> postPaymentVerifyVpa :<|> getPaymentVpaFromNumber :<|> getPaymentStripePublishableKey

getPaymentMethods :: (Kernel.Types.Id.Id Domain.Types.Person.Person, Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Environment.FlowHandler API.Types.UI.RidePayment.PaymentMethodsResponse
getPaymentMethods a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a1) $ Domain.Action.UI.RidePayment.getPaymentMethods (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a1)

postPaymentMethodsMakeDefault ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  (Kernel.External.Payment.Interface.Types.PaymentMethodId -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)
postPaymentMethodsMakeDefault a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.RidePayment.postPaymentMethodsMakeDefault (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

getPaymentIntentSetup :: (Kernel.Types.Id.Id Domain.Types.Person.Person, Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Environment.FlowHandler API.Types.UI.RidePayment.SetupIntentResponse
getPaymentIntentSetup a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a1) $ Domain.Action.UI.RidePayment.getPaymentIntentSetup (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a1)

getPaymentIntentPayment :: (Kernel.Types.Id.Id Domain.Types.Person.Person, Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Environment.FlowHandler API.Types.UI.RidePayment.PaymentIntentResponse
getPaymentIntentPayment a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a1) $ Domain.Action.UI.RidePayment.getPaymentIntentPayment (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a1)

postPaymentMethodUpdate ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  (Kernel.Types.Id.Id Domain.Types.Ride.Ride -> (Kernel.External.Payment.Interface.Types.PaymentMethodId -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))
postPaymentMethodUpdate a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a3) $ Domain.Action.UI.RidePayment.postPaymentMethodUpdate (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a3) a2 a1

deletePaymentMethodsDelete ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  (Kernel.External.Payment.Interface.Types.PaymentMethodId -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)
deletePaymentMethodsDelete a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.RidePayment.deletePaymentMethodsDelete (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

postPaymentAddTip ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  (Kernel.Types.Id.Id Domain.Types.Ride.Ride -> (API.Types.UI.RidePayment.AddTipRequest -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))
postPaymentAddTip a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a3) $ Domain.Action.UI.RidePayment.postPaymentAddTip (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a3) a2 a1

getPaymentCustomer ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Environment.FlowHandler Kernel.External.Payment.Interface.Types.CreateCustomerResp
getPaymentCustomer a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a1) $ Domain.Action.UI.RidePayment.getPaymentCustomer (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a1)

postPaymentRefundRequestCreate ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  (Kernel.Types.Id.Id Domain.Types.Ride.Ride -> (API.Types.UI.RidePayment.RefundRequestReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))
postPaymentRefundRequestCreate a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a3) $ Domain.Action.UI.RidePayment.postPaymentRefundRequestCreate (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a3) a2 a1

getPaymentRefundRequest ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  (Kernel.Types.Id.Id Domain.Types.Ride.Ride -> Environment.FlowHandler API.Types.UI.RidePayment.RefundRequestListResp)
getPaymentRefundRequest a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.RidePayment.getPaymentRefundRequest (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

getPaymentFareBreakup ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  (Kernel.Types.Id.Id Domain.Types.Ride.Ride -> Environment.FlowHandler API.Types.UI.RidePayment.FareBreakupRes)
getPaymentFareBreakup a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.RidePayment.getPaymentFareBreakup (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

getPaymentGetDueAmount :: (Kernel.Types.Id.Id Domain.Types.Person.Person, Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Environment.FlowHandler API.Types.UI.RidePayment.GetDueAmountResp
getPaymentGetDueAmount a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a1) $ Domain.Action.UI.RidePayment.getPaymentGetDueAmount (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a1)

postPaymentClearDues ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  (API.Types.UI.RidePayment.ClearDuesReq -> Environment.FlowHandler API.Types.UI.RidePayment.ClearDuesResp)
postPaymentClearDues a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.RidePayment.postPaymentClearDues (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

postPaymentRideCapture ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  (Kernel.Types.Id.Id Domain.Types.Ride.Ride -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)
postPaymentRideCapture a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.RidePayment.postPaymentRideCapture (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

postPaymentVerifyVpa ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  (Kernel.Prelude.Text -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)
postPaymentVerifyVpa a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.RidePayment.postPaymentVerifyVpa (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

getPaymentVpaFromNumber :: (Kernel.Types.Id.Id Domain.Types.Person.Person, Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Environment.FlowHandler API.Types.UI.RidePayment.VpaFromNumberResp
getPaymentVpaFromNumber a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a1) $ Domain.Action.UI.RidePayment.getPaymentVpaFromNumber (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a1)

getPaymentStripePublishableKey ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Environment.FlowHandler API.Types.UI.RidePayment.StripePublishableKeyResp
getPaymentStripePublishableKey a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a1) $ Domain.Action.UI.RidePayment.getPaymentStripePublishableKey (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a1)
