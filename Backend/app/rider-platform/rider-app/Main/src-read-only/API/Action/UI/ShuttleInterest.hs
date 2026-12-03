{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.ShuttleInterest
  ( API,
    handler,
  )
where

import qualified API.Types.UI.ShuttleInterest
import qualified Control.Lens
import qualified Data.Time
import qualified Domain.Action.UI.ShuttleInterest
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Domain.Types.ShuttleTrip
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
      :> ( "shuttle"
             :> ( "interest"
                    :> ( ReqBody ('[JSON]) API.Types.UI.ShuttleInterest.ShuttleInterestReq
                           :> Post
                                ('[JSON])
                                Kernel.Types.APISuccess.APISuccess
                       )
                )
         )
  )
    :<|> ( ( TokenAuth
               :> ( "shuttle"
                      :> ( "interest"
                             :> Get
                                  ('[JSON])
                                  API.Types.UI.ShuttleInterest.ShuttleInterestResp
                         )
                  )
           )
             :<|> ( ( TokenAuth
                        :> ( "shuttle"
                               :> ( "interest"
                                      :> ( "pause"
                                             :> ( ReqBody
                                                    ('[JSON])
                                                    API.Types.UI.ShuttleInterest.ShuttlePauseReq
                                                    :> Post
                                                         ('[JSON])
                                                         API.Types.UI.ShuttleInterest.ShuttlePauseResp
                                                )
                                         )
                                  )
                           )
                    )
                      :<|> ( ( TokenAuth
                                 :> ( "shuttle"
                                        :> ( "interest"
                                               :> ( "resume"
                                                      :> Post
                                                           ('[JSON])
                                                           Kernel.Types.APISuccess.APISuccess
                                                  )
                                           )
                                    )
                             )
                               :<|> ( ( TokenAuth
                                          :> ( "shuttle"
                                                 :> ( "banner"
                                                        :> Get
                                                             ('[JSON])
                                                             API.Types.UI.ShuttleInterest.ShuttleBannerResp
                                                    )
                                             )
                                      )
                                        :<|> ( ( TokenAuth
                                                   :> ( "shuttle"
                                                          :> ( "eligibility"
                                                                 :> Get
                                                                      ('[JSON])
                                                                      API.Types.UI.ShuttleInterest.ShuttleEligibilityResp
                                                             )
                                                      )
                                               )
                                                 :<|> ( ( TokenAuth
                                                            :> ( "shuttle"
                                                                   :> ( "trip"
                                                                          :> ( "cancel"
                                                                                 :> ( ReqBody
                                                                                        ('[JSON])
                                                                                        API.Types.UI.ShuttleInterest.ShuttleTripCancelReq
                                                                                        :> Post
                                                                                             ('[JSON])
                                                                                             Kernel.Types.APISuccess.APISuccess
                                                                                    )
                                                                             )
                                                                      )
                                                               )
                                                        )
                                                          :<|> ( ( TokenAuth
                                                                     :> ( "shuttle"
                                                                            :> ( "trip"
                                                                                   :> ( MandatoryQueryParam
                                                                                          "serviceDate"
                                                                                          Data.Time.Day
                                                                                          :> ( MandatoryQueryParam
                                                                                                 "session"
                                                                                                 Domain.Types.ShuttleTrip.ShuttleSession
                                                                                                 :> Get
                                                                                                      ('[JSON])
                                                                                                      API.Types.UI.ShuttleInterest.ShuttleTripResp
                                                                                             )
                                                                                      )
                                                                               )
                                                                        )
                                                                 )
                                                                   :<|> ( ( TokenAuth
                                                                              :> ( "shuttle"
                                                                                     :> ( "trips"
                                                                                            :> ( "upcoming"
                                                                                                   :> Get
                                                                                                        ('[JSON])
                                                                                                        API.Types.UI.ShuttleInterest.ShuttleUpcomingTripsResp
                                                                                               )
                                                                                        )
                                                                                 )
                                                                          )
                                                                            :<|> ( ( TokenAuth
                                                                                       :> ( "shuttle"
                                                                                              :> ( "trip"
                                                                                                     :> ( "rescheduleOptions"
                                                                                                            :> ( MandatoryQueryParam
                                                                                                                   "serviceDate"
                                                                                                                   Data.Time.Day
                                                                                                                   :> ( MandatoryQueryParam
                                                                                                                          "session"
                                                                                                                          Domain.Types.ShuttleTrip.ShuttleSession
                                                                                                                          :> Get
                                                                                                                               ('[JSON])
                                                                                                                               API.Types.UI.ShuttleInterest.ShuttleRescheduleOptionsResp
                                                                                                                      )
                                                                                                               )
                                                                                                        )
                                                                                                 )
                                                                                          )
                                                                                   )
                                                                                     :<|> ( ( TokenAuth
                                                                                                :> ( "shuttle"
                                                                                                       :> ( "trip"
                                                                                                              :> ( "reschedule"
                                                                                                                     :> ( ReqBody
                                                                                                                            ('[JSON])
                                                                                                                            API.Types.UI.ShuttleInterest.ShuttleTripRescheduleReq
                                                                                                                            :> Post
                                                                                                                                 ('[JSON])
                                                                                                                                 Kernel.Types.APISuccess.APISuccess
                                                                                                                        )
                                                                                                                 )
                                                                                                          )
                                                                                                   )
                                                                                            )
                                                                                              :<|> ( ( TokenAuth
                                                                                                         :> ( "shuttle"
                                                                                                                :> ( "stops"
                                                                                                                       :> Get
                                                                                                                            ('[JSON])
                                                                                                                            API.Types.UI.ShuttleInterest.ShuttleStopsResp
                                                                                                                   )
                                                                                                            )
                                                                                                     )
                                                                                                       :<|> ( ( TokenAuth
                                                                                                                  :> ( "shuttle"
                                                                                                                         :> ( "stops"
                                                                                                                                :> ( "nearby"
                                                                                                                                       :> ( MandatoryQueryParam
                                                                                                                                              "lat"
                                                                                                                                              Kernel.Prelude.Double
                                                                                                                                              :> ( MandatoryQueryParam
                                                                                                                                                     "lon"
                                                                                                                                                     Kernel.Prelude.Double
                                                                                                                                                     :> Get
                                                                                                                                                          ('[JSON])
                                                                                                                                                          API.Types.UI.ShuttleInterest.ShuttleNearbyStopsResp
                                                                                                                                                 )
                                                                                                                                          )
                                                                                                                                   )
                                                                                                                            )
                                                                                                                     )
                                                                                                              )
                                                                                                                :<|> ( ( TokenAuth
                                                                                                                           :> ( "shuttle"
                                                                                                                                  :> ( "commute"
                                                                                                                                         :> Get
                                                                                                                                              ('[JSON])
                                                                                                                                              API.Types.UI.ShuttleInterest.ShuttleCommute
                                                                                                                                     )
                                                                                                                              )
                                                                                                                       )
                                                                                                                         :<|> ( ( TokenAuth
                                                                                                                                    :> ( "shuttle"
                                                                                                                                           :> ( "commute"
                                                                                                                                                  :> ( ReqBody
                                                                                                                                                         ('[JSON])
                                                                                                                                                         API.Types.UI.ShuttleInterest.ShuttleCommute
                                                                                                                                                         :> Post
                                                                                                                                                              ('[JSON])
                                                                                                                                                              Kernel.Types.APISuccess.APISuccess
                                                                                                                                                     )
                                                                                                                                              )
                                                                                                                                       )
                                                                                                                                )
                                                                                                                                  :<|> ( ( TokenAuth
                                                                                                                                             :> ( "shuttle"
                                                                                                                                                    :> ( "subscribe"
                                                                                                                                                           :> ( ReqBody
                                                                                                                                                                  ('[JSON])
                                                                                                                                                                  API.Types.UI.ShuttleInterest.ShuttleSubscribeReq
                                                                                                                                                                  :> Post
                                                                                                                                                                       ('[JSON])
                                                                                                                                                                       API.Types.UI.ShuttleInterest.ShuttleSubscriptionResp
                                                                                                                                                              )
                                                                                                                                                       )
                                                                                                                                                )
                                                                                                                                         )
                                                                                                                                           :<|> ( TokenAuth
                                                                                                                                                    :> ( "shuttle"
                                                                                                                                                           :> ( "subscription"
                                                                                                                                                                  :> Get
                                                                                                                                                                       ('[JSON])
                                                                                                                                                                       API.Types.UI.ShuttleInterest.ShuttleSubscriptionResp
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
handler = postShuttleInterest :<|> getShuttleInterest :<|> postShuttleInterestPause :<|> postShuttleInterestResume :<|> getShuttleBanner :<|> getShuttleEligibility :<|> postShuttleTripCancel :<|> getShuttleTrip :<|> getShuttleTripsUpcoming :<|> getShuttleTripRescheduleOptions :<|> postShuttleTripReschedule :<|> getShuttleStops :<|> getShuttleStopsNearby :<|> getShuttleCommute :<|> postShuttleCommute :<|> postShuttleSubscribe :<|> getShuttleSubscription

postShuttleInterest ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  (API.Types.UI.ShuttleInterest.ShuttleInterestReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)
postShuttleInterest a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.ShuttleInterest.postShuttleInterest (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

getShuttleInterest :: (Kernel.Types.Id.Id Domain.Types.Person.Person, Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Environment.FlowHandler API.Types.UI.ShuttleInterest.ShuttleInterestResp
getShuttleInterest a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a1) $ Domain.Action.UI.ShuttleInterest.getShuttleInterest (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a1)

postShuttleInterestPause ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  (API.Types.UI.ShuttleInterest.ShuttlePauseReq -> Environment.FlowHandler API.Types.UI.ShuttleInterest.ShuttlePauseResp)
postShuttleInterestPause a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.ShuttleInterest.postShuttleInterestPause (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

postShuttleInterestResume :: (Kernel.Types.Id.Id Domain.Types.Person.Person, Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postShuttleInterestResume a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a1) $ Domain.Action.UI.ShuttleInterest.postShuttleInterestResume (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a1)

getShuttleBanner :: (Kernel.Types.Id.Id Domain.Types.Person.Person, Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Environment.FlowHandler API.Types.UI.ShuttleInterest.ShuttleBannerResp
getShuttleBanner a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a1) $ Domain.Action.UI.ShuttleInterest.getShuttleBanner (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a1)

getShuttleEligibility ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Environment.FlowHandler API.Types.UI.ShuttleInterest.ShuttleEligibilityResp
getShuttleEligibility a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a1) $ Domain.Action.UI.ShuttleInterest.getShuttleEligibility (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a1)

postShuttleTripCancel ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  (API.Types.UI.ShuttleInterest.ShuttleTripCancelReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)
postShuttleTripCancel a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.ShuttleInterest.postShuttleTripCancel (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

getShuttleTrip ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  (Data.Time.Day -> (Domain.Types.ShuttleTrip.ShuttleSession -> Environment.FlowHandler API.Types.UI.ShuttleInterest.ShuttleTripResp))
getShuttleTrip a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a3) $ Domain.Action.UI.ShuttleInterest.getShuttleTrip (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a3) a2 a1

getShuttleTripsUpcoming ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Environment.FlowHandler API.Types.UI.ShuttleInterest.ShuttleUpcomingTripsResp
getShuttleTripsUpcoming a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a1) $ Domain.Action.UI.ShuttleInterest.getShuttleTripsUpcoming (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a1)

getShuttleTripRescheduleOptions ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  (Data.Time.Day -> (Domain.Types.ShuttleTrip.ShuttleSession -> Environment.FlowHandler API.Types.UI.ShuttleInterest.ShuttleRescheduleOptionsResp))
getShuttleTripRescheduleOptions a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a3) $ Domain.Action.UI.ShuttleInterest.getShuttleTripRescheduleOptions (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a3) a2 a1

postShuttleTripReschedule ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  (API.Types.UI.ShuttleInterest.ShuttleTripRescheduleReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)
postShuttleTripReschedule a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.ShuttleInterest.postShuttleTripReschedule (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

getShuttleStops :: (Kernel.Types.Id.Id Domain.Types.Person.Person, Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Environment.FlowHandler API.Types.UI.ShuttleInterest.ShuttleStopsResp
getShuttleStops a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a1) $ Domain.Action.UI.ShuttleInterest.getShuttleStops (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a1)

getShuttleStopsNearby ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  (Kernel.Prelude.Double -> (Kernel.Prelude.Double -> Environment.FlowHandler API.Types.UI.ShuttleInterest.ShuttleNearbyStopsResp))
getShuttleStopsNearby a3 a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a3) $ Domain.Action.UI.ShuttleInterest.getShuttleStopsNearby (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a3) a2 a1

getShuttleCommute :: (Kernel.Types.Id.Id Domain.Types.Person.Person, Kernel.Types.Id.Id Domain.Types.Merchant.Merchant) -> Environment.FlowHandler API.Types.UI.ShuttleInterest.ShuttleCommute
getShuttleCommute a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a1) $ Domain.Action.UI.ShuttleInterest.getShuttleCommute (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a1)

postShuttleCommute ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  (API.Types.UI.ShuttleInterest.ShuttleCommute -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)
postShuttleCommute a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.ShuttleInterest.postShuttleCommute (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

postShuttleSubscribe ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  (API.Types.UI.ShuttleInterest.ShuttleSubscribeReq -> Environment.FlowHandler API.Types.UI.ShuttleInterest.ShuttleSubscriptionResp)
postShuttleSubscribe a2 a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a2) $ Domain.Action.UI.ShuttleInterest.postShuttleSubscribe (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a2) a1

getShuttleSubscription ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Environment.FlowHandler API.Types.UI.ShuttleInterest.ShuttleSubscriptionResp
getShuttleSubscription a1 = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 a1) $ Domain.Action.UI.ShuttleInterest.getShuttleSubscription (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just a1)
