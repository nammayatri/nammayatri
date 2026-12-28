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
  ( "frfs" :> "trip" :> Capture "tripId" Kernel.Prelude.Text :> "route" :> Capture "routeId" Kernel.Prelude.Text :> "manifest" :> Header "token" Kernel.Prelude.Text
      :> Get
           '[JSON]
           API.Types.UI.FRFSTicketService.FRFSTripPassengerManifestResp
  )
    :<|> "frfs"
    :> "trip"
    :> Capture
         "tripId"
         Kernel.Prelude.Text
    :> "notifyTripStarted"
    :> Header
         "token"
         Kernel.Prelude.Text
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> "frfs"
    :> "trip"
    :> Capture
         "tripId"
         Kernel.Prelude.Text
    :> "notifyTripEnded"
    :> Header
         "token"
         Kernel.Prelude.Text
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> "frfs"
    :> "trip"
    :> Capture
         "tripId"
         Kernel.Prelude.Text
    :> "stop"
    :> Capture
         "stopCode"
         Kernel.Prelude.Text
    :> "notifyApproaching"
    :> Header
         "token"
         Kernel.Prelude.Text
    :> ReqBody
         '[JSON]
         API.Types.UI.FRFSInternal.NotifyBusApproachingReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> "multimodal"
    :> "ticket"
    :> "verify"
    :> MandatoryQueryParam
         "city"
         Kernel.Types.Beckn.Context.City
    :> MandatoryQueryParam
         "merchantId"
         Kernel.Prelude.Text
    :> Header
         "token"
         Kernel.Prelude.Text
    :> ReqBody
         '[JSON]
         API.Types.UI.MultimodalConfirm.MultimodalTicketVerifyReq
    :> Post
         '[JSON]
         API.Types.UI.MultimodalConfirm.MultimodalTicketVerifyResp

handler :: Environment.FlowServer API
handler = getFrfsTripRouteManifest :<|> postFrfsTripNotifyTripStarted :<|> postFrfsTripNotifyTripEnded :<|> postFrfsTripStopNotifyApproaching :<|> postMultimodalTicketVerify

getFrfsTripRouteManifest :: Kernel.Prelude.Text -> Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.UI.FRFSTicketService.FRFSTripPassengerManifestResp
getFrfsTripRouteManifest tripId routeId token = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.FRFSInternal.getFrfsTripRouteManifest tripId routeId token

postFrfsTripNotifyTripStarted :: Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postFrfsTripNotifyTripStarted tripId token = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.FRFSInternal.postFrfsTripNotifyTripStarted tripId token

postFrfsTripNotifyTripEnded :: Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postFrfsTripNotifyTripEnded tripId token = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.FRFSInternal.postFrfsTripNotifyTripEnded tripId token

postFrfsTripStopNotifyApproaching :: Kernel.Prelude.Text -> Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> API.Types.UI.FRFSInternal.NotifyBusApproachingReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postFrfsTripStopNotifyApproaching tripId stopCode token req = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.FRFSInternal.postFrfsTripStopNotifyApproaching tripId stopCode token req

postMultimodalTicketVerify :: Kernel.Types.Beckn.Context.City -> Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> API.Types.UI.MultimodalConfirm.MultimodalTicketVerifyReq -> Environment.FlowHandler API.Types.UI.MultimodalConfirm.MultimodalTicketVerifyResp
postMultimodalTicketVerify city merchantId token req = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.FRFSInternal.postMultimodalTicketVerify city merchantId token req
