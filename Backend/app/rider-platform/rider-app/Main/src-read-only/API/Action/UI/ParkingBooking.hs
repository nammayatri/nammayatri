{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.ParkingBooking
  ( API,
    handler,
  )
where

import qualified API.Types.UI.ParkingBooking
import qualified Control.Lens
import qualified Data.Text
import qualified Domain.Action.UI.ParkingBooking
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Domain.Types.TicketBookingService
import qualified Domain.Types.TicketPlace
import qualified Environment
import EulerHS.Prelude
import qualified IssueManagement.Common.UI.Issue
import qualified Kernel.External.Payment.Interface.Types
import qualified Kernel.Prelude
import qualified Kernel.ServantMultipart
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo
import Tools.Auth

type API =
  ( "multimodal" :> "parking" :> "book" :> Header "api-key" Data.Text.Text :> ReqBody ('[JSON]) API.Types.UI.ParkingBooking.ParkingBookingReq
      :> Post
           ('[JSON])
           API.Types.UI.ParkingBooking.ParkingBookingResponse
  )
    :<|> "multimodal"
    :> "parking"
    :> "marshal"
    :> "create"
    :> Header
         "api-key"
         Data.Text.Text
    :> ReqBody
         ('[JSON])
         API.Types.UI.ParkingBooking.MarshalPersonReq
    :> Post
         ('[JSON])
         API.Types.UI.ParkingBooking.MarshalPersonResp
    :<|> TokenAuth
    :> "ticket"
    :> "booking"
    :> Capture
         "bookingServiceId"
         (Kernel.Types.Id.Id Domain.Types.TicketBookingService.TicketBookingService)
    :> "extend"
    :> ReqBody
         ('[JSON])
         API.Types.UI.ParkingBooking.ParkingExtendReq
    :> Post
         ('[JSON])
         Kernel.External.Payment.Interface.Types.CreateOrderResp
    :<|> TokenAuth
    :> "ticket"
    :> "booking"
    :> Capture
         "bookingServiceId"
         (Kernel.Types.Id.Id Domain.Types.TicketBookingService.TicketBookingService)
    :> "stop"
    :> Post
         ('[JSON])
         API.Types.UI.ParkingBooking.ParkingStopResp
    :<|> TokenAuth
    :> "ticket"
    :> "places"
    :> Capture
         "placeId"
         (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
    :> "violations"
    :> "media"
    :> Kernel.ServantMultipart.MultipartForm
         Kernel.ServantMultipart.Tmp
         IssueManagement.Common.UI.Issue.IssueMediaUploadReq
    :> Post
         ('[JSON])
         IssueManagement.Common.UI.Issue.IssueMediaUploadRes
    :<|> TokenAuth
    :> "ticket"
    :> "places"
    :> Capture
         "placeId"
         (Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace)
    :> "violations"
    :> "report"
    :> ReqBody
         ('[JSON])
         API.Types.UI.ParkingBooking.ParkingViolationReportReq
    :> Post
         ('[JSON])
         API.Types.UI.ParkingBooking.ParkingViolationReportResp
    :<|> TokenAuth
    :> "parking"
    :> "violations"
    :> QueryParam
         "limit"
         Kernel.Prelude.Int
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> QueryParam
         "days"
         Kernel.Prelude.Int
    :> QueryParam
         "unpaidOnly"
         Kernel.Prelude.Bool
    :> Get
         ('[JSON])
         [API.Types.UI.ParkingBooking.ParkingRiderViolation]
    :<|> TokenAuth
    :> "parking"
    :> "violations"
    :> Capture
         "violationId"
         Data.Text.Text
    :> Get
         ('[JSON])
         API.Types.UI.ParkingBooking.ParkingRiderViolation
    :<|> TokenAuth
    :> "parking"
    :> "violations"
    :> Capture
         "violationId"
         Data.Text.Text
    :> "pay"
    :> Post
         ('[JSON])
         Kernel.External.Payment.Interface.Types.CreateOrderResp

handler :: Environment.FlowServer API
handler = postMultimodalParkingBook :<|> postMultimodalParkingMarshalCreate :<|> postTicketBookingExtend :<|> postTicketBookingStop :<|> postTicketPlacesViolationsMedia :<|> postTicketPlacesViolationsReport :<|> getParkingViolations :<|> getParkingViolation :<|> postParkingViolationsPay

postMultimodalParkingBook :: Kernel.Prelude.Maybe Data.Text.Text -> API.Types.UI.ParkingBooking.ParkingBookingReq -> Environment.FlowHandler API.Types.UI.ParkingBooking.ParkingBookingResponse
postMultimodalParkingBook apiKey req = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.ParkingBooking.postMultimodalParkingBook apiKey req

postMultimodalParkingMarshalCreate :: Kernel.Prelude.Maybe Data.Text.Text -> API.Types.UI.ParkingBooking.MarshalPersonReq -> Environment.FlowHandler API.Types.UI.ParkingBooking.MarshalPersonResp
postMultimodalParkingMarshalCreate apiKey req = withFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.UI.ParkingBooking.postMultimodalParkingMarshalCreate apiKey req

postTicketBookingExtend ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.TicketBookingService.TicketBookingService ->
  API.Types.UI.ParkingBooking.ParkingExtendReq ->
  Environment.FlowHandler Kernel.External.Payment.Interface.Types.CreateOrderResp
postTicketBookingExtend auth bookingServiceId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.ParkingBooking.postTicketBookingExtend (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) bookingServiceId req

postTicketBookingStop ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.TicketBookingService.TicketBookingService ->
  Environment.FlowHandler API.Types.UI.ParkingBooking.ParkingStopResp
postTicketBookingStop auth bookingServiceId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.ParkingBooking.postTicketBookingStop (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) bookingServiceId

postTicketPlacesViolationsMedia ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace ->
  IssueManagement.Common.UI.Issue.IssueMediaUploadReq ->
  Environment.FlowHandler IssueManagement.Common.UI.Issue.IssueMediaUploadRes
postTicketPlacesViolationsMedia auth placeId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.ParkingBooking.postTicketPlacesViolationsMedia (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) placeId req

postTicketPlacesViolationsReport ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace ->
  API.Types.UI.ParkingBooking.ParkingViolationReportReq ->
  Environment.FlowHandler API.Types.UI.ParkingBooking.ParkingViolationReportResp
postTicketPlacesViolationsReport auth placeId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.ParkingBooking.postTicketPlacesViolationsReport (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) placeId req

getParkingViolations ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Environment.FlowHandler [API.Types.UI.ParkingBooking.ParkingRiderViolation]
getParkingViolations auth limit offset days unpaidOnly = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.ParkingBooking.getParkingViolations (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) limit offset days unpaidOnly

getParkingViolation ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Data.Text.Text ->
  Environment.FlowHandler API.Types.UI.ParkingBooking.ParkingRiderViolation
getParkingViolation auth violationId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.ParkingBooking.getParkingViolation (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) violationId

postParkingViolationsPay ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Data.Text.Text ->
  Environment.FlowHandler Kernel.External.Payment.Interface.Types.CreateOrderResp
postParkingViolationsPay auth violationId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.ParkingBooking.postParkingViolationsPay (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) violationId
