{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.MultimodalConfirm
  ( API,
    handler,
  )
where

import qualified API.Types.UI.FRFSTicketService
import qualified API.Types.UI.MultimodalConfirm
import qualified BecknV2.FRFS.Enums
import qualified Control.Lens
import qualified Domain.Action.UI.MultimodalConfirm
import qualified Domain.Types.Journey
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude
import qualified EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import qualified Lib.JourneyLeg.Types
import qualified Lib.JourneyModule.State.Types
import Servant
import Storage.Beam.SystemConfigs ()
import qualified Storage.CachedQueries.Merchant.MultiModalBus
import qualified Tools.ActorInfo
import Tools.Auth

type API =
  ( TokenAuth :> "multimodal" :> "routeServiceability" :> QueryParam "allPassingRoutes" Kernel.Prelude.Bool
      :> ReqBody
           '[JSON]
           API.Types.UI.MultimodalConfirm.RouteServiceabilityReq
      :> Post
           '[JSON]
           API.Types.UI.MultimodalConfirm.RouteServiceabilityResp
  )
    :<|> TokenAuth
    :> "multimodal"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "initiate"
    :> QueryParam
         "enforceFRFSPass"
         Kernel.Prelude.Bool
    :> QueryParam
         "filterServiceAndJrnyType"
         Kernel.Prelude.Bool
    :> QueryParam
         "hasPasses"
         Kernel.Prelude.Bool
    :> QueryParam
         "newServiceTiers"
         [BecknV2.FRFS.Enums.ServiceTierType]
    :> Post
         '[JSON]
         API.Types.UI.MultimodalConfirm.JourneyInfoResp
    :<|> TokenAuth
    :> "multimodal"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "confirm"
    :> QueryParam
         "forceBookLegOrder"
         Kernel.Prelude.Int
    :> QueryParam
         "isMockPayment"
         Kernel.Prelude.Bool
    :> QueryParam
         "skipCreateOrderCall"
         Kernel.Prelude.Bool
    :> ReqBody
         '[JSON]
         API.Types.UI.MultimodalConfirm.JourneyConfirmReq
    :> Post
         '[JSON]
         API.Types.UI.MultimodalConfirm.JourneyConfirmResp
    :<|> TokenAuth
    :> "multimodal"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "booking"
    :> "info"
    :> Get
         '[JSON]
         API.Types.UI.MultimodalConfirm.JourneyInfoResp
    :<|> TokenAuth
    :> "multimodal"
    :> "booking"
    :> "list"
    :> QueryParam
         "cursor"
         Kernel.Prelude.Text
    :> QueryParam
         "fromDate"
         EulerHS.Prelude.Integer
    :> QueryParam
         "limit"
         Kernel.Prelude.Int
    :> QueryParam
         "scope"
         API.Types.UI.MultimodalConfirm.TicketListScope
    :> QueryParam
         "toDate"
         EulerHS.Prelude.Integer
    :> Get
         '[JSON]
         API.Types.UI.MultimodalConfirm.MultimodalBookingListRes
    :<|> TokenAuth
    :> "multimodal"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "booking"
    :> "paymentStatus"
    :> Get
         '[JSON]
         API.Types.UI.MultimodalConfirm.JourneyBookingPaymentStatus
    :<|> TokenAuth
    :> "multimodal"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "payment"
    :> "updateOrder"
    :> ReqBody
         '[JSON]
         API.Types.UI.MultimodalConfirm.UpdatePaymentOrderReq
    :> Post
         '[JSON]
         API.Types.UI.MultimodalConfirm.UpdatePaymentOrderResp
    :<|> TokenAuth
    :> "multimodal"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "switch"
    :> QueryParam
         "filterServiceAndJrnyType"
         Kernel.Prelude.Bool
    :> QueryParam
         "newServiceTiers"
         [BecknV2.FRFS.Enums.ServiceTierType]
    :> ReqBody
         '[JSON]
         API.Types.UI.MultimodalConfirm.SwitchLegReq
    :> Post
         '[JSON]
         API.Types.UI.MultimodalConfirm.JourneyInfoResp
    :<|> TokenAuth
    :> "multimodal"
    :> "journey"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "leg"
    :> Capture
         "legOrder"
         Kernel.Prelude.Int
    :> "skip"
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "multimodal"
    :> "journey"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "leg"
    :> Capture
         "legOrder"
         Kernel.Prelude.Int
    :> "addSkippedLeg"
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "multimodal"
    :> "extend"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "leg"
    :> ReqBody
         '[JSON]
         API.Types.UI.MultimodalConfirm.ExtendLegReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "multimodal"
    :> "extend"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "leg"
    :> "getfare"
    :> ReqBody
         '[JSON]
         API.Types.UI.MultimodalConfirm.ExtendLegGetFareReq
    :> Post
         '[JSON]
         API.Types.UI.MultimodalConfirm.ExtendLegGetFareResp
    :<|> TokenAuth
    :> "multimodal"
    :> "journey"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "status"
    :> Get
         '[JSON]
         API.Types.UI.MultimodalConfirm.JourneyStatusResp
    :<|> TokenAuth
    :> "multimodal"
    :> "journey"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "cancel"
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "multimodal"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "rider"
    :> "location"
    :> QueryParam
         "fleetNo"
         Kernel.Prelude.Text
    :> ReqBody
         '[JSON]
         API.Types.UI.MultimodalConfirm.RiderLocationReq
    :> Post
         '[JSON]
         API.Types.UI.MultimodalConfirm.JourneyStatusResp
    :<|> TokenAuth
    :> "multimodal"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "order"
    :> Capture
         "legOrder"
         Kernel.Prelude.Int
    :> "switchTaxi"
    :> ReqBody
         '[JSON]
         API.Types.UI.MultimodalConfirm.SwitchTaxiReq
    :> Post
         '[JSON]
         API.Types.UI.MultimodalConfirm.JourneyInfoResp
    :<|> TokenAuth
    :> "multimodal"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "order"
    :> Capture
         "legOrder"
         Kernel.Prelude.Int
    :> "switchFRFSTier"
    :> ReqBody
         '[JSON]
         API.Types.UI.MultimodalConfirm.SwitchFRFSTierReq
    :> Post
         '[JSON]
         API.Types.UI.MultimodalConfirm.JourneyInfoResp
    :<|> TokenAuth
    :> "multimodal"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "order"
    :> Capture
         "legOrder"
         Kernel.Prelude.Int
    :> "similarJourneyLegs"
    :> Get
         '[JSON]
         API.Types.UI.MultimodalConfirm.SimilarJourneyLegsResp
    :<|> TokenAuth
    :> "multimodal"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "order"
    :> Capture
         "legOrder"
         Kernel.Prelude.Int
    :> "switchJourneyLeg"
    :> ReqBody
         '[JSON]
         API.Types.UI.MultimodalConfirm.SwitchJourneyLegReq
    :> Post
         '[JSON]
         API.Types.UI.MultimodalConfirm.JourneyInfoResp
    :<|> TokenAuth
    :> "multimodal"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "journeyFeedback"
    :> ReqBody
         '[JSON]
         API.Types.UI.MultimodalConfirm.JourneyFeedBackForm
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "multimodal"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "feedback"
    :> Get
         '[JSON]
         (Kernel.Prelude.Maybe API.Types.UI.MultimodalConfirm.JourneyFeedBackForm)
    :<|> TokenAuth
    :> "multimodal"
    :> "user"
    :> "preferences"
    :> Get
         '[JSON]
         API.Types.UI.MultimodalConfirm.MultimodalUserPreferences
    :<|> TokenAuth
    :> "multimodal"
    :> "user"
    :> "preferences"
    :> ReqBody
         '[JSON]
         API.Types.UI.MultimodalConfirm.MultimodalUserPreferences
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "multimodal"
    :> "transitOptions"
    :> "lite"
    :> ReqBody
         '[JSON]
         API.Types.UI.MultimodalConfirm.MultimodalTransitOptionsReq
    :> Post
         '[JSON]
         API.Types.UI.MultimodalConfirm.MultimodalTransitOptionsResp
    :<|> TokenAuth
    :> "publicTransport"
    :> "data"
    :> QueryParam
         "city"
         Kernel.Types.Beckn.Context.City
    :> QueryParam
         "enableSwitchRoute"
         Kernel.Prelude.Bool
    :> QueryParam
         "newServiceTiers"
         [BecknV2.FRFS.Enums.ServiceTierType]
    :> QueryParam
         "publicTransportConfigVersion"
         Kernel.Prelude.Text
    :> QueryParam
         "vehicleNumber"
         Kernel.Prelude.Text
    :> QueryParam
         "vehicleType"
         BecknV2.FRFS.Enums.VehicleCategory
    :> Get
         '[JSON]
         API.Types.UI.MultimodalConfirm.PublicTransportData
    :<|> TokenAuth
    :> "publicTransport"
    :> "vehicleData"
    :> Capture
         "vehicleType"
         BecknV2.FRFS.Enums.VehicleCategory
    :> Capture
         "vehicleNumber"
         Kernel.Prelude.Text
    :> QueryParam
         "newServiceTiers"
         [BecknV2.FRFS.Enums.ServiceTierType]
    :> Get
         '[JSON]
         API.Types.UI.MultimodalConfirm.PublicTransportData
    :<|> TokenAuth
    :> "publicTransport"
    :> "vehicleData"
    :> Capture
         "vehicleNumber"
         Kernel.Prelude.Text
    :> "block"
    :> MandatoryQueryParam
         "isBlock"
         Kernel.Prelude.Bool
    :> Post
         '[JSON]
         API.Types.UI.MultimodalConfirm.BlockedVehiclesResp
    :<|> TokenAuth
    :> "publicTransport"
    :> "blockedVehicles"
    :> Get
         '[JSON]
         API.Types.UI.MultimodalConfirm.BlockedVehiclesResp
    :<|> TokenAuth
    :> "multimodal"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "order"
    :> Capture
         "legOrder"
         Kernel.Prelude.Int
    :> "getLegTierOptions"
    :> QueryParam
         "enableSuburbanRoundTrip"
         Kernel.Prelude.Bool
    :> Get
         '[JSON]
         API.Types.UI.MultimodalConfirm.LegServiceTierOptionsResp
    :<|> TokenAuth
    :> "multimodal"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "order"
    :> Capture
         "legOrder"
         Kernel.Prelude.Int
    :> "subleg"
    :> Capture
         "subLegOrder"
         Kernel.Prelude.Int
    :> "setOnboardedVehicleDetails"
    :> ReqBody
         '[JSON]
         API.Types.UI.MultimodalConfirm.OnboardedVehicleDetailsReq
    :> Post
         '[JSON]
         API.Types.UI.MultimodalConfirm.JourneyInfoResp
    :<|> TokenAuth
    :> "multimodal"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "order"
    :> Capture
         "legOrder"
         Kernel.Prelude.Int
    :> "subleg"
    :> Capture
         "subLegOrder"
         Kernel.Prelude.Int
    :> "setStatus"
    :> Capture
         "status"
         Lib.JourneyLeg.Types.JourneyLegStatus
    :> Post
         '[JSON]
         API.Types.UI.MultimodalConfirm.JourneyStatusResp
    :<|> TokenAuth
    :> "multimodal"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "order"
    :> Capture
         "legOrder"
         Kernel.Prelude.Int
    :> "subleg"
    :> Capture
         "subLegOrder"
         Kernel.Prelude.Int
    :> "setTrackingStatus"
    :> Capture
         "trackingStatus"
         Lib.JourneyModule.State.Types.TrackingStatus
    :> QueryParam
         "trackingStatusLastUpdatedAt"
         Kernel.Prelude.UTCTime
    :> Post
         '[JSON]
         API.Types.UI.MultimodalConfirm.JourneyStatusResp
    :<|> TokenAuth
    :> "multimodal"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "complete"
    :> Post
         '[JSON]
         API.Types.UI.MultimodalConfirm.JourneyStatusResp
    :<|> TokenAuth
    :> "multimodal"
    :> "ticket"
    :> "verify"
    :> MandatoryQueryParam
         "city"
         Kernel.Types.Beckn.Context.City
    :> ReqBody
         '[JSON]
         API.Types.UI.MultimodalConfirm.MultimodalTicketVerifyReq
    :> Post
         '[JSON]
         API.Types.UI.MultimodalConfirm.MultimodalTicketVerifyResp
    :<|> TokenAuth
    :> "multimodal"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "order"
    :> Capture
         "legOrder"
         Kernel.Prelude.Int
    :> "softCancel"
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "multimodal"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "order"
    :> Capture
         "legOrder"
         Kernel.Prelude.Int
    :> "cancel"
    :> "status"
    :> Get
         '[JSON]
         API.Types.UI.MultimodalConfirm.MultimodalCancelStatusResp
    :<|> TokenAuth
    :> "multimodal"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "order"
    :> Capture
         "legOrder"
         Kernel.Prelude.Int
    :> "cancel"
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "multimodal"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "order"
    :> Capture
         "legOrder"
         Kernel.Prelude.Int
    :> "changeStops"
    :> ReqBody
         '[JSON]
         API.Types.UI.MultimodalConfirm.ChangeStopsReq
    :> Post
         '[JSON]
         API.Types.UI.MultimodalConfirm.ChangeStopsResp
    :<|> TokenAuth
    :> "multimodal"
    :> Capture
         "journeyId"
         (Kernel.Types.Id.Id Domain.Types.Journey.Journey)
    :> "order"
    :> Capture
         "legOrder"
         Kernel.Prelude.Int
    :> "reschedule"
    :> ReqBody
         '[JSON]
         API.Types.UI.FRFSTicketService.FRFSRescheduleReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "multimodal"
    :> "routeAvailability"
    :> ReqBody
         '[JSON]
         API.Types.UI.MultimodalConfirm.RouteAvailabilityReq
    :> Post
         '[JSON]
         API.Types.UI.MultimodalConfirm.RouteAvailabilityResp
    :<|> TokenAuth
    :> "multimodal"
    :> "switch"
    :> "route"
    :> ReqBody
         '[JSON]
         API.Types.UI.MultimodalConfirm.SwitchRouteReq
    :> Post
         '[JSON]
         API.Types.UI.MultimodalConfirm.JourneyInfoResp
    :<|> TokenAuth
    :> "multimodal"
    :> "set"
    :> "routeName"
    :> ReqBody
         '[JSON]
         API.Types.UI.MultimodalConfirm.SetRouteNameReq
    :> Post
         '[JSON]
         API.Types.UI.MultimodalConfirm.JourneyInfoResp
    :<|> TokenAuth
    :> "multimodal"
    :> "updateBusLocation"
    :> QueryParam
         "busOTP"
         Kernel.Prelude.Text
    :> ReqBody
         '[JSON]
         API.Types.UI.MultimodalConfirm.UpdateBusLocationReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "storeTowerInfo"
    :> ReqBody
         '[JSON]
         API.Types.UI.MultimodalConfirm.TowerInfoReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "multimodal"
    :> "track"
    :> "stop"
    :> Capture
         "stopCode"
         Kernel.Prelude.Text
    :> "routes"
    :> QueryParam
         "allowClusters"
         Kernel.Prelude.Bool
    :> QueryParam
         "routeCodes"
         Kernel.Prelude.Text
    :> QueryParam
         "serviceTier"
         BecknV2.FRFS.Enums.ServiceTierType
    :> Get
         '[JSON]
         [API.Types.UI.MultimodalConfirm.PassingRoutes]
    :<|> TokenAuth
    :> "multimodal"
    :> "route"
    :> Capture
         "routeCode"
         Kernel.Prelude.Text
    :> "traffic"
    :> Get
         '[JSON]
         Storage.CachedQueries.Merchant.MultiModalBus.RouteTraffic
    :<|> TokenAuth
    :> "multimodal"
    :> "favouriteBus"
    :> "upcoming"
    :> ReqBody
         '[JSON]
         API.Types.UI.MultimodalConfirm.FavouriteBusUpcomingReq
    :> Post
         '[JSON]
         [API.Types.UI.MultimodalConfirm.FavouriteBusUpcomingResp]

handler :: Environment.FlowServer API
handler = postMultimodalRouteServiceability :<|> postMultimodalInitiate :<|> postMultimodalConfirm :<|> getMultimodalBookingInfo :<|> getMultimodalBookingList :<|> getMultimodalBookingPaymentStatus :<|> postMultimodalPaymentUpdateOrder :<|> postMultimodalSwitch :<|> postMultimodalJourneyLegSkip :<|> postMultimodalJourneyLegAddSkippedLeg :<|> postMultimodalExtendLeg :<|> postMultimodalExtendLegGetfare :<|> getMultimodalJourneyStatus :<|> postMultimodalJourneyCancel :<|> postMultimodalRiderLocation :<|> postMultimodalOrderSwitchTaxi :<|> postMultimodalOrderSwitchFRFSTier :<|> getMultimodalOrderSimilarJourneyLegs :<|> postMultimodalOrderSwitchJourneyLeg :<|> postMultimodalJourneyFeedback :<|> getMultimodalFeedback :<|> getMultimodalUserPreferences :<|> postMultimodalUserPreferences :<|> postMultimodalTransitOptionsLite :<|> getPublicTransportData :<|> getPublicTransportVehicleData :<|> postPublicTransportVehicleDataBlock :<|> getPublicTransportBlockedVehicles :<|> getMultimodalOrderGetLegTierOptions :<|> postMultimodalOrderSublegSetOnboardedVehicleDetails :<|> postMultimodalOrderSublegSetStatus :<|> postMultimodalOrderSublegSetTrackingStatus :<|> postMultimodalComplete :<|> postMultimodalTicketVerify :<|> postMultimodalOrderSoftCancel :<|> getMultimodalOrderCancelStatus :<|> postMultimodalOrderCancel :<|> postMultimodalOrderChangeStops :<|> postMultimodalOrderReschedule :<|> postMultimodalRouteAvailability :<|> postMultimodalSwitchRoute :<|> postMultimodalSetRouteName :<|> postMultimodalUpdateBusLocation :<|> postStoreTowerInfo :<|> getMultimodalTrackStopRoutes :<|> getMultimodalRouteTraffic :<|> postMultimodalFavouriteBusUpcoming

postMultimodalRouteServiceability ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  API.Types.UI.MultimodalConfirm.RouteServiceabilityReq ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.RouteServiceabilityResp
postMultimodalRouteServiceability auth allPassingRoutes req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalRouteServiceability (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) allPassingRoutes req

postMultimodalInitiate ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe [BecknV2.FRFS.Enums.ServiceTierType] ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.JourneyInfoResp
postMultimodalInitiate auth journeyId enforceFrfsPass filterServiceAndJrnyType hasPasses newServiceTiers = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalInitiate (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId enforceFrfsPass filterServiceAndJrnyType hasPasses newServiceTiers

postMultimodalConfirm ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  API.Types.UI.MultimodalConfirm.JourneyConfirmReq ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.JourneyConfirmResp
postMultimodalConfirm auth journeyId forceBookLegOrder isMockPayment skipCreateOrderCall req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalConfirm (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId forceBookLegOrder isMockPayment skipCreateOrderCall req

getMultimodalBookingInfo ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.JourneyInfoResp
getMultimodalBookingInfo auth journeyId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.getMultimodalBookingInfo (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId

getMultimodalBookingList ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe EulerHS.Prelude.Integer ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe API.Types.UI.MultimodalConfirm.TicketListScope ->
  Kernel.Prelude.Maybe EulerHS.Prelude.Integer ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.MultimodalBookingListRes
getMultimodalBookingList auth cursor fromDate limit scope toDate = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.getMultimodalBookingList (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) cursor fromDate limit scope toDate

getMultimodalBookingPaymentStatus ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.JourneyBookingPaymentStatus
getMultimodalBookingPaymentStatus auth journeyId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.getMultimodalBookingPaymentStatus (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId

postMultimodalPaymentUpdateOrder ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  API.Types.UI.MultimodalConfirm.UpdatePaymentOrderReq ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.UpdatePaymentOrderResp
postMultimodalPaymentUpdateOrder auth journeyId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalPaymentUpdateOrder (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId req

postMultimodalSwitch ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe [BecknV2.FRFS.Enums.ServiceTierType] ->
  API.Types.UI.MultimodalConfirm.SwitchLegReq ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.JourneyInfoResp
postMultimodalSwitch auth journeyId filterServiceAndJrnyType newServiceTiers req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalSwitch (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId filterServiceAndJrnyType newServiceTiers req

postMultimodalJourneyLegSkip ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Kernel.Prelude.Int ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postMultimodalJourneyLegSkip auth journeyId legOrder = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalJourneyLegSkip (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId legOrder

postMultimodalJourneyLegAddSkippedLeg ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Kernel.Prelude.Int ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postMultimodalJourneyLegAddSkippedLeg auth journeyId legOrder = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalJourneyLegAddSkippedLeg (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId legOrder

postMultimodalExtendLeg ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  API.Types.UI.MultimodalConfirm.ExtendLegReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postMultimodalExtendLeg auth journeyId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalExtendLeg (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId req

postMultimodalExtendLegGetfare ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  API.Types.UI.MultimodalConfirm.ExtendLegGetFareReq ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.ExtendLegGetFareResp
postMultimodalExtendLegGetfare auth journeyId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalExtendLegGetfare (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId req

getMultimodalJourneyStatus ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.JourneyStatusResp
getMultimodalJourneyStatus auth journeyId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.getMultimodalJourneyStatus (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId

postMultimodalJourneyCancel ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postMultimodalJourneyCancel auth journeyId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalJourneyCancel (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId

postMultimodalRiderLocation ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  API.Types.UI.MultimodalConfirm.RiderLocationReq ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.JourneyStatusResp
postMultimodalRiderLocation auth journeyId fleetNo req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalRiderLocation (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId fleetNo req

postMultimodalOrderSwitchTaxi ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Kernel.Prelude.Int ->
  API.Types.UI.MultimodalConfirm.SwitchTaxiReq ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.JourneyInfoResp
postMultimodalOrderSwitchTaxi auth journeyId legOrder req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalOrderSwitchTaxi (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId legOrder req

postMultimodalOrderSwitchFRFSTier ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Kernel.Prelude.Int ->
  API.Types.UI.MultimodalConfirm.SwitchFRFSTierReq ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.JourneyInfoResp
postMultimodalOrderSwitchFRFSTier auth journeyId legOrder req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalOrderSwitchFRFSTier (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId legOrder req

getMultimodalOrderSimilarJourneyLegs ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Kernel.Prelude.Int ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.SimilarJourneyLegsResp
getMultimodalOrderSimilarJourneyLegs auth journeyId legOrder = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.getMultimodalOrderSimilarJourneyLegs (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId legOrder

postMultimodalOrderSwitchJourneyLeg ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Kernel.Prelude.Int ->
  API.Types.UI.MultimodalConfirm.SwitchJourneyLegReq ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.JourneyInfoResp
postMultimodalOrderSwitchJourneyLeg auth journeyId legOrder req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalOrderSwitchJourneyLeg (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId legOrder req

postMultimodalJourneyFeedback ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  API.Types.UI.MultimodalConfirm.JourneyFeedBackForm ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postMultimodalJourneyFeedback auth journeyId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalJourneyFeedback (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId req

getMultimodalFeedback ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Environment.FlowHandler (Kernel.Prelude.Maybe API.Types.UI.MultimodalConfirm.JourneyFeedBackForm)
getMultimodalFeedback auth journeyId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.getMultimodalFeedback (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId

getMultimodalUserPreferences ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.MultimodalUserPreferences
getMultimodalUserPreferences auth = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.getMultimodalUserPreferences (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth)

postMultimodalUserPreferences ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  API.Types.UI.MultimodalConfirm.MultimodalUserPreferences ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postMultimodalUserPreferences auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalUserPreferences (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

postMultimodalTransitOptionsLite ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  API.Types.UI.MultimodalConfirm.MultimodalTransitOptionsReq ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.MultimodalTransitOptionsResp
postMultimodalTransitOptionsLite auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalTransitOptionsLite (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

getPublicTransportData ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe [BecknV2.FRFS.Enums.ServiceTierType] ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe BecknV2.FRFS.Enums.VehicleCategory ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.PublicTransportData
getPublicTransportData auth city enableSwitchRoute newServiceTiers publicTransportConfigVersion vehicleNumber vehicleType = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.getPublicTransportData (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) city enableSwitchRoute newServiceTiers publicTransportConfigVersion vehicleNumber vehicleType

getPublicTransportVehicleData ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  BecknV2.FRFS.Enums.VehicleCategory ->
  Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe [BecknV2.FRFS.Enums.ServiceTierType] ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.PublicTransportData
getPublicTransportVehicleData auth vehicleType vehicleNumber newServiceTiers = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.getPublicTransportVehicleData (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) vehicleType vehicleNumber newServiceTiers

postPublicTransportVehicleDataBlock ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Text ->
  Kernel.Prelude.Bool ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.BlockedVehiclesResp
postPublicTransportVehicleDataBlock auth vehicleNumber isBlock = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postPublicTransportVehicleDataBlock (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) vehicleNumber isBlock

getPublicTransportBlockedVehicles ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.BlockedVehiclesResp
getPublicTransportBlockedVehicles auth = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.getPublicTransportBlockedVehicles (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth)

getMultimodalOrderGetLegTierOptions ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.LegServiceTierOptionsResp
getMultimodalOrderGetLegTierOptions auth journeyId legOrder enableSuburbanRoundTrip = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.getMultimodalOrderGetLegTierOptions (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId legOrder enableSuburbanRoundTrip

postMultimodalOrderSublegSetOnboardedVehicleDetails ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Kernel.Prelude.Int ->
  Kernel.Prelude.Int ->
  API.Types.UI.MultimodalConfirm.OnboardedVehicleDetailsReq ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.JourneyInfoResp
postMultimodalOrderSublegSetOnboardedVehicleDetails auth journeyId legOrder subLegOrder req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalOrderSublegSetOnboardedVehicleDetails (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId legOrder subLegOrder req

postMultimodalOrderSublegSetStatus ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Kernel.Prelude.Int ->
  Kernel.Prelude.Int ->
  Lib.JourneyLeg.Types.JourneyLegStatus ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.JourneyStatusResp
postMultimodalOrderSublegSetStatus auth journeyId legOrder subLegOrder status = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalOrderSublegSetStatus (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId legOrder subLegOrder status

postMultimodalOrderSublegSetTrackingStatus ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Kernel.Prelude.Int ->
  Kernel.Prelude.Int ->
  Lib.JourneyModule.State.Types.TrackingStatus ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.JourneyStatusResp
postMultimodalOrderSublegSetTrackingStatus auth journeyId legOrder subLegOrder trackingStatus trackingStatusLastUpdatedAt = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalOrderSublegSetTrackingStatus (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId legOrder subLegOrder trackingStatus trackingStatusLastUpdatedAt

postMultimodalComplete ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.JourneyStatusResp
postMultimodalComplete auth journeyId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalComplete (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId

postMultimodalTicketVerify ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Beckn.Context.City ->
  API.Types.UI.MultimodalConfirm.MultimodalTicketVerifyReq ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.MultimodalTicketVerifyResp
postMultimodalTicketVerify auth city req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalTicketVerify (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) city req

postMultimodalOrderSoftCancel ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Kernel.Prelude.Int ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postMultimodalOrderSoftCancel auth journeyId legOrder = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalOrderSoftCancel (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId legOrder

getMultimodalOrderCancelStatus ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Kernel.Prelude.Int ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.MultimodalCancelStatusResp
getMultimodalOrderCancelStatus auth journeyId legOrder = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.getMultimodalOrderCancelStatus (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId legOrder

postMultimodalOrderCancel ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Kernel.Prelude.Int ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postMultimodalOrderCancel auth journeyId legOrder = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalOrderCancel (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId legOrder

postMultimodalOrderChangeStops ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Kernel.Prelude.Int ->
  API.Types.UI.MultimodalConfirm.ChangeStopsReq ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.ChangeStopsResp
postMultimodalOrderChangeStops auth journeyId legOrder req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalOrderChangeStops (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId legOrder req

postMultimodalOrderReschedule ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.Journey.Journey ->
  Kernel.Prelude.Int ->
  API.Types.UI.FRFSTicketService.FRFSRescheduleReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postMultimodalOrderReschedule auth journeyId legOrder req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalOrderReschedule (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) journeyId legOrder req

postMultimodalRouteAvailability ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  API.Types.UI.MultimodalConfirm.RouteAvailabilityReq ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.RouteAvailabilityResp
postMultimodalRouteAvailability auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalRouteAvailability (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

postMultimodalSwitchRoute ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  API.Types.UI.MultimodalConfirm.SwitchRouteReq ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.JourneyInfoResp
postMultimodalSwitchRoute auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalSwitchRoute (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

postMultimodalSetRouteName ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  API.Types.UI.MultimodalConfirm.SetRouteNameReq ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.JourneyInfoResp
postMultimodalSetRouteName auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalSetRouteName (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

postMultimodalUpdateBusLocation ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  API.Types.UI.MultimodalConfirm.UpdateBusLocationReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postMultimodalUpdateBusLocation auth busOtp req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalUpdateBusLocation (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) busOtp req

postStoreTowerInfo ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  API.Types.UI.MultimodalConfirm.TowerInfoReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postStoreTowerInfo auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postStoreTowerInfo (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

getMultimodalTrackStopRoutes ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Kernel.Prelude.Text ->
  Kernel.Prelude.Maybe BecknV2.FRFS.Enums.ServiceTierType ->
  Environment.FlowHandler [API.Types.UI.MultimodalConfirm.PassingRoutes]
getMultimodalTrackStopRoutes auth stopCode allowClusters routeCodes serviceTier = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.getMultimodalTrackStopRoutes (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) stopCode allowClusters routeCodes serviceTier

getMultimodalRouteTraffic ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Text ->
  Environment.FlowHandler Storage.CachedQueries.Merchant.MultiModalBus.RouteTraffic
getMultimodalRouteTraffic auth routeCode = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.getMultimodalRouteTraffic (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) routeCode

postMultimodalFavouriteBusUpcoming ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  API.Types.UI.MultimodalConfirm.FavouriteBusUpcomingReq ->
  Environment.FlowHandler [API.Types.UI.MultimodalConfirm.FavouriteBusUpcomingResp]
postMultimodalFavouriteBusUpcoming auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.MultimodalConfirm.postMultimodalFavouriteBusUpcoming (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req
