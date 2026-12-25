{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.UI.FRFSTicketService
  ( API,
    handler,
  )
where

import qualified API.Types.UI.FRFSTicketService
import qualified API.Types.UI.MultimodalConfirm
import qualified BecknV2.FRFS.Enums
import qualified Control.Lens
import qualified Data.Text
import qualified Domain.Action.UI.FRFSTicketService
import qualified Domain.Types.FRFSQuote
import qualified Domain.Types.FRFSSearch
import qualified Domain.Types.FRFSTicketBooking
import qualified Domain.Types.IntegratedBPPConfig
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.External.Maps.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import Storage.Beam.SystemConfigs ()
import qualified Tools.ActorInfo
import Tools.Auth

type API =
  ( TokenAuth :> "frfs" :> "config" :> MandatoryQueryParam "city" Kernel.Types.Beckn.Context.City
      :> Get
           '[JSON]
           API.Types.UI.FRFSTicketService.FRFSConfigAPIRes
  )
    :<|> TokenAuth
    :> "frfs"
    :> "autocomplete"
    :> QueryParam "input" Data.Text.Text
    :> QueryParam
         "limit"
         Kernel.Prelude.Int
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> QueryParam
         "platformType"
         Domain.Types.IntegratedBPPConfig.PlatformType
    :> MandatoryQueryParam
         "city"
         Kernel.Types.Beckn.Context.City
    :> MandatoryQueryParam
         "location"
         Kernel.External.Maps.Types.LatLong
    :> MandatoryQueryParam
         "vehicleType"
         BecknV2.FRFS.Enums.VehicleCategory
    :> Get
         '[JSON]
         API.Types.UI.FRFSTicketService.AutocompleteRes
    :<|> TokenAuth
    :> "frfs"
    :> "routes"
    :> QueryParam
         "endStationCode"
         Data.Text.Text
    :> QueryParam
         "platformType"
         Domain.Types.IntegratedBPPConfig.PlatformType
    :> QueryParam
         "startStationCode"
         Data.Text.Text
    :> MandatoryQueryParam
         "city"
         Kernel.Types.Beckn.Context.City
    :> MandatoryQueryParam
         "vehicleType"
         BecknV2.FRFS.Enums.VehicleCategory
    :> Get
         '[JSON]
         [API.Types.UI.FRFSTicketService.FRFSRouteAPI]
    :<|> TokenAuth
    :> "frfs"
    :> "routesV2"
    :> QueryParam
         "endStationCode"
         Data.Text.Text
    :> QueryParam
         "platformType"
         Domain.Types.IntegratedBPPConfig.PlatformType
    :> QueryParam
         "serviceTier"
         BecknV2.FRFS.Enums.ServiceTierType
    :> QueryParam
         "startStationCode"
         Data.Text.Text
    :> MandatoryQueryParam
         "city"
         Kernel.Types.Beckn.Context.City
    :> MandatoryQueryParam
         "vehicleType"
         BecknV2.FRFS.Enums.VehicleCategory
    :> Get
         '[JSON]
         [API.Types.UI.FRFSTicketService.FRFSJourneyRouteAPI]
    :<|> TokenAuth
    :> "frfs"
    :> "stations"
    :> QueryParam
         "city"
         Kernel.Types.Beckn.Context.City
    :> QueryParam
         "endStationCode"
         Data.Text.Text
    :> QueryParam
         "location"
         Kernel.External.Maps.Types.LatLong
    :> QueryParam
         "minimalData"
         Kernel.Prelude.Bool
    :> QueryParam
         "platformType"
         Domain.Types.IntegratedBPPConfig.PlatformType
    :> QueryParam
         "routeCode"
         Data.Text.Text
    :> QueryParam
         "startStationCode"
         Data.Text.Text
    :> MandatoryQueryParam
         "vehicleType"
         BecknV2.FRFS.Enums.VehicleCategory
    :> Get
         '[JSON]
         [API.Types.UI.FRFSTicketService.FRFSStationAPI]
    :<|> TokenAuth
    :> "frfs"
    :> "stations"
    :> "possibleStops"
    :> QueryParam
         "city"
         Kernel.Types.Beckn.Context.City
    :> QueryParam
         "platformType"
         Domain.Types.IntegratedBPPConfig.PlatformType
    :> MandatoryQueryParam
         "vehicleType"
         BecknV2.FRFS.Enums.VehicleCategory
    :> ReqBody
         '[JSON]
         API.Types.UI.FRFSTicketService.FRFSPossibleStopsReq
    :> Post
         '[JSON]
         [API.Types.UI.FRFSTicketService.FRFSStationAPI]
    :<|> TokenAuth
    :> "frfs"
    :> "route"
    :> Capture
         "routeCode"
         Data.Text.Text
    :> QueryParam
         "integratedBppConfigId"
         (Kernel.Types.Id.Id Domain.Types.IntegratedBPPConfig.IntegratedBPPConfig)
    :> QueryParam
         "platformType"
         Domain.Types.IntegratedBPPConfig.PlatformType
    :> MandatoryQueryParam
         "city"
         Kernel.Types.Beckn.Context.City
    :> MandatoryQueryParam
         "vehicleType"
         BecknV2.FRFS.Enums.VehicleCategory
    :> Get
         '[JSON]
         API.Types.UI.FRFSTicketService.FRFSRouteAPI
    :<|> TokenAuth
    :> "frfs"
    :> "search"
    :> QueryParam
         "city"
         Kernel.Types.Beckn.Context.City
    :> QueryParam
         "enforceFRFSPass"
         Kernel.Prelude.Bool
    :> QueryParam
         "hasPasses"
         Kernel.Prelude.Bool
    :> QueryParam
         "integratedBppConfigId"
         (Kernel.Types.Id.Id Domain.Types.IntegratedBPPConfig.IntegratedBPPConfig)
    :> QueryParam
         "newServiceTiers"
         [BecknV2.FRFS.Enums.ServiceTierType]
    :> MandatoryQueryParam
         "vehicleType"
         BecknV2.FRFS.Enums.VehicleCategory
    :> ReqBody
         '[JSON]
         API.Types.UI.FRFSTicketService.FRFSSearchAPIReq
    :> Post
         '[JSON]
         API.Types.UI.FRFSTicketService.FRFSSearchAPIRes
    :<|> TokenAuth
    :> "frfs"
    :> "discovery"
    :> "search"
    :> QueryParam
         "integratedBppConfigId"
         (Kernel.Types.Id.Id Domain.Types.IntegratedBPPConfig.IntegratedBPPConfig)
    :> ReqBody
         '[JSON]
         API.Types.UI.FRFSTicketService.FRFSDiscoverySearchAPIReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "frfs"
    :> "search"
    :> Capture
         "searchId"
         (Kernel.Types.Id.Id Domain.Types.FRFSSearch.FRFSSearch)
    :> "quote"
    :> QueryParam
         "hasPasses"
         Kernel.Prelude.Bool
    :> QueryParam
         "tripTime"
         Kernel.Prelude.UTCTime
    :> Get
         '[JSON]
         [API.Types.UI.FRFSTicketService.FRFSQuoteAPIRes]
    :<|> TokenAuth
    :> "frfs"
    :> "quote"
    :> Capture
         "quoteId"
         (Kernel.Types.Id.Id Domain.Types.FRFSQuote.FRFSQuote)
    :> "confirm"
    :> QueryParam
         "isMockPayment"
         Kernel.Prelude.Bool
    :> Post
         '[JSON]
         API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes
    :<|> TokenAuth
    :> "frfs"
    :> "quote"
    :> "v2"
    :> Capture
         "quoteId"
         (Kernel.Types.Id.Id Domain.Types.FRFSQuote.FRFSQuote)
    :> "confirm"
    :> QueryParam
         "isMockPayment"
         Kernel.Prelude.Bool
    :> ReqBody
         '[JSON]
         API.Types.UI.FRFSTicketService.FRFSQuoteConfirmReq
    :> Post
         '[JSON]
         API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes
    :<|> TokenAuth
    :> "frfs"
    :> "pass"
    :> "instantBook"
    :> QueryParam
         "forceBook"
         Kernel.Prelude.Bool
    :> ReqBody
         '[JSON]
         API.Types.UI.FRFSTicketService.FRFSPassInstantBookReq
    :> Post
         '[JSON]
         API.Types.UI.FRFSTicketService.FRFSPassInstantBookResp
    :<|> TokenAuth
    :> "frfs"
    :> "quote"
    :> Capture
         "quoteId"
         (Kernel.Types.Id.Id Domain.Types.FRFSQuote.FRFSQuote)
    :> "payment"
    :> "retry"
    :> Post
         '[JSON]
         API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes
    :<|> TokenAuth
    :> "frfs"
    :> "booking"
    :> Capture
         "bookingId"
         (Kernel.Types.Id.Id Domain.Types.FRFSTicketBooking.FRFSTicketBooking)
    :> "status"
    :> Get
         '[JSON]
         API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes
    :<|> TokenAuth
    :> "frfs"
    :> "booking"
    :> "list"
    :> QueryParam
         "limit"
         Kernel.Prelude.Int
    :> QueryParam
         "offset"
         Kernel.Prelude.Int
    :> QueryParam
         "overrideEntityId"
         Data.Text.Text
    :> QueryParam
         "vehicleType"
         BecknV2.FRFS.Enums.VehicleCategory
    :> Get
         '[JSON]
         [API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes]
    :<|> TokenAuth
    :> "frfs"
    :> "booking"
    :> Capture
         "bookingId"
         (Kernel.Types.Id.Id Domain.Types.FRFSTicketBooking.FRFSTicketBooking)
    :> "canCancel"
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "frfs"
    :> "booking"
    :> Capture
         "bookingId"
         (Kernel.Types.Id.Id Domain.Types.FRFSTicketBooking.FRFSTicketBooking)
    :> "canCancel"
    :> "status"
    :> Get
         '[JSON]
         API.Types.UI.FRFSTicketService.FRFSCanCancelStatus
    :<|> TokenAuth
    :> "frfs"
    :> "booking"
    :> Capture
         "bookingId"
         (Kernel.Types.Id.Id Domain.Types.FRFSTicketBooking.FRFSTicketBooking)
    :> "cancel"
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "frfs"
    :> "booking"
    :> Capture
         "bookingId"
         (Kernel.Types.Id.Id Domain.Types.FRFSTicketBooking.FRFSTicketBooking)
    :> "reschedule"
    :> ReqBody
         '[JSON]
         API.Types.UI.FRFSTicketService.FRFSRescheduleReq
    :> Post
         '[JSON]
         API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes
    :<|> TokenAuth
    :> "frfs"
    :> "booking"
    :> "cancel"
    :> Capture
         "bookingId"
         (Kernel.Types.Id.Id Domain.Types.FRFSTicketBooking.FRFSTicketBooking)
    :> "status"
    :> Get
         '[JSON]
         API.Types.UI.FRFSTicketService.FRFSCancelStatus
    :<|> TokenAuth
    :> "frfs"
    :> "ticket"
    :> "verify"
    :> QueryParam
         "platformType"
         Domain.Types.IntegratedBPPConfig.PlatformType
    :> MandatoryQueryParam
         "city"
         Kernel.Types.Beckn.Context.City
    :> MandatoryQueryParam
         "vehicleType"
         BecknV2.FRFS.Enums.VehicleCategory
    :> ReqBody
         '[JSON]
         API.Types.UI.FRFSTicketService.FRFSTicketVerifyReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "frfs"
    :> "booking"
    :> Capture
         "bookingId"
         (Kernel.Types.Id.Id Domain.Types.FRFSTicketBooking.FRFSTicketBooking)
    :> "feedback"
    :> ReqBody
         '[JSON]
         API.Types.UI.FRFSTicketService.FRFSBookingFeedbackReq
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess
    :<|> TokenAuth
    :> "frfs"
    :> "booking"
    :> Capture
         "bookingId"
         (Kernel.Types.Id.Id Domain.Types.FRFSTicketBooking.FRFSTicketBooking)
    :> "rating"
    :> Get
         '[JSON]
         API.Types.UI.FRFSTicketService.FRFSBookingRatingAggRes
    :<|> TokenAuth
    :> "frfs"
    :> "trip"
    :> Capture
         "tripId"
         Data.Text.Text
    :> "route"
    :> Capture
         "routeId"
         Data.Text.Text
    :> "seats"
    :> QueryParam
         "fromStopCode"
         Data.Text.Text
    :> QueryParam
         "toStopCode"
         Data.Text.Text
    :> QueryParam
         "vehicleNumber"
         Data.Text.Text
    :> Get
         '[JSON]
         API.Types.UI.FRFSTicketService.SeatLayoutResp
    :<|> TokenAuth
    :> "frfs"
    :> "route"
    :> Capture
         "routeId"
         Data.Text.Text
    :> "seatLayout"
    :> QueryParam
         "vehicleNumber"
         Data.Text.Text
    :> Get
         '[JSON]
         API.Types.UI.FRFSTicketService.SeatLayoutDetailsResp
    :<|> TokenAuth
    :> "frfs"
    :> "route"
    :> Capture
         "routeId"
         Data.Text.Text
    :> "serviceability"
    :> ReqBody
         '[JSON]
         API.Types.UI.FRFSTicketService.FRFSRouteServiceabilityReq
    :> Post
         '[JSON]
         API.Types.UI.MultimodalConfirm.RouteWithLiveVehicle
    :<|> TokenAuth
    :> "frfs"
    :> "activeRoutes"
    :> MandatoryQueryParam
         "vehicleType"
         BecknV2.FRFS.Enums.VehicleCategory
    :> Get
         '[JSON]
         [API.Types.UI.FRFSTicketService.ActiveRouteRes]
    :<|> TokenAuth
    :> "frfs"
    :> "trip"
    :> Capture
         "tripId"
         Data.Text.Text
    :> "route"
    :> Capture
         "routeId"
         Data.Text.Text
    :> "manifest"
    :> Get
         '[JSON]
         API.Types.UI.FRFSTicketService.FRFSTripPassengerManifestResp
    :<|> TokenAuth
    :> "frfs"
    :> "fleetOperator"
    :> "tripAction"
    :> ReqBody
         '[JSON]
         API.Types.UI.FRFSTicketService.FleetOperatorTripActionReq
    :> Post
         '[JSON]
         API.Types.UI.FRFSTicketService.FleetOperatorTripActionResp
    :<|> TokenAuth
    :> "frfs"
    :> "fleetOperator"
    :> "currentOperation"
    :> ReqBody
         '[JSON]
         API.Types.UI.FRFSTicketService.FleetOperatorCurrentOperationReq
    :> Post
         '[JSON]
         API.Types.UI.FRFSTicketService.FleetOperatorCurrentOperationResp

handler :: Environment.FlowServer API
handler = getFrfsConfig :<|> getFrfsAutocomplete :<|> getFrfsRoutes :<|> getFrfsRoutesV2 :<|> getFrfsStations :<|> postFrfsStationsPossibleStops :<|> getFrfsRoute :<|> postFrfsSearch :<|> postFrfsDiscoverySearch :<|> getFrfsSearchQuote :<|> postFrfsQuoteConfirm :<|> postFrfsQuoteV2Confirm :<|> postFrfsPassInstantBook :<|> postFrfsQuotePaymentRetry :<|> getFrfsBookingStatus :<|> getFrfsBookingList :<|> postFrfsBookingCanCancel :<|> getFrfsBookingCanCancelStatus :<|> postFrfsBookingCancel :<|> postFrfsBookingReschedule :<|> getFrfsBookingCancelStatus :<|> postFrfsTicketVerify :<|> postFrfsBookingFeedback :<|> getFrfsBookingRating :<|> getFrfsTripRouteSeats :<|> getFrfsRouteSeatLayout :<|> postFrfsRouteServiceability :<|> getFrfsActiveRoutes :<|> getFrfsTripRouteManifest :<|> postFrfsFleetOperatorTripAction :<|> postFrfsFleetOperatorCurrentOperation

getFrfsConfig ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Beckn.Context.City ->
  Environment.FlowHandler API.Types.UI.FRFSTicketService.FRFSConfigAPIRes
getFrfsConfig auth city = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.getFrfsConfig (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) city

getFrfsAutocomplete ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Domain.Types.IntegratedBPPConfig.PlatformType ->
  Kernel.Types.Beckn.Context.City ->
  Kernel.External.Maps.Types.LatLong ->
  BecknV2.FRFS.Enums.VehicleCategory ->
  Environment.FlowHandler API.Types.UI.FRFSTicketService.AutocompleteRes
getFrfsAutocomplete auth input limit offset platformType city location vehicleType = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.getFrfsAutocomplete (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) input limit offset platformType city location vehicleType

getFrfsRoutes ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  Kernel.Prelude.Maybe Domain.Types.IntegratedBPPConfig.PlatformType ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  Kernel.Types.Beckn.Context.City ->
  BecknV2.FRFS.Enums.VehicleCategory ->
  Environment.FlowHandler [API.Types.UI.FRFSTicketService.FRFSRouteAPI]
getFrfsRoutes auth endStationCode platformType startStationCode city vehicleType = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.getFrfsRoutes (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) endStationCode platformType startStationCode city vehicleType

getFrfsRoutesV2 ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  Kernel.Prelude.Maybe Domain.Types.IntegratedBPPConfig.PlatformType ->
  Kernel.Prelude.Maybe BecknV2.FRFS.Enums.ServiceTierType ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  Kernel.Types.Beckn.Context.City ->
  BecknV2.FRFS.Enums.VehicleCategory ->
  Environment.FlowHandler [API.Types.UI.FRFSTicketService.FRFSJourneyRouteAPI]
getFrfsRoutesV2 auth endStationCode platformType serviceTier startStationCode city vehicleType = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.getFrfsRoutesV2 (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) endStationCode platformType serviceTier startStationCode city vehicleType

getFrfsStations ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Domain.Types.IntegratedBPPConfig.PlatformType ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  BecknV2.FRFS.Enums.VehicleCategory ->
  Environment.FlowHandler [API.Types.UI.FRFSTicketService.FRFSStationAPI]
getFrfsStations auth city endStationCode location minimalData platformType routeCode startStationCode vehicleType = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.getFrfsStations (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) city endStationCode location minimalData platformType routeCode startStationCode vehicleType

postFrfsStationsPossibleStops ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Maybe Domain.Types.IntegratedBPPConfig.PlatformType ->
  BecknV2.FRFS.Enums.VehicleCategory ->
  API.Types.UI.FRFSTicketService.FRFSPossibleStopsReq ->
  Environment.FlowHandler [API.Types.UI.FRFSTicketService.FRFSStationAPI]
postFrfsStationsPossibleStops auth city platformType vehicleType req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.postFrfsStationsPossibleStops (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) city platformType vehicleType req

getFrfsRoute ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Data.Text.Text ->
  Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.IntegratedBPPConfig.IntegratedBPPConfig) ->
  Kernel.Prelude.Maybe Domain.Types.IntegratedBPPConfig.PlatformType ->
  Kernel.Types.Beckn.Context.City ->
  BecknV2.FRFS.Enums.VehicleCategory ->
  Environment.FlowHandler API.Types.UI.FRFSTicketService.FRFSRouteAPI
getFrfsRoute auth routeCode integratedBppConfigId platformType city vehicleType = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.getFrfsRoute (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) routeCode integratedBppConfigId platformType city vehicleType

postFrfsSearch ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe Kernel.Types.Beckn.Context.City ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.IntegratedBPPConfig.IntegratedBPPConfig) ->
  Kernel.Prelude.Maybe [BecknV2.FRFS.Enums.ServiceTierType] ->
  BecknV2.FRFS.Enums.VehicleCategory ->
  API.Types.UI.FRFSTicketService.FRFSSearchAPIReq ->
  Environment.FlowHandler API.Types.UI.FRFSTicketService.FRFSSearchAPIRes
postFrfsSearch auth city enforceFrfsPass hasPasses integratedBppConfigId newServiceTiers vehicleType req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.postFrfsSearch (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) city enforceFrfsPass hasPasses integratedBppConfigId newServiceTiers vehicleType req

postFrfsDiscoverySearch ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.IntegratedBPPConfig.IntegratedBPPConfig) ->
  API.Types.UI.FRFSTicketService.FRFSDiscoverySearchAPIReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postFrfsDiscoverySearch auth integratedBppConfigId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.postFrfsDiscoverySearch (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) integratedBppConfigId req

getFrfsSearchQuote ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.FRFSSearch.FRFSSearch ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Kernel.Prelude.Maybe Kernel.Prelude.UTCTime ->
  Environment.FlowHandler [API.Types.UI.FRFSTicketService.FRFSQuoteAPIRes]
getFrfsSearchQuote auth searchId hasPasses tripTime = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.getFrfsSearchQuote (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) searchId hasPasses tripTime

postFrfsQuoteConfirm ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.FRFSQuote.FRFSQuote ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  Environment.FlowHandler API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes
postFrfsQuoteConfirm auth quoteId isMockPayment = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.postFrfsQuoteConfirm (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) quoteId isMockPayment

postFrfsQuoteV2Confirm ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.FRFSQuote.FRFSQuote ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  API.Types.UI.FRFSTicketService.FRFSQuoteConfirmReq ->
  Environment.FlowHandler API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes
postFrfsQuoteV2Confirm auth quoteId isMockPayment req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.postFrfsQuoteV2Confirm (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) quoteId isMockPayment req

postFrfsPassInstantBook ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe Kernel.Prelude.Bool ->
  API.Types.UI.FRFSTicketService.FRFSPassInstantBookReq ->
  Environment.FlowHandler API.Types.UI.FRFSTicketService.FRFSPassInstantBookResp
postFrfsPassInstantBook auth forceBook req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.postFrfsPassInstantBook (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) forceBook req

postFrfsQuotePaymentRetry ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.FRFSQuote.FRFSQuote ->
  Environment.FlowHandler API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes
postFrfsQuotePaymentRetry auth quoteId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.postFrfsQuotePaymentRetry (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) quoteId

getFrfsBookingStatus ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.FRFSTicketBooking.FRFSTicketBooking ->
  Environment.FlowHandler API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes
getFrfsBookingStatus auth bookingId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.getFrfsBookingStatus (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) bookingId

getFrfsBookingList ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Kernel.Prelude.Int ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  Kernel.Prelude.Maybe BecknV2.FRFS.Enums.VehicleCategory ->
  Environment.FlowHandler [API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes]
getFrfsBookingList auth limit offset overrideEntityId vehicleType = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.getFrfsBookingList (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) limit offset overrideEntityId vehicleType

postFrfsBookingCanCancel ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.FRFSTicketBooking.FRFSTicketBooking ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postFrfsBookingCanCancel auth bookingId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.postFrfsBookingCanCancel (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) bookingId

getFrfsBookingCanCancelStatus ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.FRFSTicketBooking.FRFSTicketBooking ->
  Environment.FlowHandler API.Types.UI.FRFSTicketService.FRFSCanCancelStatus
getFrfsBookingCanCancelStatus auth bookingId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.getFrfsBookingCanCancelStatus (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) bookingId

postFrfsBookingCancel ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.FRFSTicketBooking.FRFSTicketBooking ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postFrfsBookingCancel auth bookingId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.postFrfsBookingCancel (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) bookingId

postFrfsBookingReschedule ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.FRFSTicketBooking.FRFSTicketBooking ->
  API.Types.UI.FRFSTicketService.FRFSRescheduleReq ->
  Environment.FlowHandler API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes
postFrfsBookingReschedule auth bookingId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.postFrfsBookingReschedule (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) bookingId req

getFrfsBookingCancelStatus ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.FRFSTicketBooking.FRFSTicketBooking ->
  Environment.FlowHandler API.Types.UI.FRFSTicketService.FRFSCancelStatus
getFrfsBookingCancelStatus auth bookingId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.getFrfsBookingCancelStatus (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) bookingId

postFrfsTicketVerify ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Prelude.Maybe Domain.Types.IntegratedBPPConfig.PlatformType ->
  Kernel.Types.Beckn.Context.City ->
  BecknV2.FRFS.Enums.VehicleCategory ->
  API.Types.UI.FRFSTicketService.FRFSTicketVerifyReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postFrfsTicketVerify auth platformType city vehicleType req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.postFrfsTicketVerify (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) platformType city vehicleType req

postFrfsBookingFeedback ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.FRFSTicketBooking.FRFSTicketBooking ->
  API.Types.UI.FRFSTicketService.FRFSBookingFeedbackReq ->
  Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postFrfsBookingFeedback auth bookingId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.postFrfsBookingFeedback (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) bookingId req

getFrfsBookingRating ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Kernel.Types.Id.Id Domain.Types.FRFSTicketBooking.FRFSTicketBooking ->
  Environment.FlowHandler API.Types.UI.FRFSTicketService.FRFSBookingRatingAggRes
getFrfsBookingRating auth bookingId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.getFrfsBookingRating (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) bookingId

getFrfsTripRouteSeats ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Data.Text.Text ->
  Data.Text.Text ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  Environment.FlowHandler API.Types.UI.FRFSTicketService.SeatLayoutResp
getFrfsTripRouteSeats auth tripId routeId fromStopCode toStopCode vehicleNumber = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.getFrfsTripRouteSeats (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) tripId routeId fromStopCode toStopCode vehicleNumber

getFrfsRouteSeatLayout ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Data.Text.Text ->
  Kernel.Prelude.Maybe Data.Text.Text ->
  Environment.FlowHandler API.Types.UI.FRFSTicketService.SeatLayoutDetailsResp
getFrfsRouteSeatLayout auth routeId vehicleNumber = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.getFrfsRouteSeatLayout (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) routeId vehicleNumber

postFrfsRouteServiceability ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Data.Text.Text ->
  API.Types.UI.FRFSTicketService.FRFSRouteServiceabilityReq ->
  Environment.FlowHandler API.Types.UI.MultimodalConfirm.RouteWithLiveVehicle
postFrfsRouteServiceability auth routeId req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.postFrfsRouteServiceability (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) routeId req

getFrfsActiveRoutes ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  BecknV2.FRFS.Enums.VehicleCategory ->
  Environment.FlowHandler [API.Types.UI.FRFSTicketService.ActiveRouteRes]
getFrfsActiveRoutes auth vehicleType = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.getFrfsActiveRoutes (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) vehicleType

getFrfsTripRouteManifest ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  Data.Text.Text ->
  Data.Text.Text ->
  Environment.FlowHandler API.Types.UI.FRFSTicketService.FRFSTripPassengerManifestResp
getFrfsTripRouteManifest auth tripId routeId = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.getFrfsTripRouteManifest (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) tripId routeId

postFrfsFleetOperatorTripAction ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  API.Types.UI.FRFSTicketService.FleetOperatorTripActionReq ->
  Environment.FlowHandler API.Types.UI.FRFSTicketService.FleetOperatorTripActionResp
postFrfsFleetOperatorTripAction auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.postFrfsFleetOperatorTripAction (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req

postFrfsFleetOperatorCurrentOperation ::
  ( Kernel.Types.Id.Id Domain.Types.Person.Person,
    Kernel.Types.Id.Id Domain.Types.Merchant.Merchant
  ) ->
  API.Types.UI.FRFSTicketService.FleetOperatorCurrentOperationReq ->
  Environment.FlowHandler API.Types.UI.FRFSTicketService.FleetOperatorCurrentOperationResp
postFrfsFleetOperatorCurrentOperation auth req = withFlowHandlerAPI $ Tools.ActorInfo.withPersonIdActorInfo (Control.Lens.view Control.Lens._1 auth) $ Domain.Action.UI.FRFSTicketService.postFrfsFleetOperatorCurrentOperation (Control.Lens.over Control.Lens._1 Kernel.Prelude.Just auth) req
