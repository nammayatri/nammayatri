{-# LANGUAGE StandaloneKindSignatures #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Types.Dashboard.AppManagement.Endpoints.FRFSTicketService where

import qualified "this" API.Types.UI.FRFSTicketService
import qualified "this" API.Types.UI.MultimodalConfirm
import qualified BecknV2.FRFS.Enums
import Data.OpenApi (ToSchema)
import qualified Data.Singletons.TH
import qualified "this" Domain.Types.FRFSQuote
import qualified "this" Domain.Types.FRFSSearch
import qualified "this" Domain.Types.FRFSTicketBooking
import qualified "this" Domain.Types.IntegratedBPPConfig
import qualified "this" Domain.Types.Person
import EulerHS.Prelude hiding (id, state)
import qualified Kernel.External.Maps.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import Kernel.Types.Common
import qualified Kernel.Types.Id
import Servant

type GetFRFSTicketServiceCustomerFrfsConfig =
  "customer" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> "frfs" :> "config"
    :> MandatoryQueryParam
         "city"
         Kernel.Types.Beckn.Context.City
    :> Get '[JSON] API.Types.UI.FRFSTicketService.FRFSConfigAPIRes

type GetFRFSTicketServiceCustomerFrfsAutocomplete =
  "customer" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> "frfs" :> "autocomplete"
    :> QueryParam
         "input"
         Kernel.Prelude.Text
    :> QueryParam "limit" Kernel.Prelude.Int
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

type GetFRFSTicketServiceCustomerFrfsRoutes =
  "customer" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> "frfs" :> "routes"
    :> QueryParam
         "endStationCode"
         Kernel.Prelude.Text
    :> QueryParam "startStationCode" Kernel.Prelude.Text
    :> MandatoryQueryParam
         "city"
         Kernel.Types.Beckn.Context.City
    :> MandatoryQueryParam
         "vehicleType"
         BecknV2.FRFS.Enums.VehicleCategory
    :> Get
         '[JSON]
         [API.Types.UI.FRFSTicketService.FRFSRouteAPI]

type GetFRFSTicketServiceCustomerFrfsStations =
  "customer" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> "frfs" :> "stations"
    :> QueryParam
         "city"
         Kernel.Types.Beckn.Context.City
    :> QueryParam "endStationCode" Kernel.Prelude.Text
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
         Kernel.Prelude.Text
    :> QueryParam
         "startStationCode"
         Kernel.Prelude.Text
    :> MandatoryQueryParam
         "vehicleType"
         BecknV2.FRFS.Enums.VehicleCategory
    :> Get
         '[JSON]
         [API.Types.UI.FRFSTicketService.FRFSStationAPI]

type PostFRFSTicketServiceCustomerFrfsStationsPossibleStops =
  "customer"
    :> Capture
         "customerId"
         (Kernel.Types.Id.Id Domain.Types.Person.Person)
    :> "frfs"
    :> "stations"
    :> "possibleStops"
    :> QueryParam "city" Kernel.Types.Beckn.Context.City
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

type GetFRFSTicketServiceCustomerFrfsRoute =
  "customer" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> "frfs" :> "route"
    :> Capture
         "routeCode"
         Kernel.Prelude.Text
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

type PostFRFSTicketServiceCustomerFrfsSearch =
  "customer" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> "frfs" :> "search"
    :> QueryParam
         "city"
         Kernel.Types.Beckn.Context.City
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

type GetFRFSTicketServiceCustomerFrfsSearchQuote =
  "customer" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> "frfs" :> "search"
    :> Capture
         "searchId"
         (Kernel.Types.Id.Id Domain.Types.FRFSSearch.FRFSSearch)
    :> "quote"
    :> Get
         '[JSON]
         [API.Types.UI.FRFSTicketService.FRFSQuoteAPIRes]

type PostFRFSTicketServiceCustomerFrfsQuoteV2Confirm =
  "customer" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> "frfs" :> "quote" :> "v2"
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

type GetFRFSTicketServiceCustomerFrfsBookingStatus =
  "customer" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> "frfs" :> "booking"
    :> Capture
         "bookingId"
         (Kernel.Types.Id.Id Domain.Types.FRFSTicketBooking.FRFSTicketBooking)
    :> "status"
    :> Get
         '[JSON]
         API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes

type PostFRFSTicketServiceCustomerFrfsBookingCancel =
  "customer" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> "frfs" :> "booking"
    :> Capture
         "bookingId"
         (Kernel.Types.Id.Id Domain.Types.FRFSTicketBooking.FRFSTicketBooking)
    :> "cancel"
    :> Post
         '[JSON]
         Kernel.Types.APISuccess.APISuccess

type PostFRFSTicketServiceCustomerFrfsBookingReschedule =
  "customer" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> "frfs" :> "booking"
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

type GetFRFSTicketServiceCustomerFrfsBookingPaymentAttempts =
  "customer" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> "frfs" :> "booking"
    :> Capture
         "bookingId"
         (Kernel.Types.Id.Id Domain.Types.FRFSTicketBooking.FRFSTicketBooking)
    :> "paymentAttempts"
    :> Get
         '[JSON]
         API.Types.UI.FRFSTicketService.FRFSBookingPaymentAttemptsAPIRes

type GetFRFSTicketServiceCustomerFrfsPaymentAttempts =
  "customer"
    :> Capture
         "customerId"
         (Kernel.Types.Id.Id Domain.Types.Person.Person)
    :> "frfs"
    :> "payment"
    :> "attempts"
    :> QueryParam "limit" Kernel.Prelude.Int
    :> QueryParam "offset" Kernel.Prelude.Int
    :> Get
         '[JSON]
         API.Types.UI.FRFSTicketService.FRFSPaymentAttemptsListAPIRes

type GetFRFSTicketServiceCustomerFrfsRouteSeatLayout =
  "customer" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> "frfs" :> "route"
    :> Capture
         "routeId"
         Kernel.Prelude.Text
    :> "seatLayout"
    :> QueryParam "vehicleNumber" Kernel.Prelude.Text
    :> Get
         '[JSON]
         API.Types.UI.FRFSTicketService.SeatLayoutDetailsResp

type GetFRFSTicketServiceCustomerFrfsTripRouteSeats =
  "customer" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> "frfs" :> "trip"
    :> Capture
         "tripId"
         Kernel.Prelude.Text
    :> "route"
    :> Capture "routeId" Kernel.Prelude.Text
    :> "seats"
    :> QueryParam
         "fromStopCode"
         Kernel.Prelude.Text
    :> QueryParam
         "toStopCode"
         Kernel.Prelude.Text
    :> QueryParam
         "vehicleNumber"
         Kernel.Prelude.Text
    :> Get
         '[JSON]
         API.Types.UI.FRFSTicketService.SeatLayoutResp

type PostFRFSTicketServiceCustomerFrfsRouteServiceability =
  "customer" :> Capture "customerId" (Kernel.Types.Id.Id Domain.Types.Person.Person) :> "frfs" :> "route"
    :> Capture
         "routeId"
         Kernel.Prelude.Text
    :> "serviceability"
    :> ReqBody
         '[JSON]
         API.Types.UI.FRFSTicketService.FRFSRouteServiceabilityReq
    :> Post
         '[JSON]
         API.Types.UI.MultimodalConfirm.RouteWithLiveVehicle

type PostFRFSTicketServiceCustomerFrfsFleetOperatorTripAction =
  "customer"
    :> Capture
         "customerId"
         (Kernel.Types.Id.Id Domain.Types.Person.Person)
    :> "frfs"
    :> "fleetOperator"
    :> "tripAction"
    :> ReqBody '[JSON] API.Types.UI.FRFSTicketService.FleetOperatorTripActionReq
    :> Post
         '[JSON]
         API.Types.UI.FRFSTicketService.FleetOperatorTripActionResp

type PostFRFSTicketServiceCustomerFrfsFleetOperatorCurrentOperation =
  "customer"
    :> Capture
         "customerId"
         (Kernel.Types.Id.Id Domain.Types.Person.Person)
    :> "frfs"
    :> "fleetOperator"
    :> "currentOperation"
    :> ReqBody
         '[JSON]
         API.Types.UI.FRFSTicketService.FleetOperatorCurrentOperationReq
    :> Post
         '[JSON]
         API.Types.UI.FRFSTicketService.FleetOperatorCurrentOperationResp

data FRFSTicketServiceUserActionType
  = GET_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_CONFIG
  | GET_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_AUTOCOMPLETE
  | GET_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_ROUTES
  | GET_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_STATIONS
  | POST_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_STATIONS_POSSIBLE_STOPS
  | GET_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_ROUTE
  | POST_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_SEARCH
  | GET_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_SEARCH_QUOTE
  | POST_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_QUOTE_V2_CONFIRM
  | GET_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_BOOKING_STATUS
  | POST_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_BOOKING_CANCEL
  | POST_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_BOOKING_RESCHEDULE
  | GET_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_BOOKING_PAYMENT_ATTEMPTS
  | GET_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_PAYMENT_ATTEMPTS
  | GET_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_ROUTE_SEAT_LAYOUT
  | GET_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_TRIP_ROUTE_SEATS
  | POST_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_ROUTE_SERVICEABILITY
  | POST_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_FLEET_OPERATOR_TRIP_ACTION
  | POST_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_FLEET_OPERATOR_CURRENT_OPERATION
  deriving stock (Show, Read, Generic, Eq, Ord)
  deriving anyclass (ToJSON, FromJSON, ToSchema)

$(Data.Singletons.TH.genSingletons [''FRFSTicketServiceUserActionType])
