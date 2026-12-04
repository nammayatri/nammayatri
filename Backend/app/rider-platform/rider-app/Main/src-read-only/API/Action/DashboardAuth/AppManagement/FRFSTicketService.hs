{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.AppManagement.FRFSTicketService
  ( API,
    handler,
  )
where

import qualified API.Types.Dashboard.AppManagement.FRFSTicketService
import qualified "this" API.Types.UI.FRFSTicketService
import qualified "this" API.Types.UI.MultimodalConfirm
import qualified BecknV2.FRFS.Enums
import qualified Control.Lens
import qualified Domain.Action.Dashboard.AppManagement.FRFSTicketService
import qualified "this" Domain.Types.FRFSQuote
import qualified "this" Domain.Types.FRFSSearch
import qualified "this" Domain.Types.FRFSTicketBooking
import qualified "this" Domain.Types.IntegratedBPPConfig
import qualified Domain.Types.Merchant
import qualified "this" Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (sortOn)
import qualified Kernel.External.Maps.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "fRFSTicketService" :> (GetFRFSTicketServiceCustomerFrfsConfig :<|> GetFRFSTicketServiceCustomerFrfsAutocomplete :<|> GetFRFSTicketServiceCustomerFrfsRoutes :<|> GetFRFSTicketServiceCustomerFrfsStations :<|> PostFRFSTicketServiceCustomerFrfsStationsPossibleStops :<|> GetFRFSTicketServiceCustomerFrfsRoute :<|> PostFRFSTicketServiceCustomerFrfsSearch :<|> GetFRFSTicketServiceCustomerFrfsSearchQuote :<|> PostFRFSTicketServiceCustomerFrfsQuoteV2Confirm :<|> GetFRFSTicketServiceCustomerFrfsBookingStatus :<|> PostFRFSTicketServiceCustomerFrfsBookingCancel :<|> PostFRFSTicketServiceCustomerFrfsBookingReschedule :<|> GetFRFSTicketServiceCustomerFrfsBookingPaymentAttempts :<|> GetFRFSTicketServiceCustomerFrfsPaymentAttempts :<|> GetFRFSTicketServiceCustomerFrfsRouteSeatLayout :<|> GetFRFSTicketServiceCustomerFrfsTripRouteSeats :<|> PostFRFSTicketServiceCustomerFrfsRouteServiceability :<|> PostFRFSTicketServiceCustomerFrfsFleetOperatorTripAction :<|> PostFRFSTicketServiceCustomerFrfsFleetOperatorCurrentOperation)

type GetFRFSTicketServiceCustomerFrfsConfig =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/GET_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_CONFIG"
    :> API.Types.Dashboard.AppManagement.FRFSTicketService.GetFRFSTicketServiceCustomerFrfsConfig

type GetFRFSTicketServiceCustomerFrfsAutocomplete =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/GET_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_AUTOCOMPLETE"
    :> API.Types.Dashboard.AppManagement.FRFSTicketService.GetFRFSTicketServiceCustomerFrfsAutocomplete

type GetFRFSTicketServiceCustomerFrfsRoutes =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/GET_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_ROUTES"
    :> API.Types.Dashboard.AppManagement.FRFSTicketService.GetFRFSTicketServiceCustomerFrfsRoutes

type GetFRFSTicketServiceCustomerFrfsStations =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/GET_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_STATIONS"
    :> API.Types.Dashboard.AppManagement.FRFSTicketService.GetFRFSTicketServiceCustomerFrfsStations

type PostFRFSTicketServiceCustomerFrfsStationsPossibleStops =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/POST_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_STATIONS_POSSIBLE_STOPS"
    :> API.Types.Dashboard.AppManagement.FRFSTicketService.PostFRFSTicketServiceCustomerFrfsStationsPossibleStops

type GetFRFSTicketServiceCustomerFrfsRoute =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/GET_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_ROUTE"
    :> API.Types.Dashboard.AppManagement.FRFSTicketService.GetFRFSTicketServiceCustomerFrfsRoute

type PostFRFSTicketServiceCustomerFrfsSearch =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/POST_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_SEARCH"
    :> API.Types.Dashboard.AppManagement.FRFSTicketService.PostFRFSTicketServiceCustomerFrfsSearch

type GetFRFSTicketServiceCustomerFrfsSearchQuote =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/GET_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_SEARCH_QUOTE"
    :> API.Types.Dashboard.AppManagement.FRFSTicketService.GetFRFSTicketServiceCustomerFrfsSearchQuote

type PostFRFSTicketServiceCustomerFrfsQuoteV2Confirm =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/POST_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_QUOTE_V2_CONFIRM"
    :> API.Types.Dashboard.AppManagement.FRFSTicketService.PostFRFSTicketServiceCustomerFrfsQuoteV2Confirm

type GetFRFSTicketServiceCustomerFrfsBookingStatus =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/GET_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_BOOKING_STATUS"
    :> API.Types.Dashboard.AppManagement.FRFSTicketService.GetFRFSTicketServiceCustomerFrfsBookingStatus

type PostFRFSTicketServiceCustomerFrfsBookingCancel =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/POST_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_BOOKING_CANCEL"
    :> API.Types.Dashboard.AppManagement.FRFSTicketService.PostFRFSTicketServiceCustomerFrfsBookingCancel

type PostFRFSTicketServiceCustomerFrfsBookingReschedule =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/POST_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_BOOKING_RESCHEDULE"
    :> API.Types.Dashboard.AppManagement.FRFSTicketService.PostFRFSTicketServiceCustomerFrfsBookingReschedule

type GetFRFSTicketServiceCustomerFrfsBookingPaymentAttempts =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/GET_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_BOOKING_PAYMENT_ATTEMPTS"
    :> API.Types.Dashboard.AppManagement.FRFSTicketService.GetFRFSTicketServiceCustomerFrfsBookingPaymentAttempts

type GetFRFSTicketServiceCustomerFrfsPaymentAttempts =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/GET_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_PAYMENT_ATTEMPTS"
    :> API.Types.Dashboard.AppManagement.FRFSTicketService.GetFRFSTicketServiceCustomerFrfsPaymentAttempts

type GetFRFSTicketServiceCustomerFrfsRouteSeatLayout =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/GET_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_ROUTE_SEAT_LAYOUT"
    :> API.Types.Dashboard.AppManagement.FRFSTicketService.GetFRFSTicketServiceCustomerFrfsRouteSeatLayout

type GetFRFSTicketServiceCustomerFrfsTripRouteSeats =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/GET_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_TRIP_ROUTE_SEATS"
    :> API.Types.Dashboard.AppManagement.FRFSTicketService.GetFRFSTicketServiceCustomerFrfsTripRouteSeats

type PostFRFSTicketServiceCustomerFrfsRouteServiceability =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/POST_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_ROUTE_SERVICEABILITY"
    :> API.Types.Dashboard.AppManagement.FRFSTicketService.PostFRFSTicketServiceCustomerFrfsRouteServiceability

type PostFRFSTicketServiceCustomerFrfsFleetOperatorTripAction =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/POST_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_FLEET_OPERATOR_TRIP_ACTION"
    :> API.Types.Dashboard.AppManagement.FRFSTicketService.PostFRFSTicketServiceCustomerFrfsFleetOperatorTripAction

type PostFRFSTicketServiceCustomerFrfsFleetOperatorCurrentOperation =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/POST_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_FLEET_OPERATOR_CURRENT_OPERATION"
    :> API.Types.Dashboard.AppManagement.FRFSTicketService.PostFRFSTicketServiceCustomerFrfsFleetOperatorCurrentOperation

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = getFRFSTicketServiceCustomerFrfsConfig merchantId city :<|> getFRFSTicketServiceCustomerFrfsAutocomplete merchantId city :<|> getFRFSTicketServiceCustomerFrfsRoutes merchantId city :<|> getFRFSTicketServiceCustomerFrfsStations merchantId city :<|> postFRFSTicketServiceCustomerFrfsStationsPossibleStops merchantId city :<|> getFRFSTicketServiceCustomerFrfsRoute merchantId city :<|> postFRFSTicketServiceCustomerFrfsSearch merchantId city :<|> getFRFSTicketServiceCustomerFrfsSearchQuote merchantId city :<|> postFRFSTicketServiceCustomerFrfsQuoteV2Confirm merchantId city :<|> getFRFSTicketServiceCustomerFrfsBookingStatus merchantId city :<|> postFRFSTicketServiceCustomerFrfsBookingCancel merchantId city :<|> postFRFSTicketServiceCustomerFrfsBookingReschedule merchantId city :<|> getFRFSTicketServiceCustomerFrfsBookingPaymentAttempts merchantId city :<|> getFRFSTicketServiceCustomerFrfsPaymentAttempts merchantId city :<|> getFRFSTicketServiceCustomerFrfsRouteSeatLayout merchantId city :<|> getFRFSTicketServiceCustomerFrfsTripRouteSeats merchantId city :<|> postFRFSTicketServiceCustomerFrfsRouteServiceability merchantId city :<|> postFRFSTicketServiceCustomerFrfsFleetOperatorTripAction merchantId city :<|> postFRFSTicketServiceCustomerFrfsFleetOperatorCurrentOperation merchantId city

getFRFSTicketServiceCustomerFrfsConfig :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Kernel.Types.Beckn.Context.City -> Environment.FlowHandler API.Types.UI.FRFSTicketService.FRFSConfigAPIRes))))
getFRFSTicketServiceCustomerFrfsConfig merchantShortId opCity dashboardUser customerId city =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.FRFSTicketService.getFRFSTicketServiceCustomerFrfsConfig merchantShortId opCity customerId city
    )

getFRFSTicketServiceCustomerFrfsAutocomplete :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Domain.Types.IntegratedBPPConfig.PlatformType -> (Kernel.Types.Beckn.Context.City -> (Kernel.External.Maps.Types.LatLong -> (BecknV2.FRFS.Enums.VehicleCategory -> Environment.FlowHandler API.Types.UI.FRFSTicketService.AutocompleteRes))))))))))
getFRFSTicketServiceCustomerFrfsAutocomplete merchantShortId opCity dashboardUser customerId input limit offset platformType city location vehicleType =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.FRFSTicketService.getFRFSTicketServiceCustomerFrfsAutocomplete merchantShortId opCity customerId input limit offset platformType city location vehicleType
    )

getFRFSTicketServiceCustomerFrfsRoutes :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Types.Beckn.Context.City -> (BecknV2.FRFS.Enums.VehicleCategory -> Environment.FlowHandler [API.Types.UI.FRFSTicketService.FRFSRouteAPI])))))))
getFRFSTicketServiceCustomerFrfsRoutes merchantShortId opCity dashboardUser customerId endStationCode startStationCode city vehicleType =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.FRFSTicketService.getFRFSTicketServiceCustomerFrfsRoutes merchantShortId opCity customerId endStationCode startStationCode city vehicleType
    )

getFRFSTicketServiceCustomerFrfsStations :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Kernel.Prelude.Maybe Kernel.Types.Beckn.Context.City -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.External.Maps.Types.LatLong -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Domain.Types.IntegratedBPPConfig.PlatformType -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (BecknV2.FRFS.Enums.VehicleCategory -> Environment.FlowHandler [API.Types.UI.FRFSTicketService.FRFSStationAPI])))))))))))
getFRFSTicketServiceCustomerFrfsStations merchantShortId opCity dashboardUser customerId city endStationCode location minimalData platformType routeCode startStationCode vehicleType =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.FRFSTicketService.getFRFSTicketServiceCustomerFrfsStations merchantShortId opCity customerId city endStationCode location minimalData platformType routeCode startStationCode vehicleType
    )

postFRFSTicketServiceCustomerFrfsStationsPossibleStops :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Kernel.Prelude.Maybe Kernel.Types.Beckn.Context.City -> (Kernel.Prelude.Maybe Domain.Types.IntegratedBPPConfig.PlatformType -> (BecknV2.FRFS.Enums.VehicleCategory -> (API.Types.UI.FRFSTicketService.FRFSPossibleStopsReq -> Environment.FlowHandler [API.Types.UI.FRFSTicketService.FRFSStationAPI])))))))
postFRFSTicketServiceCustomerFrfsStationsPossibleStops merchantShortId opCity dashboardUser customerId city platformType vehicleType req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/POST_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_STATIONS_POSSIBLE_STOPS" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.FRFSTicketService.postFRFSTicketServiceCustomerFrfsStationsPossibleStops merchantShortId opCity customerId city platformType vehicleType req
    )

getFRFSTicketServiceCustomerFrfsRoute :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.IntegratedBPPConfig.IntegratedBPPConfig) -> (Kernel.Prelude.Maybe Domain.Types.IntegratedBPPConfig.PlatformType -> (Kernel.Types.Beckn.Context.City -> (BecknV2.FRFS.Enums.VehicleCategory -> Environment.FlowHandler API.Types.UI.FRFSTicketService.FRFSRouteAPI))))))))
getFRFSTicketServiceCustomerFrfsRoute merchantShortId opCity dashboardUser customerId routeCode integratedBppConfigId platformType city vehicleType =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.FRFSTicketService.getFRFSTicketServiceCustomerFrfsRoute merchantShortId opCity customerId routeCode integratedBppConfigId platformType city vehicleType
    )

postFRFSTicketServiceCustomerFrfsSearch :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Kernel.Prelude.Maybe Kernel.Types.Beckn.Context.City -> (Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.IntegratedBPPConfig.IntegratedBPPConfig) -> (Kernel.Prelude.Maybe [BecknV2.FRFS.Enums.ServiceTierType] -> (BecknV2.FRFS.Enums.VehicleCategory -> (API.Types.UI.FRFSTicketService.FRFSSearchAPIReq -> Environment.FlowHandler API.Types.UI.FRFSTicketService.FRFSSearchAPIRes))))))))
postFRFSTicketServiceCustomerFrfsSearch merchantShortId opCity dashboardUser customerId city integratedBppConfigId newServiceTiers vehicleType req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/POST_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_SEARCH" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.FRFSTicketService.postFRFSTicketServiceCustomerFrfsSearch merchantShortId opCity customerId city integratedBppConfigId newServiceTiers vehicleType req
    )

getFRFSTicketServiceCustomerFrfsSearchQuote :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Kernel.Types.Id.Id Domain.Types.FRFSSearch.FRFSSearch -> Environment.FlowHandler [API.Types.UI.FRFSTicketService.FRFSQuoteAPIRes]))))
getFRFSTicketServiceCustomerFrfsSearchQuote merchantShortId opCity dashboardUser customerId searchId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.FRFSTicketService.getFRFSTicketServiceCustomerFrfsSearchQuote merchantShortId opCity customerId searchId
    )

postFRFSTicketServiceCustomerFrfsQuoteV2Confirm :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Kernel.Types.Id.Id Domain.Types.FRFSQuote.FRFSQuote -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (API.Types.UI.FRFSTicketService.FRFSQuoteConfirmReq -> Environment.FlowHandler API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes))))))
postFRFSTicketServiceCustomerFrfsQuoteV2Confirm merchantShortId opCity dashboardUser customerId quoteId isMockPayment req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/POST_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_QUOTE_V2_CONFIRM" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.FRFSTicketService.postFRFSTicketServiceCustomerFrfsQuoteV2Confirm merchantShortId opCity customerId quoteId isMockPayment (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )

getFRFSTicketServiceCustomerFrfsBookingStatus :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Kernel.Types.Id.Id Domain.Types.FRFSTicketBooking.FRFSTicketBooking -> Environment.FlowHandler API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes))))
getFRFSTicketServiceCustomerFrfsBookingStatus merchantShortId opCity dashboardUser customerId bookingId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.FRFSTicketService.getFRFSTicketServiceCustomerFrfsBookingStatus merchantShortId opCity customerId bookingId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser))
    )

postFRFSTicketServiceCustomerFrfsBookingCancel :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Kernel.Types.Id.Id Domain.Types.FRFSTicketBooking.FRFSTicketBooking -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postFRFSTicketServiceCustomerFrfsBookingCancel merchantShortId opCity dashboardUser customerId bookingId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/POST_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_BOOKING_CANCEL" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.FRFSTicketService.postFRFSTicketServiceCustomerFrfsBookingCancel merchantShortId opCity customerId bookingId
    )

postFRFSTicketServiceCustomerFrfsBookingReschedule :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Kernel.Types.Id.Id Domain.Types.FRFSTicketBooking.FRFSTicketBooking -> (API.Types.UI.FRFSTicketService.FRFSRescheduleReq -> Environment.FlowHandler API.Types.UI.FRFSTicketService.FRFSTicketBookingStatusAPIRes)))))
postFRFSTicketServiceCustomerFrfsBookingReschedule merchantShortId opCity dashboardUser customerId bookingId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/POST_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_BOOKING_RESCHEDULE" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.FRFSTicketService.postFRFSTicketServiceCustomerFrfsBookingReschedule merchantShortId opCity customerId bookingId req
    )

getFRFSTicketServiceCustomerFrfsBookingPaymentAttempts :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Kernel.Types.Id.Id Domain.Types.FRFSTicketBooking.FRFSTicketBooking -> Environment.FlowHandler API.Types.UI.FRFSTicketService.FRFSBookingPaymentAttemptsAPIRes))))
getFRFSTicketServiceCustomerFrfsBookingPaymentAttempts merchantShortId opCity dashboardUser customerId bookingId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.FRFSTicketService.getFRFSTicketServiceCustomerFrfsBookingPaymentAttempts merchantShortId opCity customerId bookingId
    )

getFRFSTicketServiceCustomerFrfsPaymentAttempts :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.UI.FRFSTicketService.FRFSPaymentAttemptsListAPIRes)))))
getFRFSTicketServiceCustomerFrfsPaymentAttempts merchantShortId opCity dashboardUser customerId limit offset =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.FRFSTicketService.getFRFSTicketServiceCustomerFrfsPaymentAttempts merchantShortId opCity customerId limit offset
    )

getFRFSTicketServiceCustomerFrfsRouteSeatLayout :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.UI.FRFSTicketService.SeatLayoutDetailsResp)))))
getFRFSTicketServiceCustomerFrfsRouteSeatLayout merchantShortId opCity dashboardUser customerId routeId vehicleNumber =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.FRFSTicketService.getFRFSTicketServiceCustomerFrfsRouteSeatLayout merchantShortId opCity customerId routeId vehicleNumber
    )

getFRFSTicketServiceCustomerFrfsTripRouteSeats :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Kernel.Prelude.Text -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.UI.FRFSTicketService.SeatLayoutResp))))))))
getFRFSTicketServiceCustomerFrfsTripRouteSeats merchantShortId opCity dashboardUser customerId tripId routeId fromStopCode toStopCode vehicleNumber =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.FRFSTicketService.getFRFSTicketServiceCustomerFrfsTripRouteSeats merchantShortId opCity customerId tripId routeId fromStopCode toStopCode vehicleNumber
    )

postFRFSTicketServiceCustomerFrfsRouteServiceability :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Kernel.Prelude.Text -> (API.Types.UI.FRFSTicketService.FRFSRouteServiceabilityReq -> Environment.FlowHandler API.Types.UI.MultimodalConfirm.RouteWithLiveVehicle)))))
postFRFSTicketServiceCustomerFrfsRouteServiceability merchantShortId opCity dashboardUser customerId routeId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/POST_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_ROUTE_SERVICEABILITY" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.FRFSTicketService.postFRFSTicketServiceCustomerFrfsRouteServiceability merchantShortId opCity customerId routeId req
    )

postFRFSTicketServiceCustomerFrfsFleetOperatorTripAction :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (API.Types.UI.FRFSTicketService.FleetOperatorTripActionReq -> Environment.FlowHandler API.Types.UI.FRFSTicketService.FleetOperatorTripActionResp))))
postFRFSTicketServiceCustomerFrfsFleetOperatorTripAction merchantShortId opCity dashboardUser customerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/POST_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_FLEET_OPERATOR_TRIP_ACTION" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.FRFSTicketService.postFRFSTicketServiceCustomerFrfsFleetOperatorTripAction merchantShortId opCity customerId req
    )

postFRFSTicketServiceCustomerFrfsFleetOperatorCurrentOperation :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (API.Types.UI.FRFSTicketService.FleetOperatorCurrentOperationReq -> Environment.FlowHandler API.Types.UI.FRFSTicketService.FleetOperatorCurrentOperationResp))))
postFRFSTicketServiceCustomerFrfsFleetOperatorCurrentOperation merchantShortId opCity dashboardUser customerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/FRFS_TICKET_SERVICE/POST_FRFS_TICKET_SERVICE_CUSTOMER_FRFS_FLEET_OPERATOR_CURRENT_OPERATION" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.FRFSTicketService.postFRFSTicketServiceCustomerFrfsFleetOperatorCurrentOperation merchantShortId opCity customerId req
    )
