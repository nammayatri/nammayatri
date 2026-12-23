{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.AppManagement.Tickets
  ( API,
    handler,
  )
where

import qualified API.Types.Dashboard.AppManagement.Tickets
import qualified "this" API.Types.UI.TicketService
import qualified Control.Lens
import qualified "shared-services" DashboardAlert.Domain.Types.DashboardAlert
import qualified Data.Time
import qualified Domain.Action.Dashboard.AppManagement.Tickets
import qualified Domain.Types.Alert.AlertRequestStatus
import qualified Domain.Types.Alert.VehicleViolation
import qualified Domain.Types.Merchant
import qualified "this" Domain.Types.MerchantOnboarding
import qualified Domain.Types.Person
import qualified "this" Domain.Types.ServiceCategory
import qualified "this" Domain.Types.TicketBooking
import qualified "this" Domain.Types.TicketBookingService
import qualified "this" Domain.Types.TicketDashboard
import qualified "this" Domain.Types.TicketPlace
import qualified "this" Domain.Types.TicketService
import qualified Domain.Types.TicketSubPlace
import qualified Environment
import EulerHS.Prelude
import qualified "shared-services" IssueManagement.Common.UI.Issue
import qualified Kernel.External.Payment.Interface.Types
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth
import qualified VehicleRecovery.Domain.Types.VehicleRecovery

type API = (PostTicketsVerify :<|> PostTicketsServices :<|> GetTicketsPlaces :<|> PostTicketsUpdate :<|> PostTicketsBookingsCancel :<|> PostTicketsServiceCancel :<|> GetTicketsBookingDetails :<|> PostTicketsTicketdashboardRegister :<|> PostTicketsTicketdashboardLoginAuth :<|> PostTicketsTicketdashboardLoginVerify :<|> GetTicketsTicketdashboardAgreement :<|> GetTicketsTicketdashboardUserInfo :<|> GetTicketsTicketdashboardFile :<|> PostTicketsTicketdashboardSendverifyotp :<|> GetTicketsTicketdashboardTicketplaceInfo :<|> PostTicketsTicketdashboardTicketplaceUpdate :<|> GetTicketsTicketdashboardTicketplaces :<|> GetTicketsTicketdashboardTicketplaceSubPlaces :<|> PostTicketsTicketdashboardTicketplaceUpdateSubPlaces :<|> GetTicketFleetVehicles :<|> GetTicketFleetVehiclesV2 :<|> PostTicketBookingsVerifyV2 :<|> PostTicketPlacesBook :<|> GetTicketPlaces :<|> GetTicketPlaceServices :<|> GetTicketBookingDetails :<|> GetTicketsDashboardBookingStatus :<|> GetAllTicketBookings :<|> PostTicketBookingCashCollect :<|> PostTicketPlacesDirectBook :<|> GetTicketPlaceBookings :<|> GetTicketServiceOccupancy :<|> GetTicketPlaceRevenue :<|> GetTicketCityRevenue :<|> PostTicketPlacePlateOcr :<|> PostTicketPlaceViolationMedia :<|> PostTicketPlaceViolations :<|> GetTicketPlaceViolations :<|> GetTicketPlaceViolation :<|> PostTicketPlaceViolationRespond :<|> GetTicketCityViolations :<|> PostTicketPlaceDuties :<|> GetTicketPlaceDuties :<|> GetTicketPlaceDutyOptions :<|> PostTicketPlaceDutyUpdate :<|> PostTicketPlaceDutyCheckIn :<|> PostTicketPlaceDutyCheckOut :<|> GetTicketPlaceTowings :<|> GetTicketPlaceTowingAgencies :<|> GetTicketPlaceTowing :<|> PostTicketPlaceTowingManage :<|> PostTicketPlaceTowingAgency :<|> PostTicketPlaceTowingField :<|> PostTicketPlaceTowingWaiveFee :<|> GetTicketPlaceClampings :<|> GetTicketPlaceClamping :<|> PostTicketPlaceClampingManage :<|> PostTicketPlaceClampingField :<|> PostTicketPlaceClampingWaiveFee)

type PostTicketsVerify = DashboardUserAuth ('APP_BACKEND_MANAGEMENT) "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKETS_VERIFY" :> API.Types.Dashboard.AppManagement.Tickets.PostTicketsVerify

type PostTicketsServices = DashboardUserAuth ('APP_BACKEND_MANAGEMENT) "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKETS_SERVICES" :> API.Types.Dashboard.AppManagement.Tickets.PostTicketsServices

type GetTicketsPlaces = DashboardUserAuth ('APP_BACKEND_MANAGEMENT) "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKETS_PLACES" :> API.Types.Dashboard.AppManagement.Tickets.GetTicketsPlaces

type PostTicketsUpdate = DashboardUserAuth ('APP_BACKEND_MANAGEMENT) "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKETS_UPDATE" :> API.Types.Dashboard.AppManagement.Tickets.PostTicketsUpdate

type PostTicketsBookingsCancel =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKETS_BOOKINGS_CANCEL"
    :> API.Types.Dashboard.AppManagement.Tickets.PostTicketsBookingsCancel

type PostTicketsServiceCancel =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKETS_SERVICE_CANCEL"
    :> API.Types.Dashboard.AppManagement.Tickets.PostTicketsServiceCancel

type GetTicketsBookingDetails =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKETS_BOOKING_DETAILS"
    :> API.Types.Dashboard.AppManagement.Tickets.GetTicketsBookingDetails

type PostTicketsTicketdashboardRegister = API.Types.Dashboard.AppManagement.Tickets.PostTicketsTicketdashboardRegister

type PostTicketsTicketdashboardLoginAuth = API.Types.Dashboard.AppManagement.Tickets.PostTicketsTicketdashboardLoginAuth

type PostTicketsTicketdashboardLoginVerify = API.Types.Dashboard.AppManagement.Tickets.PostTicketsTicketdashboardLoginVerify

type GetTicketsTicketdashboardAgreement =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKETS_TICKETDASHBOARD_AGREEMENT"
    :> API.Types.Dashboard.AppManagement.Tickets.GetTicketsTicketdashboardAgreement

type GetTicketsTicketdashboardUserInfo =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKETS_TICKETDASHBOARD_USER_INFO"
    :> API.Types.Dashboard.AppManagement.Tickets.GetTicketsTicketdashboardUserInfo

type GetTicketsTicketdashboardFile =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKETS_TICKETDASHBOARD_FILE"
    :> API.Types.Dashboard.AppManagement.Tickets.GetTicketsTicketdashboardFile

type PostTicketsTicketdashboardSendverifyotp = API.Types.Dashboard.AppManagement.Tickets.PostTicketsTicketdashboardSendverifyotp

type GetTicketsTicketdashboardTicketplaceInfo =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKETS_TICKETDASHBOARD_TICKETPLACE_INFO"
    :> API.Types.Dashboard.AppManagement.Tickets.GetTicketsTicketdashboardTicketplaceInfo

type PostTicketsTicketdashboardTicketplaceUpdate =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKETS_TICKETDASHBOARD_TICKETPLACE_UPDATE"
    :> API.Types.Dashboard.AppManagement.Tickets.PostTicketsTicketdashboardTicketplaceUpdate

type GetTicketsTicketdashboardTicketplaces =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKETS_TICKETDASHBOARD_TICKETPLACES"
    :> API.Types.Dashboard.AppManagement.Tickets.GetTicketsTicketdashboardTicketplaces

type GetTicketsTicketdashboardTicketplaceSubPlaces =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKETS_TICKETDASHBOARD_TICKETPLACE_SUB_PLACES"
    :> API.Types.Dashboard.AppManagement.Tickets.GetTicketsTicketdashboardTicketplaceSubPlaces

type PostTicketsTicketdashboardTicketplaceUpdateSubPlaces =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKETS_TICKETDASHBOARD_TICKETPLACE_UPDATE_SUB_PLACES"
    :> API.Types.Dashboard.AppManagement.Tickets.PostTicketsTicketdashboardTicketplaceUpdateSubPlaces

type GetTicketFleetVehicles = DashboardUserAuth ('APP_BACKEND_MANAGEMENT) "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_FLEET_VEHICLES" :> API.Types.Dashboard.AppManagement.Tickets.GetTicketFleetVehicles

type GetTicketFleetVehiclesV2 =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_FLEET_VEHICLES_V2"
    :> API.Types.Dashboard.AppManagement.Tickets.GetTicketFleetVehiclesV2

type PostTicketBookingsVerifyV2 =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_BOOKINGS_VERIFY_V2"
    :> API.Types.Dashboard.AppManagement.Tickets.PostTicketBookingsVerifyV2

type PostTicketPlacesBook = DashboardUserAuth ('APP_BACKEND_MANAGEMENT) "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACES_BOOK" :> API.Types.Dashboard.AppManagement.Tickets.PostTicketPlacesBook

type GetTicketPlaces = DashboardUserAuth ('APP_BACKEND_MANAGEMENT) "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACES" :> API.Types.Dashboard.AppManagement.Tickets.GetTicketPlaces

type GetTicketPlaceServices = DashboardUserAuth ('APP_BACKEND_MANAGEMENT) "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_SERVICES" :> API.Types.Dashboard.AppManagement.Tickets.GetTicketPlaceServices

type GetTicketBookingDetails =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_BOOKING_DETAILS"
    :> API.Types.Dashboard.AppManagement.Tickets.GetTicketBookingDetails

type GetTicketsDashboardBookingStatus =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKETS_DASHBOARD_BOOKING_STATUS"
    :> API.Types.Dashboard.AppManagement.Tickets.GetTicketsDashboardBookingStatus

type GetAllTicketBookings = DashboardUserAuth ('APP_BACKEND_MANAGEMENT) "RIDER_APP_MANAGEMENT/TICKETS/GET_ALL_TICKET_BOOKINGS" :> API.Types.Dashboard.AppManagement.Tickets.GetAllTicketBookings

type PostTicketBookingCashCollect =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_BOOKING_CASH_COLLECT"
    :> API.Types.Dashboard.AppManagement.Tickets.PostTicketBookingCashCollect

type PostTicketPlacesDirectBook =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACES_DIRECT_BOOK"
    :> API.Types.Dashboard.AppManagement.Tickets.PostTicketPlacesDirectBook

type GetTicketPlaceBookings = DashboardUserAuth ('APP_BACKEND_MANAGEMENT) "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_BOOKINGS" :> API.Types.Dashboard.AppManagement.Tickets.GetTicketPlaceBookings

type GetTicketServiceOccupancy =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_SERVICE_OCCUPANCY"
    :> API.Types.Dashboard.AppManagement.Tickets.GetTicketServiceOccupancy

type GetTicketPlaceRevenue = DashboardUserAuth ('APP_BACKEND_MANAGEMENT) "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_REVENUE" :> API.Types.Dashboard.AppManagement.Tickets.GetTicketPlaceRevenue

type GetTicketCityRevenue = DashboardUserAuth ('APP_BACKEND_MANAGEMENT) "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_CITY_REVENUE" :> API.Types.Dashboard.AppManagement.Tickets.GetTicketCityRevenue

type PostTicketPlacePlateOcr =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_PLATE_OCR"
    :> API.Types.Dashboard.AppManagement.Tickets.PostTicketPlacePlateOcr

type PostTicketPlaceViolationMedia =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_VIOLATION_MEDIA"
    :> API.Types.Dashboard.AppManagement.Tickets.PostTicketPlaceViolationMedia

type PostTicketPlaceViolations =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_VIOLATIONS"
    :> API.Types.Dashboard.AppManagement.Tickets.PostTicketPlaceViolations

type GetTicketPlaceViolations =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_VIOLATIONS"
    :> API.Types.Dashboard.AppManagement.Tickets.GetTicketPlaceViolations

type GetTicketPlaceViolation =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_VIOLATION"
    :> API.Types.Dashboard.AppManagement.Tickets.GetTicketPlaceViolation

type PostTicketPlaceViolationRespond =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_VIOLATION_RESPOND"
    :> API.Types.Dashboard.AppManagement.Tickets.PostTicketPlaceViolationRespond

type GetTicketCityViolations =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_CITY_VIOLATIONS"
    :> API.Types.Dashboard.AppManagement.Tickets.GetTicketCityViolations

type PostTicketPlaceDuties = DashboardUserAuth ('APP_BACKEND_MANAGEMENT) "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_DUTIES" :> API.Types.Dashboard.AppManagement.Tickets.PostTicketPlaceDuties

type GetTicketPlaceDuties = DashboardUserAuth ('APP_BACKEND_MANAGEMENT) "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_DUTIES" :> API.Types.Dashboard.AppManagement.Tickets.GetTicketPlaceDuties

type GetTicketPlaceDutyOptions =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_DUTY_OPTIONS"
    :> API.Types.Dashboard.AppManagement.Tickets.GetTicketPlaceDutyOptions

type PostTicketPlaceDutyUpdate =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_DUTY_UPDATE"
    :> API.Types.Dashboard.AppManagement.Tickets.PostTicketPlaceDutyUpdate

type PostTicketPlaceDutyCheckIn =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_DUTY_CHECK_IN"
    :> API.Types.Dashboard.AppManagement.Tickets.PostTicketPlaceDutyCheckIn

type PostTicketPlaceDutyCheckOut =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_DUTY_CHECK_OUT"
    :> API.Types.Dashboard.AppManagement.Tickets.PostTicketPlaceDutyCheckOut

type GetTicketPlaceTowings = DashboardUserAuth ('APP_BACKEND_MANAGEMENT) "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_TOWINGS" :> API.Types.Dashboard.AppManagement.Tickets.GetTicketPlaceTowings

type GetTicketPlaceTowingAgencies =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_TOWING_AGENCIES"
    :> API.Types.Dashboard.AppManagement.Tickets.GetTicketPlaceTowingAgencies

type GetTicketPlaceTowing = DashboardUserAuth ('APP_BACKEND_MANAGEMENT) "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_TOWING" :> API.Types.Dashboard.AppManagement.Tickets.GetTicketPlaceTowing

type PostTicketPlaceTowingManage =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_TOWING_MANAGE"
    :> API.Types.Dashboard.AppManagement.Tickets.PostTicketPlaceTowingManage

type PostTicketPlaceTowingAgency =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_TOWING_AGENCY"
    :> API.Types.Dashboard.AppManagement.Tickets.PostTicketPlaceTowingAgency

type PostTicketPlaceTowingField =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_TOWING_FIELD"
    :> API.Types.Dashboard.AppManagement.Tickets.PostTicketPlaceTowingField

type PostTicketPlaceTowingWaiveFee =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_TOWING_WAIVE_FEE"
    :> API.Types.Dashboard.AppManagement.Tickets.PostTicketPlaceTowingWaiveFee

type GetTicketPlaceClampings =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_CLAMPINGS"
    :> API.Types.Dashboard.AppManagement.Tickets.GetTicketPlaceClampings

type GetTicketPlaceClamping = DashboardUserAuth ('APP_BACKEND_MANAGEMENT) "RIDER_APP_MANAGEMENT/TICKETS/GET_TICKET_PLACE_CLAMPING" :> API.Types.Dashboard.AppManagement.Tickets.GetTicketPlaceClamping

type PostTicketPlaceClampingManage =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_CLAMPING_MANAGE"
    :> API.Types.Dashboard.AppManagement.Tickets.PostTicketPlaceClampingManage

type PostTicketPlaceClampingField =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_CLAMPING_FIELD"
    :> API.Types.Dashboard.AppManagement.Tickets.PostTicketPlaceClampingField

type PostTicketPlaceClampingWaiveFee =
  DashboardUserAuth
    ('APP_BACKEND_MANAGEMENT)
    "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_CLAMPING_WAIVE_FEE"
    :> API.Types.Dashboard.AppManagement.Tickets.PostTicketPlaceClampingWaiveFee

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Environment.FlowServer API
handler merchantId city = postTicketsVerify merchantId city :<|> postTicketsServices merchantId city :<|> getTicketsPlaces merchantId city :<|> postTicketsUpdate merchantId city :<|> postTicketsBookingsCancel merchantId city :<|> postTicketsServiceCancel merchantId city :<|> getTicketsBookingDetails merchantId city :<|> postTicketsTicketdashboardRegister merchantId city :<|> postTicketsTicketdashboardLoginAuth merchantId city :<|> postTicketsTicketdashboardLoginVerify merchantId city :<|> getTicketsTicketdashboardAgreement merchantId city :<|> getTicketsTicketdashboardUserInfo merchantId city :<|> getTicketsTicketdashboardFile merchantId city :<|> postTicketsTicketdashboardSendverifyotp merchantId city :<|> getTicketsTicketdashboardTicketplaceInfo merchantId city :<|> postTicketsTicketdashboardTicketplaceUpdate merchantId city :<|> getTicketsTicketdashboardTicketplaces merchantId city :<|> getTicketsTicketdashboardTicketplaceSubPlaces merchantId city :<|> postTicketsTicketdashboardTicketplaceUpdateSubPlaces merchantId city :<|> getTicketFleetVehicles merchantId city :<|> getTicketFleetVehiclesV2 merchantId city :<|> postTicketBookingsVerifyV2 merchantId city :<|> postTicketPlacesBook merchantId city :<|> getTicketPlaces merchantId city :<|> getTicketPlaceServices merchantId city :<|> getTicketBookingDetails merchantId city :<|> getTicketsDashboardBookingStatus merchantId city :<|> getAllTicketBookings merchantId city :<|> postTicketBookingCashCollect merchantId city :<|> postTicketPlacesDirectBook merchantId city :<|> getTicketPlaceBookings merchantId city :<|> getTicketServiceOccupancy merchantId city :<|> getTicketPlaceRevenue merchantId city :<|> getTicketCityRevenue merchantId city :<|> postTicketPlacePlateOcr merchantId city :<|> postTicketPlaceViolationMedia merchantId city :<|> postTicketPlaceViolations merchantId city :<|> getTicketPlaceViolations merchantId city :<|> getTicketPlaceViolation merchantId city :<|> postTicketPlaceViolationRespond merchantId city :<|> getTicketCityViolations merchantId city :<|> postTicketPlaceDuties merchantId city :<|> getTicketPlaceDuties merchantId city :<|> getTicketPlaceDutyOptions merchantId city :<|> postTicketPlaceDutyUpdate merchantId city :<|> postTicketPlaceDutyCheckIn merchantId city :<|> postTicketPlaceDutyCheckOut merchantId city :<|> getTicketPlaceTowings merchantId city :<|> getTicketPlaceTowingAgencies merchantId city :<|> getTicketPlaceTowing merchantId city :<|> postTicketPlaceTowingManage merchantId city :<|> postTicketPlaceTowingAgency merchantId city :<|> postTicketPlaceTowingField merchantId city :<|> postTicketPlaceTowingWaiveFee merchantId city :<|> getTicketPlaceClampings merchantId city :<|> getTicketPlaceClamping merchantId city :<|> postTicketPlaceClampingManage merchantId city :<|> postTicketPlaceClampingField merchantId city :<|> postTicketPlaceClampingWaiveFee merchantId city

postTicketsVerify :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketService.TicketService -> Kernel.Types.Id.ShortId Domain.Types.TicketBookingService.TicketBookingService -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.UI.TicketService.TicketServiceVerificationResp
postTicketsVerify merchantShortId opCity dashboardUser personServiceId ticketBookingShortId fleetOwnerId vehicleId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKETS_VERIFY" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketsVerify merchantShortId opCity personServiceId ticketBookingShortId fleetOwnerId vehicleId
    )

postTicketsServices :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Prelude.Maybe Data.Time.Day -> Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.TicketSubPlace.TicketSubPlace) -> Environment.FlowHandler [API.Types.UI.TicketService.TicketServiceResp]
postTicketsServices merchantShortId opCity dashboardUser ticketPlaceId date subPlaceId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKETS_SERVICES" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketsServices merchantShortId opCity ticketPlaceId date subPlaceId
    )

getTicketsPlaces :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Environment.FlowHandler [Domain.Types.TicketPlace.TicketPlace]
getTicketsPlaces merchantShortId opCity dashboardUser =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketsPlaces merchantShortId opCity
    )

postTicketsUpdate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.UI.TicketService.TicketBookingUpdateSeatsReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postTicketsUpdate merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKETS_UPDATE" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketsUpdate merchantShortId opCity req
    )

postTicketsBookingsCancel :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.UI.TicketService.TicketBookingCancelReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postTicketsBookingsCancel merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKETS_BOOKINGS_CANCEL" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketsBookingsCancel merchantShortId opCity req
    )

postTicketsServiceCancel :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.UI.TicketService.TicketServiceCancelReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postTicketsServiceCancel merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKETS_SERVICE_CANCEL" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketsServiceCancel merchantShortId opCity req
    )

getTicketsBookingDetails :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking -> Environment.FlowHandler API.Types.UI.TicketService.TicketBookingDetails
getTicketsBookingDetails merchantShortId opCity dashboardUser ticketBookingShortId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketsBookingDetails merchantShortId opCity ticketBookingShortId
    )

postTicketsTicketdashboardRegister :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> API.Types.Dashboard.AppManagement.Tickets.TicketDashboardRegisterReq -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Tickets.TicketDashboardRegisterResp
postTicketsTicketdashboardRegister merchantShortId opCity req = withDashboardFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketsTicketdashboardRegister merchantShortId opCity req

postTicketsTicketdashboardLoginAuth :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> API.Types.Dashboard.AppManagement.Tickets.TicketDashboardLoginReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postTicketsTicketdashboardLoginAuth merchantShortId opCity req = withDashboardFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketsTicketdashboardLoginAuth merchantShortId opCity req

postTicketsTicketdashboardLoginVerify :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> API.Types.Dashboard.AppManagement.Tickets.TicketDashboardLoginReq -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Tickets.TicketDashboardLoginResp
postTicketsTicketdashboardLoginVerify merchantShortId opCity req = withDashboardFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketsTicketdashboardLoginVerify merchantShortId opCity req

getTicketsTicketdashboardAgreement :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Text -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Tickets.TicketDashboardAgreementTemplateResp
getTicketsTicketdashboardAgreement merchantShortId opCity dashboardUser templateName =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketsTicketdashboardAgreement merchantShortId opCity templateName
    )

getTicketsTicketdashboardUserInfo :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Domain.Types.MerchantOnboarding.RequestorRole -> Kernel.Prelude.Maybe Domain.Types.MerchantOnboarding.RequestorRole -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Tickets.TicketDashboardUserInfo
getTicketsTicketdashboardUserInfo merchantShortId opCity dashboardUser requestorId userRole requestorRole =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketsTicketdashboardUserInfo merchantShortId opCity requestorId userRole requestorRole
    )

getTicketsTicketdashboardFile :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Domain.Types.MerchantOnboarding.RequestorRole -> Environment.FlowHandler Domain.Types.MerchantOnboarding.GetFileResponse
getTicketsTicketdashboardFile merchantShortId opCity dashboardUser fileId requestorId requestorRole =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketsTicketdashboardFile merchantShortId opCity fileId requestorId requestorRole
    )

postTicketsTicketdashboardSendverifyotp :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> API.Types.Dashboard.AppManagement.Tickets.SendVerifyOtpReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postTicketsTicketdashboardSendverifyotp merchantShortId opCity req = withDashboardFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketsTicketdashboardSendverifyotp merchantShortId opCity req

getTicketsTicketdashboardTicketplaceInfo :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Domain.Types.MerchantOnboarding.RequestorRole -> Environment.FlowHandler Domain.Types.TicketDashboard.TicketPlaceDashboardDetails
getTicketsTicketdashboardTicketplaceInfo merchantShortId opCity dashboardUser ticketPlaceId requestorId requestorRole =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketsTicketdashboardTicketplaceInfo merchantShortId opCity ticketPlaceId requestorId requestorRole
    )

postTicketsTicketdashboardTicketplaceUpdate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Domain.Types.MerchantOnboarding.RequestorRole -> Domain.Types.TicketDashboard.TicketPlaceDashboardDetails -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postTicketsTicketdashboardTicketplaceUpdate merchantShortId opCity dashboardUser requestorId requestorRole req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKETS_TICKETDASHBOARD_TICKETPLACE_UPDATE" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketsTicketdashboardTicketplaceUpdate merchantShortId opCity requestorId requestorRole req
    )

getTicketsTicketdashboardTicketplaces :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Domain.Types.MerchantOnboarding.RequestorRole -> Environment.FlowHandler [Domain.Types.TicketPlace.TicketPlace]
getTicketsTicketdashboardTicketplaces merchantShortId opCity dashboardUser status requestorId requestorRole =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketsTicketdashboardTicketplaces merchantShortId opCity status requestorId requestorRole
    )

getTicketsTicketdashboardTicketplaceSubPlaces :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Environment.FlowHandler [Domain.Types.TicketSubPlace.TicketSubPlace]
getTicketsTicketdashboardTicketplaceSubPlaces merchantShortId opCity dashboardUser ticketPlaceId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketsTicketdashboardTicketplaceSubPlaces merchantShortId opCity ticketPlaceId
    )

postTicketsTicketdashboardTicketplaceUpdateSubPlaces :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> [Domain.Types.TicketSubPlace.TicketSubPlace] -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postTicketsTicketdashboardTicketplaceUpdateSubPlaces merchantShortId opCity dashboardUser ticketPlaceId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKETS_TICKETDASHBOARD_TICKETPLACE_UPDATE_SUB_PLACES" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketsTicketdashboardTicketplaceUpdateSubPlaces merchantShortId opCity ticketPlaceId req
    )

getTicketFleetVehicles :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler [API.Types.UI.TicketService.TicketFleetVehicleResp]
getTicketFleetVehicles merchantShortId opCity dashboardUser placeId limit offset searchString =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketFleetVehicles merchantShortId opCity placeId limit offset searchString
    )

getTicketFleetVehiclesV2 :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler [API.Types.UI.TicketService.TicketFleetVehicleResp]
getTicketFleetVehiclesV2 merchantShortId opCity dashboardUser placeId limit offset searchString =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketFleetVehiclesV2 merchantShortId opCity placeId limit offset searchString
    )

postTicketBookingsVerifyV2 :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketService.TicketService -> Kernel.Types.Id.ShortId Domain.Types.TicketBookingService.TicketBookingService -> API.Types.UI.TicketService.TicketServiceVerificationReq -> Environment.FlowHandler API.Types.UI.TicketService.TicketServiceVerificationResp
postTicketBookingsVerifyV2 merchantShortId opCity dashboardUser personServiceId ticketServiceShortId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_BOOKINGS_VERIFY_V2" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketBookingsVerifyV2 merchantShortId opCity personServiceId ticketServiceShortId req
    )

postTicketPlacesBook :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> API.Types.UI.TicketService.TicketBookingReq -> Environment.FlowHandler Kernel.External.Payment.Interface.Types.CreateOrderResp
postTicketPlacesBook merchantShortId opCity dashboardUser placeId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACES_BOOK" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketPlacesBook merchantShortId opCity placeId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )

getTicketPlaces :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Domain.Types.TicketPlace.PlaceType -> Environment.FlowHandler [Domain.Types.TicketPlace.TicketPlace]
getTicketPlaces merchantShortId opCity dashboardUser placeType =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketPlaces merchantShortId opCity placeType
    )

getTicketPlaceServices :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Prelude.Maybe Data.Time.Day -> Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.TicketSubPlace.TicketSubPlace) -> Environment.FlowHandler [API.Types.UI.TicketService.TicketServiceResp]
getTicketPlaceServices merchantShortId opCity dashboardUser placeId date subPlaceId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketPlaceServices merchantShortId opCity placeId date subPlaceId
    )

getTicketBookingDetails :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking -> Environment.FlowHandler API.Types.UI.TicketService.TicketBookingDetails
getTicketBookingDetails merchantShortId opCity dashboardUser bookingShortId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketBookingDetails merchantShortId opCity bookingShortId
    )

getTicketsDashboardBookingStatus :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Text -> Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking -> Environment.FlowHandler Domain.Types.TicketBooking.BookingStatus
getTicketsDashboardBookingStatus merchantShortId opCity dashboardUser userPhoneNumber bookingShortId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketsDashboardBookingStatus merchantShortId opCity userPhoneNumber bookingShortId
    )

getAllTicketBookings :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Domain.Types.TicketBooking.BookingStatus -> Environment.FlowHandler [API.Types.UI.TicketService.TicketBookingAPIEntityV2]
getAllTicketBookings merchantShortId opCity dashboardUser limit offset status =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getAllTicketBookings merchantShortId opCity limit offset status
    )

postTicketBookingCashCollect :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.ShortId Domain.Types.TicketBooking.TicketBooking -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postTicketBookingCashCollect merchantShortId opCity dashboardUser bookingShortId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_BOOKING_CASH_COLLECT" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketBookingCashCollect merchantShortId opCity bookingShortId
    )

postTicketPlacesDirectBook :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> API.Types.UI.TicketService.DirectTicketBookingReq -> Environment.FlowHandler API.Types.UI.TicketService.DirectTicketBookingResp
postTicketPlacesDirectBook merchantShortId opCity dashboardUser placeId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACES_DIRECT_BOOK" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketPlacesDirectBook merchantShortId opCity placeId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )

getTicketPlaceBookings :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.TicketService.TicketService) -> Kernel.Prelude.Maybe API.Types.UI.TicketService.ParkingEntryStatus -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.ServiceCategory.ServiceCategory) -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Domain.Types.TicketBooking.BookingStatus -> Environment.FlowHandler API.Types.UI.TicketService.TicketPlaceBookingList
getTicketPlaceBookings merchantShortId opCity dashboardUser placeId limit offset from to serviceId entryStatus vehicleNumber categoryId live status =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketPlaceBookings merchantShortId opCity placeId limit offset from to serviceId entryStatus vehicleNumber categoryId live status
    )

getTicketServiceOccupancy :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Types.Id.Id Domain.Types.TicketService.TicketService -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Tickets.TicketServiceOccupancyResp
getTicketServiceOccupancy merchantShortId opCity dashboardUser placeId serviceId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketServiceOccupancy merchantShortId opCity placeId serviceId
    )

getTicketPlaceRevenue :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Data.Time.Day -> Data.Time.Day -> Environment.FlowHandler [API.Types.Dashboard.AppManagement.Tickets.TicketServiceRevenue]
getTicketPlaceRevenue merchantShortId opCity dashboardUser placeId from to =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketPlaceRevenue merchantShortId opCity placeId from to
    )

getTicketCityRevenue :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Domain.Types.TicketPlace.PlaceType -> Data.Time.Day -> Data.Time.Day -> Environment.FlowHandler [API.Types.Dashboard.AppManagement.Tickets.TicketServiceRevenue]
getTicketCityRevenue merchantShortId opCity dashboardUser placeType from to =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketCityRevenue merchantShortId opCity placeType from to
    )

postTicketPlacePlateOcr :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> API.Types.Dashboard.AppManagement.Tickets.ParkingPlateOcrReq -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Tickets.ParkingPlateOcrResp
postTicketPlacePlateOcr merchantShortId opCity dashboardUser placeId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_PLATE_OCR" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketPlacePlateOcr merchantShortId opCity placeId req
    )

postTicketPlaceViolationMedia :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> IssueManagement.Common.UI.Issue.IssueMediaUploadReq -> Environment.FlowHandler IssueManagement.Common.UI.Issue.IssueMediaUploadRes
postTicketPlaceViolationMedia merchantShortId opCity dashboardUser placeId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_VIOLATION_MEDIA" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketPlaceViolationMedia merchantShortId opCity placeId req
    )

postTicketPlaceViolations :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> API.Types.Dashboard.AppManagement.Tickets.ParkingViolationReq -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Tickets.ParkingViolation
postTicketPlaceViolations merchantShortId opCity dashboardUser placeId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_VIOLATIONS" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketPlaceViolations merchantShortId opCity placeId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )

getTicketPlaceViolations :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Prelude.Maybe Domain.Types.Alert.AlertRequestStatus.AlertRequestStatus -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe (Kernel.Types.Id.Id Domain.Types.TicketService.TicketService) -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Domain.Types.Alert.VehicleViolation.VehicleViolationType -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler [API.Types.Dashboard.AppManagement.Tickets.ParkingViolation]
getTicketPlaceViolations merchantShortId opCity dashboardUser placeId status from to serviceId vehicleNumber violationType limit offset =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketPlaceViolations merchantShortId opCity placeId status from to serviceId vehicleNumber violationType limit offset
    )

getTicketPlaceViolation :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Types.Id.Id DashboardAlert.Domain.Types.DashboardAlert.DashboardAlert -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Tickets.ParkingViolation
getTicketPlaceViolation merchantShortId opCity dashboardUser placeId violationId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketPlaceViolation merchantShortId opCity placeId violationId
    )

postTicketPlaceViolationRespond :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Types.Id.Id DashboardAlert.Domain.Types.DashboardAlert.DashboardAlert -> API.Types.Dashboard.AppManagement.Tickets.ParkingViolationRespondReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postTicketPlaceViolationRespond merchantShortId opCity dashboardUser placeId violationId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_VIOLATION_RESPOND" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketPlaceViolationRespond merchantShortId opCity placeId violationId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )

getTicketCityViolations :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Domain.Types.Alert.AlertRequestStatus.AlertRequestStatus -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Domain.Types.Alert.VehicleViolation.VehicleViolationType -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler [API.Types.Dashboard.AppManagement.Tickets.ParkingViolation]
getTicketCityViolations merchantShortId opCity dashboardUser status from to vehicleNumber violationType limit offset =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketCityViolations merchantShortId opCity status from to vehicleNumber violationType limit offset
    )

postTicketPlaceDuties :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> API.Types.Dashboard.AppManagement.Tickets.ParkingDutyCreateReq -> Environment.FlowHandler [API.Types.Dashboard.AppManagement.Tickets.ParkingDuty]
postTicketPlaceDuties merchantShortId opCity dashboardUser placeId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_DUTIES" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketPlaceDuties merchantShortId opCity placeId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )

getTicketPlaceDuties :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Prelude.UTCTime -> Kernel.Prelude.UTCTime -> Environment.FlowHandler [API.Types.Dashboard.AppManagement.Tickets.ParkingDuty]
getTicketPlaceDuties merchantShortId opCity dashboardUser placeId from to =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketPlaceDuties merchantShortId opCity placeId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) from to
    )

getTicketPlaceDutyOptions :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Tickets.ParkingDutyOptions
getTicketPlaceDutyOptions merchantShortId opCity dashboardUser placeId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketPlaceDutyOptions merchantShortId opCity placeId
    )

postTicketPlaceDutyUpdate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Types.Id.Id DashboardAlert.Domain.Types.DashboardAlert.DashboardAlert -> API.Types.Dashboard.AppManagement.Tickets.ParkingDutyUpdateReq -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Tickets.ParkingDuty
postTicketPlaceDutyUpdate merchantShortId opCity dashboardUser placeId dutyId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_DUTY_UPDATE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketPlaceDutyUpdate merchantShortId opCity placeId dutyId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )

postTicketPlaceDutyCheckIn :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Types.Id.Id DashboardAlert.Domain.Types.DashboardAlert.DashboardAlert -> API.Types.Dashboard.AppManagement.Tickets.ParkingDutyCheckInReq -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Tickets.ParkingDuty
postTicketPlaceDutyCheckIn merchantShortId opCity dashboardUser placeId dutyId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_DUTY_CHECK_IN" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketPlaceDutyCheckIn merchantShortId opCity placeId dutyId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )

postTicketPlaceDutyCheckOut :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Types.Id.Id DashboardAlert.Domain.Types.DashboardAlert.DashboardAlert -> API.Types.Dashboard.AppManagement.Tickets.ParkingDutyCheckOutReq -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Tickets.ParkingDuty
postTicketPlaceDutyCheckOut merchantShortId opCity dashboardUser placeId dutyId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_DUTY_CHECK_OUT" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketPlaceDutyCheckOut merchantShortId opCity placeId dutyId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )

getTicketPlaceTowings :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Prelude.Maybe VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryStatus -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Tickets.RecoveryListResp
getTicketPlaceTowings merchantShortId opCity dashboardUser placeId status vehicleNumber agentId limit offset withAgents =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketPlaceTowings merchantShortId opCity placeId status vehicleNumber agentId limit offset withAgents (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser))
    )

getTicketPlaceTowingAgencies :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Tickets.RecoveryAgenciesResp
getTicketPlaceTowingAgencies merchantShortId opCity dashboardUser placeId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketPlaceTowingAgencies merchantShortId opCity placeId
    )

getTicketPlaceTowing :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Tickets.RecoveryDetail
getTicketPlaceTowing merchantShortId opCity dashboardUser placeId recoveryId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketPlaceTowing merchantShortId opCity placeId recoveryId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser))
    )

postTicketPlaceTowingManage :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery -> API.Types.Dashboard.AppManagement.Tickets.RecoveryManageReq -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Tickets.RecoveryManageResp
postTicketPlaceTowingManage merchantShortId opCity dashboardUser placeId recoveryId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_TOWING_MANAGE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketPlaceTowingManage merchantShortId opCity placeId recoveryId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )

postTicketPlaceTowingAgency :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery -> API.Types.Dashboard.AppManagement.Tickets.RecoveryAgencyReq -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Tickets.RecoveryResp
postTicketPlaceTowingAgency merchantShortId opCity dashboardUser placeId recoveryId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_TOWING_AGENCY" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketPlaceTowingAgency merchantShortId opCity placeId recoveryId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )

postTicketPlaceTowingField :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery -> API.Types.Dashboard.AppManagement.Tickets.RecoveryFieldReq -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Tickets.RecoveryFieldResp
postTicketPlaceTowingField merchantShortId opCity dashboardUser placeId recoveryId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_TOWING_FIELD" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketPlaceTowingField merchantShortId opCity placeId recoveryId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )

postTicketPlaceTowingWaiveFee :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery -> API.Types.Dashboard.AppManagement.Tickets.RecoveryWaiveReq -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Tickets.RecoveryResp
postTicketPlaceTowingWaiveFee merchantShortId opCity dashboardUser placeId recoveryId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_TOWING_WAIVE_FEE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketPlaceTowingWaiveFee merchantShortId opCity placeId recoveryId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )

getTicketPlaceClampings :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Prelude.Maybe VehicleRecovery.Domain.Types.VehicleRecovery.RecoveryStatus -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Tickets.RecoveryListResp
getTicketPlaceClampings merchantShortId opCity dashboardUser placeId status vehicleNumber limit offset =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketPlaceClampings merchantShortId opCity placeId status vehicleNumber limit offset (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser))
    )

getTicketPlaceClamping :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Tickets.RecoveryDetail
getTicketPlaceClamping merchantShortId opCity dashboardUser placeId recoveryId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.getTicketPlaceClamping merchantShortId opCity placeId recoveryId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser))
    )

postTicketPlaceClampingManage :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery -> API.Types.Dashboard.AppManagement.Tickets.RecoveryManageReq -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Tickets.RecoveryManageResp
postTicketPlaceClampingManage merchantShortId opCity dashboardUser placeId recoveryId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_CLAMPING_MANAGE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketPlaceClampingManage merchantShortId opCity placeId recoveryId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )

postTicketPlaceClampingField :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery -> API.Types.Dashboard.AppManagement.Tickets.RecoveryFieldReq -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Tickets.RecoveryFieldResp
postTicketPlaceClampingField merchantShortId opCity dashboardUser placeId recoveryId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_CLAMPING_FIELD" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketPlaceClampingField merchantShortId opCity placeId recoveryId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )

postTicketPlaceClampingWaiveFee :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.TicketPlace.TicketPlace -> Kernel.Types.Id.Id VehicleRecovery.Domain.Types.VehicleRecovery.VehicleRecovery -> API.Types.Dashboard.AppManagement.Tickets.RecoveryWaiveReq -> Environment.FlowHandler API.Types.Dashboard.AppManagement.Tickets.RecoveryResp
postTicketPlaceClampingWaiveFee merchantShortId opCity dashboardUser placeId recoveryId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_APP_MANAGEMENT/TICKETS/POST_TICKET_PLACE_CLAMPING_WAIVE_FEE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.AppManagement.Tickets.postTicketPlaceClampingWaiveFee merchantShortId opCity placeId recoveryId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )
