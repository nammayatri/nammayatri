{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.RideBooking.Booking
  ( API,
    handler,
  )
where

import qualified API.Types.Dashboard.RideBooking.Booking
import qualified Control.Lens
import qualified Domain.Action.Dashboard.RideBooking.Booking
import qualified "this" Domain.Action.UI.Booking
import qualified "this" Domain.Types.Booking
import qualified "this" Domain.Types.Booking.API
import qualified Domain.Types.BookingStatus
import qualified Domain.Types.Merchant
import qualified "this" Domain.Types.Person
import qualified Environment
import EulerHS.Prelude
import qualified EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "booking" :> (PostBookingStatus :<|> GetBookingBooking :<|> PostBookingShareInvoice :<|> GetBookingInvoice :<|> GetBookingSearch :<|> GetBookingList :<|> GetBookingAgentL1List :<|> GetBookingAgentL2List)

type PostBookingStatus = DashboardUserAuth 'APP_BACKEND "RIDER_RIDE_BOOKING/BOOKING/POST_BOOKING_STATUS" :> API.Types.Dashboard.RideBooking.Booking.PostBookingStatus

type GetBookingBooking = API.Types.Dashboard.RideBooking.Booking.GetBookingBooking

type PostBookingShareInvoice = DashboardUserAuth 'APP_BACKEND "RIDER_RIDE_BOOKING/BOOKING/POST_BOOKING_SHARE_INVOICE" :> API.Types.Dashboard.RideBooking.Booking.PostBookingShareInvoice

type GetBookingInvoice = API.Types.Dashboard.RideBooking.Booking.GetBookingInvoice

type GetBookingSearch = DashboardUserAuth 'APP_BACKEND "RIDER_RIDE_BOOKING/BOOKING/GET_BOOKING_SEARCH" :> API.Types.Dashboard.RideBooking.Booking.GetBookingSearch

type GetBookingList = DashboardUserAuth 'APP_BACKEND "RIDER_RIDE_BOOKING/BOOKING/GET_BOOKING_LIST" :> API.Types.Dashboard.RideBooking.Booking.GetBookingList

type GetBookingAgentL1List = DashboardUserAuth 'APP_BACKEND "RIDER_RIDE_BOOKING/BOOKING/GET_BOOKING_AGENT_L1_LIST" :> API.Types.Dashboard.RideBooking.Booking.GetBookingAgentL1List

type GetBookingAgentL2List = DashboardUserAuth 'APP_BACKEND "RIDER_RIDE_BOOKING/BOOKING/GET_BOOKING_AGENT_L2_LIST" :> API.Types.Dashboard.RideBooking.Booking.GetBookingAgentL2List

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Environment.FlowServer API
handler merchantId city = postBookingStatus merchantId city :<|> getBookingBooking merchantId city :<|> postBookingShareInvoice merchantId city :<|> getBookingInvoice merchantId city :<|> getBookingSearch merchantId city :<|> getBookingList merchantId city :<|> getBookingAgentL1List merchantId city :<|> getBookingAgentL2List merchantId city

postBookingStatus :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.Booking.Booking -> Kernel.Types.Id.Id Domain.Types.Person.Person -> Environment.FlowHandler Domain.Types.Booking.API.BookingAPIEntity
postBookingStatus merchantShortId opCity dashboardUser rideBookingId customerId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND "RIDER_RIDE_BOOKING/BOOKING/POST_BOOKING_STATUS" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Booking.postBookingStatus merchantShortId opCity rideBookingId customerId
    )

getBookingBooking :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Prelude.Text -> Environment.FlowHandler Domain.Types.Booking.API.BookingAPIEntity
getBookingBooking merchantShortId opCity searchValue = withDashboardFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.Dashboard.RideBooking.Booking.getBookingBooking merchantShortId opCity searchValue

postBookingShareInvoice :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.Booking.Booking -> Environment.FlowHandler API.Types.Dashboard.RideBooking.Booking.ShareInvoiceResp
postBookingShareInvoice merchantShortId opCity dashboardUser rideBookingId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND "RIDER_RIDE_BOOKING/BOOKING/POST_BOOKING_SHARE_INVOICE" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Booking.postBookingShareInvoice merchantShortId opCity rideBookingId
    )

getBookingInvoice :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Prelude.Text -> Environment.FlowHandler Domain.Types.Booking.API.BookingAPIEntity
getBookingInvoice merchantShortId opCity code = withDashboardFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.Dashboard.RideBooking.Booking.getBookingInvoice merchantShortId opCity code

getBookingSearch :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Text -> Kernel.Prelude.Maybe API.Types.Dashboard.RideBooking.Booking.BookingSearchType -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler Domain.Types.Booking.API.BookingAPIEntity
getBookingSearch merchantShortId opCity dashboardUser searchValue searchType mobileCountryCode =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Booking.getBookingSearch merchantShortId opCity searchValue searchType mobileCountryCode
    )

getBookingList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Domain.Types.Person.Person -> Kernel.Prelude.Maybe EulerHS.Prelude.Integer -> Kernel.Prelude.Maybe EulerHS.Prelude.Integer -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Prelude.Maybe Domain.Types.BookingStatus.BookingStatus -> Environment.FlowHandler Domain.Action.UI.Booking.BookingListRes
getBookingList merchantShortId opCity dashboardUser customerId limit offset onlyActive status =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Booking.getBookingList merchantShortId opCity customerId limit offset onlyActive status
    )

getBookingAgentL1List :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe EulerHS.Prelude.Integer -> Kernel.Prelude.Maybe EulerHS.Prelude.Integer -> Kernel.Prelude.Maybe Domain.Types.BookingStatus.BookingStatus -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Environment.FlowHandler Domain.Action.UI.Booking.BookingListRes
getBookingAgentL1List merchantShortId opCity dashboardUser limit offset status customerPhoneNo fromDate toDate =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Booking.getBookingAgentL1List merchantShortId opCity (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) limit offset status customerPhoneNo fromDate toDate
    )

getBookingAgentL2List :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe EulerHS.Prelude.Integer -> Kernel.Prelude.Maybe EulerHS.Prelude.Integer -> Kernel.Prelude.Maybe Domain.Types.BookingStatus.BookingStatus -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Environment.FlowHandler Domain.Action.UI.Booking.BookingListRes
getBookingAgentL2List merchantShortId opCity dashboardUser limit offset status customerPhoneNo fromDate toDate =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Booking.getBookingAgentL2List merchantShortId opCity limit offset status customerPhoneNo fromDate toDate
    )
