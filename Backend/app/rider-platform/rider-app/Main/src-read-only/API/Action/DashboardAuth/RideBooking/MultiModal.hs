{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.RideBooking.MultiModal
  ( API,
    handler,
  )
where

import qualified API.Types.Dashboard.RideBooking.MultiModal
import qualified Control.Lens
import qualified Domain.Action.Dashboard.RideBooking.MultiModal
import qualified "this" Domain.Action.UI.Booking
import qualified "this" Domain.Types.Booking.API
import qualified "beckn-spec" Domain.Types.BookingStatus
import qualified "this" Domain.Types.Journey
import qualified Domain.Types.Merchant
import qualified "this" Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (sortOn)
import qualified EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "multiModal" :> (GetMultiModalList :<|> PostMultiModalSendMessage :<|> PostMultiModalSendDirectMessage :<|> PostMultiModalAddComment :<|> GetMultiModalGetComments)

type GetMultiModalList = DashboardUserAuth 'APP_BACKEND "RIDER_RIDE_BOOKING/MULTI_MODAL/GET_MULTI_MODAL_LIST" :> API.Types.Dashboard.RideBooking.MultiModal.GetMultiModalList

type PostMultiModalSendMessage = DashboardUserAuth 'APP_BACKEND "RIDER_RIDE_BOOKING/MULTI_MODAL/POST_MULTI_MODAL_SEND_MESSAGE" :> API.Types.Dashboard.RideBooking.MultiModal.PostMultiModalSendMessage

type PostMultiModalSendDirectMessage =
  DashboardUserAuth
    'APP_BACKEND
    "RIDER_RIDE_BOOKING/MULTI_MODAL/POST_MULTI_MODAL_SEND_DIRECT_MESSAGE"
    :> API.Types.Dashboard.RideBooking.MultiModal.PostMultiModalSendDirectMessage

type PostMultiModalAddComment = DashboardUserAuth 'APP_BACKEND "RIDER_RIDE_BOOKING/MULTI_MODAL/POST_MULTI_MODAL_ADD_COMMENT" :> API.Types.Dashboard.RideBooking.MultiModal.PostMultiModalAddComment

type GetMultiModalGetComments = DashboardUserAuth 'APP_BACKEND "RIDER_RIDE_BOOKING/MULTI_MODAL/GET_MULTI_MODAL_GET_COMMENTS" :> API.Types.Dashboard.RideBooking.MultiModal.GetMultiModalGetComments

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = getMultiModalList merchantId city :<|> postMultiModalSendMessage merchantId city :<|> postMultiModalSendDirectMessage merchantId city :<|> postMultiModalAddComment merchantId city :<|> getMultiModalGetComments merchantId city

getMultiModalList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe EulerHS.Prelude.Integer -> (Kernel.Prelude.Maybe EulerHS.Prelude.Integer -> (Kernel.Prelude.Maybe EulerHS.Prelude.Integer -> (Kernel.Prelude.Maybe EulerHS.Prelude.Integer -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe EulerHS.Prelude.Integer -> (Kernel.Prelude.Maybe EulerHS.Prelude.Integer -> (Kernel.Prelude.Maybe [Domain.Types.BookingStatus.BookingStatus] -> (Kernel.Prelude.Maybe [Domain.Types.Journey.JourneyStatus] -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Domain.Types.Booking.API.BookingRequestType -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler Domain.Action.UI.Booking.BookingListResV2))))))))))))))))
getMultiModalList merchantShortId opCity dashboardUser limit offset bookingOffset journeyOffset customerPhoneNo countryCode email fromDate toDate rideStatus journeyStatus isPaymentSuccess bookingRequestType customerId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.MultiModal.getMultiModalList merchantShortId opCity limit offset bookingOffset journeyOffset customerPhoneNo countryCode email fromDate toDate rideStatus journeyStatus isPaymentSuccess bookingRequestType customerId
    )

postMultiModalSendMessage :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (API.Types.Dashboard.RideBooking.MultiModal.CustomerSendMessageReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postMultiModalSendMessage merchantShortId opCity dashboardUser customerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND "RIDER_RIDE_BOOKING/MULTI_MODAL/POST_MULTI_MODAL_SEND_MESSAGE" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.MultiModal.postMultiModalSendMessage merchantShortId opCity customerId req
    )

postMultiModalSendDirectMessage :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.Dashboard.RideBooking.MultiModal.CustomerSendDirectMessageReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))
postMultiModalSendDirectMessage merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND "RIDER_RIDE_BOOKING/MULTI_MODAL/POST_MULTI_MODAL_SEND_DIRECT_MESSAGE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.MultiModal.postMultiModalSendDirectMessage merchantShortId opCity req
    )

postMultiModalAddComment :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (API.Types.Dashboard.RideBooking.MultiModal.CustomerCommentReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postMultiModalAddComment merchantShortId opCity dashboardUser customerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND "RIDER_RIDE_BOOKING/MULTI_MODAL/POST_MULTI_MODAL_ADD_COMMENT" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.MultiModal.postMultiModalAddComment merchantShortId opCity customerId req
    )

getMultiModalGetComments :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler API.Types.Dashboard.RideBooking.MultiModal.CustomerCommentsResp)))
getMultiModalGetComments merchantShortId opCity dashboardUser customerId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.MultiModal.getMultiModalGetComments merchantShortId opCity customerId
    )
