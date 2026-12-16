{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Management.Ride
  ( API,
    handler,
  )
where

import qualified API.Types.RiderPlatform.Management.Ride
import qualified Control.Lens
import qualified Dashboard.Common
import qualified Dashboard.Common.Ride
import qualified Dashboard.Common.RideDebug
import qualified "this" Domain.Action.Dashboard.Ride
import qualified Domain.Action.DashboardAuth.Management.Ride
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.External.Maps
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "ride" :> (GetRideList :<|> GetRideInfo :<|> CancellationChargesWaiveOff :<|> GetShareRideInfo :<|> GetShareRideInfoByShortId :<|> GetRideTripRoute :<|> GetRidePickupRoute :<|> PostRideSyncMultiple :<|> GetRidePendingCompletion :<|> PostRidePayoutOfferSync :<|> PostRideCancelMultiple :<|> GetRideKaptureList :<|> GetRideFlowDebugBap)

type GetRideList = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/RIDE/GET_RIDE_LIST" :> API.Types.RiderPlatform.Management.Ride.GetRideList

type GetRideInfo = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/RIDE/GET_RIDE_INFO" :> API.Types.RiderPlatform.Management.Ride.GetRideInfo

type CancellationChargesWaiveOff =
  DashboardUserAuth
    'APP_BACKEND_MANAGEMENT
    "RIDER_MANAGEMENT/RIDE/CANCELLATION_CHARGES_WAIVE_OFF"
    :> API.Types.RiderPlatform.Management.Ride.CancellationChargesWaiveOff

type GetShareRideInfo = API.Types.RiderPlatform.Management.Ride.GetShareRideInfo

type GetShareRideInfoByShortId = API.Types.RiderPlatform.Management.Ride.GetShareRideInfoByShortId

type GetRideTripRoute = API.Types.RiderPlatform.Management.Ride.GetRideTripRoute

type GetRidePickupRoute = API.Types.RiderPlatform.Management.Ride.GetRidePickupRoute

type PostRideSyncMultiple = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/RIDE/POST_RIDE_SYNC_MULTIPLE" :> API.Types.RiderPlatform.Management.Ride.PostRideSyncMultiple

type GetRidePendingCompletion = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/RIDE/GET_RIDE_PENDING_COMPLETION" :> API.Types.RiderPlatform.Management.Ride.GetRidePendingCompletion

type PostRidePayoutOfferSync = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/RIDE/POST_RIDE_PAYOUT_OFFER_SYNC" :> API.Types.RiderPlatform.Management.Ride.PostRidePayoutOfferSync

type PostRideCancelMultiple = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/RIDE/POST_RIDE_CANCEL_MULTIPLE" :> API.Types.RiderPlatform.Management.Ride.PostRideCancelMultiple

type GetRideKaptureList = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/RIDE/GET_RIDE_KAPTURE_LIST" :> API.Types.RiderPlatform.Management.Ride.GetRideKaptureList

type GetRideFlowDebugBap = DashboardUserAuth 'APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/RIDE/GET_RIDE_FLOW_DEBUG_BAP" :> API.Types.RiderPlatform.Management.Ride.GetRideFlowDebugBap

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Environment.FlowServer API
handler merchantId city = getRideList merchantId city :<|> getRideInfo merchantId city :<|> cancellationChargesWaiveOff merchantId city :<|> getShareRideInfo merchantId city :<|> getShareRideInfoByShortId merchantId city :<|> getRideTripRoute merchantId city :<|> getRidePickupRoute merchantId city :<|> postRideSyncMultiple merchantId city :<|> getRidePendingCompletion merchantId city :<|> postRidePayoutOfferSync merchantId city :<|> postRideCancelMultiple merchantId city :<|> getRideKaptureList merchantId city :<|> getRideFlowDebugBap merchantId city

getRideList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe API.Types.RiderPlatform.Management.Ride.BookingStatus -> Kernel.Prelude.Maybe (Kernel.Types.Id.ShortId Dashboard.Common.Ride) -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Environment.FlowHandler API.Types.RiderPlatform.Management.Ride.RideListRes
getRideList merchantShortId opCity dashboardUser limit offset bookingStatus rideShortId customerPhoneNo driverPhoneNo from to =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Ride.getRideList merchantShortId opCity limit offset bookingStatus rideShortId customerPhoneNo driverPhoneNo from to
    )

getRideInfo :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Dashboard.Common.Ride -> Environment.FlowHandler API.Types.RiderPlatform.Management.Ride.RideInfoRes
getRideInfo merchantShortId opCity dashboardUser rideId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.Ride.getRideInfo merchantShortId opCity dashboardUser rideId
    )

cancellationChargesWaiveOff :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Types.Id.Id Dashboard.Common.Ride -> Environment.FlowHandler API.Types.RiderPlatform.Management.Ride.CancellationChargesWaiveOffRes
cancellationChargesWaiveOff merchantShortId opCity dashboardUser rideId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Ride.cancellationChargesWaiveOff merchantShortId opCity rideId
    )

getShareRideInfo :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id Dashboard.Common.Ride -> Environment.FlowHandler API.Types.RiderPlatform.Management.Ride.ShareRideInfoRes
getShareRideInfo merchantShortId opCity rideId = withDashboardFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.Dashboard.Ride.getShareRideInfo merchantShortId opCity rideId

getShareRideInfoByShortId :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.ShortId Dashboard.Common.Ride -> Environment.FlowHandler API.Types.RiderPlatform.Management.Ride.ShareRideInfoRes
getShareRideInfoByShortId merchantShortId opCity rideShortId = withDashboardFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.Dashboard.Ride.getShareRideInfoByShortId merchantShortId opCity rideShortId

getRideTripRoute :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id Dashboard.Common.Ride -> Kernel.Prelude.Double -> Kernel.Prelude.Double -> Environment.FlowHandler Kernel.External.Maps.GetRoutesResp
getRideTripRoute merchantShortId opCity rideId lat lon = withDashboardFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.Dashboard.Ride.getRideTripRoute merchantShortId opCity rideId lat lon

getRidePickupRoute :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Kernel.Types.Id.Id Dashboard.Common.Ride -> Kernel.Prelude.Double -> Kernel.Prelude.Double -> Environment.FlowHandler Kernel.External.Maps.GetRoutesResp
getRidePickupRoute merchantShortId opCity rideId lat lon = withDashboardFlowHandlerAPI $ Tools.ActorInfo.withRequestIdActorInfo $ Domain.Action.Dashboard.Ride.getRidePickupRoute merchantShortId opCity rideId lat lon

postRideSyncMultiple :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.RiderPlatform.Management.Ride.MultipleRideSyncReq -> Environment.FlowHandler Dashboard.Common.Ride.MultipleRideSyncResp
postRideSyncMultiple merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/RIDE/POST_RIDE_SYNC_MULTIPLE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Ride.postRideSyncMultiple merchantShortId opCity req
    )

getRidePendingCompletion :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Environment.FlowHandler API.Types.RiderPlatform.Management.Ride.PendingRideCompletionRes
getRidePendingCompletion merchantShortId opCity dashboardUser =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Ride.getRidePendingCompletion merchantShortId opCity
    )

postRidePayoutOfferSync :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.RiderPlatform.Management.Ride.MultipleRideSyncReq -> Environment.FlowHandler Dashboard.Common.Ride.MultipleRideSyncResp
postRidePayoutOfferSync merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/RIDE/POST_RIDE_PAYOUT_OFFER_SYNC" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Ride.postRidePayoutOfferSync merchantShortId opCity (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )

postRideCancelMultiple :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> API.Types.RiderPlatform.Management.Ride.MultipleRideCancelReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess
postRideCancelMultiple merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND_MANAGEMENT "RIDER_MANAGEMENT/RIDE/POST_RIDE_CANCEL_MULTIPLE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Ride.postRideCancelMultiple merchantShortId opCity req
    )

getRideKaptureList :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe (Kernel.Types.Id.ShortId Dashboard.Common.Ride) -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler API.Types.RiderPlatform.Management.Ride.TicketRideListRes
getRideKaptureList merchantShortId opCity dashboardUser rideShortId countryCode phoneNumber supportPhoneNumber =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Ride.getRideKaptureList merchantShortId opCity rideShortId countryCode phoneNumber supportPhoneNumber
    )

getRideFlowDebugBap :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Environment.FlowHandler Dashboard.Common.RideDebug.BAPSideDebug
getRideFlowDebugBap merchantShortId opCity dashboardUser bapBookingId bapRideId bapRideShortId bapSearchRequestId bppBookingId transactionId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.Ride.getRideFlowDebugBap merchantShortId opCity bapBookingId bapRideId bapRideShortId bapSearchRequestId bppBookingId transactionId
    )
