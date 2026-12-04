{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.RideBooking.Ride
  ( API,
    handler,
  )
where

import qualified API.Types.Dashboard.RideBooking.Ride
import qualified Control.Lens
import qualified Dashboard.Common
import qualified Domain.Action.Dashboard.RideBooking.Ride
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (sortBy, sortOn)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "ride" :> (PostRideStart :<|> PostRideScheduledActivate :<|> PostRideEnd :<|> GetRideCurrentActiveRide :<|> PostRideCancel :<|> PostRideBookingWithVehicleNumberAndPhone)

type PostRideStart = DashboardUserAuth 'DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/RIDE/POST_RIDE_START" :> API.Types.Dashboard.RideBooking.Ride.PostRideStart

type PostRideScheduledActivate = DashboardUserAuth 'DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/RIDE/POST_RIDE_SCHEDULED_ACTIVATE" :> API.Types.Dashboard.RideBooking.Ride.PostRideScheduledActivate

type PostRideEnd = DashboardUserAuth 'DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/RIDE/POST_RIDE_END" :> API.Types.Dashboard.RideBooking.Ride.PostRideEnd

type GetRideCurrentActiveRide = DashboardUserAuth 'DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/RIDE/GET_RIDE_CURRENT_ACTIVE_RIDE" :> API.Types.Dashboard.RideBooking.Ride.GetRideCurrentActiveRide

type PostRideCancel = DashboardUserAuth 'DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/RIDE/POST_RIDE_CANCEL" :> API.Types.Dashboard.RideBooking.Ride.PostRideCancel

type PostRideBookingWithVehicleNumberAndPhone =
  DashboardUserAuth
    'DRIVER_OFFER_BPP
    "PROVIDER_RIDE_BOOKING/RIDE/POST_RIDE_BOOKING_WITH_VEHICLE_NUMBER_AND_PHONE"
    :> API.Types.Dashboard.RideBooking.Ride.PostRideBookingWithVehicleNumberAndPhone

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = postRideStart merchantId city :<|> postRideScheduledActivate merchantId city :<|> postRideEnd merchantId city :<|> getRideCurrentActiveRide merchantId city :<|> postRideCancel merchantId city :<|> postRideBookingWithVehicleNumberAndPhone merchantId city

postRideStart :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Ride -> (API.Types.Dashboard.RideBooking.Ride.StartRideReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postRideStart merchantShortId opCity dashboardUser rideId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/RIDE/POST_RIDE_START" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Ride.postRideStart merchantShortId opCity rideId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )

postRideScheduledActivate :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Ride -> (API.Types.Dashboard.RideBooking.Ride.ActivateScheduledRideReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postRideScheduledActivate merchantShortId opCity dashboardUser rideId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/RIDE/POST_RIDE_SCHEDULED_ACTIVATE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Ride.postRideScheduledActivate merchantShortId opCity rideId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )

postRideEnd :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Ride -> (API.Types.Dashboard.RideBooking.Ride.EndRideReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postRideEnd merchantShortId opCity dashboardUser rideId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/RIDE/POST_RIDE_END" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Ride.postRideEnd merchantShortId opCity rideId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )

getRideCurrentActiveRide :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler (Kernel.Types.Id.Id Dashboard.Common.Ride))))
getRideCurrentActiveRide merchantShortId opCity dashboardUser vehicleNumber =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Ride.getRideCurrentActiveRide merchantShortId opCity vehicleNumber
    )

postRideCancel :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Dashboard.Common.Ride -> (API.Types.Dashboard.RideBooking.Ride.CancelRideReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess))))
postRideCancel merchantShortId opCity dashboardUser rideId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/RIDE/POST_RIDE_CANCEL" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Ride.postRideCancel merchantShortId opCity rideId (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )

postRideBookingWithVehicleNumberAndPhone :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (API.Types.Dashboard.RideBooking.Ride.BookingWithVehicleAndPhoneReq -> Environment.FlowHandler API.Types.Dashboard.RideBooking.Ride.BookingWithVehicleAndPhoneRes)))
postRideBookingWithVehicleNumberAndPhone merchantShortId opCity dashboardUser req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.DRIVER_OFFER_BPP "PROVIDER_RIDE_BOOKING/RIDE/POST_RIDE_BOOKING_WITH_VEHICLE_NUMBER_AND_PHONE" dashboardUser (Kernel.Prelude.Just req)
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Ride.postRideBookingWithVehicleNumberAndPhone merchantShortId opCity (Kernel.Prelude.Just (Tools.Auth.DashboardUserAuth.dashboardRequestorId dashboardUser)) req
    )
