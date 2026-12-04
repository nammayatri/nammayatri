{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.RideBooking.Cancel
  ( API,
    handler,
  )
where

import qualified API.Types.Dashboard.RideBooking.Cancel
import qualified Control.Lens
import qualified Domain.Action.Dashboard.RideBooking.Cancel
import qualified "this" Domain.Action.UI.Cancel
import qualified "this" Domain.Types.Booking
import qualified Domain.Types.Merchant
import qualified "this" Domain.Types.Person
import qualified Environment
import EulerHS.Prelude hiding (sortOn)
import qualified Kernel.Prelude
import qualified Kernel.Types.APISuccess
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "rideBooking" :> PostCancelBooking

type PostCancelBooking = DashboardUserAuth 'APP_BACKEND "RIDER_RIDE_BOOKING/CANCEL/POST_CANCEL_BOOKING" :> API.Types.Dashboard.RideBooking.Cancel.PostCancelBooking

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = postCancelBooking merchantId city

postCancelBooking :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Types.Id.Id Domain.Types.Booking.Booking -> (Kernel.Types.Id.Id Domain.Types.Person.Person -> (Domain.Action.UI.Cancel.CancelReq -> Environment.FlowHandler Kernel.Types.APISuccess.APISuccess)))))
postCancelBooking merchantShortId opCity dashboardUser rideBookingId customerId req =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.Auth.DashboardUserAuth.auditDashboardAction Tools.Auth.DashboardUserAuth.APP_BACKEND "RIDER_RIDE_BOOKING/CANCEL/POST_CANCEL_BOOKING" dashboardUser (Kernel.Prelude.Nothing :: Kernel.Prelude.Maybe ())
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.Dashboard.RideBooking.Cancel.postCancelBooking merchantShortId opCity rideBookingId customerId req
    )
