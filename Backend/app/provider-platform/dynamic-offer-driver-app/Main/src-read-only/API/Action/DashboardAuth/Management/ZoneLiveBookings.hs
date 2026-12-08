{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}

module API.Action.DashboardAuth.Management.ZoneLiveBookings
  ( API,
    handler,
  )
where

import qualified API.Types.ProviderPlatform.Management.ScheduledBooking
import qualified API.Types.ProviderPlatform.Management.ZoneLiveBookings
import qualified Control.Lens
import qualified Domain.Action.Dashboard.Management.ZoneLiveBookings
import qualified Domain.Action.DashboardAuth.Management.ZoneLiveBookings
import qualified Domain.Types.Merchant
import qualified Domain.Types.Person
import qualified Environment
import EulerHS.Prelude
import qualified Kernel.Prelude
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "zoneLiveBookings" :> (GetZoneLiveBookingsMyZones :<|> (GetZoneLiveBookingsBookings :<|> (GetZoneLiveBookingsNeedsAction :<|> (GetZoneLiveBookingsCancellations :<|> (GetZoneLiveBookingsRequests :<|> (GetZoneLiveBookingsInfo :<|> GetZoneLiveBookingsNearbyDrivers))))))

type GetZoneLiveBookingsMyZones =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/ZONE_LIVE_BOOKINGS/GET_ZONE_LIVE_BOOKINGS_MY_ZONES"
    :> API.Types.ProviderPlatform.Management.ZoneLiveBookings.GetZoneLiveBookingsMyZones

type GetZoneLiveBookingsBookings =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/ZONE_LIVE_BOOKINGS/GET_ZONE_LIVE_BOOKINGS_BOOKINGS"
    :> API.Types.ProviderPlatform.Management.ZoneLiveBookings.GetZoneLiveBookingsBookings

type GetZoneLiveBookingsNeedsAction =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/ZONE_LIVE_BOOKINGS/GET_ZONE_LIVE_BOOKINGS_NEEDS_ACTION"
    :> API.Types.ProviderPlatform.Management.ZoneLiveBookings.GetZoneLiveBookingsNeedsAction

type GetZoneLiveBookingsCancellations =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/ZONE_LIVE_BOOKINGS/GET_ZONE_LIVE_BOOKINGS_CANCELLATIONS"
    :> API.Types.ProviderPlatform.Management.ZoneLiveBookings.GetZoneLiveBookingsCancellations

type GetZoneLiveBookingsRequests =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/ZONE_LIVE_BOOKINGS/GET_ZONE_LIVE_BOOKINGS_REQUESTS"
    :> API.Types.ProviderPlatform.Management.ZoneLiveBookings.GetZoneLiveBookingsRequests

type GetZoneLiveBookingsInfo =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/ZONE_LIVE_BOOKINGS/GET_ZONE_LIVE_BOOKINGS_INFO"
    :> API.Types.ProviderPlatform.Management.ZoneLiveBookings.GetZoneLiveBookingsInfo

type GetZoneLiveBookingsNearbyDrivers =
  DashboardUserAuth
    'DRIVER_OFFER_BPP_MANAGEMENT
    "PROVIDER_MANAGEMENT/ZONE_LIVE_BOOKINGS/GET_ZONE_LIVE_BOOKINGS_NEARBY_DRIVERS"
    :> API.Types.ProviderPlatform.Management.ZoneLiveBookings.GetZoneLiveBookingsNearbyDrivers

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> Environment.FlowServer API)
handler merchantId city = getZoneLiveBookingsMyZones merchantId city :<|> getZoneLiveBookingsBookings merchantId city :<|> getZoneLiveBookingsNeedsAction merchantId city :<|> getZoneLiveBookingsCancellations merchantId city :<|> getZoneLiveBookingsRequests merchantId city :<|> getZoneLiveBookingsInfo merchantId city :<|> getZoneLiveBookingsNearbyDrivers merchantId city

getZoneLiveBookingsMyZones :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> Environment.FlowHandler API.Types.ProviderPlatform.Management.ZoneLiveBookings.ZoneListRes))
getZoneLiveBookingsMyZones a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a1 a3 a2
        Tools.ActorInfo.withDashboardUserActorInfo a1 $ Domain.Action.DashboardAuth.Management.ZoneLiveBookings.getZoneLiveBookingsMyZones a3 a2 a1
    )

getZoneLiveBookingsBookings :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.ScheduledBooking.AssignmentStatus -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.ProviderPlatform.Management.ZoneLiveBookings.ZoneBookingsRes))))))))))
getZoneLiveBookingsBookings a11 a10 a9 a8 a7 a6 a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a9 a11 a10
        Tools.ActorInfo.withDashboardUserActorInfo a9 $ Domain.Action.DashboardAuth.Management.ZoneLiveBookings.getZoneLiveBookingsBookings a11 a10 a9 a8 a7 a6 a5 a4 a3 a2 a1
    )

getZoneLiveBookingsNeedsAction :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.ProviderPlatform.Management.ZoneLiveBookings.ZoneNeedsActionRes))))))
getZoneLiveBookingsNeedsAction a7 a6 a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a5 a7 a6
        Tools.ActorInfo.withDashboardUserActorInfo a5 $ Domain.Action.DashboardAuth.Management.ZoneLiveBookings.getZoneLiveBookingsNeedsAction a7 a6 a5 a4 a3 a2 a1
    )

getZoneLiveBookingsCancellations :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.ProviderPlatform.Management.ZoneLiveBookings.ZoneCancellationsRes))))))))
getZoneLiveBookingsCancellations a9 a8 a7 a6 a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a7 a9 a8
        Tools.ActorInfo.withDashboardUserActorInfo a7 $ Domain.Action.DashboardAuth.Management.ZoneLiveBookings.getZoneLiveBookingsCancellations a9 a8 a7 a6 a5 a4 a3 a2 a1
    )

getZoneLiveBookingsRequests :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.ProviderPlatform.Management.ZoneLiveBookings.ZoneRequestsRes)))))))
getZoneLiveBookingsRequests a8 a7 a6 a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a6 a8 a7
        Tools.ActorInfo.withDashboardUserActorInfo a6 $ Domain.Action.DashboardAuth.Management.ZoneLiveBookings.getZoneLiveBookingsRequests a8 a7 a6 a5 a4 a3 a2 a1
    )

getZoneLiveBookingsInfo :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Management.ZoneLiveBookings.ZoneBookingInfoRes)))
getZoneLiveBookingsInfo a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a2 a4 a3
        Tools.ActorInfo.withDashboardUserActorInfo a2 $ Domain.Action.DashboardAuth.Management.ZoneLiveBookings.getZoneLiveBookingsInfo a4 a3 a2 a1
    )

getZoneLiveBookingsNearbyDrivers :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> (Kernel.Types.Beckn.Context.City -> (DashboardUser -> (Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Double -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Text -> (Kernel.Prelude.Maybe Kernel.Prelude.Bool -> (Kernel.Prelude.Maybe Kernel.Prelude.Double -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe Kernel.Prelude.Int -> (Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.ScheduledBooking.NearbyDriverSortBy -> Environment.FlowHandler API.Types.ProviderPlatform.Management.ScheduledBooking.NearbyDriversRes))))))))))))
getZoneLiveBookingsNearbyDrivers a13 a12 a11 a10 a9 a8 a7 a6 a5 a4 a3 a2 a1 =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser a11 a13 a12
        Tools.ActorInfo.withDashboardUserActorInfo a11 $ Domain.Action.DashboardAuth.Management.ZoneLiveBookings.getZoneLiveBookingsNearbyDrivers a13 a12 a11 a10 a9 a8 a7 a6 a5 a4 a3 a2 a1
    )
