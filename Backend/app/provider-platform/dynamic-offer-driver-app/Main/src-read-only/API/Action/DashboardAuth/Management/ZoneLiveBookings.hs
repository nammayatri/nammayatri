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
import EulerHS.Prelude hiding (sortBy, sortOn)
import qualified Kernel.Prelude
import qualified Kernel.Types.Beckn.Context
import qualified Kernel.Types.Id
import Kernel.Utils.Common
import Servant
import qualified Tools.ActorInfo
import Tools.Auth
import Tools.Auth.DashboardUserAuth

type API = "zoneLiveBookings" :> (GetZoneLiveBookingsMyZones :<|> GetZoneLiveBookingsBookings :<|> GetZoneLiveBookingsNeedsAction :<|> GetZoneLiveBookingsCancellations :<|> GetZoneLiveBookingsRequests :<|> GetZoneLiveBookingsInfo :<|> GetZoneLiveBookingsNearbyDrivers)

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

handler :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> Environment.FlowServer API
handler merchantId city = getZoneLiveBookingsMyZones merchantId city :<|> getZoneLiveBookingsBookings merchantId city :<|> getZoneLiveBookingsNeedsAction merchantId city :<|> getZoneLiveBookingsCancellations merchantId city :<|> getZoneLiveBookingsRequests merchantId city :<|> getZoneLiveBookingsInfo merchantId city :<|> getZoneLiveBookingsNearbyDrivers merchantId city

getZoneLiveBookingsMyZones :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Environment.FlowHandler API.Types.ProviderPlatform.Management.ZoneLiveBookings.ZoneListRes
getZoneLiveBookingsMyZones merchantShortId opCity dashboardUser =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.ZoneLiveBookings.getZoneLiveBookingsMyZones merchantShortId opCity dashboardUser
    )

getZoneLiveBookingsBookings :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.ScheduledBooking.AssignmentStatus -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.ProviderPlatform.Management.ZoneLiveBookings.ZoneBookingsRes
getZoneLiveBookingsBookings merchantShortId opCity dashboardUser specialLocationId gateId tripCategory assignmentStatus from to limit offset =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.ZoneLiveBookings.getZoneLiveBookingsBookings merchantShortId opCity dashboardUser specialLocationId gateId tripCategory assignmentStatus from to limit offset
    )

getZoneLiveBookingsNeedsAction :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.ProviderPlatform.Management.ZoneLiveBookings.ZoneNeedsActionRes
getZoneLiveBookingsNeedsAction merchantShortId opCity dashboardUser specialLocationId gateId tripCategory waitLimitMin =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.ZoneLiveBookings.getZoneLiveBookingsNeedsAction merchantShortId opCity dashboardUser specialLocationId gateId tripCategory waitLimitMin
    )

getZoneLiveBookingsCancellations :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe Kernel.Prelude.UTCTime -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.ProviderPlatform.Management.ZoneLiveBookings.ZoneCancellationsRes
getZoneLiveBookingsCancellations merchantShortId opCity dashboardUser specialLocationId gateId from to limit offset =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.ZoneLiveBookings.getZoneLiveBookingsCancellations merchantShortId opCity dashboardUser specialLocationId gateId from to limit offset
    )

getZoneLiveBookingsRequests :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Environment.FlowHandler API.Types.ProviderPlatform.Management.ZoneLiveBookings.ZoneRequestsRes
getZoneLiveBookingsRequests merchantShortId opCity dashboardUser specialLocationId gateId windowMin limit offset =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.ZoneLiveBookings.getZoneLiveBookingsRequests merchantShortId opCity dashboardUser specialLocationId gateId windowMin limit offset
    )

getZoneLiveBookingsInfo :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Text -> Environment.FlowHandler API.Types.ProviderPlatform.Management.ZoneLiveBookings.ZoneBookingInfoRes
getZoneLiveBookingsInfo merchantShortId opCity dashboardUser transactionId =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.ZoneLiveBookings.getZoneLiveBookingsInfo merchantShortId opCity dashboardUser transactionId
    )

getZoneLiveBookingsNearbyDrivers :: Kernel.Types.Id.ShortId Domain.Types.Merchant.Merchant -> Kernel.Types.Beckn.Context.City -> DashboardUser -> Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Double -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Text -> Kernel.Prelude.Maybe Kernel.Prelude.Bool -> Kernel.Prelude.Maybe Kernel.Prelude.Double -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe Kernel.Prelude.Int -> Kernel.Prelude.Maybe API.Types.ProviderPlatform.Management.ScheduledBooking.NearbyDriverSortBy -> Environment.FlowHandler API.Types.ProviderPlatform.Management.ScheduledBooking.NearbyDriversRes
getZoneLiveBookingsNearbyDrivers merchantShortId opCity dashboardUser transactionId radiusKm limit offset tags onlyFavourites minRating maxCancellationRatePercent minCompletedRides sortBy =
  withDashboardFlowHandlerAPI $
    ( do
        Tools.Auth.DashboardUserAuth.enforceMerchantCityAccessForUser dashboardUser merchantShortId opCity
        Tools.ActorInfo.withDashboardUserActorInfo dashboardUser $ Domain.Action.DashboardAuth.Management.ZoneLiveBookings.getZoneLiveBookingsNearbyDrivers merchantShortId opCity dashboardUser transactionId radiusKm limit offset tags onlyFavourites minRating maxCancellationRatePercent minCompletedRides sortBy
    )
