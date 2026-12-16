-- | Hand-written handlers for the Zone Live Bookings routes (every endpoint is
-- @appServerHandler: custom@). The screen only reads: assigning, unassigning and ops notes are done
-- from Scheduled Bookings.
--
-- nearbyDrivers works for scheduled and OTP bookings picked up at a zone of this city.
module Domain.Action.DashboardAuth.Management.ZoneLiveBookings
  ( getZoneLiveBookingsMyZones,
    getZoneLiveBookingsBookings,
    getZoneLiveBookingsNeedsAction,
    getZoneLiveBookingsCancellations,
    getZoneLiveBookingsRequests,
    getZoneLiveBookingsInfo,
    getZoneLiveBookingsNearbyDrivers,
  )
where

import qualified API.Types.ProviderPlatform.Management.ScheduledBooking as SBCommon
import qualified API.Types.ProviderPlatform.Management.ZoneLiveBookings as Common
import qualified Domain.Action.Dashboard.Management.ZoneLiveBookings as DZone
import qualified Domain.Types.Merchant as DM
import qualified Environment
import Kernel.Prelude
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id (ShortId (..))
import Tools.Auth.DashboardUserAuth (DashboardUser)

getZoneLiveBookingsMyZones :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Environment.Flow Common.ZoneListRes
getZoneLiveBookingsMyZones merchantShortId opCity _dashboardUser =
  DZone.getZoneLiveBookingsMyZones merchantShortId opCity

getZoneLiveBookingsBookings ::
  ShortId DM.Merchant ->
  Context.City ->
  DashboardUser ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe SBCommon.AssignmentStatus ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe Int ->
  Maybe Int ->
  Environment.Flow Common.ZoneBookingsRes
getZoneLiveBookingsBookings merchantShortId opCity _dashboardUser =
  DZone.getZoneLiveBookingsBookings merchantShortId opCity

getZoneLiveBookingsNeedsAction :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Int -> Environment.Flow Common.ZoneNeedsActionRes
getZoneLiveBookingsNeedsAction merchantShortId opCity _dashboardUser =
  DZone.getZoneLiveBookingsNeedsAction merchantShortId opCity

getZoneLiveBookingsCancellations ::
  ShortId DM.Merchant ->
  Context.City ->
  DashboardUser ->
  Maybe Text ->
  Maybe Text ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe Int ->
  Maybe Int ->
  Environment.Flow Common.ZoneCancellationsRes
getZoneLiveBookingsCancellations merchantShortId opCity _dashboardUser =
  DZone.getZoneLiveBookingsCancellations merchantShortId opCity

getZoneLiveBookingsRequests :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Maybe Text -> Maybe Text -> Maybe Int -> Maybe Int -> Maybe Int -> Environment.Flow Common.ZoneRequestsRes
getZoneLiveBookingsRequests merchantShortId opCity _dashboardUser =
  DZone.getZoneLiveBookingsRequests merchantShortId opCity

getZoneLiveBookingsInfo :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> Environment.Flow Common.ZoneBookingInfoRes
getZoneLiveBookingsInfo merchantShortId opCity _dashboardUser =
  DZone.getZoneLiveBookingsInfo merchantShortId opCity

getZoneLiveBookingsNearbyDrivers ::
  ShortId DM.Merchant ->
  Context.City ->
  DashboardUser ->
  Text ->
  Maybe Double ->
  Maybe Int ->
  Maybe Int ->
  Maybe Text ->
  Maybe Bool ->
  Maybe Double ->
  Maybe Int ->
  Maybe Int ->
  Maybe SBCommon.NearbyDriverSortBy ->
  Environment.Flow SBCommon.NearbyDriversRes
getZoneLiveBookingsNearbyDrivers merchantShortId opCity _dashboardUser =
  DZone.getZoneLiveBookingsNearbyDrivers merchantShortId opCity
