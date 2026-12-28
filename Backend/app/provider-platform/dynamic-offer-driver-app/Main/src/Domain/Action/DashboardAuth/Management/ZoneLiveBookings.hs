-- | Hand-written handlers for the Zone Live Bookings routes (every endpoint is
-- @appServerHandler: custom@).
--
-- Whoever holds the Scheduled Bookings capabilities these routes are bound to sees every zone of the
-- city.
--
-- Assign, unassign and OTP ride start act as the session's dashboard user; ops notes are still added
-- from Scheduled Bookings.
module Domain.Action.DashboardAuth.Management.ZoneLiveBookings
  ( getZoneLiveBookingsMyZones,
    getZoneLiveBookingsBookings,
    getZoneLiveBookingsNeedsAction,
    getZoneLiveBookingsCancellations,
    getZoneLiveBookingsRequests,
    getZoneLiveBookingsInfo,
    getZoneLiveBookingsNearbyDrivers,
    postZoneLiveBookingsAssign,
    postZoneLiveBookingsUnassign,
    postZoneLiveBookingsStartOtpRide,
  )
where

import qualified API.Types.ProviderPlatform.Management.ScheduledBooking as SBCommon
import qualified API.Types.ProviderPlatform.Management.ZoneLiveBookings as Common
-- The audit trail's HideSecrets instances for the requests (the ride code is masked).
import Dashboard.ProviderPlatform.Management.ZoneLiveBookings ()
import qualified Domain.Action.Dashboard.Management.ZoneLiveBookings as DZone
import qualified Domain.Types.Merchant as DM
import qualified Environment
import Kernel.Prelude
import qualified Kernel.Types.APISuccess as APISuccess
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id (ShortId (..))
import Tools.Auth.DashboardUserAuth (DashboardUser, dashboardRequestorId)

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
  Maybe Text ->
  Maybe UTCTime ->
  Maybe UTCTime ->
  Maybe Int ->
  Maybe Int ->
  Environment.Flow Common.ZoneCancellationsRes
getZoneLiveBookingsCancellations merchantShortId opCity _dashboardUser =
  DZone.getZoneLiveBookingsCancellations merchantShortId opCity

getZoneLiveBookingsRequests ::
  ShortId DM.Merchant ->
  Context.City ->
  DashboardUser ->
  Maybe Text ->
  Maybe Text ->
  Maybe Text ->
  Maybe Int ->
  Maybe Int ->
  Maybe Int ->
  Environment.Flow Common.ZoneRequestsRes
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

postZoneLiveBookingsAssign :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> SBCommon.AssignDriverReq -> Environment.Flow APISuccess.APISuccess
postZoneLiveBookingsAssign merchantShortId opCity dashboardUser transactionId req =
  DZone.postZoneLiveBookingsAssign merchantShortId opCity transactionId (dashboardRequestorId dashboardUser) req

postZoneLiveBookingsUnassign :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> Environment.Flow APISuccess.APISuccess
postZoneLiveBookingsUnassign merchantShortId opCity dashboardUser transactionId =
  DZone.postZoneLiveBookingsUnassign merchantShortId opCity transactionId (dashboardRequestorId dashboardUser)

postZoneLiveBookingsStartOtpRide :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> Common.StartOtpRideReq -> Environment.Flow APISuccess.APISuccess
postZoneLiveBookingsStartOtpRide merchantShortId opCity dashboardUser transactionId req =
  DZone.postZoneLiveBookingsStartOtpRide merchantShortId opCity transactionId (dashboardRequestorId dashboardUser) req
