-- | Hand-written handlers for the Zone Live Bookings routes. Every endpoint is
-- @appServerHandler: custom@, so each lands here with the verified session's 'DashboardUser',
-- which decides what the client never does:
--
-- * which pickup zones the caller sees — 'zoneScope', from person_resource_access
--   (SPECIAL_LOCATION): no rows or a wildcard row is every zone in the city, otherwise the granted
--   ids. FOS staff get specific zones, city ops get none (all).
-- * the read audit — every list or detail that returns phone numbers is logged once per
--   caller, endpoint and zone every few minutes ('auditDashboardRead'); writes go through the
--   usual 'auditDashboardAction'.
--
-- Driver actions reuse the Scheduled Bookings logic once the booking's pickup zone has passed the
-- scope check, so they stay scheduled-only and keep their own checks.
module Domain.Action.DashboardAuth.Management.ZoneLiveBookings
  ( getZoneLiveBookingsMyZones,
    getZoneLiveBookingsSummary,
    getZoneLiveBookingsBookings,
    getZoneLiveBookingsNeedsAction,
    getZoneLiveBookingsCancellations,
    getZoneLiveBookingsRequests,
    getZoneLiveBookingsInfo,
    getZoneLiveBookingsDriverDistance,
    getZoneLiveBookingsNearbyDrivers,
    postZoneLiveBookingsAssign,
    postZoneLiveBookingsUnassign,
    postZoneLiveBookingsOpsNote,
  )
where

import qualified API.Types.ProviderPlatform.Management.ScheduledBooking as SBCommon
import qualified API.Types.ProviderPlatform.Management.ZoneLiveBookings as Common
import qualified Domain.Action.Dashboard.Management.ScheduledBooking as DSB
import qualified Domain.Action.Dashboard.Management.ZoneLiveBookings as DZone
import qualified "lib-dashboard" Domain.Types.ResourceScope as DResourceScope
import qualified "lib-dashboard" Domain.Types.ServerName as DSN
import qualified Domain.Types.Merchant as DM
import qualified Environment
import Kernel.Prelude
import qualified Kernel.Types.APISuccess as APISuccess
import qualified Kernel.Types.Beckn.Context as Context
import Kernel.Types.Id (ShortId (..))
import Tools.Auth.DashboardUserAuth (DashboardUser, auditDashboardRead, dashboardRequestorId, requestorResourceScope)

zoneScope :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Environment.Flow DZone.ZoneScope
zoneScope merchantShortId opCity dashboardUser =
  requestorResourceScope dashboardUser merchantShortId.getShortId opCity DResourceScope.SPECIAL_LOCATION

-- | Logs that the caller saw rider / driver phone numbers through this endpoint.
auditPhoneRead :: DashboardUser -> Text -> Text -> Environment.Flow ()
auditPhoneRead dashboardUser endpointName scope =
  auditDashboardRead DSN.DRIVER_OFFER_BPP_MANAGEMENT ("PROVIDER_MANAGEMENT/ZONE_LIVE_BOOKINGS/" <> endpointName) dashboardUser scope

zoneAuditScope :: Maybe Text -> Text
zoneAuditScope mbSpecialLocationId = "specialLocationId=" <> fromMaybe "" mbSpecialLocationId

transactionAuditScope :: Text -> Text
transactionAuditScope transactionId = "transactionId=" <> transactionId

getZoneLiveBookingsMyZones :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Environment.Flow Common.ZoneListRes
getZoneLiveBookingsMyZones merchantShortId opCity dashboardUser = do
  scope <- zoneScope merchantShortId opCity dashboardUser
  DZone.getZoneLiveBookingsMyZones merchantShortId opCity scope

getZoneLiveBookingsSummary :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Maybe Text -> Maybe Text -> Environment.Flow Common.ZoneSummaryRes
getZoneLiveBookingsSummary merchantShortId opCity dashboardUser mbSpecialLocationId mbGateId = do
  scope <- zoneScope merchantShortId opCity dashboardUser
  DZone.getZoneLiveBookingsSummary merchantShortId opCity scope mbSpecialLocationId mbGateId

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
getZoneLiveBookingsBookings merchantShortId opCity dashboardUser mbSpecialLocationId mbGateId mbTripCategory mbAssignmentStatus mbFrom mbTo mbLimit mbOffset = do
  scope <- zoneScope merchantShortId opCity dashboardUser
  res <- DZone.getZoneLiveBookingsBookings merchantShortId opCity scope mbSpecialLocationId mbGateId mbTripCategory mbAssignmentStatus mbFrom mbTo mbLimit mbOffset
  auditPhoneRead dashboardUser "GET_ZONE_LIVE_BOOKINGS_BOOKINGS" (zoneAuditScope mbSpecialLocationId)
  pure res

getZoneLiveBookingsNeedsAction :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Int -> Environment.Flow Common.ZoneNeedsActionRes
getZoneLiveBookingsNeedsAction merchantShortId opCity dashboardUser mbSpecialLocationId mbGateId mbTripCategory mbWaitLimitMin = do
  scope <- zoneScope merchantShortId opCity dashboardUser
  res <- DZone.getZoneLiveBookingsNeedsAction merchantShortId opCity scope mbSpecialLocationId mbGateId mbTripCategory mbWaitLimitMin
  auditPhoneRead dashboardUser "GET_ZONE_LIVE_BOOKINGS_NEEDS_ACTION" (zoneAuditScope mbSpecialLocationId)
  pure res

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
getZoneLiveBookingsCancellations merchantShortId opCity dashboardUser mbSpecialLocationId mbGateId mbFrom mbTo mbLimit mbOffset = do
  scope <- zoneScope merchantShortId opCity dashboardUser
  res <- DZone.getZoneLiveBookingsCancellations merchantShortId opCity scope mbSpecialLocationId mbGateId mbFrom mbTo mbLimit mbOffset
  auditPhoneRead dashboardUser "GET_ZONE_LIVE_BOOKINGS_CANCELLATIONS" (zoneAuditScope mbSpecialLocationId)
  pure res

getZoneLiveBookingsRequests :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Maybe Text -> Maybe Text -> Maybe Int -> Maybe Int -> Maybe Int -> Environment.Flow Common.ZoneRequestsRes
getZoneLiveBookingsRequests merchantShortId opCity dashboardUser mbSpecialLocationId mbGateId mbWindowMin mbLimit mbOffset = do
  scope <- zoneScope merchantShortId opCity dashboardUser
  res <- DZone.getZoneLiveBookingsRequests merchantShortId opCity scope mbSpecialLocationId mbGateId mbWindowMin mbLimit mbOffset
  auditPhoneRead dashboardUser "GET_ZONE_LIVE_BOOKINGS_REQUESTS" (zoneAuditScope mbSpecialLocationId)
  pure res

getZoneLiveBookingsInfo :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> Environment.Flow Common.ZoneBookingInfoRes
getZoneLiveBookingsInfo merchantShortId opCity dashboardUser transactionId = do
  scope <- zoneScope merchantShortId opCity dashboardUser
  res <- DZone.getZoneLiveBookingsInfo merchantShortId opCity scope transactionId
  auditPhoneRead dashboardUser "GET_ZONE_LIVE_BOOKINGS_INFO" (transactionAuditScope transactionId)
  pure res

getZoneLiveBookingsDriverDistance :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> Environment.Flow SBCommon.DriverDistanceRes
getZoneLiveBookingsDriverDistance merchantShortId opCity dashboardUser transactionId = do
  scope <- zoneScope merchantShortId opCity dashboardUser
  DZone.getZoneLiveBookingsDriverDistance merchantShortId opCity scope transactionId

-- | Query order follows the spec's list (radiusKm first); Scheduled Bookings takes them alphabetically.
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
getZoneLiveBookingsNearbyDrivers merchantShortId opCity dashboardUser transactionId mbRadiusKm mbLimit mbOffset mbTags mbOnlyFavourites mbMinRating mbMaxCancellationRatePercent mbMinCompletedRides mbSortBy = do
  checkTransaction merchantShortId opCity dashboardUser transactionId
  res <- DSB.getScheduledBookingNearbyDrivers merchantShortId opCity transactionId mbLimit mbMaxCancellationRatePercent mbMinCompletedRides mbMinRating mbOffset mbOnlyFavourites mbRadiusKm mbSortBy mbTags
  auditPhoneRead dashboardUser "GET_ZONE_LIVE_BOOKINGS_NEARBY_DRIVERS" (transactionAuditScope transactionId)
  pure res

postZoneLiveBookingsAssign :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> SBCommon.AssignDriverReq -> Environment.Flow APISuccess.APISuccess
postZoneLiveBookingsAssign merchantShortId opCity dashboardUser transactionId req = do
  checkTransaction merchantShortId opCity dashboardUser transactionId
  DSB.postScheduledBookingAssign merchantShortId opCity transactionId (Just $ dashboardRequestorId dashboardUser) req

postZoneLiveBookingsUnassign :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> Environment.Flow APISuccess.APISuccess
postZoneLiveBookingsUnassign merchantShortId opCity dashboardUser transactionId = do
  checkTransaction merchantShortId opCity dashboardUser transactionId
  DSB.postScheduledBookingUnassign merchantShortId opCity transactionId (Just $ dashboardRequestorId dashboardUser)

postZoneLiveBookingsOpsNote :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> SBCommon.OpsNoteReq -> Environment.Flow APISuccess.APISuccess
postZoneLiveBookingsOpsNote merchantShortId opCity dashboardUser transactionId req = do
  checkTransaction merchantShortId opCity dashboardUser transactionId
  DSB.postScheduledBookingOpsNote merchantShortId opCity transactionId (Just $ dashboardRequestorId dashboardUser) req

-- | The booking must be picked up at a zone the caller may see; otherwise BookingNotFound, as for an unknown one.
checkTransaction :: ShortId DM.Merchant -> Context.City -> DashboardUser -> Text -> Environment.Flow ()
checkTransaction merchantShortId opCity dashboardUser transactionId = do
  scope <- zoneScope merchantShortId opCity dashboardUser
  void $ DZone.checkZoneTransaction merchantShortId opCity scope transactionId
